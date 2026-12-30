#include "aihc_runtime_internal.h"

#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The generational collector. See docs/gc-design.md.

   The heap has three generations. The nursery, generation zero, is one run
   of regions that compiled code fills with a bump pointer between heap_start
   and heap_limit. Gen1 is a list of blocks that only the collector fills.
   Gen2 is a set of segments that never move an object. A collection of the
   generations up to g copies every live object of the nursery and gen1 that
   it covers one generation up, except that an object a scanned object of
   generation k refers to goes to generation k at least. Thus an old object
   points only at old objects after one scan, and the barrier entry for it
   can be dropped. A full collection marks the live gen2 objects in place.

   Gen2 is collected by an incremental snapshot-at-the-beginning marking:
   a cycle starts at the end of a collection that emptied gen1, the write
   barrier shades the old values of stores into old objects, and slices at
   the end of later collections mark until the mark stack and the stacks
   are done. A full collection runs a whole cycle in one pause.

   The gen1 blocks a collection copies away are relabeled FROM1 in the
   region table at its start, so one lookup tells whether a pointer names an
   object that moves. A copied object keeps its new address in its old
   header with the low two bits set to two: an info table pointer never has
   that pattern, because the second bit is set only on a blackhole, whose
   first bit is set as well.

   Objects that never move carry their age elsewhere. A large object and a
   pinned block keep it in their pinned block header, with the mark of the
   running collection. A continuation frame takes the age of its stack
   chunk. A static object is older than every generation: a minor collection
   reaches it only through the remembered set, and only a full collection
   traces the static reference tables. */

/* The capacity of a block of an old generation. Every object below the large
   object bound fits in one. */
#define AIHC_HEAP_BLOCK_REGIONS ((size_t)4)
#define AIHC_HEAP_BLOCK_BYTES (AIHC_HEAP_BLOCK_REGIONS * AIHC_REGION_BYTES)
/* The generation that is older than every heap generation. */
#define AIHC_GENERATION_STATIC 3U
/* The largest -F factor, and the bits it takes. */
#define AIHC_GEN2_FACTOR_BITS 10
#define AIHC_GEN2_FACTOR_MAX (UINT64_C(1) << AIHC_GEN2_FACTOR_BITS)

/* Gen2 segments. A segment is one block of regions that holds slots of one
   size class, with one bit for each slot. A set bit is an occupied slot. A
   full collection takes the bits of a segment as cleared until it marks an
   object in the segment, and sets the bit of each object it reaches. An
   object copied into gen2 sets its bit when it is allocated. Thus the
   bitmap is the free map of the allocator between full collections.

   The size classes are the word counts two to eight, and then four classes
   in each doubling: a class holds at most a quarter more than the object
   needs. The largest class holds every object below the large object
   bound. */
#define AIHC_SEGMENT_BYTES AIHC_HEAP_BLOCK_BYTES
#define AIHC_SEGMENT_REGIONS AIHC_HEAP_BLOCK_REGIONS
#define AIHC_SLOT_MIN_WORDS 2
#define AIHC_SLOT_MAX_WORDS 4096
#define AIHC_SEGMENT_MAX_SLOTS                                                 \
  (AIHC_SEGMENT_BYTES / (AIHC_SLOT_MIN_WORDS * sizeof(AihcSlot)))
#define AIHC_SEGMENT_BITMAP_WORDS (AIHC_SEGMENT_MAX_SLOTS / 64)
#define AIHC_SIZE_CLASS_COUNT 43U
/* The unswept segments one collection sweeps when it ends. */
#define AIHC_SWEEP_SLICE 64U
/* Gen2 is sparse when the bytes of its segments are at least this ratio of
   the bytes of its occupied slots, and at least the minimum. See
   aihc_gen2_reuse. */
#define AIHC_SPARSE_MINIMUM_BYTES (UINT64_C(64) << 20)
#define AIHC_SPARSE_NUMERATOR 3U
#define AIHC_SPARSE_DENOMINATOR 2U

/* A large boxed array keeps one card for each run of this many elements
   after its elements. The card is set when a store touches the run. */
#define AIHC_CARD_SHIFT 7
#define AIHC_CARD_ELEMENTS (UINT64_C(1) << AIHC_CARD_SHIFT)
/* A group byte follows the cards for each group of this many cards. A
   group is set when one of its cards turns dirty, so a scan of the dirty
   cards does not read the cards of a clean group. */
#define AIHC_CARD_GROUP_SHIFT 6
#define AIHC_CARD_GROUP_CARDS (UINT64_C(1) << AIHC_CARD_GROUP_SHIFT)

/* The least free bytes that a collection at the soft limit gives back to
   the host. */
#define AIHC_SOFT_LIMIT_TRIM_BYTES (UINT64_C(16) << 20)

/* The least live gen2 bytes that aihc_gen2_inflated uses. */
#define AIHC_EXACT_MINIMUM_BYTES (UINT64_C(64) << 20)

typedef struct AihcSegment {
  struct AihcSegment *link;
  /* The gen2 cycle whose marks the mark bitmap holds. A segment with an
     older epoch has no mark in the running cycle. */
  uint64_t epoch;
  uint32_t size_class;
  uint32_t slot_words;
  uint32_t slot_count;
  /* The slot below which every slot is occupied. */
  uint32_t cursor;
  /* Whether the allocator can fill the free slots during the active cycle.
     Such a segment can hold dead objects, so it needs a sweep after the
     cycle. */
  uint32_t reused;
  /* The multiplier that divides a byte offset by the slot bytes. See
     aihc_segment_slot_of. */
  uint64_t slot_reciprocal;
  /* The marks of the cycle of the epoch. */
  uint64_t bitmap[AIHC_SEGMENT_BITMAP_WORDS];
  /* The occupied slots: the live slots after the last sweep and the slots
     allocated since. The heap walk of the test drivers reads this map. */
  uint64_t occupied[AIHC_SEGMENT_BITMAP_WORDS];
  /* The slots that other capabilities can reach, in the local old space
     mode. A slot without the bit is private to the capability that filled
     it. */
  uint64_t shared[AIHC_SEGMENT_BITMAP_WORDS];
  /* The marks of the local collection of the owner, for its local epoch. */
  uint64_t local[AIHC_SEGMENT_BITMAP_WORDS];
  uint64_t local_epoch;
  /* The capability that fills the segment. Each private slot holds an
     object of this capability. */
  uint32_t owner;
  /* Not zero while the segment waits for the sweep of a gen2 cycle. */
  uint32_t unswept;
} AihcSegment;

/* The elements of a boxed array one mark step scans before it puts the
   rest back on the mark stack. */
#define AIHC_MARK_ARRAY_PIECE ((uint64_t)4096)

/* One item of mark work: an object, and for a boxed array the first
   element the step scans. */
typedef struct {
  AihcValue *object;
  uint64_t start;
} AihcMarkEntry;

typedef struct {
  AihcMarkEntry *items;
  size_t count;
  size_t capacity;
} AihcMarkStack;

_Static_assert(AIHC_SLOT_MAX_WORDS * sizeof(AihcSlot) >=
                   AIHC_LARGE_OBJECT_BYTES,
               "every object below the large object bound fits a size class");
_Static_assert(sizeof(AihcSegment) % sizeof(AihcSlot) == 0,
               "segment slots start at a word boundary");

/* The segments of one size class. Each capability fills a current segment
   of its own. The allocator takes available segments, which a sweep found
   room in, before it sweeps an unswept segment or acquires a new one. A
   filled segment waits for the next full collection. */
typedef struct {
  AihcSegment *available;
  AihcSegment *filled;
  AihcSegment *unswept;
} AihcSizeClass;

/* The largest -N count. */
#define AIHC_CAPABILITY_MAX UINT64_C(256)

static AihcSizeClass aihc_size_classes[AIHC_SIZE_CLASS_COUNT];
/* The current segment of each capability for each size class. A
   capability allocates in its own segments without a lock, so promotions
   on different capabilities run at the same time. */
static AihcSegment
    *aihc_gen2_current[AIHC_CAPABILITY_MAX][AIHC_SIZE_CLASS_COUNT];
/* The lock of the segment lists of the size classes and of the gen2 byte
   counts, or null on a machine without workers. The heap lock comes
   before it, and the region lock comes after it. */
static void *aihc_gen2_lock;

static void aihc_gen2_lock_acquire(void) {
  if (aihc_gen2_lock != NULL) {
    aihc_host_lock_acquire(aihc_gen2_lock);
  }
}

static void aihc_gen2_lock_release(void) {
  if (aihc_gen2_lock != NULL) {
    aihc_host_lock_release(aihc_gen2_lock);
  }
}

void aihc_gc_workers_init(void) {
  aihc_regions_set_lock(aihc_host_recursive_lock_new());
  aihc_gen2_lock = aihc_host_lock_new();
}
/* The size class the sweep slice looks at first. */
static unsigned aihc_sweep_class;
/* The work of the active gen2 cycle: the old objects that are marked and
   not yet scanned. */
static AihcMarkStack aihc_mark_stack;

/* The mark without a stop.

   With several capabilities, a capability does mark work at the end of its
   local collection while the other capabilities run. One capability marks
   at a time: it holds the marker flag. The flag guards the state of the
   marker outside a stop: the mark stack, the list of the static reference
   tables with their stamps, the set of the marked static objects, and the
   epoch of a segment. The leader of a stop needs no flag, because a
   capability that holds the flag does not park. The mark holds no heap
   lock. A gen2 object and a gen2 fixed block are released only at the end
   of a cycle, which is in a stop.

   The mutators write objects while the marker reads them. The deletion
   barrier keeps the snapshot: it shades the old value of a field before
   the store. A pointer field always holds a pointer, so the marker reads
   the old value or the new value. The new value is a global object,
   because a store into a global object promotes the value. The marker
   loads the header of an object one time and reads the states of a thunk
   as the barrier does. See aihc_shade_fields.

   The marker scans only some kinds of object without a stop: the objects
   of compiled code, the arrays, and the objects with no pointer field. A
   mutator changes a runtime record, such as an MVar or a waiter, in more
   than one store, and the scan of a waiter writes to it. The owner of a
   stack changes its frames without a lock. Thus a runtime record, and an
   object that names a frame, go on a list. A mark slice in a stop scans
   the objects of the list. The deferred frames of the stacks, the mark
   buffers of the other capabilities, the weak objects, and the end of the
   cycle also stay in a stop. When the mark without a stop has no work, it
   asks for that stop. */

/* The snapshot of the local heaps.

   A young object that exists at the start of a cycle can name an old
   object, and the deletion barrier does not shade for a store into a young
   object. Thus the snapshot scans the young objects as roots. The stop
   that starts a cycle after a local collection does not scan the local
   heap of each capability, because that work grows with the number of
   capabilities and with their gen1. It scans the local heap of its leader,
   which that collection made exact. Each other capability gets a pending
   mark.

   A capability with the mark takes its part of the snapshot before it
   runs program code: at the end of its park, or when it starts to run
   after an idle wait or a foreign call. See aihc_gc_snapshot_resume. It
   collects its gen1, and that collection shades each old object that it
   reaches, as a barrier does. The other capabilities run during this work.
   The collection reaches only live objects. Thus an old object that only
   a dead young object names gets no mark, and the cycle frees it.

   This is correct, because the capability changed no object between the
   start of the cycle and its collection, and no other capability can reach
   its local heap. An old object that a young object named at the start of
   the cycle still has that reference, or it is not reachable.

   The collection shades the result of each evacuation, and not only the
   referents of its survivors. The start of the cycle visited the roots
   and the frames when they named young objects, and it ignored those
   objects. A collection changes a reference to a young indirection, or to
   a young thunk with a value, into a reference to the target. When the
   target is old, the root or the frame then names an old object that no
   survivor names. A scan of the survivors after the collection does not
   find that object.

   The collection also shades the static reference table of each object that
   it scans. See aihc_scan_srt.

   A scan of the local heap as it is, with its dead objects, is correct
   too. The leader of a stop does that scan, and a capability does it when
   its collection needs a stop.

   The cycle does not end while a capability has the mark. The leader of a
   stop takes the snapshot for each capability that still has the mark: a
   mark slice does it when it has no other work, and each stop that is not
   a gen2 step does it at its start, because its collection can move the
   objects of every local heap. The leader scans the local heap of that
   capability as it is. */
static uint8_t aihc_snapshot_pending[AIHC_CAPABILITY_MAX];
/* The capability asks for the collection of its part of the snapshot. Its
   next local collection without a stop takes the flag. */
static uint8_t aihc_snapshot_wanted[AIHC_CAPABILITY_MAX];
/* The capability runs the collection of its part of the snapshot. */
static uint8_t aihc_snapshot_collecting[AIHC_CAPABILITY_MAX];

/* A capability or the marker thread uses the state of the marker outside
   a stop. An atomic exchange takes the flag. */
static int aihc_marker_busy;

/* The marker thread.

   With workers, one thread that is not a capability marks gen2 while a
   cycle is active. Its mark work is not a pause of a Haskell thread. It
   marks in pieces. For each piece it takes the marker flag, as a
   capability does for the mark without a stop, so one of them marks at a
   time. Between two pieces, a capability can take the flag and mark its
   buffer.

   The thread is not a capability, so a stop does not wait for it to park.
   Thus the marker lock guards the marking flag: the thread sets the flag
   before a piece, only when no stop is requested, and it clears the flag
   after the piece. The leader of a stop requests the stop first, and then
   it waits until the flag is clear. The thread holds the marker lock for
   a short time only, and it takes no other lock while it holds that lock.

   The thread sleeps on the marker condition when it has no work, when a
   stop is requested, or when a capability holds the marker flag. The end
   of a stop wakes it, and a capability that releases the marker flag
   wakes it if it waits for the flag. The thread does not poll.

   A capability with a full mark buffer cannot mark the buffer while the
   thread holds the flag. It moves the entries to the handoff buffer,
   which the heap lock guards. Each mark outside a stop, and each mark
   slice in a stop, marks the entries of the handoff buffer first. */
static void *aihc_marker_lock;
static void *aihc_marker_condition;
/* The thread runs. The flag does not change after the start. */
static int aihc_marker_thread;
/* The marker lock guards these two flags. The thread has a reason to look
   for work, and the thread marks a piece now. */
static int aihc_marker_wake;
static int aihc_marker_marking;
/* The thread waits for the marker flag. An atomic flag. */
static int aihc_marker_blocked;
/* The numbers of the thread for the collector profile. Only the thread
   adds to them. */
static uint64_t aihc_marker_thread_count;
static uint64_t aihc_marker_thread_ns;
static uint64_t aihc_marker_thread_bytes;
static uint64_t aihc_marker_thread_deferred;

static void aihc_marker_wake_up(void) {
  if (!aihc_marker_thread) {
    return;
  }
  aihc_host_lock_acquire(aihc_marker_lock);
  aihc_marker_wake = 1;
  aihc_host_condition_broadcast(aihc_marker_condition);
  aihc_host_lock_release(aihc_marker_lock);
}

/* Release the marker flag. The result is not zero when the marker thread
   waits for the flag. Then the caller calls aihc_marker_wake_up when it
   holds no lock. */
static int aihc_marker_flag_release(void) {
  __atomic_store_n(&aihc_marker_busy, 0, __ATOMIC_SEQ_CST);
  return __atomic_load_n(&aihc_marker_blocked, __ATOMIC_SEQ_CST);
}
/* The marker runs without a stop now. The marker flag guards this flag. */
static int aihc_marker_shared;
/* The scan of the current object found a frame. The marker flag guards
   this flag. */
static int aihc_marker_saw_frame;
/* The mark without a stop has no work, and a stop must do the next
   slice. The heap lock guards the flag. */
static int aihc_remark_wanted;
/* The objects that a mark slice in a stop scans. The marker flag guards
   the list. */
static AihcMarkStack aihc_mark_rescan;

typedef struct AihcCompactBlock {
  AihcValue *owner;
  struct AihcCompactBlock *next;
  size_t used;
  size_t capacity;
  _Alignas(8) size_t image_offset;
} AihcCompactBlock;

typedef struct {
  AihcSlot header;
  AihcCompactBlock *last;
  size_t next_capacity;
  uint64_t capacity;
} AihcCompact;

extern const AihcInfo aihc_frozen_array_info;

static const AihcInfo aihc_compact_info = {
    .object_kind = AIHC_OBJECT_NODE,
    .constructor_index = AIHC_INFO_NO_CONSTRUCTOR_INDEX,
    .field_count = (sizeof(AihcCompact) - sizeof(AihcSlot)) / sizeof(AihcSlot),
};

/* The copied bytes start here. The allocator metadata stays in the prefix
   of the run. The executable address gives the change in load address. */
typedef struct {
  uint64_t magic;
  uint64_t address;
  uint64_t executable;
  uint64_t used;
  uint64_t next_capacity;
} AihcCompactImage;

#define AIHC_COMPACT_IMAGE_MAGIC UINT64_C(0x41494843434e4601)

static AihcCompactImage *aihc_compact_image(AihcCompactBlock *block) {
  return (AihcCompactImage *)((uint8_t *)block + block->image_offset);
}

static void aihc_compact_write_image(AihcCompactBlock *block,
                                     size_t next_capacity) {
  AihcCompactImage *image = aihc_compact_image(block);
  *image = (AihcCompactImage){.magic = AIHC_COMPACT_IMAGE_MAGIC,
                              .address = (uintptr_t)image,
                              .executable = (uintptr_t)&aihc_compact_info,
                              .used = block->used - block->image_offset,
                              .next_capacity = next_capacity};
}

static void aihc_compact_release_blocks(AihcCompactBlock *block) {
  while (block != NULL) {
    AihcCompactBlock *next = block->next;
    aihc_regions_release(block);
    block = next;
  }
}

static AihcCompactBlock *aihc_compact_block(const AihcValue *value) {
  return aihc_region_run_base(value);
}

static AihcValue *aihc_compact_owner(const AihcValue *value) {
  return aihc_compact_block(value)->owner;
}

static void aihc_mark_old(AihcCapability *capability, AihcValue *value);
static int aihc_marks_object(const AihcValue *object);
static void aihc_shade_fields(AihcCapability *capability, AihcValue *object);
static void aihc_shade_object(AihcCapability *capability, AihcValue *object);
static void aihc_shade_old(AihcCapability *capability, AihcValue *value);
static void aihc_shade_elements(AihcCapability *capability, AihcValue *array,
                                uint64_t first, uint64_t end);
static void aihc_shade_frames(AihcCapability *capability, AihcValue *frame);
static void aihc_shade_srt(AihcCapability *capability, const AihcSrt *srt);
static void aihc_shade_finish(AihcCapability *capability);
static void aihc_mark_buffers_clear(void);
static void aihc_mark_frames(AihcCapability *capability, AihcValue *frame);
static void aihc_stack_mark_lock(AihcStack *stack);
static void aihc_stack_mark_unlock(AihcStack *stack);
static int aihc_frame_above(const AihcValue *first, const AihcValue *second);
typedef struct AihcGcContext AihcGcContext;
static void aihc_reach_frame(AihcGcContext *context, AihcValue *frame);
static int aihc_frame_is_live(const AihcCapability *capability,
                              const AihcValue *frame);
#ifdef AIHC_GC_VERIFY
static void aihc_gc_verify(AihcCapability *capability, uint64_t root_count,
                           AihcSlot *roots, const AihcSrt *srt,
                           const AihcCapability *local);
#endif

struct AihcGcContext {
  AihcCapability *capability;
  /* The oldest generation this collection copies. */
  unsigned collected;
  /* The generation that receives the survivors of the nursery: gen1, or
     gen2 when the -B count is zero. */
  unsigned young_target;
  /* The generation that receives the survivors of gen1: gen2, or gen1 for
     a local collection with several capabilities. */
  unsigned gen1_target;
  /* Set at the end of a gen2 cycle: the young generations were swept
     already, so a young object is live, and gen2 is judged by the marks of
     the cycle. */
  int finishing;
  /* Objects the next collection must scan again: an object that points at
     a younger object after its scan. */
  AihcValue **kept;
  size_t kept_count;
  size_t kept_capacity;
  /* The stack chunks with a frame this collection scanned. */
  AihcStackChunk **touched;
  size_t touched_count;
  size_t touched_capacity;
  /* The bytes this collection copied. The mark slice at its end may do as
     much work. */
  uint64_t copied_bytes;
  /* The part of copied_bytes whose original was in gen1. */
  uint64_t gen1_copied_bytes;
  /* Set while the thunk field of an update frame is scanned. An evaluated
     thunk is then kept, not followed to its value, because a second update
     of the thunk must not write into the value. See "Indirections and
     update frames" in docs/multi-threaded-rts-design.md. */
  int keep_thunk;
  /* The capability whose local heap a local collection copies, or NULL for a
     bridge collection, which copies every local heap. See "Local heaps" in
     docs/multi-threaded-rts-design.md. */
  AihcCapability *local;
  /* Set for a local collection that runs while the other capabilities run.
     It holds the heap lock, which is also the object lock, while it visits
     its roots and while it sweeps, and it traces without the lock. It
     touches no state of another capability and no global object, because
     no global object names an object of a local heap. See "Local heaps" in
     docs/multi-threaded-rts-design.md. */
  int concurrent;
  /* Set for the collection that takes the part of a capability of the
     snapshot of a gen2 cycle: each evacuation shades its result when the
     result is not in a local heap. See "The snapshot of the local
     heaps". */
  int snapshot;
  /* The nursery of the collection when it copies one nursery alone: its
     start, its size, and its owner. The size is zero when the collection
     copies several nurseries. The evacuation then tests most references
     with one subtraction and one compare. */
  uintptr_t young_start;
  uint64_t young_bytes;
  AihcCapability *young_owner;
  /* The gen2 slots that copies took and that gen2 does not count yet. */
  uint64_t gen2_slot_bytes;
  /* Set when a copy table that the collection reads has an entry. Each
     young object it copies is then looked up first. See aihc_copy_young. */
  int promoted_lookup;
  /* Whether the collection records the live objects of gen1. See
     aihc_collect. */
  int record_old;
  /* The worklists of the capability of the collection. */
  struct AihcGcWork *work;
  /* The number of the collection in the collection count. */
  uint64_t number;
  /* For a collection without a stop: the stacks of the threads of the
     capability, which it takes under the heap lock, and the claims of
     global thunks that wait for the object lock. Each claim is a thunk and
     its thread. */
  AihcStack **kept_stacks;
  size_t kept_stack_count;
  size_t kept_stack_capacity;
  AihcValue **claims;
  size_t claim_count;
  size_t claim_capacity;
};

/* The packed state of a stack chunk. */
#define AIHC_CHUNK_GENERATION_MASK UINT64_C(0xFF)
#define AIHC_CHUNK_YOUNGEST_SHIFT 8
#define AIHC_CHUNK_YOUNGEST_MASK (UINT64_C(0xFF) << AIHC_CHUNK_YOUNGEST_SHIFT)
/* The offset in the chunk of the highest frame the running collection has
   scanned, or zero. A chunk has 4096 bytes, so an offset has 12 bits, and
   the header occupies offset zero. */
#define AIHC_CHUNK_SCANNED_SHIFT 16
#define AIHC_CHUNK_SCANNED_MASK (UINT64_C(0xFFF) << AIHC_CHUNK_SCANNED_SHIFT)
#define AIHC_CHUNK_STAMP_SHIFT 28

_Static_assert(AIHC_STACK_CHUNK_BYTES == 4096,
               "the scanned-frame offset of a chunk has 12 bits");

static unsigned aihc_chunk_generation(const AihcStackChunk *chunk) {
  return (unsigned)(chunk->state & AIHC_CHUNK_GENERATION_MASK);
}

static void aihc_chunk_set_generation(AihcStackChunk *chunk,
                                      unsigned generation) {
  chunk->state = (chunk->state & ~AIHC_CHUNK_GENERATION_MASK) | generation;
}

/* The visitor state of one object scan. target is the lowest generation a
   referent may end in, and youngest is the youngest generation any referent
   ended in. */
typedef struct {
  AihcGcContext *gc;
  unsigned target;
  unsigned youngest;
  /* Whether the scanned object is a frame. The parent link of a frame does
     not age its chunk, but a record that names a frame must stay in the
     remembered set while the chunk of the frame can be scanned again. */
  int from_frame;
  /* For a frame: the frame, and the highest frame below it in the same
     chunk among its fields, which the scan of the chunk continues with. */
  AihcValue *frame;
  AihcValue *parent;
} AihcScanContext;

/* Static objects never move, so the collector marks each one it reaches in
   an open-addressed hash set and scans it once from a worklist. A frame
   never moves either, but it is scanned with the frames below it in its
   chunk, and the chunk records the frame that scan started from. */
typedef struct {
  AihcValue **slots;
  size_t capacity;
  size_t count;
} AihcAddressSet;

typedef struct {
  AihcValue **items;
  size_t count;
  size_t capacity;
} AihcValueWorklist;

/* An open-addressed table from young originals to their gen2 copies. A key
   is an original, and the value at the same index is its copy. See
   aihc_copy_table_insert. */
typedef struct {
  AihcValue **originals;
  AihcValue **copies;
  size_t capacity;
  size_t count;
} AihcCopyTable;

typedef struct {
  const AihcSrt **items;
  size_t count;
  size_t capacity;
} AihcSrtWorklist;

/* A host buffer is a pinned byte array. The link to the next buffer of its
   scope is the last word of its block, after the payload. Thus the payload
   is where the payload of each byte array is, and a shrink of the array
   does not move the link. The payload of a block without an offset has the
   alignment of max_align_t. */
struct AihcHostBuffer {
  AihcByteArray array;
};

_Static_assert(AIHC_PINNED_NATURAL_ALIGNMENT % _Alignof(max_align_t) == 0,
               "pinned payloads must have the alignment of host buffers");

/* The link of a host buffer, in the last word of its block. */
static uint8_t *aihc_host_buffer_link(AihcHostBuffer *buffer) {
  AihcPinnedBlock *block = aihc_pinned_block_of((AihcValue *)buffer);
  return (uint8_t *)block + aihc_pinned_bytes(block) - sizeof(AihcSlot);
}

static AihcHostBuffer *aihc_host_buffer_next(AihcHostBuffer *buffer) {
  AihcHostBuffer *next;
  memcpy(&next, aihc_host_buffer_link(buffer), sizeof(AihcHostBuffer *));
  return next;
}

/* The largest count of values of one promotion: the key, the value, and the
   finalizers of a weak object. */
#define AIHC_ESCAPE_VALUES 4

/* The work of one collection. Each capability has its own, so local
   collections on several capabilities trace at the same time. */
typedef struct AihcGcWork {
  /* The static objects the collection has reached, and the static objects
     and frames it has not scanned yet. */
  AihcAddressSet marked_statics;
  AihcValueWorklist statics;
  AihcValueWorklist pinned;
  /* The gen2 objects the collection has marked or copied and not yet
     scanned. Gen2 has no Cheney cursor, because its slots are not in
     allocation order. */
  AihcValueWorklist gen2;
  /* The values of the last promotion of the capability that needed a
     collection, and whether their young graph reaches gen1. A new weak
     object has more than one value. The escape collection that follows
     moves only this graph into gen2. Each collection of the capability
     clears the count, because it moves the values. */
  AihcSlot escape_values[AIHC_ESCAPE_VALUES];
  unsigned escape_value_count;
  int escape_reaches_gen1;
  /* The local old space mode: the escape values after the collection moved
     them, and whether the publish after the collection shares each object
     that the capability reaches. */
  AihcSlot published[AIHC_ESCAPE_VALUES];
  unsigned published_count;
  int publish_all;
  /* Whether the next collection fills old_objects. */
  int record_old;
  /* The threads that a push moves to other capabilities, during the
     collection before the push. See aihc_promote_threads. */
  AihcThread **promote_threads;
  uint64_t promote_thread_count;
  /* The head of the young pinned list of the capability after its last
     sweep, or NULL. Adoption puts a new block at the head, so the blocks
     from this one on are older than the last sweep: gen1 or gen2. A sweep
     of the nursery alone frees and moves none of them, so it stops here. */
  struct AihcPinnedBlock *pinned_seen;
  /* The gen1 blocks that collections of the capability copied away, for
     the next gen1 blocks of the capability. They keep their regions, so a
     collection takes a block without the region lock. */
  struct AihcHeapBlock *spare_blocks;
  size_t spare_block_count;
  /* The worklists of a promotion by a copy: the young originals that have
     a forwarding header to their copies, and the copies whose fields are
     not promoted yet. They keep their storage between promotions. */
  AihcValueWorklist promote_originals;
  AihcValueWorklist promote_pending;
  /* The gen2 copies of the young originals that the promotions of the
     capability copied. Only the capability changes its tables. A local
     collection reads the tables of its own capability, and a collection
     with a stop reads each table. The first table has the originals in the
     nursery, and the second has the originals in gen1. Each collection
     removes all entries of the first table, and only a collection of gen1
     removes the entries of the second. Thus a collection of the nursery
     does no work for the gen1 originals. */
  AihcCopyTable promoted_nursery;
  AihcCopyTable promoted_gen1;
  /* The gen1 copies of the live objects that were in gen1 before the last
     collection of the capability, when record_old asked for them. The
     next collection of the capability uses or clears them, because it
     moves the objects. */
  AihcValueWorklist old_objects;
} AihcGcWork;

static AihcGcWork aihc_gc_works[AIHC_CAPABILITY_MAX];

/* The collector profile of each capability. */
static AihcGcProfile aihc_gc_profiles[AIHC_CAPABILITY_MAX];

static void aihc_histogram_sum(AihcHistogram *sum, const AihcHistogram *part) {
  for (unsigned index = 0; index < AIHC_HISTOGRAM_BUCKETS; ++index) {
    sum->counts[index] += part->counts[index];
  }
  sum->sum += part->sum;
  if (part->maximum > sum->maximum) {
    sum->maximum = part->maximum;
  }
}

void aihc_gc_profile_sum(const AihcMachine *machine, AihcGcProfile *sum) {
  *sum = (AihcGcProfile){0};
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcGcProfile *part =
        &aihc_gc_profiles[machine->capabilities[index]->index];
    for (unsigned kind = 0; kind < 3; ++kind) {
      aihc_histogram_sum(&sum->collection_ns[kind], &part->collection_ns[kind]);
    }
    aihc_histogram_sum(&sum->mutator_pause_ns, &part->mutator_pause_ns);
    aihc_histogram_sum(&sum->survivor_bytes, &part->survivor_bytes);
    aihc_histogram_sum(&sum->promotion_bytes, &part->promotion_bytes);
    aihc_histogram_sum(&sum->escape_collection_bytes,
                       &part->escape_collection_bytes);
    aihc_histogram_sum(&sum->push_collection_bytes,
                       &part->push_collection_bytes);
    aihc_histogram_sum(&sum->push_copy_bytes, &part->push_copy_bytes);
    aihc_histogram_sum(&sum->publish_bytes, &part->publish_bytes);
    sum->publish_all_count += part->publish_all_count;
    sum->publish_push_count += part->publish_push_count;
    sum->local_collection_count += part->local_collection_count;
    sum->local_behalf_count += part->local_behalf_count;
    sum->local_time_ns += part->local_time_ns;
    sum->local_behalf_ns += part->local_behalf_ns;
    if (part->local_max_ns > sum->local_max_ns) {
      sum->local_max_ns = part->local_max_ns;
    }
    sum->local_live_bytes += part->local_live_bytes;
    sum->local_freed_bytes += part->local_freed_bytes;
    sum->push_copy_blocked_count += part->push_copy_blocked_count;
    sum->shared_mark_count += part->shared_mark_count;
    sum->shared_mark_ns += part->shared_mark_ns;
    sum->shared_mark_bytes += part->shared_mark_bytes;
    sum->shared_mark_deferred_count += part->shared_mark_deferred_count;
    sum->snapshot_own_count += part->snapshot_own_count;
    sum->snapshot_own_ns += part->snapshot_own_ns;
    if (part->snapshot_own_max_ns > sum->snapshot_own_max_ns) {
      sum->snapshot_own_max_ns = part->snapshot_own_max_ns;
    }
    sum->snapshot_leader_count += part->snapshot_leader_count;
    sum->snapshot_leader_ns += part->snapshot_leader_ns;
    sum->nursery_survivor_bytes += part->nursery_survivor_bytes;
    sum->gen1_survivor_bytes += part->gen1_survivor_bytes;
    sum->gen1_collected_bytes += part->gen1_collected_bytes;
    sum->promotion_nursery_bytes += part->promotion_nursery_bytes;
    sum->promotion_gen1_bytes += part->promotion_gen1_bytes;
    sum->promotion_blocked_count += part->promotion_blocked_count;
    sum->update_gen1_count += part->update_gen1_count;
    sum->update_old_count += part->update_old_count;
    sum->store_gen1_count += part->store_gen1_count;
    sum->store_old_count += part->store_old_count;
    for (unsigned cause = 0; cause < AIHC_FULL_CAUSE_COUNT; ++cause) {
      sum->full_cause_counts[cause] += part->full_cause_counts[cause];
    }
    sum->cycle_count += part->cycle_count;
    sum->cycle_start_bytes += part->cycle_start_bytes;
    sum->cycle_promoted_bytes += part->cycle_promoted_bytes;
    sum->cycle_kept_bytes += part->cycle_kept_bytes;
    sum->exact_count += part->exact_count;
    sum->exact_before_bytes += part->exact_before_bytes;
    sum->exact_live_bytes += part->exact_live_bytes;
  }
  sum->marker_thread_count =
      __atomic_load_n(&aihc_marker_thread_count, __ATOMIC_RELAXED);
  sum->marker_thread_ns =
      __atomic_load_n(&aihc_marker_thread_ns, __ATOMIC_RELAXED);
  sum->marker_thread_bytes =
      __atomic_load_n(&aihc_marker_thread_bytes, __ATOMIC_RELAXED);
  sum->shared_mark_deferred_count +=
      __atomic_load_n(&aihc_marker_thread_deferred, __ATOMIC_RELAXED);
}

/* The bytes that the capabilities had copied into gen2 when the active
   cycle started, and whether the last cycle that ended was not a
   collection of every generation. A stop or the single capability guards
   them, as it guards the start and the end of a cycle. */
static uint64_t aihc_cycle_copied_start;
static int aihc_cycle_before_full;

/* The bytes that every capability copied into gen2. The caller stopped the
   other capabilities, or the machine has one capability. */
static uint64_t aihc_gen2_copied_bytes(const AihcMachine *machine) {
  uint64_t bytes = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    bytes += machine->capabilities[index]->gc_copied_bytes[2];
  }
  return bytes;
}
/* The promote_all argument of a collection that moves only the young
   graph of the escape value of its capability into gen2. See
   aihc_escape_collect. */
#define AIHC_PROMOTE_ESCAPE 2
/* The promote_all argument of a collection that moves only the graphs of
   the recorded old objects of its capability into gen2. See
   aihc_collect. */
#define AIHC_PROMOTE_OLD 3
/* The static objects the active gen2 cycle has marked. */
static AihcAddressSet aihc_cycle_statics;
static AihcSrtWorklist aihc_srt_worklist;
/* Terminates the list of tables this collection has walked. Tables form a
   cyclic graph across recursive functions, so each one is stamped once and the
   whole list is cleared when the collection ends. */
static AihcSrt aihc_srt_list_end;
static AihcSrt *aihc_srt_stamped;

/* The static objects that became indirections after a call of
   aihc_keep_cafs. Each collection of gen2 takes them as roots. */
static int aihc_keeping_cafs;
static AihcValue **aihc_kept_cafs;
static size_t aihc_kept_caf_count;
static size_t aihc_kept_caf_capacity;

static size_t aihc_static_slot_of(uintptr_t address, size_t capacity) {
  /* Object addresses are word-aligned, so the low bits carry no information. */
  uintptr_t mixed = address >> 3;
  mixed ^= mixed >> 17;
  mixed *= (uintptr_t)0x27d4eb2dU;
  mixed ^= mixed >> 15;
  return (size_t)mixed & (capacity - 1);
}

static void aihc_address_set_grow(AihcAddressSet *set) {
  size_t capacity = set->capacity == 0 ? 64 : set->capacity * 2;
  if (capacity > SIZE_MAX / sizeof(*set->slots) / 2) {
    aihc_fail("static object set is too large");
  }
  AihcValue **slots = calloc(capacity, sizeof(*slots));
  if (slots == NULL) {
    aihc_fail("out of memory");
  }
  for (size_t index = 0; index < set->capacity; ++index) {
    AihcValue *object = set->slots[index];
    if (object == NULL) {
      continue;
    }
    size_t slot = aihc_static_slot_of((uintptr_t)object, capacity);
    while (slots[slot] != NULL) {
      slot = (slot + 1) & (capacity - 1);
    }
    slots[slot] = object;
  }
  free(set->slots);
  set->slots = slots;
  set->capacity = capacity;
}

/* Add one address to a set. Returns whether the address was new. */
static int aihc_address_set_insert(AihcAddressSet *set, AihcValue *object) {
  if (set->count * 2 >= set->capacity) {
    aihc_address_set_grow(set);
  }
  size_t slot = aihc_static_slot_of((uintptr_t)object, set->capacity);
  while (set->slots[slot] != NULL) {
    if (set->slots[slot] == object) {
      return 0;
    }
    slot = (slot + 1) & (set->capacity - 1);
  }
  set->slots[slot] = object;
  ++set->count;
  return 1;
}

/* Test membership without allocation or a new mark. */
static int aihc_address_set_contains(const AihcAddressSet *set,
                                     AihcValue *object) {
  if (set->capacity == 0) {
    return 0;
  }
  size_t slot = aihc_static_slot_of((uintptr_t)object, set->capacity);
  while (set->slots[slot] != NULL) {
    if (set->slots[slot] == object) {
      return 1;
    }
    slot = (slot + 1) & (set->capacity - 1);
  }
  return 0;
}

static void aihc_address_set_clear(AihcAddressSet *set) {
  if (set->count != 0 && set->capacity > 64 &&
      set->count * 8 <= set->capacity) {
    /* One collection can fill a large set, and the next collections fill
       a small part of it. The clear of the whole table would then cost
       more than the collection, so a table that is mostly empty gets a
       smaller one with room for four times the count. */
    size_t capacity = 64;
    while (capacity < set->count * 4) {
      capacity *= 2;
    }
    AihcValue **slots = calloc(capacity, sizeof(*slots));
    if (slots == NULL) {
      aihc_fail("out of memory");
    }
    free(set->slots);
    set->slots = slots;
    set->capacity = capacity;
  } else if (set->count != 0) {
    memset(set->slots, 0, sizeof(*set->slots) * set->capacity);
  }
  set->count = 0;
}

/* The copy table of a capability. A promotion by a copy leaves each
   immutable young original as it is, because compiled code reads the
   fields of a constructor without a test. The table gives the gen2 copy of
   each such original. Thus a later promotion that reaches the original
   takes the copy and does not copy the original again. The next collection
   of the original sends each reference to the copy, so the original dies.
   See "Local heaps" in docs/multi-threaded-rts-design.md. */

static void aihc_copy_table_place(AihcCopyTable *table, AihcValue *original,
                                  AihcValue *copy) {
  size_t slot = aihc_static_slot_of((uintptr_t)original, table->capacity);
  while (table->originals[slot] != NULL) {
    slot = (slot + 1) & (table->capacity - 1);
  }
  table->originals[slot] = original;
  table->copies[slot] = copy;
  ++table->count;
}

/* Put the entries in new storage of a capacity. The capacity is a power of
   two above the count. */
static void aihc_copy_table_resize(AihcCopyTable *table, size_t capacity) {
  if (capacity == 0 || capacity > SIZE_MAX / sizeof(AihcValue *) / 2) {
    aihc_fail("promotion copy table is too large");
  }
  AihcValue **originals = table->originals;
  AihcValue **copies = table->copies;
  size_t old_capacity = table->capacity;
  table->originals = calloc(capacity, sizeof(AihcValue *));
  table->copies = calloc(capacity, sizeof(AihcValue *));
  if (table->originals == NULL || table->copies == NULL) {
    aihc_fail("out of memory");
  }
  table->capacity = capacity;
  table->count = 0;
  for (size_t index = 0; index < old_capacity; ++index) {
    if (originals[index] != NULL) {
      aihc_copy_table_place(table, originals[index], copies[index]);
    }
  }
  free(originals);
  free(copies);
}

/* Remove each entry and free the storage. */
static void aihc_copy_table_free(AihcCopyTable *table) {
  free(table->originals);
  free(table->copies);
  *table = (AihcCopyTable){0};
}

/* Record the gen2 copy of a young original. A promotion looks up the
   original first, so the original has no entry yet. */
static void aihc_copy_table_insert(AihcCopyTable *table, AihcValue *original,
                                   AihcValue *copy) {
  if (table->count * 2 >= table->capacity) {
    size_t capacity = table->capacity == 0 ? 64 : table->capacity * 2;
    if (capacity <= table->capacity) {
      aihc_fail("promotion copy table is too large");
    }
    aihc_copy_table_resize(table, capacity);
  }
  aihc_copy_table_place(table, original, copy);
}

/* The gen2 copy of a young original, or NULL. */
static AihcValue *aihc_copy_table_find(const AihcCopyTable *table,
                                       const AihcValue *original) {
  if (table->count == 0) {
    return NULL;
  }
  size_t slot = aihc_static_slot_of((uintptr_t)original, table->capacity);
  while (table->originals[slot] != NULL) {
    if (table->originals[slot] == original) {
      return table->copies[slot];
    }
    slot = (slot + 1) & (table->capacity - 1);
  }
  return NULL;
}

static __attribute__((noinline)) void *
aihc_worklist_grow(void *items, size_t *capacity, size_t item_bytes) {
  size_t next = *capacity == 0 ? 16 : *capacity * 2;
  if (next > SIZE_MAX / item_bytes) {
    aihc_fail("collector worklist is too large");
  }
  void *grown = realloc(items, next * item_bytes);
  if (grown == NULL) {
    aihc_fail("out of memory");
  }
  *capacity = next;
  return grown;
}

static inline __attribute__((always_inline)) void
aihc_value_worklist_push(AihcValueWorklist *list, AihcValue *object) {
  if (list->count == list->capacity) {
    list->items =
        aihc_worklist_grow(list->items, &list->capacity, sizeof(*list->items));
  }
  list->items[list->count++] = object;
}

/* Mark one object that never moves and queue it for scanning. A static
   object is also marked for the gen2 cycle, which decides the liveness of
   static objects at its end. */
static void aihc_mark_static(AihcGcWork *work, AihcValue *object) {
  if (object == NULL ||
      !aihc_address_set_insert(&work->marked_statics, object)) {
    return;
  }
  if (aihc_region_kind(object) == AIHC_REGION_OUTSIDE) {
    (void)aihc_address_set_insert(&aihc_cycle_statics, object);
  }
  aihc_value_worklist_push(&work->statics, object);
}

static void aihc_walk_srt(const AihcSrt *srt) {
  if (srt == NULL || srt->walked != NULL) {
    return;
  }
  AihcSrt *stamped = (AihcSrt *)(uintptr_t)srt;
  stamped->walked =
      aihc_srt_stamped == NULL ? &aihc_srt_list_end : aihc_srt_stamped;
  aihc_srt_stamped = stamped;
  if (aihc_srt_worklist.count == aihc_srt_worklist.capacity) {
    aihc_srt_worklist.items =
        aihc_worklist_grow(aihc_srt_worklist.items, &aihc_srt_worklist.capacity,
                           sizeof(*aihc_srt_worklist.items));
  }
  aihc_srt_worklist.items[aihc_srt_worklist.count++] = srt;
}

static void aihc_clear_srt_stamps(void) {
  AihcSrt *stamped = aihc_srt_stamped;
  while (stamped != NULL) {
    AihcSrt *next =
        stamped->walked == &aihc_srt_list_end ? NULL : stamped->walked;
    stamped->walked = NULL;
    stamped = next;
  }
  aihc_srt_stamped = NULL;
}

static int aihc_in_nursery(const AihcCapability *capability,
                           const void *value) {
  /* The base has window alignment. The budget can be less than the window. */
  return ((uintptr_t)value ^ (uintptr_t)capability->heap_start) <
         capability->nursery_bytes;
}

/* The capability whose nursery holds an address, or NULL. The window of
   capability i is at i times the stride, and the stride is a power of two. */
static AihcCapability *aihc_nursery_owner(const AihcMachine *machine,
                                          const void *value) {
  uintptr_t offset = (uintptr_t)value - (uintptr_t)machine->nursery_arena;
  uint64_t stride = machine->nursery_stride_bytes;
  if (machine->nursery_arena == NULL ||
      offset >= machine->capability_count * stride) {
    return NULL;
  }
  AihcCapability *owner =
      machine->capabilities[offset >> __builtin_ctzll(stride)];
  return aihc_in_nursery(owner, value) ? owner : NULL;
}

/* Whether an address is in the nursery of any capability. A collection
   copies every nursery in one stop. */
static int aihc_in_any_nursery(const AihcMachine *machine, const void *value) {
  return aihc_nursery_owner(machine, value) != NULL;
}

/* The copy table of a capability for the generation of a young original. The
   original is in the local heap of the capability, because a capability
   reaches no object of another local heap. Thus an original outside the
   nursery of the capability is in its gen1. The verifier checks this. */
static AihcCopyTable *aihc_copy_table_for(const AihcCapability *capability,
                                          const AihcValue *original) {
  AihcGcWork *work = &aihc_gc_works[capability->index];
  return aihc_in_nursery(capability, original) ? &work->promoted_nursery
                                               : &work->promoted_gen1;
}

/* The gen2 copy that a promotion of the capability made of an original, or
   NULL. */
static AihcValue *aihc_promoted_copy(const AihcCapability *capability,
                                     const AihcValue *original) {
  return aihc_copy_table_find(aihc_copy_table_for(capability, original),
                              original);
}

/* Remove each entry of a table after a collection copied or freed every
   original in it. A live original went to its copy, and the others are
   dead. The storage stays for the next promotions, because new storage of
   a large table costs a page fault for each page. A table that is much
   larger than its entries goes to half its capacity, so one large table
   does not make each later clear slow. */
static void aihc_copy_table_clear(AihcCopyTable *table) {
  if (table->count == 0) {
    return;
  }
  if (table->capacity > 64 && table->count * 32 <= table->capacity) {
    size_t capacity = table->capacity / 2;
    aihc_copy_table_free(table);
    aihc_copy_table_resize(table, capacity);
    return;
  }
  memset(table->originals, 0, sizeof(*table->originals) * table->capacity);
  table->count = 0;
}

/* The room between the allocation pointer and the end of the nursery. A
   caller of the runtime allocator has reserved its words against the heap
   limit, and a large object adopted since then may have moved the limit
   below the reserved words, so the check of a reservation is against the
   end of the nursery and not against the limit. The allocation pointer can
   thus pass the limit, and every compare against the limit allows for
   that. */
static size_t aihc_nursery_room(const AihcCapability *capability) {
  return (size_t)(capability->heap_start + capability->nursery_bytes -
                  capability->heap_next);
}

/* Whether an object outside every region is a block of the pinned list and
   not a static object. The only kinds the runtime allocates pinned are byte
   arrays and IO requests, and no static object has either kind. */
static int aihc_outside_is_pinned(const AihcValue *object) {
  AihcObjectKind kind = aihc_value_kind(object);
  if (kind == AIHC_OBJECT_IO_REQUEST) {
    return 1;
  }
  return kind == AIHC_OBJECT_BYTE_ARRAY &&
         aihc_byte_array_pinned((const AihcByteArray *)object);
}

/* The blocks of gen1. */

static AihcGeneration *aihc_generation(AihcCapability *capability,
                                       unsigned generation) {
  return generation == 1 ? &capability->gen1 : &capability->machine->gen2;
}

/* The bytes the gen2 tests read: the segments of gen2 and the fixed blocks
   of gen2. A fixed block is a large object or a pinned block. It has no
   space in a generation. Without its charge here, a dead old fixed block
   waits for the -M limit. Gen1 needs no such test: the -B count copies all
   of gen1, with its fixed blocks, after a bounded number of collections. */
static uint64_t aihc_gen2_bytes(const AihcCapability *capability) {
  return capability->machine->gen2.bytes +
         capability->machine->fixed_generation_bytes[2];
}

static uint64_t aihc_generation_used(const AihcGeneration *generation) {
  uint64_t used = 0;
  for (const AihcHeapBlock *block = generation->first; block != NULL;
       block = block->link) {
    used += (uint64_t)(block->next - block->start);
  }
  return used;
}

/* Allocate bytes for a copied object in a new gen1 block. */
static __attribute__((noinline)) uint8_t *
aihc_gen1_allocate_block(AihcCapability *capability, size_t bytes) {
  AihcGeneration *target = aihc_generation(capability, 1);
  AihcHeapBlock *block = target->last;
  if (block == NULL || bytes > (size_t)(block->limit - block->next)) {
    if (bytes > AIHC_HEAP_BLOCK_BYTES) {
      aihc_fail("object exceeds a heap block");
    }
    AihcGcWork *work = &aihc_gc_works[capability->index];
    block = work->spare_blocks;
    if (block != NULL) {
      work->spare_blocks = block->link;
      --work->spare_block_count;
    } else {
      block = malloc(sizeof(*block));
      if (block == NULL) {
        aihc_fail("out of memory");
      }
      block->start =
          aihc_regions_acquire(AIHC_HEAP_BLOCK_REGIONS, AIHC_REGION_GEN1);
    }
    block->next = block->start;
    block->limit = block->start + AIHC_HEAP_BLOCK_BYTES;
    block->link = NULL;
    if (target->last == NULL) {
      target->first = block;
    } else {
      target->last->link = block;
    }
    target->last = block;
    target->bytes += AIHC_HEAP_BLOCK_BYTES;
  }
  uint8_t *object = block->next;
  block->next += bytes;
  return object;
}

/* Allocate bytes for a copied object in gen1. Most copies fit in the last
   block, so that case needs no call. */
static inline __attribute__((always_inline)) uint8_t *
aihc_gen1_allocate(AihcCapability *capability, size_t bytes) {
  AihcHeapBlock *block = capability->gen1.last;
  if (block != NULL && bytes <= (size_t)(block->limit - block->next)) {
    uint8_t *object = block->next;
    block->next += bytes;
    return object;
  }
  return aihc_gen1_allocate_block(capability, bytes);
}

static void aihc_blocks_set_kind(AihcHeapBlock *blocks, AihcRegionKind kind) {
  for (AihcHeapBlock *block = blocks; block != NULL; block = block->link) {
    aihc_regions_set_kind(block->start, kind);
  }
}

static void aihc_blocks_release(AihcHeapBlock *blocks) {
  while (blocks != NULL) {
    AihcHeapBlock *link = blocks->link;
    aihc_regions_release(blocks->start);
    free(blocks);
    blocks = link;
  }
}

/* The most gen1 blocks that a capability keeps for later collections. */
#define AIHC_SPARE_GEN1_BLOCKS ((size_t)64)

/* Keep the gen1 blocks that a collection copied away for the next gen1
   blocks of their capability, up to a bound, and release the rest. Each
   region table change takes the region lock, and the collections of all
   capabilities take blocks. A kept block is labeled gen1 again. */
static void aihc_blocks_recycle(AihcCapability *owner, AihcHeapBlock *blocks) {
  AihcGcWork *work = &aihc_gc_works[owner->index];
  while (blocks != NULL && work->spare_block_count < AIHC_SPARE_GEN1_BLOCKS) {
    AihcHeapBlock *link = blocks->link;
    aihc_regions_relabel(blocks->start, AIHC_REGION_GEN1);
    blocks->link = work->spare_blocks;
    work->spare_blocks = blocks;
    ++work->spare_block_count;
    blocks = link;
  }
  aihc_blocks_release(blocks);
}

/* Release the kept gen1 blocks of a capability. */
static void aihc_blocks_release_spare(AihcCapability *owner) {
  AihcGcWork *work = &aihc_gc_works[owner->index];
  aihc_blocks_release(work->spare_blocks);
  work->spare_blocks = NULL;
  work->spare_block_count = 0;
}

/* The segments of gen2. */

/* The class of the smallest slot that holds the given words. */
static unsigned aihc_size_class_of(uint64_t words) {
  if (words <= 8) {
    return words < AIHC_SLOT_MIN_WORDS ? 0 : (unsigned)words - 2;
  }
  if (words > AIHC_SLOT_MAX_WORDS) {
    aihc_fail("object exceeds the largest gen2 size class");
  }
  /* words is in the doubling above two to the power, and the quarter of
     that doubling that holds it names the class. */
  unsigned power = 63U - (unsigned)__builtin_clzll(words - 1);
  uint64_t quarter =
      (words - (UINT64_C(1) << power) + (UINT64_C(1) << (power - 2)) - 1) >>
      (power - 2);
  return 7U + (power - 3U) * 4U + (unsigned)quarter - 1U;
}

static uint32_t aihc_size_class_words(unsigned size_class) {
  if (size_class < 7U) {
    return size_class + 2U;
  }
  unsigned power = 3U + (size_class - 7U) / 4U;
  unsigned quarter = (size_class - 7U) % 4U + 1U;
  return (1U << power) + quarter * (1U << (power - 2U));
}

static uint8_t *aihc_segment_slots(AihcSegment *segment) {
  return (uint8_t *)segment + sizeof(AihcSegment);
}

static size_t aihc_segment_slot_bytes(const AihcSegment *segment) {
  return (size_t)segment->slot_words * sizeof(AihcSlot);
}

static AihcSegment *aihc_segment_of(const void *object) {
  AihcSegment *segment = aihc_region_run_base(object);
  if (segment == NULL) {
    aihc_fail("gen2 object is outside every segment");
  }
  return segment;
}

/* The slot of an object. A multiply and a shift replace the division by
   the slot bytes, which is one of the largest costs of a mark. With the
   multiplier m = ceil(2^40 / d), the quotient of n by d is (n * m) >> 40
   when n * (m * d - 2^40) is below 2^40. An offset n is below the segment
   bytes, and m * d - 2^40 is below d, so the bounds below are sufficient. */
#define AIHC_SLOT_RECIPROCAL_SHIFT 40
_Static_assert(AIHC_SEGMENT_BYTES <= (UINT64_C(1) << 20) &&
                   AIHC_SLOT_MAX_WORDS * sizeof(AihcSlot) <=
                       (UINT64_C(1) << 16),
               "the slot reciprocal is exact");

static uint64_t aihc_slot_reciprocal(size_t slot_bytes) {
  return ((UINT64_C(1) << AIHC_SLOT_RECIPROCAL_SHIFT) + slot_bytes - 1) /
         slot_bytes;
}

static uint32_t aihc_segment_slot_of(AihcSegment *segment, const void *object) {
  uint64_t offset =
      (uint64_t)((const uint8_t *)object - aihc_segment_slots(segment));
  return (uint32_t)((offset * segment->slot_reciprocal) >>
                    AIHC_SLOT_RECIPROCAL_SHIFT);
}

static int aihc_segment_test(const AihcSegment *segment, uint32_t slot) {
  return (int)((segment->bitmap[slot >> 6] >> (slot & 63U)) & 1U);
}

/* A mutator can shade an object of a segment in which another capability
   allocates black, so a mark is an atomic OR. A machine with one capability
   has no other writer, and a plain OR costs much less than a locked one. */
static inline void aihc_segment_set(const AihcMachine *machine,
                                    AihcSegment *segment, uint32_t slot) {
  uint64_t bit = UINT64_C(1) << (slot & 63U);
  if (machine->capability_count == 1) {
    segment->bitmap[slot >> 6] |= bit;
  } else {
    __atomic_fetch_or(&segment->bitmap[slot >> 6], bit, __ATOMIC_RELAXED);
  }
}

int aihc_local_old;

__attribute__((constructor)) static void aihc_local_old_read(void) {
  aihc_local_old = getenv("AIHC_LOCAL_OLD") != NULL;
}

/* The local collection of the private old space. See the comment at
   aihc_local_collect.

   Not zero while the marker of the gen2 cycle does not mark the private
   objects: the local old space mode with several capabilities, and a cycle
   that is not a full collection. The start of a cycle sets it in a stop.
   The sweep after the cycle reads it too. */
static int aihc_marker_split;

/* The slot bytes of the private objects of each capability, and the
   count at which the capability collects them. */
static uint64_t aihc_private_bytes[AIHC_CAPABILITY_MAX];
static uint64_t aihc_private_limit[AIHC_CAPABILITY_MAX];
#define AIHC_PRIVATE_MINIMUM_BYTES (UINT64_C(16) << 20)

/* The count of the local marks of each capability. The local marks of a
   segment are void when its local epoch is not this count. */
static uint64_t aihc_local_epochs[AIHC_CAPABILITY_MAX];

/* The epoch of the gen2 cycle for which each capability marked its private
   objects. A cycle ends only after each capability did this mark. */
static uint64_t aihc_local_done[AIHC_CAPABILITY_MAX];

/* The private objects that a barrier of each capability shaded before the
   local mark of the cycle. That mark scans them. */
static AihcValueWorklist aihc_local_pending[AIHC_CAPABILITY_MAX];

/* The time of the start of the gen2 cycle. */
static uint64_t aihc_cycle_started_ns;

/* The time that the end of a cycle waits for the local mark of a
   capability. After it, the leader of a stop does the mark. */
#define AIHC_LOCAL_WAIT_NS UINT64_C(10000000)

/* Whether the capability has not marked its private objects for the
   active cycle. */
static int aihc_local_owes(const AihcCapability *capability) {
  const AihcMachine *machine = capability->machine;
  return aihc_marker_split && machine->gen2_cycle_active &&
         aihc_local_done[capability->index] != machine->gen2_epoch;
}

static int aihc_segment_occupied(const AihcSegment *segment, uint32_t slot) {
  return (int)((segment->occupied[slot >> 6] >> (slot & 63U)) & 1U);
}

/* Whether another capability can reach an object outside the nurseries
   and gen1, in the local old space mode. */
static int aihc_object_is_shared(const AihcValue *object) {
  switch (aihc_region_kind(object)) {
  case AIHC_REGION_GEN2: {
    AihcSegment *segment = aihc_segment_of(object);
    uint32_t slot = aihc_segment_slot_of(segment, object);
    return (
        int)((__atomic_load_n(&segment->shared[slot >> 6], __ATOMIC_RELAXED) >>
              (slot & 63U)) &
             1U);
  }
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    return (aihc_pinned_block_of(object)->bytes & AIHC_PINNED_SHARED) != 0;
  case AIHC_REGION_OUTSIDE:
    return !aihc_outside_is_pinned(object) ||
           (aihc_pinned_block_of(object)->bytes & AIHC_PINNED_SHARED) != 0;
  default:
    return 1;
  }
}

/* Make an old object reachable for the other capabilities. */
static void aihc_object_share(AihcValue *object) {
  switch (aihc_region_kind(object)) {
  case AIHC_REGION_GEN2: {
    AihcSegment *segment = aihc_segment_of(object);
    uint32_t slot = aihc_segment_slot_of(segment, object);
    __atomic_fetch_or(&segment->shared[slot >> 6], UINT64_C(1) << (slot & 63U),
                      __ATOMIC_RELAXED);
    break;
  }
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    __atomic_fetch_or(&aihc_pinned_block_of(object)->bytes, AIHC_PINNED_SHARED,
                      __ATOMIC_RELAXED);
    break;
  case AIHC_REGION_OUTSIDE:
    if (aihc_outside_is_pinned(object)) {
      __atomic_fetch_or(&aihc_pinned_block_of(object)->bytes,
                        AIHC_PINNED_SHARED, __ATOMIC_RELAXED);
    }
    break;
  default:
    break;
  }
}

static AihcSegment *aihc_segment_new(AihcCapability *capability,
                                     unsigned size_class) {
  AihcSegment *segment =
      aihc_regions_acquire(AIHC_SEGMENT_REGIONS, AIHC_REGION_GEN2);
  segment->link = NULL;
  segment->epoch = capability->machine->gen2_epoch;
  segment->size_class = size_class;
  segment->slot_words = aihc_size_class_words(size_class);
  segment->slot_count = (uint32_t)((AIHC_SEGMENT_BYTES - sizeof(AihcSegment)) /
                                   aihc_segment_slot_bytes(segment));
  segment->slot_reciprocal =
      aihc_slot_reciprocal(aihc_segment_slot_bytes(segment));
  segment->cursor = 0;
  segment->reused = 0;
  segment->owner = (uint32_t)capability->index;
  segment->unswept = 0;
  segment->local_epoch = 0;
  memset(segment->bitmap, 0, sizeof(segment->bitmap));
  memset(segment->occupied, 0, sizeof(segment->occupied));
  memset(segment->shared, 0, sizeof(segment->shared));
  return segment;
}

/* Take the first free slot at or above the cursor, or UINT32_MAX when the
   segment is full. Every slot below the cursor is occupied. While a cycle
   marks, the slot is marked as well: the object is live by construction. */
static uint32_t aihc_segment_take(const AihcMachine *machine,
                                  AihcSegment *segment, int marking) {
  uint32_t word = segment->cursor >> 6;
  uint32_t words = (segment->slot_count + 63U) >> 6;
  while (word < words) {
    uint64_t free = ~segment->occupied[word];
    if (free != 0) {
      uint32_t slot = word * 64U + (uint32_t)__builtin_ctzll(free);
      if (slot >= segment->slot_count) {
        break;
      }
      segment->occupied[word] |= UINT64_C(1) << (slot & 63U);
      if (marking) {
        aihc_segment_set(machine, segment, slot);
      }
      segment->cursor = slot + 1U;
      return slot;
    }
    ++word;
  }
  segment->cursor = segment->slot_count;
  return UINT32_MAX;
}

/* Sweep one segment after a gen2 cycle: the marks become the occupied
   slots. The segment is released when no object was marked in it, and goes
   where the allocator finds it otherwise. A segment the cycle did not touch
   kept an older epoch, and nothing is allocated in an unswept segment, so
   such a segment is empty. */
static void aihc_segment_sweep(AihcCapability *capability, AihcSizeClass *class,
                               AihcSegment *segment) {
  uint32_t live = 0;
  if (aihc_marker_split) {
    /* The cycle marked the shared objects only. A private slot stays
       until a local collection of its owner. The marks of a segment that
       the cycle did not touch are void. */
    int marked = segment->epoch == capability->machine->gen2_epoch;
    for (size_t index = 0; index < AIHC_SEGMENT_BITMAP_WORDS; ++index) {
      uint64_t shared =
          __atomic_load_n(&segment->shared[index], __ATOMIC_RELAXED);
      uint64_t keep = ((marked ? segment->bitmap[index] : 0) & shared) |
                      (segment->occupied[index] & ~shared);
      segment->bitmap[index] = keep;
    }
    segment->epoch = capability->machine->gen2_epoch;
  }
  if (segment->epoch == capability->machine->gen2_epoch) {
    for (size_t index = 0; index < AIHC_SEGMENT_BITMAP_WORDS; ++index) {
      live += (uint32_t)__builtin_popcountll(segment->bitmap[index]);
    }
  }
  /* The occupied slots before the sweep, for the statistics. The caller
     holds the gen2 lock. */
  uint32_t occupied = 0;
  for (size_t index = 0; index < AIHC_SEGMENT_BITMAP_WORDS; ++index) {
    occupied += (uint32_t)__builtin_popcountll(segment->occupied[index]);
  }
  if (occupied > live) {
    capability->machine->gc_swept_free_bytes +=
        (uint64_t)(occupied - live) * aihc_segment_slot_bytes(segment);
  }
  if (live == 0) {
    aihc_regions_release(segment);
    return;
  }
  memcpy(segment->occupied, segment->bitmap, sizeof(segment->occupied));
  if (aihc_local_old) {
    /* A free slot is private again. A publish sets a bit of a live slot
       while the sweep runs. */
    for (size_t index = 0; index < AIHC_SEGMENT_BITMAP_WORDS; ++index) {
      __atomic_fetch_and(&segment->shared[index], segment->bitmap[index],
                         __ATOMIC_RELAXED);
    }
  }
  segment->cursor = 0;
  segment->reused = 0;
  segment->unswept = 0;
  if (live == segment->slot_count) {
    segment->link = class->filled;
    class->filled = segment;
  } else {
    segment->link = class->available;
    class->available = segment;
  }
}

/* Sweep a bounded number of unswept segments. Each collection runs one
   slice, so the sweep is paced by collections and no pause depends on the
   size of gen2. */
static void aihc_sweep_slice(AihcCapability *capability) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  unsigned budget = AIHC_SWEEP_SLICE;
  unsigned idle = 0;
  aihc_gen2_lock_acquire();
  while (budget != 0 && idle < AIHC_SIZE_CLASS_COUNT) {
    AihcSizeClass *class = &aihc_size_classes[aihc_sweep_class];
    AihcSegment *segment = class->unswept;
    if (segment == NULL) {
      ++idle;
      aihc_sweep_class = (aihc_sweep_class + 1U) % AIHC_SIZE_CLASS_COUNT;
      continue;
    }
    idle = 0;
    class->unswept = segment->link;
    aihc_segment_sweep(capability, class, segment);
    --budget;
  }
  aihc_gen2_lock_release();
  uint64_t sweep_ns = aihc_host_monotonic_ns() - started_ns;
  capability->gc_sweep_time_ns += sweep_ns;
  aihc_stop_phase_add(capability, AIHC_STOP_PHASE_SWEEP, sweep_ns);
}

/* The segment the allocator fills next for a size class. */
static AihcSegment *aihc_class_next_segment(AihcCapability *capability,
                                            unsigned size_class) {
  AihcSizeClass *class = &aihc_size_classes[size_class];
  if (aihc_local_old && capability->machine->capability_count > 1) {
    /* A capability fills only its own segments, so each private slot of a
       segment holds an object of the owner. The sweep is bounded, because
       the swept segments can all have other owners. */
    unsigned budget = AIHC_SWEEP_SLICE;
    for (;;) {
      for (AihcSegment **link = &class->available; *link != NULL;
           link = &(*link)->link) {
        AihcSegment *segment = *link;
        if (segment->owner == capability->index) {
          *link = segment->link;
          segment->link = NULL;
          return segment;
        }
      }
      if (capability->machine->gen2_cycle_active || class->unswept == NULL ||
          budget == 0) {
        return aihc_segment_new(capability, size_class);
      }
      AihcSegment *segment = class->unswept;
      class->unswept = segment->link;
      aihc_segment_sweep(capability, class, segment);
      --budget;
    }
  }
  for (;;) {
    AihcSegment *segment = class->available;
    if (segment != NULL) {
      class->available = segment->link;
      segment->link = NULL;
      return segment;
    }
    if (capability->machine->gen2_cycle_active || class->unswept == NULL) {
      return aihc_segment_new(capability, size_class);
    }
    segment = class->unswept;
    class->unswept = segment->link;
    aihc_segment_sweep(capability, class, segment);
  }
}

/* Count the gen2 slots that the allocator took. Each promotion and each
   local collection counts its slots, so the counts are atomic and take no
   lock. A stop changes them only while no capability runs. */
static void aihc_gen2_account(AihcMachine *machine, uint64_t slot_bytes) {
  if (slot_bytes == 0) {
    return;
  }
  __atomic_fetch_add(&machine->gen2.bytes, slot_bytes, __ATOMIC_RELAXED);
  if (machine->gen2_cycle_active) {
    /* The object is black: the cycle counts it and owes mark work for
       it. */
    __atomic_fetch_add(&machine->gen2_marked_bytes, slot_bytes,
                       __ATOMIC_RELAXED);
    uint64_t owed = slot_bytes * machine->mark_factor;
    uint64_t debt = __atomic_load_n(&machine->mark_debt, __ATOMIC_RELAXED);
    uint64_t next;
    do {
      next = owed > UINT64_MAX - debt ? UINT64_MAX : debt + owed;
    } while (!__atomic_compare_exchange_n(&machine->mark_debt, &debt, next, 1,
                                          __ATOMIC_RELAXED, __ATOMIC_RELAXED));
  }
}

/* Allocate a slot for a copied object in gen2, in a current segment of
   the capability. The slot is occupied from now on: in a full collection
   the object is live by construction. The slot bytes go to pending, which
   the caller gives to aihc_gen2_account. */
static uint8_t *aihc_gen2_allocate(AihcCapability *capability, size_t bytes,
                                   uint64_t *pending) {
  unsigned size_class = aihc_size_class_of(bytes / sizeof(AihcSlot));
  AihcSegment **current = &aihc_gen2_current[capability->index][size_class];
  for (;;) {
    AihcSegment *segment = *current;
    if (segment == NULL) {
      aihc_gen2_lock_acquire();
      segment = aihc_class_next_segment(capability, size_class);
      aihc_gen2_lock_release();
      *current = segment;
    }
    uint32_t slot =
        aihc_segment_take(capability->machine, segment,
                          capability->machine->gen2_cycle_active != 0);
    if (slot != UINT32_MAX) {
      size_t slot_bytes = aihc_segment_slot_bytes(segment);
      *pending += slot_bytes;
      return aihc_segment_slots(segment) + (size_t)slot * slot_bytes;
    }
    AihcSizeClass *class = &aihc_size_classes[size_class];
    aihc_gen2_lock_acquire();
    AihcSegment **list = segment->reused ? &class->unswept : &class->filled;
    segment->unswept = segment->reused;
    segment->link = *list;
    *list = segment;
    aihc_gen2_lock_release();
    *current = NULL;
  }
}

/* Allocate a gen2 slot for a small copied object. Most copies take the slot
   at the cursor of the current segment of their class, which is free in a
   new segment. This path takes that slot without a call, and adds the slot
   to the bytes that pending counts: the collection counts them all once at
   its end. Every other case goes to aihc_gen2_allocate. */
static inline __attribute__((always_inline)) uint8_t *
aihc_gen2_allocate_small(AihcCapability *capability, uint64_t words,
                         uint64_t *pending) {
  unsigned size_class = words < AIHC_SLOT_MIN_WORDS ? 0 : (unsigned)words - 2;
  AihcSegment *segment = aihc_gen2_current[capability->index][size_class];
  if (segment != NULL) {
    uint32_t slot = segment->cursor;
    uint64_t bit = UINT64_C(1) << (slot & 63U);
    if (slot < segment->slot_count &&
        (segment->occupied[slot >> 6] & bit) == 0) {
      AihcMachine *machine = capability->machine;
      segment->occupied[slot >> 6] |= bit;
      if (machine->gen2_cycle_active) {
        aihc_segment_set(machine, segment, slot);
      }
      segment->cursor = slot + 1U;
      size_t slot_bytes = aihc_segment_slot_bytes(segment);
      *pending += slot_bytes;
      return aihc_segment_slots(segment) + (size_t)slot * slot_bytes;
    }
  }
  return aihc_gen2_allocate(capability, words * sizeof(AihcSlot), pending);
}

/* Set the mark of a gen2 object in the active cycle. Returns whether the
   object was unmarked. */
static int aihc_gen2_set_mark(AihcCapability *capability, AihcValue *object,
                              AihcSegment *segment) {
  if (segment->epoch != capability->machine->gen2_epoch) {
    memset(segment->bitmap, 0, sizeof(segment->bitmap));
    /* A mutator reads the epoch and the mark without a lock, to keep a
       marked object out of its mark buffer. The release makes the clear
       bitmap visible to a reader that sees the new epoch. */
    __atomic_store_n(&segment->epoch, capability->machine->gen2_epoch,
                     __ATOMIC_RELEASE);
  }
  uint32_t slot = aihc_segment_slot_of(segment, object);
  if (aihc_segment_test(segment, slot)) {
    return 0;
  }
  AihcMachine *machine = capability->machine;
  aihc_segment_set(machine, segment, slot);
  /* As for the mark, one capability needs no locked add. */
  if (machine->capability_count == 1) {
    machine->gen2_marked_bytes += (uint64_t)aihc_segment_slot_bytes(segment);
  } else {
    __atomic_fetch_add(&machine->gen2_marked_bytes,
                       (uint64_t)aihc_segment_slot_bytes(segment),
                       __ATOMIC_RELAXED);
  }
  return 1;
}

/* Mark one gen2 object a full collection reaches and queue it for the
   scan of the copy phase, which copies its young referents. */
static void aihc_mark_gen2(AihcCapability *capability, AihcValue *object) {
  if (aihc_gen2_set_mark(capability, object, aihc_segment_of(object))) {
    aihc_value_worklist_push(&aihc_gc_works[capability->index].gen2, object);
  }
}

/* Whether a gen2 object is marked in the active cycle. */
static int aihc_gen2_marked(const AihcCapability *capability,
                            const AihcValue *object) {
  AihcSegment *segment = aihc_segment_of(object);
  return segment->epoch == capability->machine->gen2_epoch &&
         aihc_segment_test(segment, aihc_segment_slot_of(segment, object));
}

static void aihc_mark_push(AihcValue *object, uint64_t start) {
  if (aihc_mark_stack.count == aihc_mark_stack.capacity) {
    aihc_mark_stack.items =
        aihc_worklist_grow(aihc_mark_stack.items, &aihc_mark_stack.capacity,
                           sizeof(*aihc_mark_stack.items));
  }
  aihc_mark_stack.items[aihc_mark_stack.count++] =
      (AihcMarkEntry){.object = object, .start = start};
}

/* Sweep each unswept segment. The caller holds the heap lock, and no gen2
   cycle is active. */
static void aihc_sweep_all(AihcCapability *capability) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  aihc_gen2_lock_acquire();
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    AihcSizeClass *class = &aihc_size_classes[index];
    while (class->unswept != NULL) {
      AihcSegment *segment = class->unswept;
      class->unswept = segment->link;
      aihc_segment_sweep(capability, class, segment);
    }
  }
  aihc_gen2_lock_release();
  uint64_t sweep_ns = aihc_host_monotonic_ns() - started_ns;
  capability->gc_sweep_time_ns += sweep_ns;
  aihc_stop_phase_add(capability, AIHC_STOP_PHASE_SWEEP, sweep_ns);
}

/* Whether the next cycle fills the free slots of the available segments.

   Usually a cycle allocates in new segments only, which is faster for the
   mutator. But if most promotions occur during a cycle, a small number of
   live objects can hold each new segment, and the lazy sweep does not
   reach all of the segments before the next cycle. Then gen2 grows without
   limit. Thus a sparse gen2 is swept in full before the cycle, and the
   cycle uses the free slots again. */
static int aihc_gen2_reuse(AihcCapability *capability) {
  const AihcMachine *machine = capability->machine;
  if (machine->gen2_cycle_active) {
    /* The marks of the cycle that is given up are not final. */
    return 0;
  }
  uint64_t segments = aihc_regions_account_bytes(AIHC_ACCOUNT_GEN2);
  uint64_t slots = __atomic_load_n(&machine->gen2.bytes, __ATOMIC_RELAXED);
  if (segments < machine->gen2_sparse_bytes ||
      segments / AIHC_SPARSE_NUMERATOR < slots / AIHC_SPARSE_DENOMINATOR) {
    return 0;
  }
  aihc_sweep_all(capability);
  return 1;
}

/* Start a gen2 cycle: the marks of the last cycle are void through the new
   epoch, and every segment goes to the unswept list. The available segments
   of a sparse gen2 stay available, with clear marks. Without them, the
   allocator takes new segments until the cycle ends. A cycle that was
   active is given up: the new cycle marks everything again. */
static void aihc_gen2_begin_marking(AihcCapability *capability) {
  int reuse = aihc_gen2_reuse(capability);
  if (capability->machine->gen2_epoch == UINT64_MAX) {
    aihc_fail("gen2 cycle counter overflow");
  }
  if (capability->machine->gen2_cycle_active) {
    /* The cycle that is given up marked pinned blocks. The segments carry
       the epoch, but a block carries one bit, so the marks are cleared
       here. This is the degradation path, so the walk is acceptable. */
    AihcMachine *machine = capability->machine;
    for (uint64_t index = 0; index <= machine->capability_count; ++index) {
      for (AihcPinnedBlock *block = aihc_pinned_list(machine, index);
           block != NULL; block = block->next) {
        block->bytes &= ~AIHC_PINNED_CYCLE_MARK;
      }
    }
  }
  ++capability->machine->gen2_epoch;
  capability->machine->gen2_cycle_active = 1;
  aihc_marker_split = aihc_local_old &&
                      capability->machine->capability_count > 1 &&
                      !capability->machine->gen2_cycle_full;
  aihc_cycle_started_ns = aihc_host_monotonic_ns();
  for (uint64_t index = 0; index < AIHC_CAPABILITY_MAX; ++index) {
    aihc_local_pending[index].count = 0;
  }
  capability->machine->gen2_marked_bytes = 0;
  capability->machine->gen2_cycle_start_bytes = aihc_gen2_bytes(capability);
  aihc_cycle_copied_start = aihc_gen2_copied_bytes(capability->machine);
  capability->machine->mark_debt = 0;
  aihc_mark_stack.count = 0;
  aihc_mark_rescan.count = 0;
  aihc_remark_wanted = 0;
  /* A stop that gives a cycle up took each pending snapshot at its
     start. */
  memset(aihc_snapshot_pending, 0, sizeof(aihc_snapshot_pending));
  /* The shades of a cycle that is given up belong to its snapshot. */
  aihc_mark_buffers_clear();
  aihc_address_set_clear(&aihc_cycle_statics);
  aihc_clear_srt_stamps();
  aihc_srt_worklist.count = 0;
  for (AihcStack *stack = capability->machine->stacks; stack != NULL;
       stack = stack->next) {
    stack->pending_count = 0;
  }
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    AihcSizeClass *class = &aihc_size_classes[index];
    for (uint64_t each = 0; each < capability->machine->capability_count;
         ++each) {
      AihcSegment *segment = aihc_gen2_current[each][index];
      if (segment != NULL) {
        aihc_gen2_current[each][index] = NULL;
        segment->unswept = 1;
        segment->link = class->unswept;
        class->unswept = segment;
      }
    }
    if (reuse) {
      /* The clear is here and not in the allocator, because the marker can
         mark an object of the segment before the allocator takes it. */
      for (AihcSegment *segment = class->available; segment != NULL;
           segment = segment->link) {
        memset(segment->bitmap, 0, sizeof(segment->bitmap));
        __atomic_store_n(&segment->epoch, capability->machine->gen2_epoch,
                         __ATOMIC_RELEASE);
        segment->reused = 1;
      }
    }
    AihcSegment **lists[] = {&class->filled, &class->available};
    for (size_t list = 0; list < (reuse ? 1U : 2U); ++list) {
      while (*lists[list] != NULL) {
        AihcSegment *segment = *lists[list];
        *lists[list] = segment->link;
        segment->unswept = 1;
        segment->link = class->unswept;
        class->unswept = segment;
      }
    }
  }
}

static void aihc_segments_release(AihcSegment *segments) {
  while (segments != NULL) {
    AihcSegment *link = segments->link;
    aihc_regions_release(segments);
    segments = link;
  }
}

static void aihc_gen2_release(AihcCapability *capability) {
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    AihcSizeClass *class = &aihc_size_classes[index];
    for (uint64_t each = 0; each < AIHC_CAPABILITY_MAX; ++each) {
      aihc_segments_release(aihc_gen2_current[each][index]);
      aihc_gen2_current[each][index] = NULL;
    }
    aihc_segments_release(class->available);
    aihc_segments_release(class->filled);
    aihc_segments_release(class->unswept);
    *class = (AihcSizeClass){0};
  }
  capability->machine->gen2.bytes = 0;
}

/* The bytes the objects of the old generations and the pinned list take.
   The -M limit bounds this count, not the capacity of the blocks that hold
   it and not the nursery: a block is a whole run of regions, and a program
   with a limit far below one run still has to run. */
/* The used bytes of the gen1 of each capability at the end of its last
   collection. Only a collection changes gen1, and another capability can
   free the blocks of its gen1 at the same time, so a count of the machine
   reads these values and not the blocks. */
static uint64_t aihc_gen1_used[AIHC_CAPABILITY_MAX];

static void aihc_gen1_note_used(const AihcCapability *capability) {
  __atomic_store_n(&aihc_gen1_used[capability->index],
                   aihc_generation_used(&capability->gen1), __ATOMIC_RELAXED);
}

static uint64_t aihc_old_bytes(const AihcCapability *capability) {
  const AihcMachine *machine = capability->machine;
  uint64_t bytes = machine->gen2.bytes + machine->fixed_bytes;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    bytes += __atomic_load_n(&aihc_gen1_used[index], __ATOMIC_RELAXED);
  }
  return bytes;
}

static uint64_t aihc_occupied_bytes(const AihcCapability *capability) {
  const AihcMachine *machine = capability->machine;
  uint64_t bytes = aihc_old_bytes(capability);
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcCapability *other = machine->capabilities[index];
    bytes += (uint64_t)(other->heap_next - other->heap_start);
  }
  return bytes;
}

/* Move the charge of a fixed block from one generation to another. The
   counters are atomic, because a capability adopts and promotes its pinned
   blocks without the heap lock. */
static void aihc_fixed_move(AihcMachine *machine, unsigned from, unsigned to,
                            uint64_t bytes) {
  __atomic_fetch_sub(&machine->fixed_generation_bytes[from], bytes,
                     __ATOMIC_RELAXED);
  __atomic_fetch_add(&machine->fixed_generation_bytes[to], bytes,
                     __ATOMIC_RELAXED);
}

/* Cards of large boxed arrays. */

/* The cards of a large object of the given bytes when it is a boxed array.
   The count comes from the size of the object, not from the length of the
   array. A shrink changes the length, and the groups must stay in place. */
static uint64_t aihc_card_capacity(uint64_t object_bytes) {
  return (object_bytes / sizeof(AihcSlot) + AIHC_CARD_ELEMENTS - 1) >>
         AIHC_CARD_SHIFT;
}

static uint64_t aihc_card_group_count(uint64_t card_count) {
  return (card_count + AIHC_CARD_GROUP_CARDS - 1) >> AIHC_CARD_GROUP_SHIFT;
}

/* The bytes of the card table a large object of the given bytes needs
   when it is a boxed array: its cards, then its groups. The table follows
   the object in its run. */
static size_t aihc_card_table_bytes(size_t object_bytes) {
  uint64_t cards = aihc_card_capacity(object_bytes);
  return (size_t)(cards + aihc_card_group_count(cards));
}

/* Whether an object has a card table: a boxed array in a large region. */
static int aihc_has_cards(const AihcValue *object) {
  return aihc_region_kind(object) == AIHC_REGION_LARGE &&
         aihc_value_kind(object) == AIHC_OBJECT_ARRAY;
}

static uint8_t *aihc_array_cards(AihcValue *array) {
  AihcPinnedBlock *block = aihc_pinned_block_of(array);
  return (uint8_t *)block->object + aihc_pinned_bytes(block);
}

static uint64_t aihc_array_card_count(const AihcValue *array) {
  return (aihc_array_length(array) + AIHC_CARD_ELEMENTS - 1) >> AIHC_CARD_SHIFT;
}

/* The group bytes of a large boxed array. They follow all the cards that
   the size of the object gives. */
static uint8_t *aihc_array_card_groups(AihcValue *array) {
  AihcPinnedBlock *block = aihc_pinned_block_of(array);
  return aihc_array_cards(array) + aihc_card_capacity(aihc_pinned_bytes(block));
}

/* The first byte from index that is not zero, or count when there is none.
   The bytes are mostly zero, so the search reads 32 of them at a time. */
static uint64_t aihc_next_nonzero_byte(const uint8_t *bytes, uint64_t index,
                                       uint64_t count) {
  while (index + 32 <= count) {
    uint64_t words[4];
    memcpy(words, &bytes[index], sizeof(words));
    if ((words[0] | words[1] | words[2] | words[3]) != 0) {
      break;
    }
    index += 32;
  }
  while (index < count && bytes[index] == 0) {
    ++index;
  }
  return index;
}

/* Charge fixed allocation and new stack chunks to the nursery budget.
   Reduce the current block limit to make the next heap check use that charge.
   A refill accounts for all charges before it extends the block limit.
   If the nursery budget is full, the refill collects.
   The first charge after a collection only empties the available room.
   This permits progress when one stack chunk exceeds the nursery budget.
   Compiled code can hold a heap pointer above the capability copy. */
static void aihc_charge_fixed(AihcCapability *capability, size_t bytes) {
  size_t room = capability->heap_limit > capability->heap_next
                    ? (size_t)(capability->heap_limit - capability->heap_next)
                    : 0;
  if (bytes < room) {
    capability->heap_limit -= bytes;
  } else if (capability->fixed_since_gc == 0) {
    capability->heap_limit = capability->heap_next;
  } else {
    capability->heap_limit = (uint8_t *)((uintptr_t)capability->heap_start - 1);
  }
  capability->fixed_since_gc += bytes;
}

/* Thread stacks. */

static AihcStackChunk *aihc_stack_chunk_of(const void *address) {
  return (AihcStackChunk *)((uintptr_t)address &
                            ~(uintptr_t)(AIHC_STACK_CHUNK_BYTES - 1));
}

/* The end of the stack chunk that holds an address. */
static uint8_t *aihc_stack_chunk_end(const void *address) {
  return (uint8_t *)aihc_stack_chunk_of(address) + AIHC_STACK_CHUNK_BYTES;
}

void aihc_stack_set_limit(AihcCapability *capability) {
  /* The stack pointer can be the end of a full chunk, so the limit comes
     from the byte before it. */
  capability->stack_limit =
      capability->stack_next == NULL
          ? NULL
          : aihc_stack_chunk_end(capability->stack_next - 1);
}

/* The capability that runs a stack: the stack holds its stack pointer. A
   stopped capability without a thread has no stack pointer. */
static const AihcCapability *aihc_running_capability(const AihcMachine *machine,
                                                     const AihcStack *stack) {
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcCapability *capability = machine->capabilities[index];
    if (capability->stack_next != NULL &&
        aihc_stack_chunk_of(capability->stack_next - 1)->stack == stack) {
      return capability;
    }
  }
  return NULL;
}

/* Whether a chunk holds the stack pointer of a capability. */
static int aihc_chunk_is_running(const AihcMachine *machine,
                                 const AihcStackChunk *chunk) {
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcCapability *capability = machine->capabilities[index];
    if (capability->stack_next != NULL &&
        aihc_stack_chunk_of(capability->stack_next - 1) == chunk) {
      return 1;
    }
  }
  return 0;
}

static uint8_t *aihc_stack_chunk_frames(AihcStackChunk *chunk) {
  return (uint8_t *)chunk + AIHC_STACK_CHUNK_HEADER_BYTES;
}

_Static_assert(AIHC_REGION_BYTES % AIHC_STACK_CHUNK_BYTES == 0,
               "a stack region holds whole chunks");

static AihcStackChunk *aihc_stack_chunk_new(AihcCapability *capability,
                                            AihcStack *stack) {
  if (capability->spare_chunks == NULL) {
    /* Chunks come from stack regions. The chunks of a region stay with the
       capability: a released chunk goes to the spare list and is used again. */
    uint8_t *region = aihc_regions_acquire(1, AIHC_REGION_STACK);
    for (size_t offset = AIHC_REGION_BYTES; offset != 0;) {
      offset -= AIHC_STACK_CHUNK_BYTES;
      AihcStackChunk *spare = (AihcStackChunk *)(region + offset);
      spare->stack = NULL;
      spare->below = NULL;
      spare->above = capability->spare_chunks;
      capability->spare_chunks = spare;
      ++capability->spare_chunk_count;
    }
  }
  AihcStackChunk *chunk = capability->spare_chunks;
  capability->spare_chunks = chunk->above;
  --capability->spare_chunk_count;
  chunk->stack = stack;
  chunk->below = NULL;
  chunk->above = NULL;
  chunk->state = 0;
  chunk->scanned_from = NULL;
  chunk->scanned_cycle = 0;
  chunk->depth = 0;
  chunk->charged_gc = (uint32_t)capability->machine->gc_count;
  chunk->capability = capability;
  return chunk;
}

static void aihc_stack_chunk_free(AihcCapability *capability,
                                  AihcStackChunk *chunk) {
  chunk->stack = NULL;
  chunk->below = NULL;
  chunk->above = capability->spare_chunks;
  capability->spare_chunks = chunk;
  ++capability->spare_chunk_count;
}

static AihcStack *aihc_stack_new_unlocked(AihcCapability *capability,
                                          AihcThread *thread) {
  AihcStack *stack = malloc(sizeof(*stack));
  if (stack == NULL) {
    aihc_fail("out of memory for the thread stack");
  }
  stack->thread = thread;
  stack->base = aihc_stack_chunk_new(capability, stack);
  stack->next = capability->machine->stacks;
  stack->previous = NULL;
  if (stack->next != NULL) {
    stack->next->previous = stack;
  }
  stack->top = NULL;
  stack->pending = NULL;
  stack->pending_count = 0;
  stack->pending_capacity = 0;
  stack->mark_lock = 0;
  capability->machine->stacks = stack;
  return stack;
}

AihcStack *aihc_stack_new(AihcCapability *capability, AihcThread *thread) {
  aihc_heap_lock(capability->machine);
  AihcStack *result = aihc_stack_new_unlocked(capability, thread);
  aihc_heap_unlock(capability->machine);
  return result;
}

uint8_t *aihc_stack_base(const AihcStack *stack) {
  return aihc_stack_chunk_frames(stack->base);
}

AihcStack *aihc_stack_of(const void *frame) {
  return aihc_stack_chunk_of(frame)->stack;
}

static void aihc_stack_move_unlocked(AihcThread *thread,
                                     AihcCapability *capability) {
  for (AihcStack *stack = capability->machine->stacks; stack != NULL;
       stack = stack->next) {
    if (stack->thread != thread) {
      continue;
    }
    for (AihcStackChunk *chunk = stack->base; chunk != NULL;
         chunk = chunk->above) {
      chunk->capability = capability;
    }
    return;
  }
  aihc_fail("a pushed thread has no stack");
}

void aihc_stack_move(AihcThread *thread, AihcCapability *capability) {
  aihc_heap_lock(capability->machine);
  aihc_stack_move_unlocked(thread, capability);
  aihc_heap_unlock(capability->machine);
}

static void aihc_stack_release_unlocked(AihcCapability *capability,
                                        AihcStack *stack) {
  if (stack->previous != NULL) {
    stack->previous->next = stack->next;
  } else if (capability->machine->stacks == stack) {
    capability->machine->stacks = stack->next;
  } else {
    aihc_fail("released stack is not registered");
  }
  if (stack->next != NULL) {
    stack->next->previous = stack->previous;
  }
  AihcStackChunk *chunk = stack->base;
  while (chunk != NULL) {
    AihcStackChunk *above = chunk->above;
    aihc_stack_chunk_free(capability, chunk);
    chunk = above;
  }
  free(stack->pending);
  free(stack);
}

void aihc_stack_release(AihcCapability *capability, AihcStack *stack) {
  aihc_heap_lock(capability->machine);
  aihc_stack_release_unlocked(capability, stack);
  aihc_heap_unlock(capability->machine);
}

extern const AihcInfo aihc_lir_chunk_forward_info;

AihcValue *aihc_stack_grow(AihcCapability *capability, uint8_t *stack_next,
                           uint64_t words, AihcValue *parent) {
  if (words > (AIHC_STACK_CHUNK_BYTES - AIHC_STACK_CHUNK_HEADER_BYTES -
               AIHC_STACK_CHUNK_FORWARD_BYTES) /
                  sizeof(AihcSlot)) {
    aihc_fail("continuation frame exceeds a stack chunk");
  }
  AihcStackChunk *current = aihc_stack_chunk_of(stack_next - 1);
  AihcStackChunk *next = current->above;
  if (next == NULL) {
    next = aihc_stack_chunk_new(capability, current->stack);
    next->below = current;
    current->above = next;
  }
  if (current->depth == UINT32_MAX) {
    aihc_fail("thread stack exceeds the chunk limit");
  }
  next->depth = current->depth + 1;
  next->capability = capability;
  aihc_chunk_set_generation(next, 0);
  /* The next minor collection scans each young chunk, so a young chunk
     costs that pause as much as a nursery object of its size. Charge the
     chunk once for each collection: a push and pop across one boundary
     then does not bring the collection closer each time. */
  if (next->charged_gc != (uint32_t)(capability->machine->gc_count + 1)) {
    next->charged_gc = (uint32_t)(capability->machine->gc_count + 1);
    aihc_charge_fixed(capability, AIHC_STACK_CHUNK_BYTES);
  }
  /* The forward frame links the chunk to the continuation below. A return
     to it sets the stack limit of the entered chunk. Thus the inline return
     of compiled code tests no chunk: each other frame is in the chunk of
     the stack pointer. */
  AihcValue *forward = (AihcValue *)aihc_stack_chunk_frames(next);
  forward->header = aihc_frame_word(&aihc_lir_chunk_forward_info);
  forward->fields[0] = (AihcSlot)(uintptr_t)parent;
  /* The caller pushes its frame after the forward frame. */
  capability->stack_limit = aihc_stack_chunk_end(forward);
  return (AihcValue *)((uint8_t *)forward + AIHC_STACK_CHUNK_FORWARD_BYTES);
}

AihcValue *aihc_stack_push(AihcCapability *capability, uint64_t words,
                           AihcValue **parent) {
  uint8_t *frame = capability->stack_next;
  if (frame == NULL) {
    aihc_fail("stack push before the capability started");
  }
  uintptr_t last = (uintptr_t)frame + words * sizeof(AihcSlot) - 1;
  if ((((uintptr_t)frame - 1) ^ last) >= AIHC_STACK_CHUNK_BYTES) {
    frame = (uint8_t *)aihc_stack_grow(capability, frame, words,
                                       parent == NULL ? NULL : *parent);
    if (parent != NULL) {
      *parent = (AihcValue *)(frame - AIHC_STACK_CHUNK_FORWARD_BYTES);
    }
  }
  capability->stack_next = frame + words * sizeof(AihcSlot);
  aihc_stack_set_limit(capability);
  return (AihcValue *)frame;
}

void aihc_stack_resume_after(AihcCapability *capability,
                             const AihcValue *frame) {
  capability->stack_next =
      (uint8_t *)frame + aihc_frame_words(frame) * sizeof(AihcSlot);
  aihc_stack_enter_chunk(capability, frame);
}

/* Scan and remove the deferred frames at or above a frame that the stack
   pointer enters. The entry pops the frames above it, and a pop can pass a
   frame without a read: a forward frame gives its values to its parent.
   The snapshot reached the passed frames, so the cycle must keep what they
   name. Their slots are intact until new frames take their place, so they
   are scanned now, and a slice must not scan them later. A scan can defer
   a lower frame that the pop passes too, so the walk repeats until no
   passed frame is left. The entered frame itself is scanned at once by the
   caller, so its entry goes too: the code of the frame pops it next, and
   the list holds live frames only. */
static void aihc_stack_scan_passed_frames(AihcCapability *capability,
                                          AihcStack *stack,
                                          const AihcValue *frame) {
  size_t index = 0;
  while (index < stack->pending_count) {
    AihcValue *pending = stack->pending[index];
    if (aihc_frame_above(frame, pending)) {
      ++index;
      continue;
    }
    stack->pending[index] = stack->pending[--stack->pending_count];
    if (pending != frame) {
      aihc_shade_frames(capability, pending);
      index = 0;
    }
  }
}

/* The scan of the entered chunk takes the mark lock of the stack and no
   heap lock: it puts the old referents of the frames in the mark buffer of
   the capability. See "The mark buffers". The capability runs the stack,
   so no other capability releases it. */
void aihc_stack_enter_chunk(AihcCapability *capability,
                            const AihcValue *frame) {
  AihcStackChunk *chunk = aihc_stack_chunk_of(frame);
  chunk->capability = capability;
  capability->stack_limit = aihc_stack_chunk_end(frame);
  aihc_chunk_set_generation(chunk, 0);
  if (!capability->machine->gen2_cycle_active) {
    return;
  }
  aihc_stack_mark_lock(chunk->stack);
  aihc_stack_scan_passed_frames(capability, chunk->stack, frame);
  /* The frames above the entered one are gone. The entered frame and the
     frames below it in the chunk are read from now on, so the cycle scans
     them before the mutator overwrites any of them. */
  aihc_shade_frames(capability, (AihcValue *)(uintptr_t)frame);
  aihc_stack_mark_unlock(chunk->stack);
  aihc_shade_finish(capability);
}

/* The caller reads a live frame, so its stack exists. A stack of this
   capability stays until the capability releases it. Another capability
   can release each other stack, and it holds the heap lock while it does
   that. */
void aihc_gc_frame_read(AihcCapability *capability, AihcValue *frame) {
  AihcMachine *machine = capability->machine;
  if (!machine->gen2_cycle_active) {
    return;
  }
  AihcStackChunk *chunk = aihc_stack_chunk_of(frame);
  int own = chunk->capability == capability;
  if (!own) {
    aihc_heap_lock(machine);
  }
  aihc_stack_mark_lock(chunk->stack);
  aihc_shade_frames(capability, frame);
  aihc_stack_mark_unlock(chunk->stack);
  if (!own) {
    aihc_heap_unlock(machine);
  }
  aihc_shade_finish(capability);
}

void aihc_thunk_claim(AihcValue *thunk, AihcThread *owner) {
  AihcSlot header = __atomic_load_n(&thunk->header, __ATOMIC_ACQUIRE);
  if ((header & AIHC_HEADER_TAG_MASK) != 0) {
    return;
  }
  /* A thunk that another evaluation finished can be an indirection now,
     which also has no tag. Its field zero is the value, so a claim must
     not touch it. */
  if (aihc_header_info_table(header)->object_kind != AIHC_OBJECT_THUNK) {
    return;
  }
  /* The swap takes the state Claiming. A failed swap found another state,
     which a claim leaves as it is. The swap comes before the owner store,
     because field zero can be the first free variable. A thread that loads
     the header again after its loads of the free variables then sees the
     claim. The owner store is a release store with this order. See
     "Blackholing" in docs/multi-threaded-rts-design.md. */
  if (!__atomic_compare_exchange_n(&thunk->header, &header,
                                   header | AIHC_HEADER_TAG_MASK, 0,
                                   __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
    return;
  }
  __atomic_store_n(&thunk->fields[0], (AihcSlot)(uintptr_t)owner,
                   __ATOMIC_RELEASE);
  __atomic_store_n(&thunk->header, header | AIHC_HEADER_EVALUATING,
                   __ATOMIC_RELEASE);
}

/* The pause of the running thread: claim the thunk of each update frame
   that no pause processed, from the top. The walk marks each frame that it
   passes, not only the update frames, and it stops at the first marked
   frame, because the walk that marked it processed every frame below it.
   Thus a frame is walked once, and a deep stack does not make each pause
   walk the full stack again. A thunk that is claimed or evaluated stays as it
   is. On one capability its owner is the thread itself: the thread entered
   the thunk twice, and the next evaluation of the thunk reports the loop.
   The claim stores a pointer into a thunk that can be old, so it takes the
   write barrier. The barrier comes before the store, while the header says
   that field zero holds no pointer. */
static void aihc_pause_locked(AihcCapability *capability, AihcThread *thread,
                              AihcValue *frame);

static void aihc_drop_free_variables(AihcCapability *capability,
                                     unsigned collected, AihcValue *object);

/* The deletion barrier of a claim in a collection. A thunk without an owner
   word has a free variable in field zero, and the claim deletes it. The other
   claims take aihc_write_barrier, which shades each field. An update of the
   thunk takes no lock, so the load of field zero is atomic. If it gives a
   later word, the claim or the update that stored the word shaded the free
   variable. */
static void aihc_shade_claimed_field(AihcCapability *capability,
                                     unsigned collected, AihcValue *thunk) {
  if (collected == 2 || !capability->machine->gen2_cycle_active ||
      !aihc_marks_object(thunk)) {
    return;
  }
  AihcSlot header = __atomic_load_n(&thunk->header, __ATOMIC_ACQUIRE);
  if ((header & AIHC_HEADER_TAG_MASK) != 0) {
    return;
  }
  const AihcInfo *info = aihc_header_info_table(header);
  if (info->object_kind == AIHC_OBJECT_THUNK && info->field_count != 0 &&
      info->field_is_pointer != NULL && info->field_is_pointer[0]) {
    AihcSlot field = __atomic_load_n(&thunk->fields[0], __ATOMIC_ACQUIRE);
    aihc_shade_old(capability, (AihcValue *)(uintptr_t)field);
  }
}

/* Claim a thunk in a pause of its thread. On one capability, no other thread
   can be between the entry of the thunk and the loads of its free variables.
   Thus the free variables are dead now, and the claim deletes them. A young
   collection does not scan an old thunk, and the marker traces what it
   finds. Without this step, an old thunk under evaluation kept alive all of
   its input until its update. */
static void aihc_pause_claim(AihcCapability *capability, AihcThread *thread,
                             AihcValue *thunk) {
  aihc_write_barrier(capability, thunk);
  aihc_thunk_claim(thunk, thread);
  if (capability->machine->capability_count == 1) {
    aihc_drop_free_variables(capability, 0, thunk);
  }
}

/* With workers, the claims take the object lock, as the updates and the
   attach of a waiter do. Only the thread of the stack marks its frames,
   and only the threads of this capability reach a young thunk, so a claim
   of a young thunk needs no lock either. The walk takes the lock at the
   first update frame with a global thunk that can need a claim. */
static void aihc_pause(AihcCapability *capability, AihcThread *thread,
                       AihcValue *frame) {
  while (frame != NULL && aihc_region_kind(frame) == AIHC_REGION_STACK) {
    const AihcInfo *info = aihc_frame_info_table(frame);
    if (info->frame_kind == AIHC_FRAME_STOP || info->field_count == 0 ||
        (frame->header & AIHC_FRAME_PROCESSED) != 0) {
      return;
    }
    if (info->frame_kind == AIHC_FRAME_UPDATE) {
      AihcValue *thunk = (AihcValue *)(uintptr_t)frame->fields[1];
      if ((__atomic_load_n(&thunk->header, __ATOMIC_ACQUIRE) &
           AIHC_HEADER_TAG_MASK) != 0) {
        /* Claimed or evaluated: the claim leaves it as it is. */
      } else if (aihc_value_is_young(capability->machine, thunk)) {
        aihc_pause_claim(capability, thread, thunk);
      } else {
        aihc_object_lock(capability->machine);
        aihc_pause_locked(capability, thread, frame);
        aihc_object_unlock(capability->machine);
        return;
      }
    }
    frame->header |= AIHC_FRAME_PROCESSED;
    frame = (AihcValue *)(uintptr_t)frame->fields[0];
  }
}

static void aihc_pause_locked(AihcCapability *capability, AihcThread *thread,
                              AihcValue *frame) {
  while (frame != NULL && aihc_region_kind(frame) == AIHC_REGION_STACK) {
    const AihcInfo *info = aihc_frame_info_table(frame);
    if (info->frame_kind == AIHC_FRAME_STOP || info->field_count == 0) {
      return;
    }
    if ((frame->header & AIHC_FRAME_PROCESSED) != 0) {
      return;
    }
    if (info->frame_kind == AIHC_FRAME_UPDATE) {
      AihcValue *thunk = (AihcValue *)(uintptr_t)frame->fields[1];
      if ((thunk->header & AIHC_HEADER_TAG_MASK) == 0) {
        aihc_pause_claim(capability, thread, thunk);
      }
    }
    frame->header |= AIHC_FRAME_PROCESSED;
    frame = (AihcValue *)(uintptr_t)frame->fields[0];
  }
}

void aihc_stack_note_top(AihcValue *continuation) {
  if (continuation != NULL &&
      aihc_region_kind(continuation) == AIHC_REGION_STACK) {
    aihc_stack_chunk_of(continuation)->stack->top = continuation;
  }
}

void aihc_thread_pause(AihcCapability *capability, AihcValue *continuation) {
  aihc_pause(capability, capability->current_thread, continuation);
}

/* The remembered set. */

/* Sort a list of objects by address. The C library qsort is not used: it
   calls a comparison function for each step, and the qsort of musl swaps
   each pair with memcpy. With musl, the sort took one quarter of the
   collection time. This sort is an introsort. It does a quicksort, an
   insertion sort for short ranges, and a heapsort when a quicksort is too
   deep. */

static void aihc_addresses_insertion_sort(AihcValue **items, uint64_t count) {
  for (uint64_t index = 1; index < count; ++index) {
    AihcValue *item = items[index];
    uint64_t hole = index;
    while (hole > 0 && (uintptr_t)items[hole - 1] > (uintptr_t)item) {
      items[hole] = items[hole - 1];
      --hole;
    }
    items[hole] = item;
  }
}

static void aihc_addresses_sift_down(AihcValue **items, uint64_t root,
                                     uint64_t count) {
  AihcValue *item = items[root];
  for (;;) {
    uint64_t child = root * 2 + 1;
    if (child >= count) {
      break;
    }
    if (child + 1 < count &&
        (uintptr_t)items[child + 1] > (uintptr_t)items[child]) {
      ++child;
    }
    if ((uintptr_t)items[child] <= (uintptr_t)item) {
      break;
    }
    items[root] = items[child];
    root = child;
  }
  items[root] = item;
}

static void aihc_addresses_heap_sort(AihcValue **items, uint64_t count) {
  for (uint64_t root = count / 2; root > 0; --root) {
    aihc_addresses_sift_down(items, root - 1, count);
  }
  for (uint64_t end = count; end > 1; --end) {
    AihcValue *largest = items[0];
    items[0] = items[end - 1];
    items[end - 1] = largest;
    aihc_addresses_sift_down(items, 0, end - 1);
  }
}

static void aihc_addresses_sort_range(AihcValue **items, uint64_t count,
                                      unsigned depth) {
  while (count > 16) {
    if (depth == 0) {
      aihc_addresses_heap_sort(items, count);
      return;
    }
    --depth;
    /* The pivot is the median of the first, middle, and last items. */
    uintptr_t low_item = (uintptr_t)items[0];
    uintptr_t pivot = (uintptr_t)items[count / 2];
    uintptr_t high_item = (uintptr_t)items[count - 1];
    if (low_item > high_item) {
      uintptr_t swap = low_item;
      low_item = high_item;
      high_item = swap;
    }
    if (pivot < low_item) {
      pivot = low_item;
    } else if (pivot > high_item) {
      pivot = high_item;
    }
    /* Hoare partition: items below low are at most the pivot, and items
       above high are at least the pivot. */
    uint64_t low = 0;
    uint64_t high = count - 1;
    for (;;) {
      while ((uintptr_t)items[low] < pivot) {
        ++low;
      }
      while ((uintptr_t)items[high] > pivot) {
        --high;
      }
      if (low >= high) {
        break;
      }
      AihcValue *swap = items[low];
      items[low] = items[high];
      items[high] = swap;
      ++low;
      --high;
    }
    uint64_t split = high + 1;
    /* Sort the smaller part first, so that the stack depth is a logarithm
       of the count. */
    if (split < count - split) {
      aihc_addresses_sort_range(items, split, depth);
      items += split;
      count -= split;
    } else {
      aihc_addresses_sort_range(items + split, count - split, depth);
      count = split;
    }
  }
  aihc_addresses_insertion_sort(items, count);
}

static void aihc_addresses_sort(AihcValue **items, uint64_t count) {
  unsigned depth = 0;
  for (uint64_t rest = count; rest > 1; rest >>= 1) {
    depth += 2;
  }
  aihc_addresses_sort_range(items, count, depth);
}

static void aihc_remembered_grow(AihcCapability *capability) {
  uint64_t capacity = capability->remembered_capacity == 0
                          ? 256
                          : capability->remembered_capacity * 2;
  AihcValue **grown = realloc(capability->remembered,
                              capacity * sizeof(*capability->remembered));
  if (grown == NULL) {
    aihc_fail("out of memory");
  }
  capability->remembered = grown;
  capability->remembered_capacity = capacity;
}

/* Keep one entry for each object. A hot mutable object enters the set at
   every store, so the list is compacted when it is full of such entries.
   Without a repeatable entry since the last compaction, the list has no
   duplicate and the sort is skipped. */
static void aihc_remembered_compact(AihcCapability *capability) {
  if (capability->remembered_repeatable == 0) {
    return;
  }
  capability->remembered_repeatable = 0;
  aihc_addresses_sort(capability->remembered, capability->remembered_count);
  uint64_t kept = 0;
  for (uint64_t index = 0; index < capability->remembered_count; ++index) {
    if (kept == 0 ||
        capability->remembered[kept - 1] != capability->remembered[index]) {
      capability->remembered[kept++] = capability->remembered[index];
    }
  }
  capability->remembered_count = kept;
}

/* Add the scan work of a barrier to the budget of the capability. When the
   work reaches the budget, the heap limit goes below the nursery, so the
   next reservation of the thread takes the slow path, which collects. See
   "Remembered set and mark buffer" in docs/multi-threaded-rts-design.md. */
static void aihc_barrier_charge(AihcCapability *capability, uint64_t bytes) {
  capability->barrier_work += bytes;
  if (capability->barrier_work >= capability->machine->barrier_budget) {
    capability->heap_limit = (uint8_t *)((uintptr_t)capability->heap_start - 1);
  }
}

/* Empty the filter of aihc_remember. Do this each time an object can leave
   the remembered set. */
static void aihc_remembered_recent_clear(AihcCapability *capability) {
  memset(capability->remembered_recent, 0,
         sizeof(capability->remembered_recent));
}

/* The place of an object in the filter of aihc_remember. An object has at
   least two words of eight bytes. The low bits of an entry are
   AIHC_RECENT_GEN1 for an object of gen1, AIHC_RECENT_LARGE for a large
   object, and zero for each other object. */
#define AIHC_RECENT_GEN1 ((uintptr_t)1)
#define AIHC_RECENT_LARGE ((uintptr_t)2)
#define AIHC_RECENT_MASK ((uintptr_t)3)

static uintptr_t *aihc_remembered_place(AihcCapability *capability,
                                        const AihcValue *object) {
  return &capability->remembered_recent[((uintptr_t)object >> 4) %
                                        AIHC_REMEMBERED_RECENT_COUNT];
}

void aihc_remember(AihcCapability *capability, AihcValue *object) {
  /* A loop that stores into a small number of objects enters each one once. */
  uintptr_t *recent = aihc_remembered_place(capability, object);
  if ((*recent & ~AIHC_RECENT_MASK) == (uintptr_t)object) {
    return;
  }
  AihcRegionKind kind = aihc_region_kind(object);
  *recent = (uintptr_t)object | (kind == AIHC_REGION_GEN1    ? AIHC_RECENT_GEN1
                                 : kind == AIHC_REGION_LARGE ? AIHC_RECENT_LARGE
                                                             : 0);
  /* The next collection scans the object, or only its dirty cards when it
     has them: the cards count on their own. */
  aihc_barrier_charge(capability,
                      aihc_has_cards(object)
                          ? sizeof(AihcSlot)
                          : sizeof(AihcSlot) * aihc_value_words(object));
  ++capability->remembered_repeatable;
  if (capability->remembered_count == capability->remembered_capacity) {
    /* Compact only when repeatable entries are half the list or more.
       Otherwise the sort would mostly reorder unique entries. */
    if (capability->remembered_capacity != 0 &&
        capability->remembered_repeatable * 2 >= capability->remembered_count) {
      aihc_remembered_compact(capability);
    }
    if (capability->remembered_count * 2 >= capability->remembered_capacity) {
      uint64_t capacity = capability->remembered_capacity == 0
                              ? 256
                              : capability->remembered_capacity * 2;
      if (capacity > SIZE_MAX / sizeof(*capability->remembered)) {
        aihc_fail("remembered set is too large");
      }
      AihcValue **grown = realloc(capability->remembered,
                                  capacity * sizeof(*capability->remembered));
      if (grown == NULL) {
        aihc_fail("out of memory");
      }
      capability->remembered = grown;
      capability->remembered_capacity = capacity;
    }
  }
  capability->remembered[capability->remembered_count++] = object;
}

/* Add an object that the set cannot hold since the last collection: no
   compaction is necessary. */
static void aihc_remember_unique(AihcCapability *capability,
                                 AihcValue *object) {
  if (capability->remembered_count == capability->remembered_capacity) {
    aihc_remembered_grow(capability);
  }
  capability->remembered[capability->remembered_count++] = object;
}

/* Mark the cards from first up to end. A card byte is a relaxed atomic
   exchange: a collection worker reads it, and the store needs no order. A
   card that turns dirty adds the scan of its run to the barrier budget,
   and it sets its group. A dirty card thus always has a dirty group. */
static void aihc_mark_cards(AihcCapability *capability, AihcValue *array,
                            uint64_t first, uint64_t end) {
  uint8_t *cards = aihc_array_cards(array);
  uint8_t *groups = aihc_array_card_groups(array);
  for (uint64_t card = first; card < end; ++card) {
    if (__atomic_exchange_n(&cards[card], (uint8_t)1, __ATOMIC_RELAXED) == 0) {
      aihc_barrier_charge(capability, sizeof(AihcSlot) << AIHC_CARD_SHIFT);
      __atomic_store_n(&groups[card >> AIHC_CARD_GROUP_SHIFT], (uint8_t)1,
                       __ATOMIC_RELAXED);
    }
  }
}

/* The end of a barrier: the frames and the full mark buffer that the
   shade left for the heap lock. */
static void aihc_barrier_finish(AihcCapability *capability) {
  if (capability->machine->gen2_cycle_active) {
    aihc_shade_finish(capability);
  }
}

/* The barrier of a blackhole update. The update writes the result over the
   payload, so the old referents are shaded as aihc_write_barrier does. A
   blackhole is updated once, so its entry is unique. */
static void aihc_write_barrier_update_unlocked(AihcCapability *capability,
                                               AihcValue *object) {
  if (object == NULL || aihc_in_any_nursery(capability->machine, object)) {
    return;
  }
  if (aihc_region_kind(object) == AIHC_REGION_GEN1) {
    ++aihc_gc_profiles[capability->index].update_gen1_count;
  } else {
    ++aihc_gc_profiles[capability->index].update_old_count;
  }
  if (capability->machine->gen2_cycle_active) {
    aihc_shade_fields(capability, object);
  }
  /* With several capabilities, the update of a global object stores a
     global value: the escape promoted it. A global object names no object
     of a local heap, so it needs no entry, and a local collection would
     drop the entry. */
  if (capability->machine->capability_count > 1 &&
      !aihc_value_is_young(capability->machine, object)) {
    return;
  }
  aihc_remember_unique(capability, object);
}

/* Keep the values of all evaluated CAFs. Without this call, a full
   collection traces static objects through the static reference tables
   alone, so an evaluated CAF that no live code reaches gives its value up.
   That is correct when all code is linked before the program starts. An
   engine loads code into a running instance, and new code can refer to a
   CAF that the old code evaluated. Thus the guest of an engine calls this
   function before it runs code, as GHCi sets keepCAFs. */
void aihc_keep_cafs(void) { aihc_keeping_cafs = 1; }

/* Whether the update of an object makes a CAF that the collector must
   keep. */
static int aihc_keeps_caf(AihcValue *object) {
  return aihc_keeping_cafs && object != NULL &&
         aihc_region_kind(object) == AIHC_REGION_OUTSIDE &&
         !aihc_outside_is_pinned(object);
}

/* Add a CAF to the kept CAFs. A static thunk is updated once, so the list
   holds each object once. The caller holds the heap lock. */
static void aihc_keep_caf_unlocked(AihcValue *object) {
  if (aihc_kept_caf_count == aihc_kept_caf_capacity) {
    aihc_kept_cafs = aihc_worklist_grow(aihc_kept_cafs, &aihc_kept_caf_capacity,
                                        sizeof(*aihc_kept_cafs));
  }
  aihc_kept_cafs[aihc_kept_caf_count++] = object;
}

void aihc_write_barrier_update(AihcCapability *capability, AihcValue *object) {
  object = aihc_untag_pointer(object);
  int keep = aihc_keeps_caf(object);
  aihc_write_barrier_update_unlocked(capability, object);
  if (keep) {
    aihc_heap_lock(capability->machine);
    aihc_keep_caf_unlocked(object);
    aihc_heap_unlock(capability->machine);
  }
  aihc_barrier_finish(capability);
}

/* The barrier of the update of a thunk of the local heap. A local object
   is not static, so it is no CAF. */
void aihc_write_barrier_update_local(AihcCapability *capability,
                                     AihcValue *object) {
  object = aihc_untag_pointer(object);
  aihc_write_barrier_update_unlocked(capability, object);
  aihc_barrier_finish(capability);
}

/* Count the cold path of the barrier of a pointer store that is not the
   update of a thunk. */
static void aihc_count_store(const AihcCapability *capability,
                             const AihcValue *object) {
  if (aihc_region_kind(object) == AIHC_REGION_GEN1) {
    ++aihc_gc_profiles[capability->index].store_gen1_count;
  } else {
    ++aihc_gc_profiles[capability->index].store_old_count;
  }
}

static void aihc_write_barrier_unlocked(AihcCapability *capability,
                                        AihcValue *object) {
  if (object == NULL || aihc_in_any_nursery(capability->machine, object)) {
    return;
  }
  aihc_count_store(capability, object);
  if (capability->machine->gen2_cycle_active) {
    aihc_shade_fields(capability, object);
  }
  if (aihc_has_cards(object)) {
    aihc_mark_cards(capability, object, 0, aihc_array_card_count(object));
  }
  aihc_remember(capability, object);
}

void aihc_write_barrier(AihcCapability *capability, AihcValue *object) {
  object = aihc_untag_pointer(object);
  aihc_write_barrier_unlocked(capability, object);
  aihc_barrier_finish(capability);
}

/* Whether an address is in the local heap of a capability: its nursery or
   its gen1 blocks. */
static int aihc_is_local(const AihcCapability *capability,
                         const void *address) {
  return address != NULL && (aihc_in_nursery(capability, address) ||
                             aihc_region_kind(address) == AIHC_REGION_GEN1);
}

void aihc_count_escape(AihcCapability *capability, const AihcValue *object,
                       AihcSlot value) {
  if (!aihc_is_local(capability, aihc_untag_pointer(object)) &&
      aihc_is_local(capability, aihc_untag(value))) {
    ++capability->escape_count;
  }
}

/* The complete barrier of a store. aihc_write_barrier_store does the
   frequent case without it. */
static __attribute__((noinline)) AihcSlot aihc_write_barrier_store_full(
    AihcCapability *capability, AihcValue *object, AihcSlot value) {
  AihcSlot stored = aihc_escape(capability, object, value);
  if (stored == AIHC_ESCAPE_COLLECT) {
    return stored;
  }
  aihc_count_escape(capability, object, value);
  aihc_write_barrier(capability, object);
  return stored;
}

/* A program can store many times into the same object, for example into the
   counter of a buffer. The filter of aihc_remember then holds the object: it
   is in the remembered set, and it is not in a nursery. With one capability,
   no store is an escape, thus only the counts stay to do. While a gen2 cycle
   is active, the barrier must also shade the old referents. A large array
   needs its cards. */
AihcSlot aihc_write_barrier_store(AihcCapability *capability, AihcValue *object,
                                  AihcSlot value) {
  const AihcMachine *machine = capability->machine;
  uintptr_t target = (uintptr_t)aihc_untag_pointer(object);
  uintptr_t recent =
      *aihc_remembered_place(capability, aihc_untag_pointer(object));
  if (target == 0 || machine->capability_count > 1 ||
      machine->gen2_cycle_active ||
      (recent != target && recent != (target | AIHC_RECENT_GEN1))) {
    return aihc_write_barrier_store_full(capability, object, value);
  }
  capability->pause_top = NULL;
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  if (recent != target) {
    ++profile->store_gen1_count;
    return value;
  }
  ++profile->store_old_count;
  if (aihc_is_local(capability, aihc_untag(value))) {
    ++capability->escape_count;
  }
  return value;
}

AihcSlot aihc_write_barrier_store_at(AihcCapability *capability,
                                     AihcValue *object, uint64_t index,
                                     AihcSlot value) {
  AihcSlot stored = aihc_escape(capability, object, value);
  if (stored == AIHC_ESCAPE_COLLECT) {
    return stored;
  }
  aihc_count_escape(capability, object, value);
  aihc_write_barrier_at(capability, object, index);
  return stored;
}

static void aihc_write_barrier_at_unlocked(AihcCapability *capability,
                                           AihcValue *object, uint64_t index) {
  if (object == NULL || aihc_in_any_nursery(capability->machine, object)) {
    return;
  }
  aihc_count_store(capability, object);
  if (capability->machine->gen2_cycle_active) {
    aihc_shade_elements(capability, object, index, index + 1);
  }
  if (aihc_has_cards(object)) {
    uint64_t card = index >> AIHC_CARD_SHIFT;
    if (card < aihc_array_card_count(object)) {
      aihc_mark_cards(capability, object, card, card + 1);
    }
  }
  aihc_remember(capability, object);
}

void aihc_write_barrier_at(AihcCapability *capability, AihcValue *object,
                           uint64_t index) {
  object = aihc_untag_pointer(object);
  aihc_write_barrier_at_unlocked(capability, object, index);
  aihc_barrier_finish(capability);
}

static void aihc_write_barrier_range_unlocked(AihcCapability *capability,
                                              AihcValue *object,
                                              uint64_t offset, uint64_t count) {
  if (object == NULL || count == 0 ||
      aihc_in_any_nursery(capability->machine, object)) {
    return;
  }
  aihc_count_store(capability, object);
  if (capability->machine->gen2_cycle_active) {
    aihc_shade_elements(capability, object, offset, offset + count);
  }
  if (aihc_has_cards(object)) {
    uint64_t last = (offset + count - 1) >> AIHC_CARD_SHIFT;
    uint64_t card_count = aihc_array_card_count(object);
    if (last >= card_count) {
      last = card_count - 1;
    }
    aihc_mark_cards(capability, object, offset >> AIHC_CARD_SHIFT, last + 1);
  }
  aihc_remember(capability, object);
}

void aihc_write_barrier_range(AihcCapability *capability, AihcValue *object,
                              uint64_t offset, uint64_t count) {
  object = aihc_untag_pointer(object);
  aihc_write_barrier_range_unlocked(capability, object, offset, count);
  aihc_barrier_finish(capability);
}

static void aihc_gc_keep(AihcGcContext *context, AihcValue *object) {
  if (context->kept_count == context->kept_capacity) {
    context->kept = aihc_worklist_grow(context->kept, &context->kept_capacity,
                                       sizeof(*context->kept));
  }
  context->kept[context->kept_count++] = object;
}

/* Copying. */

/* The info table of an indirection, defined by aihc_helpers.lir. */
extern const AihcInfo aihc_indirection_info;

/* A forwarding header has bit one alone. A thunk never has that state: a
   claim sets bit zero first. A frame has it when a pause processed the
   frame, but frames never move, so no forwarding test reads a frame. */
#define AIHC_HEADER_FORWARD UINT64_C(2)
/* A forwarding header also gives the generation of the copy in bit two,
   which is free because every object is word aligned. Set means gen2.
   Thus a later reference to the object needs no region lookup. */
#define AIHC_HEADER_FORWARD_GEN2 UINT64_C(4)
#define AIHC_HEADER_FORWARD_MASK UINT64_C(7)

static int aihc_header_is_forward(AihcSlot header) {
  return (header & AIHC_HEADER_TAG_MASK) == AIHC_HEADER_FORWARD;
}

static AihcValue *aihc_header_forward(AihcSlot header) {
  return (AihcValue *)(uintptr_t)(header & ~(AihcSlot)AIHC_HEADER_FORWARD_MASK);
}

/* The generation of the copy that a forwarding header names. */
static unsigned aihc_header_forward_generation(AihcSlot header) {
  return (header & AIHC_HEADER_FORWARD_GEN2) != 0 ? 2 : 1;
}

/* Whether a header that is not a forwarding header is of an indirection.
   Only the runtime makes an indirection, so its header is an address. */
static inline int aihc_header_is_indirection(AihcSlot header) {
  return !aihc_header_is_tag_word(header) &&
         aihc_header_info_table(header)->object_kind == AIHC_OBJECT_INDIRECTION;
}

/* Whether field zero of a thunk with bit zero alone holds the value, and
   not the owner. The caller gives the word of the field. The caller excludes
   the state Claiming, in which field zero can be null. The owner is a thread
   record or a blackhole queue, and no Haskell value has those kinds. A queue
   can have moved in this collection, so its forwarding header is followed. A
   value can carry a tag. */
static int aihc_owner_word_is_value(AihcSlot slot) {
  const AihcValue *word = aihc_untag(slot);
  AihcSlot header = word->header;
  if (aihc_header_is_forward(header)) {
    word = aihc_header_forward(header);
    header = word->header;
  }
  if (aihc_header_is_tag_word(header)) {
    return 1;
  }
  AihcObjectKind kind = aihc_header_info_table(header)->object_kind;
  return kind != AIHC_OBJECT_THREAD && kind != AIHC_OBJECT_BLACKHOLE_QUEUE;
}

/* Whether a thunk with bit zero alone is evaluated. */
static int aihc_thunk_is_evaluated(const AihcValue *thunk) {
  return aihc_owner_word_is_value(thunk->fields[0]);
}

/* Whether a reference to an object can go to the object that field zero
   names: an indirection, or an evaluated thunk. */
static int aihc_follows_to_field_zero(const AihcValue *value) {
  AihcSlot header = value->header;
  if ((header & AIHC_HEADER_TAG_MASK) == AIHC_HEADER_EVALUATING) {
    return aihc_thunk_is_evaluated(value);
  }
  return aihc_header_is_indirection(header);
}

/* Delete the free variables of a claimed thunk. The entry of the thunk
   loaded them before any pause could claim it, and the evaluation keeps
   what it still needs. An exception that interrupts the evaluation does not
   put the thunk back to its code: see aihc_raise and aihc_raise_async. Thus
   the free variables are dead, as GHC makes them dead when it blackholes a
   thunk. If the collector traced them, a thunk under evaluation kept alive
   all of its input, such as the head of a long lazy list that the
   evaluation consumes. Field zero is the owner now, also when the pointer map
   marks it as a free variable. The caller holds the heap with no mutator. */
static void aihc_drop_free_variables(AihcCapability *capability,
                                     unsigned collected, AihcValue *object) {
  const AihcInfo *info = aihc_value_info_table(object);
  const uint8_t *pointers = info->field_is_pointer;
  if (pointers == NULL) {
    return;
  }
  /* The drop deletes pointers of an old object, so it takes the deletion
     barrier of an incremental gen2 cycle: the snapshot can be older than
     the claim. A full collection does not take it. Its cycle starts in
     this pause and marks only what the copy phase reaches. A shade would
     keep a dead object that the copy phase did not scan, and the fields of
     that object can name young objects that the collection moved. */
  int shade = collected < 2 && capability->machine->gen2_cycle_active &&
              aihc_marks_object(object);
  for (uint64_t index = 1; index < info->field_count; ++index) {
    if (pointers[index]) {
      if (shade) {
        aihc_shade_old(capability,
                       (AihcValue *)(uintptr_t)object->fields[index]);
      }
      object->fields[index] = 0;
    }
  }
}

/* The words of an object. The kinds that compiled code allocates are read
   from the info table here, and the runtime records go to
   aihc_value_words. The collector asks once for each copy and once for
   each scanned gen1 object. A node, a closure, and a thunk come first in
   the kinds, so one comparison selects the fast path. A thunk under
   evaluation keeps its thunk table and has the same size. A thunk needs one
   field even without free variables. The words include the era word of a
   profile build. */
_Static_assert(AIHC_OBJECT_NODE == 0 && AIHC_OBJECT_CLOSURE == 1 &&
                   AIHC_OBJECT_THUNK == 2,
               "aihc_gc_words fast path");
static inline uint64_t aihc_gc_words(const AihcValue *value) {
  unsigned shape = aihc_header_shape(value->header);
  if (shape != 0) {
    return 1 + aihc_shape_count(shape) + AIHC_ERA_WORDS;
  }
  const AihcInfo *info = aihc_value_info_table(value);
  AihcObjectKind table_kind = info->object_kind;
  if (table_kind <= AIHC_OBJECT_THUNK) {
    uint64_t fields = info->field_count;
    return 1 + fields + (fields == 0 && table_kind == AIHC_OBJECT_THUNK) +
           AIHC_ERA_WORDS;
  }
  AihcObjectKind kind = aihc_value_kind(value);
  if (kind == AIHC_OBJECT_INDIRECTION || kind == AIHC_OBJECT_BLACKHOLE) {
    uint64_t fields = info->field_count;
    return 1 + (fields == 0 ? 1 : fields) + AIHC_ERA_WORDS;
  }
  return aihc_value_words(value);
}

/* The distance in front of a copy at which the collector prefetches the
   memory of the next copies, in bytes. It is four cache lines. */
#define AIHC_COPY_PREFETCH_BYTES 256

/* Copy an object into a generation. A survivor of a nursery goes to the gen1
   blocks of the capability of that nursery, its owner. */
static inline __attribute__((always_inline)) AihcValue *
aihc_copy(AihcGcContext *context, AihcValue *value, unsigned generation,
          AihcCapability *owner) {
  uint64_t words = aihc_gc_words(value);
  size_t bytes = sizeof(AihcSlot) * words;
  /* In the local old space mode, a survivor is a private object of the
     owner of its nursery, so it goes to a segment of that owner. A bridge
     collection copies the nursery of each capability. */
  AihcCapability *filler = aihc_local_old && generation != 1 && owner != NULL
                               ? owner
                               : context->capability;
  AihcValue *copy =
      (AihcValue *)(generation == 1 ? aihc_gen1_allocate(owner, bytes)
                    : words <= 8
                        ? aihc_gen2_allocate_small(filler, words,
                                                   &context->gen2_slot_bytes)
                        : aihc_gen2_allocate(filler, bytes,
                                             &context->gen2_slot_bytes));
  context->copied_bytes += bytes;
  context->capability->gc_copied_bytes[generation == 1 ? 1 : 2] += bytes;
  /* Most objects have a few words, and a call of memcpy costs more than
     the copy.

     The scan of the copy reads the header of each referent soon, and most of
     those reads miss the first cache. Thus the copy prefetches the address in
     each word after the header. A word can be a number and not a pointer. A
     prefetch never faults, so such a word costs only a wasted prefetch. A
     tagged pointer needs no mask, because the tag stays in the first word of
     the object. The next copies go to higher addresses, so the copy also
     prefetches the memory there. That address can be past the end of the
     block, which is harmless for the same reason. */
  if (words <= 8) {
    AihcSlot *to = (AihcSlot *)copy;
    const AihcSlot *from = (const AihcSlot *)value;
    __builtin_prefetch((const void *)((uintptr_t)to + AIHC_COPY_PREFETCH_BYTES),
                       1);
    to[0] = from[0];
    for (uint64_t index = 1; index < words; ++index) {
      AihcSlot word = from[index];
      __builtin_prefetch((const void *)(uintptr_t)word);
      to[index] = word;
    }
  } else {
    memcpy(copy, value, bytes);
  }
  value->header = (AihcSlot)(uintptr_t)copy | AIHC_HEADER_FORWARD |
                  (generation == 2 ? AIHC_HEADER_FORWARD_GEN2 : 0);
  if (generation == 2) {
    aihc_value_worklist_push(&context->work->gen2, copy);
  }
  return copy;
}

/* The gen2 copy that a promotion made of a young original, or NULL. A
   local collection reads the table of its own capability. A collection with
   a stop copies every local heap, so it reads each table: a gen1 original
   does not tell its capability. */
static __attribute__((noinline)) AihcValue *
aihc_gc_promoted_copy(const AihcGcContext *context, const AihcValue *value) {
  if (context->local != NULL) {
    return aihc_promoted_copy(context->local, value);
  }
  const AihcMachine *machine = context->capability->machine;
  const AihcCapability *owner = aihc_nursery_owner(machine, value);
  if (owner != NULL) {
    return aihc_promoted_copy(owner, value);
  }
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcValue *copy = aihc_promoted_copy(machine->capabilities[index], value);
    if (copy != NULL) {
      return copy;
    }
  }
  return NULL;
}

/* Copy a young object that the collection reached into a generation, and
   give that generation in where. An original that a promotion copied goes
   to its gen2 copy instead: its forwarding header names the copy, so each
   reference goes there and the original dies. The copy has the same value,
   and its graph is all in gen2. A full collection marks the copy, as it
   marks each gen2 object it reaches. Another collection needs no mark:
   the start of the active cycle marked the copy, or the copy was made in
   the cycle and is black. See aihc_cycle_start. */
static inline __attribute__((always_inline)) AihcValue *
aihc_copy_young(AihcGcContext *context, AihcValue *value, unsigned generation,
                AihcCapability *owner, unsigned *where) {
  if (__builtin_expect(context->promoted_lookup, 0)) {
    AihcValue *copy = aihc_gc_promoted_copy(context, value);
    if (copy != NULL) {
      value->header = (AihcSlot)(uintptr_t)copy | AIHC_HEADER_FORWARD |
                      AIHC_HEADER_FORWARD_GEN2;
      *where = 2;
      if (context->collected == 2) {
        aihc_mark_gen2(context->capability, copy);
      }
      return copy;
    }
  }
  *where = generation;
  return aihc_copy(context, value, generation, owner);
}

/* Record the copy of a live gen1 object that stays in gen1, when the
   collection asks for it. */
static inline void aihc_record_old(AihcGcContext *context, AihcValue *copy,
                                   unsigned where) {
  if (__builtin_expect(context->record_old, 0) && where == 1) {
    aihc_value_worklist_push(&context->work->old_objects, copy);
  }
}

/* Whether a local collection leaves a young pinned block alone: the block
   belongs to the local heap of another capability. */
static int aihc_pinned_foreign(const AihcGcContext *context,
                               const AihcPinnedBlock *block) {
  return context->local != NULL && aihc_pinned_generation(block) < 2 &&
         aihc_pinned_owner(block) != context->local->index;
}

static void aihc_mark_pinned(AihcGcContext *context, AihcValue *object,
                             unsigned target) {
  AihcPinnedBlock *block = aihc_pinned_block_of(object);
  unsigned generation = aihc_pinned_generation(block);
  /* A collection collects gen2 at most, so the first test also keeps the
     generation an index of the three fixed charges. It is explicit for the
     static analyzer, which does not know the bound of collected. */
  if (generation > 2 || generation > context->collected ||
      (block->bytes & AIHC_PINNED_MARK) != 0 ||
      aihc_pinned_foreign(context, block)) {
    return;
  }
  /* A fixed block ages as a copied object of its generation does. A local
     collection with several capabilities thus keeps a gen1 block in gen1.
     In gen2, the block could name local objects, and a collection without
     a stop does not scan a gen2 object of the remembered set. */
  unsigned promoted =
      generation == 0 ? context->young_target : context->gen1_target;
  if (promoted < target) {
    promoted = target;
  }
  if (promoted > 2) {
    promoted = 2;
  }
  block->bytes |= AIHC_PINNED_MARK;
  if (promoted == 2 && context->capability->machine->gen2_cycle_active) {
    /* The block enters gen2 black: the cycle keeps it. */
    block->bytes |= AIHC_PINNED_CYCLE_MARK;
  }
  /* The charge of the fixed block moves with it to its new generation. */
  aihc_fixed_move(context->capability->machine, generation, promoted,
                  aihc_pinned_bytes(block));
  aihc_pinned_set_generation(block, promoted);
  aihc_value_worklist_push(&context->work->pinned, object);
}

/* The capability whose nursery holds an address, or NULL. The nursery of
   the collection is tested first. Outside it, a collection of the one
   nursery of the machine has no other nursery to test. */
static inline AihcCapability *
aihc_gc_nursery_owner(const AihcGcContext *context, const void *value) {
  if ((uintptr_t)value - context->young_start < context->young_bytes) {
    return context->young_owner;
  }
  if (context->young_bytes != 0 && context->local == NULL) {
    return NULL;
  }
  return aihc_nursery_owner(context->capability->machine, value);
}

/* The where of an evacuated frame. A frame counts as static for its
   referrer, unless the referrer is a thread record or a waiter, which reads
   the age of the chunk. */
#define AIHC_EVACUATED_FRAME (AIHC_GENERATION_STATIC + 1)

/* The slot that names a moved object. The result keeps the tag of the slot.
   In a program with an enumeration, a thunk that updates itself becomes a
   value in place, and the pointers to it have no tag. The collection gives
   them the tag of the value, so that compiled code uses them without a load.
   Such a value has a tag word. No other program needs this, thus the
   collector does not read the object there. The thunk field of an update
   frame stays without a tag. */
static inline AihcSlot aihc_moved_slot(const AihcGcContext *context,
                                       const AihcValue *object, unsigned tag) {
#if defined(AIHC_POINTER_TAGS)
  if (tag == 0 && aihc_program_infos[0] != NULL && !context->keep_thunk) {
    AihcSlot header = object->header;
    if (aihc_header_is_tag_word(header)) {
      switch (aihc_header_kind(header)) {
      case AIHC_OBJECT_THUNK:
        break;
      case AIHC_OBJECT_NODE:
        tag = (unsigned)(header >> AIHC_HEADER_NUMBER_SHIFT) &
              (unsigned)AIHC_POINTER_TAG_MASK;
        break;
      default:
        tag = aihc_info_tag(aihc_header_info_table(header));
        break;
      }
    }
  }
#else
  (void)context;
#endif
  return aihc_tag_pointer(object, tag);
}

/* Copy or mark one object and return where it lives now. target is the
   lowest generation a copied object may land in, or zero when the referrer
   makes no demand. Heap indirections in a from-space are followed and not
   copied, so no indirection chain grows across collections. where receives
   the generation that holds the object after this collection: a frame, a
   static object, and a null pointer are older than every generation. The
   evacuation knows it from the region it looked up or from the copy, so
   the scan of the referrer does not look it up again. This is the general
   path. aihc_evacuate_at below does the most frequent cases inline.

   The slot can carry a pointer tag, which the result keeps. When the
   evacuation follows an indirection or an evaluated thunk to its value,
   the result takes the tag of the field it read. */
static __attribute__((noinline)) AihcSlot aihc_evacuate_slow(
    AihcGcContext *context, AihcSlot slot, unsigned target, unsigned *where) {
  AihcCapability *capability = context->capability;
  unsigned tag = aihc_tag_of(slot);
  AihcValue *value = aihc_untag(slot);
  for (;;) {
    if (value == NULL) {
      *where = AIHC_GENERATION_STATIC;
      return slot;
    }
    unsigned source;
    AihcCapability *owner = aihc_gc_nursery_owner(context, value);
    if (owner != NULL) {
      if (context->local != NULL && owner != context->local) {
        /* The nursery of another capability, which a local collection
           leaves alone. */
        *where = 0;
        return slot;
      }
      source = 0;
    } else {
      switch (aihc_region_kind(value)) {
      case AIHC_REGION_FROM1:
        source = 1;
        break;
      case AIHC_REGION_GEN1:
        *where = 1;
        return slot;
      case AIHC_REGION_GEN2:
        *where = 2;
        if (context->collected < 2) {
          return slot;
        }
        /* A full collection follows a gen2 indirection as the copy follows
           one in a from-space: the indirection stays unmarked, and its
           slot is free after the collection. */
        if (!context->keep_thunk && aihc_follows_to_field_zero(value)) {
          slot = value->fields[0];
          tag = aihc_tag_of(slot);
          value = aihc_untag(slot);
          continue;
        }
        aihc_mark_gen2(capability, value);
        return slot;
      case AIHC_REGION_COMPACT:
        *where = 2;
        if (context->collected == 2) {
          AihcPinnedBlock *block =
              aihc_pinned_block_of(aihc_compact_owner(value));
          block->bytes |= AIHC_PINNED_MARK | AIHC_PINNED_CYCLE_MARK;
        }
        return slot;
      case AIHC_REGION_LARGE:
      case AIHC_REGION_PINNED:
        aihc_mark_pinned(context, value, target);
        *where = aihc_pinned_generation(aihc_pinned_block_of(value));
        return slot;
      case AIHC_REGION_STACK:
        *where = AIHC_EVACUATED_FRAME;
        /* A frame of a young chunk is scanned from the worklist. A frame of
           an older chunk points only at objects of that generation or
           above, which this collection does not move. A dead object in the
           remembered set can name a frame that is popped, and new frames
           can be at its address, so only a live frame is scanned. */
        /* A collection without a stop does not scan a frame of another
           capability, which runs that stack. Such a frame names no object
           of this local heap. */
        if (aihc_chunk_generation(aihc_stack_chunk_of(value)) <=
                context->collected &&
            (!context->concurrent ||
             aihc_stack_chunk_of(value)->capability == context->local) &&
            aihc_frame_is_live(capability, value)) {
          aihc_reach_frame(context, value);
        }
        return slot;
      case AIHC_REGION_OUTSIDE:
        if (aihc_outside_is_pinned(value)) {
          aihc_mark_pinned(context, value, target);
          *where = aihc_pinned_generation(aihc_pinned_block_of(value));
        } else {
          *where = AIHC_GENERATION_STATIC;
          if (context->collected == 2) {
            aihc_mark_static(context->work, value);
          }
        }
        return slot;
      default:
        aihc_fail("collector reached an invalid address");
      }
    }
    AihcSlot header = value->header;
    if (aihc_header_is_forward(header)) {
      /* An earlier reference copied the object into gen1 or gen2. */
      *where = aihc_header_forward_generation(header);
      return aihc_moved_slot(context, aihc_header_forward(header), tag);
    }
    if (!context->keep_thunk && aihc_follows_to_field_zero(value)) {
      slot = value->fields[0];
      tag = aihc_tag_of(slot);
      value = aihc_untag(slot);
      continue;
    }
    unsigned generation =
        source == 0 ? context->young_target : context->gen1_target;
    if (generation < target) {
      generation = target;
    }
    if (generation > 2) {
      generation = 2;
    }
    /* A survivor of gen1 goes to gen2, which has no owner, or back to the
       gen1 of the collecting capability in a local collection. */
    uint64_t copied_before = context->copied_bytes;
    AihcValue *copy = aihc_copy_young(
        context, value, generation, owner != NULL ? owner : capability, where);
    if (source == 1) {
      context->gen1_copied_bytes += context->copied_bytes - copied_before;
      aihc_record_old(context, copy, *where);
    }
    return aihc_moved_slot(context, copy, tag);
  }
}

/* The evacuation of the most frequent referents, inline in the scan: a
   nursery object that is forwarded or that is copied. A forwarded object
   gives its generation in its header. A thunk that a thread claimed, an
   indirection, and every object outside the nurseries take the general
   path, but an evaluated thunk or an indirection in a nursery gives its
   value here, and the evacuation continues with the value. The result
   keeps the pointer tag of the slot, or of the field that the evacuation
   followed. The null test and the nursery test read the slot with its
   tag, so they do not wait for the mask: an object has a header word, so
   a tagged pointer into a nursery window stays inside the window, and a
   tagged pointer outside stays outside. */
static inline __attribute__((always_inline)) AihcSlot aihc_evacuate_plain(
    AihcGcContext *context, AihcSlot slot, unsigned target, unsigned *where) {
  while (slot != 0) {
    AihcValue *value = aihc_untag(slot);
    unsigned tag = aihc_tag_of(slot);
    AihcCapability *owner =
        (uintptr_t)slot - context->young_start < context->young_bytes
            ? context->young_owner
        : context->young_bytes == 0
            ? aihc_nursery_owner(context->capability->machine, value)
            : NULL;
    if (owner != NULL && (context->local == NULL || owner == context->local)) {
      AihcSlot header = value->header;
      if (aihc_header_is_forward(header)) {
        *where = aihc_header_forward_generation(header);
        return aihc_moved_slot(context, aihc_header_forward(header), tag);
      }
      if ((header & AIHC_HEADER_TAG_MASK) == 0 &&
          !aihc_header_is_indirection(header)) {
        unsigned generation =
            context->young_target < target ? target : context->young_target;
        if (generation > 2) {
          generation = 2;
        }
        return aihc_moved_slot(
            context, aihc_copy_young(context, value, generation, owner, where),
            tag);
      }
      if (!context->keep_thunk && aihc_follows_to_field_zero(value)) {
        /* An evaluated thunk or an indirection in the nursery: the slot
           takes the value. Each cell of a lazy list names its tail through
           an evaluated thunk, so this case is as frequent as the copy. */
        slot = value->fields[0];
        continue;
      }
    } else if (owner == NULL && context->collected < 2) {
      /* A collection of the young generations leaves an old object where
         it is. Most references outside the nursery name gen2 or a static
         object, so they need no call. */
      AihcRegionKind kind = aihc_region_kind(value);
      if (kind == AIHC_REGION_GEN2 || kind == AIHC_REGION_GEN1) {
        *where = kind == AIHC_REGION_GEN2 ? 2 : 1;
        return slot;
      }
      if (kind == AIHC_REGION_OUTSIDE && !aihc_outside_is_pinned(value)) {
        *where = AIHC_GENERATION_STATIC;
        return slot;
      }
      if (kind == AIHC_REGION_FROM1) {
        /* A survivor of gen1 ages into gen2, or into the gen1 of the
           capability of a local collection. */
        AihcSlot header = value->header;
        if (aihc_header_is_forward(header)) {
          *where = aihc_header_forward_generation(header);
          return aihc_moved_slot(context, aihc_header_forward(header), tag);
        }
        if ((header & AIHC_HEADER_TAG_MASK) == 0 &&
            !aihc_header_is_indirection(header)) {
          unsigned generation =
              context->gen1_target < target ? target : context->gen1_target;
          if (generation > 2) {
            generation = 2;
          }
          uint64_t copied_before = context->copied_bytes;
          AihcValue *copy = aihc_copy_young(context, value, generation,
                                            context->capability, where);
          context->gen1_copied_bytes += context->copied_bytes - copied_before;
          aihc_record_old(context, copy, *where);
          return aihc_moved_slot(context, copy, tag);
        }
      }
    }
    break;
  }
  return aihc_evacuate_slow(context, slot, target, where);
}

/* The evacuation of one slot. The collection of a snapshot also shades
   the result. A copy in gen2 has a mark, so the shade ignores it, and the
   scan of the copy shades its referents. */
static inline __attribute__((always_inline)) AihcSlot aihc_evacuate_at(
    AihcGcContext *context, AihcSlot slot, unsigned target, unsigned *where) {
  AihcSlot result = aihc_evacuate_plain(context, slot, target, where);
  if (__builtin_expect(context->snapshot, 0) && *where >= 2 && result != 0 &&
      !(aihc_marker_split && !aihc_object_is_shared(aihc_untag(result)))) {
    /* The local mark of the owner starts again at the roots, so it finds
       each private object that the capability can still use. */
    aihc_shade_old(context->capability, (AihcValue *)(uintptr_t)result);
  }
  return result;
}

static AihcSlot aihc_evacuate_root(AihcSlot root, void *opaque_context) {
  unsigned where;
  return aihc_evacuate_at(opaque_context, root, 0, &where);
}

/* Update the wait objects of the threads of a capability in a local
   collection of a machine with several capabilities. A thread record is global,
   but its wait can name an object of the local heap: aihc_mvar_new makes a
   young MVar, and a wait on it does not promote it. The write barrier of the
   wait puts the record into the remembered set. But a collection without a stop
   drops each global entry of the set (see aihc_scan_remembered_of). Thus the
   collection moved the object and left the record with a stale pointer. A
   collection with a stop scans the record, and the scan alone would move the
   object into gen2 without its weak objects.
   The gen2 marker and a cancel of the wait then read a freed address. The
   record goes back into the set while its wait names a young object, so
   that the next collection with a stop updates the wait too. The caller
   holds the heap lock, which guards the wait fields. */
static void aihc_update_local_waits(AihcGcContext *context,
                                    const AihcCapability *owner) {
  for (AihcStack *stack = owner->machine->stacks; stack != NULL;
       stack = stack->next) {
    AihcThread *thread = stack->thread;
    if (thread->capability != owner->index || thread->blocked_on == NULL) {
      continue;
    }
    unsigned where = 2;
    thread->blocked_on = (AihcValue *)(uintptr_t)aihc_evacuate_at(
        context, (AihcSlot)(uintptr_t)thread->blocked_on, 0, &where);
    if (where < 2) {
      aihc_gc_keep(context, (AihcValue *)thread);
    }
  }
}

static inline __attribute__((always_inline)) AihcSlot
aihc_scan_slot(AihcSlot slot, void *opaque_context) {
  AihcScanContext *scan = opaque_context;
  if (scan->from_frame &&
      (slot ^ (uintptr_t)scan->frame) < AIHC_STACK_CHUNK_BYTES &&
      slot < (uintptr_t)scan->frame) {
    /* A frame below the scanned frame in the same chunk: its parent, or a
       frame under the parent. The scan of the chunk continues with the
       highest of them, and the others are below it on the chain, so the
       slot needs no evacuation, no liveness test, and no region lookup. A
       frame does not move, and its link ages no chunk. A frame in a lower
       chunk is evacuated below and reached through the worklist, as every
       frame is. */
    AihcValue *frame = (AihcValue *)(uintptr_t)slot;
    if (scan->parent == NULL || frame > scan->parent) {
      scan->parent = frame;
    }
    return slot;
  }
  unsigned generation;
  AihcSlot moved = aihc_evacuate_at(scan->gc, slot, scan->target, &generation);
  /* Only a frame gives AIHC_EVACUATED_FRAME, so a static referent needs
     no region lookup here. */
  if (generation == AIHC_EVACUATED_FRAME) {
    generation = AIHC_GENERATION_STATIC;
    if (!scan->from_frame) {
      /* A waiter or an IO request names a frame. The chunk of the frame is
         reached only through the record, so the record stays in the
         remembered set until the chunk is older than every collection that
         could scan it again: a chunk this collection scans is young, and
         another chunk has its own age. Without this rule, a record in gen2
         drops out of the set after one scan, and a later gen1 collection
         never reaches the frames of its thread. */
      unsigned age =
          aihc_chunk_generation(aihc_stack_chunk_of(aihc_untag(moved)));
      generation = age <= scan->gc->collected ? 0 : age;
    }
  }
  if (generation < scan->youngest) {
    scan->youngest = generation;
  }
  return moved;
}

/* Record a scanned frame on its chunk. The first frame of a collection
   starts the youngest-referent record of the chunk, and every frame lowers
   it. The chunk takes the result when the collection ends. */
static void aihc_chunk_note_frame(AihcGcContext *context, AihcStackChunk *chunk,
                                  unsigned youngest) {
  uint64_t stamp = context->number;
  if ((chunk->state >> AIHC_CHUNK_STAMP_SHIFT) != stamp) {
    chunk->state =
        (stamp << AIHC_CHUNK_STAMP_SHIFT) |
        ((uint64_t)AIHC_GENERATION_STATIC << AIHC_CHUNK_YOUNGEST_SHIFT) |
        aihc_chunk_generation(chunk);
    if (context->touched_count == context->touched_capacity) {
      context->touched =
          aihc_worklist_grow(context->touched, &context->touched_capacity,
                             sizeof(*context->touched));
    }
    context->touched[context->touched_count++] = chunk;
  }
  unsigned recorded = (unsigned)((chunk->state & AIHC_CHUNK_YOUNGEST_MASK) >>
                                 AIHC_CHUNK_YOUNGEST_SHIFT);
  if (youngest < recorded) {
    chunk->state = (chunk->state & ~AIHC_CHUNK_YOUNGEST_MASK) |
                   ((uint64_t)youngest << AIHC_CHUNK_YOUNGEST_SHIFT);
  }
}

/* The highest frame of a chunk that this collection has scanned, or NULL
   when it has scanned no frame of the chunk. Every live frame of the chunk
   at or below that frame is scanned. */
static uint8_t *aihc_chunk_scanned_from(const AihcGcContext *context,
                                        const AihcStackChunk *chunk) {
  if ((chunk->state >> AIHC_CHUNK_STAMP_SHIFT) != context->number) {
    return NULL;
  }
  uint64_t offset =
      (chunk->state & AIHC_CHUNK_SCANNED_MASK) >> AIHC_CHUNK_SCANNED_SHIFT;
  return offset == 0 ? NULL : (uint8_t *)chunk + offset;
}

static void aihc_chunk_set_scanned_from(AihcGcContext *context,
                                        AihcStackChunk *chunk,
                                        const AihcValue *frame) {
  /* The note stamps the chunk for this collection when no frame of it was
     noted yet, and a youngest of static lowers nothing. */
  aihc_chunk_note_frame(context, chunk, AIHC_GENERATION_STATIC);
  uint64_t offset = (uintptr_t)frame & (AIHC_STACK_CHUNK_BYTES - 1);
  chunk->state = (chunk->state & ~AIHC_CHUNK_SCANNED_MASK) |
                 (offset << AIHC_CHUNK_SCANNED_SHIFT);
}

/* Queue a live frame of a young chunk for a scan, unless a scan of this
   collection covers it. The test is one compare with the record of its
   chunk. The scan runs from the worklist, so a walk down a deep stack is a
   loop and not a recursion. A frame queued twice before its scan costs the
   second time one compare. */
static void aihc_reach_frame(AihcGcContext *context, AihcValue *frame) {
  uint8_t *scanned =
      aihc_chunk_scanned_from(context, aihc_stack_chunk_of(frame));
  if (scanned != NULL && (uint8_t *)frame <= scanned) {
    return;
  }
  aihc_value_worklist_push(&context->work->statics, frame);
}

static int aihc_compare_chunk_depths(const void *left, const void *right) {
  uint32_t left_depth = (*(AihcStackChunk *const *)left)->depth;
  uint32_t right_depth = (*(AihcStackChunk *const *)right)->depth;
  return (left_depth > right_depth) - (left_depth < right_depth);
}

/* Give each chunk with a scanned frame its new generation: one above the
   collected generation, or the youngest generation its frames refer to when
   that is lower. The chunk of the running stack pointer stays young, because
   compiled code pushes into it without a runtime call. */
static void aihc_age_chunks(AihcGcContext *context) {
  AihcCapability *capability = context->capability;
  for (size_t index = 0; index < context->touched_count; ++index) {
    AihcStackChunk *chunk = context->touched[index];
    unsigned youngest = (unsigned)((chunk->state & AIHC_CHUNK_YOUNGEST_MASK) >>
                                   AIHC_CHUNK_YOUNGEST_SHIFT);
    unsigned generation = context->collected + 1;
    if (youngest < generation) {
      generation = youngest;
    }
    if (generation > 2) {
      generation = 2;
    }
    if (aihc_chunk_is_running(capability->machine, chunk)) {
      generation = 0;
    }
    aihc_chunk_set_generation(chunk, generation);
  }
  /* The walk of a collection stops at the first chunk older than the
     collected generations, so no chunk may be younger than a chunk above
     it. A chunk whose frames refer to a young object takes a low age, and
     the chunks above it take that age as well: the walk then reaches it
     again. Without this rule a gen1 collection stopped at an older chunk
     above a chunk with a gen1 referent, and the referent moved away from
     under the frame. */
  /* The lowest chunks go first. A walk up from a chunk stops at the next
     chunk of this collection, which gives the lower age to the chunks above
     it in its own walk. Thus each chunk is walked once. A walk from each
     chunk to the top of its stack walked a deep stack once for each of its
     chunks, which took seconds in one pause. */
  if (context->touched_count > 1) {
    qsort(context->touched, context->touched_count, sizeof(*context->touched),
          aihc_compare_chunk_depths);
  }
  uint64_t stamp = context->number;
  for (size_t index = 0; index < context->touched_count; ++index) {
    AihcStackChunk *chunk = context->touched[index];
    unsigned generation = aihc_chunk_generation(chunk);
    for (AihcStackChunk *above = chunk->above; above != NULL;
         above = above->above) {
      if (aihc_chunk_generation(above) > generation) {
        aihc_chunk_set_generation(above, generation);
      }
      if ((above->state >> AIHC_CHUNK_STAMP_SHIFT) == stamp) {
        break;
      }
    }
  }
  free(context->touched);
}

/* Visit the pointer fields of a stack frame. */
static void aihc_visit_frame_fields(AihcValue *frame, AihcRootVisitor visitor,
                                    void *context) {
  const AihcInfo *info = aihc_frame_info_table(frame);
  for (uint64_t index = 0; index < info->field_count; ++index) {
    if (info->field_is_pointer != NULL && info->field_is_pointer[index]) {
      aihc_visit_slot(&frame->fields[index], visitor, context);
    }
  }
}

/* Visit the pointer fields of a heap object that is not a runtime record. */
static void aihc_visit_plain_fields(AihcValue *object, AihcRootVisitor visitor,
                                    void *context) {
  const AihcInfo *info = aihc_value_info_table(object);
  AihcObjectKind kind = info->object_kind;
  if (kind == AIHC_OBJECT_INDIRECTION) {
    aihc_visit_slot(&object->fields[0], visitor, context);
  } else if (kind == AIHC_OBJECT_ARRAY) {
    uint64_t length = aihc_array_length(object);
    AihcSlot *elements = aihc_array_elements(object);
    for (uint64_t index = 0; index < length; ++index) {
      aihc_visit_slot(&elements[index], visitor, context);
    }
  } else if (kind == AIHC_OBJECT_PARTIAL_CONSTRUCTOR) {
    /* Field zero holds the applied count, and the slots filled so far are
       a prefix of the saturated constructor's, so the shared bitmap
       answers for them. */
    uint64_t applied = aihc_partial_applied(object);
    AihcSlot *fields = aihc_partial_fields(object);
    for (uint64_t index = 0; index < applied; ++index) {
      if (info->field_is_pointer != NULL && info->field_is_pointer[index]) {
        aihc_visit_slot(&fields[index], visitor, context);
      }
    }
  } else if (kind == AIHC_OBJECT_NODE || kind == AIHC_OBJECT_CLOSURE ||
             kind == AIHC_OBJECT_THUNK || kind == AIHC_OBJECT_BLACKHOLE) {
    uint64_t first = 0;
    if (aihc_value_kind(object) == AIHC_OBJECT_BLACKHOLE) {
      first = 1;
      int evaluated = aihc_thunk_is_evaluated(object);
      aihc_visit_slot(&object->fields[0], visitor, context);
      if (evaluated) {
        return;
      }
    }
    for (uint64_t index = first; index < info->field_count; ++index) {
      if (info->field_is_pointer != NULL && info->field_is_pointer[index]) {
        aihc_visit_slot(&object->fields[index], visitor, context);
      }
    }
  } else {
    aihc_fail("collector encountered an invalid object kind");
  }
}

/* The floor of the generations of the referents of a heap object of
   generation g. The copy applies promotion by reference, thus the floor is
   g. A mutable object is the exception, as in GHC: its referents age as other
   survivors do, and the object stays in the remembered set while a referent
   is younger. Without this exception, a store into an old mutable variable
   puts each new value into the old generation at the next collection. A
   network of reactive-banana is in old variables, thus each new node goes
   to gen2, and only a gen2 cycle frees it. With several capabilities, gen2
   is global and names no object of a local heap, thus the floor stays 2. */
static unsigned aihc_mutable_floor(const AihcGcContext *context,
                                   AihcObjectKind kind, unsigned generation) {
  if ((kind == AIHC_OBJECT_ARRAY || kind == AIHC_OBJECT_MVAR) &&
      (generation < 2 || context->capability->machine->capability_count == 1)) {
    return 0;
  }
  return generation;
}

/* Scan a large boxed array card by card. With dirty_only, only the cards
   that stores touched are scanned: the array is in the remembered set, and
   its clean cards point at objects of its generation or above. A card stays
   dirty when a referent of it still ends younger than the array, and the
   array then goes back to the remembered set. generation is where the
   array lives, which is one at least: a young array is scanned after its
   promotion.

   The scan goes group by group. With dirty_only, it reads only the cards
   of the dirty groups. A large array is in the remembered set at most
   collections of a program that stores into it, and a read of all its
   cards made the cost of each such collection grow with the length of the
   array. A group stays dirty when one of its cards stays dirty. */
static void aihc_scan_large_array(AihcGcContext *context, AihcValue *array,
                                  unsigned generation, int dirty_only) {
  AihcScanContext scan = {
      .gc = context,
      .target = aihc_mutable_floor(context, AIHC_OBJECT_ARRAY, generation)};
  uint8_t *cards = aihc_array_cards(array);
  uint8_t *groups = aihc_array_card_groups(array);
  uint64_t length = aihc_array_length(array);
  AihcSlot *elements = aihc_array_elements(array);
  uint64_t card_count = aihc_array_card_count(array);
  uint64_t group_count = aihc_card_group_count(card_count);
  int kept = 0;
  for (uint64_t group = 0; group < group_count; ++group) {
    if (dirty_only) {
      group = aihc_next_nonzero_byte(groups, group, group_count);
      if (group == group_count) {
        break;
      }
    }
    uint64_t group_end = (group + 1) << AIHC_CARD_GROUP_SHIFT;
    if (group_end > card_count) {
      group_end = card_count;
    }
    uint8_t group_kept = 0;
    for (uint64_t card = group << AIHC_CARD_GROUP_SHIFT; card < group_end;
         ++card) {
      if (dirty_only) {
        card = aihc_next_nonzero_byte(cards, card, group_end);
        if (card == group_end) {
          break;
        }
      }
      uint64_t end = (card + 1) << AIHC_CARD_SHIFT;
      if (end > length) {
        end = length;
      }
      scan.youngest = AIHC_GENERATION_STATIC;
      for (uint64_t index = card << AIHC_CARD_SHIFT; index < end; ++index) {
        aihc_visit_slot(&elements[index], aihc_scan_slot, &scan);
      }
      cards[card] = scan.youngest < generation;
      group_kept |= cards[card];
    }
    groups[group] = group_kept;
    kept |= group_kept;
  }
  if (kept) {
    aihc_gc_keep(context, array);
  }
}

/* Keep the static objects that the code of a scanned object reaches. A full
   collection walks the table. The collection of a snapshot shades it: the
   start of the cycle did not scan the object, and the marker does not scan
   an object of a local heap or a copy that is black. Without the shade, the
   cycle frees the value of a CAF that only the code of a young object
   names. */
static void aihc_scan_srt(AihcGcContext *context, const AihcSrt *srt) {
  if (context->collected == 2) {
    aihc_walk_srt(srt);
  } else if (context->snapshot) {
    aihc_shade_srt(context->capability, srt);
  }
}

/* Scan one object wherever it lives. generation is where the object lives
   now, or AIHC_GENERATION_STATIC for a frame or a static object. A referent
   lands in that generation at least, except for a mutable object. See
   aihc_mutable_floor. When a referent still ends younger,
   because an earlier reference copied it there, the object goes back to the
   remembered set. In a full collection the info table of the object also
   names the static objects its code reaches. For a frame, parent receives
   the highest frame below it in its chunk among its fields, or NULL. */
static void aihc_scan_one(AihcGcContext *context, AihcValue *object,
                          unsigned generation, int is_frame,
                          AihcValue **parent) {
  /* The referents of a static object go to gen2. A frame makes no demand:
     its referents age as other survivors do, the chunk takes the youngest
     generation that its frames name, and later collections scan it again.
     GHC does the same for a stack, which is a mutable object.

     A frame that put its referents into gen2 put a thunk under evaluation
     there. The update of the old thunk then entered the remembered set, and
     its value went to gen2 at the next collection, with the evaluated cells
     after it. A lazy list whose producer is old thus put each new cell into
     gen2, until a gen2 cycle found the producer dead. The breadth-first
     queue of fgl, a nest of appends, made 94% of the copies of a
     collection this way. When gen2 is global and the collection keeps its
     survivors local, an escape of each new cell had the same cause. */
  unsigned static_target = is_frame ? 0 : 2;
  const AihcInfo *info =
      is_frame ? aihc_frame_info_table(object) : aihc_value_info_table(object);
  AihcObjectKind kind = is_frame ? info->object_kind : aihc_value_kind(object);
  AihcScanContext scan = {
      .gc = context,
      .target = generation == AIHC_GENERATION_STATIC
                    ? static_target
                    : aihc_mutable_floor(context, kind, generation),
      .youngest = AIHC_GENERATION_STATIC,
      .from_frame = is_frame,
      .frame = is_frame ? object : NULL,
      .parent = NULL,
  };
  /* The kinds that compiled code allocates are the most frequent. Their
     pointer fields are scanned here, with no indirect call for each field.
     The other kinds go through the general visitors. */
  int update_frame = is_frame && info->frame_kind == AIHC_FRAME_UPDATE;
  int evaluated =
      kind == AIHC_OBJECT_BLACKHOLE && aihc_thunk_is_evaluated(object);
  if (kind == AIHC_OBJECT_BLACKHOLE) {
    /* Field zero of a claimed thunk is the owner or the value. The code and
       the free variables of an evaluated thunk are dead. */
    aihc_visit_slot(&object->fields[0], aihc_scan_slot, &scan);
  }
  if (evaluated) {
    /* The collector keeps an evaluated thunk here: it is old, static, or
       named by an update frame. It becomes an indirection, which compiled
       code follows with one compare. A claim acts only on a thunk in the
       state Thunk, and field zero keeps the value, so the header store
       races with no step of the protocol. The rest of the thunk becomes
       slop, which reads as zero words, as after aihc_update. */
    uint64_t words = aihc_gc_words(object) - AIHC_ERA_WORDS;
    object->header = (AihcSlot)(uintptr_t)&aihc_indirection_info;
    for (uint64_t index = 1; index + 1 < words; ++index) {
      object->fields[index] = 0;
    }
    aihc_era_indirection(object, words);
  }
  if (evaluated) {
    /* Nothing else to scan. */
  } else if (kind == AIHC_OBJECT_BLACKHOLE &&
             !(context->concurrent && aihc_marks_object(object))) {
    /* A claimed thunk. Its code runs until the update, which deletes the
       code, so the static objects of the code stay. Its entry loaded the
       free variables before the claim, so they are dead. A collection
       without a stop keeps the free variables of a thunk of gen2: it runs
       beside the other capabilities, and one of them can have entered the
       global thunk before the claim and not yet loaded them. */
    aihc_scan_srt(context, aihc_object_srt(info, object));
    aihc_drop_free_variables(context->capability, context->collected, object);
  } else if (kind == AIHC_OBJECT_NODE || kind == AIHC_OBJECT_CLOSURE ||
             kind == AIHC_OBJECT_THUNK || kind == AIHC_OBJECT_BLACKHOLE) {
    aihc_scan_srt(context, aihc_object_srt(info, object));
    const uint8_t *pointers = info->field_is_pointer;
    if (pointers != NULL) {
      /* Field zero of a claimed thunk was visited above. */
      for (uint64_t index = kind == AIHC_OBJECT_BLACKHOLE;
           index < info->field_count; ++index) {
        if (pointers[index]) {
          context->keep_thunk = update_frame && index == 1;
          aihc_visit_slot(&object->fields[index], aihc_scan_slot, &scan);
        }
      }
      context->keep_thunk = 0;
    }
  } else if (!aihc_visit_runtime_object(object, aihc_scan_slot, &scan)) {
    aihc_scan_srt(context, aihc_object_srt(info, object));
    if (info->object_kind == AIHC_OBJECT_ARRAY && aihc_has_cards(object)) {
      aihc_scan_large_array(context, object, generation, 0);
      return;
    }
    aihc_visit_plain_fields(object, aihc_scan_slot, &scan);
  }
  /* A static object is traced at every full collection, so it needs an
     entry only for a referent in gen1, which a full collection does not
     reach through it: the entry keeps the referent alive and updated until
     then. A frame needs no entry: its chunk takes the youngest generation
     its frames refer to, and a collection of that generation scans it. */
  if (update_frame && (object->header & AIHC_FRAME_PROCESSED) == 0) {
    /* A collection is a pause of every thread whose frames it scans. Each
       frame without the mark is in a young chunk, so the collection reaches
       it. A collection without a stop traces without the object lock, so it
       claims at its end. */
    AihcValue *thunk = aihc_untag(object->fields[1]);
    AihcThread *thread = aihc_stack_chunk_of(object)->stack->thread;
    if (context->concurrent) {
      if (context->claim_count + 2 > context->claim_capacity) {
        context->claims =
            aihc_worklist_grow(context->claims, &context->claim_capacity,
                               sizeof(*context->claims));
      }
      context->claims[context->claim_count++] = thunk;
      context->claims[context->claim_count++] = (AihcValue *)thread;
    } else {
      aihc_shade_claimed_field(context->capability, context->collected, thunk);
      aihc_thunk_claim(thunk, thread);
      if (aihc_value_kind(thunk) == AIHC_OBJECT_BLACKHOLE &&
          !aihc_thunk_is_evaluated(thunk)) {
        /* This collection does not scan an old thunk, so the scan does not
           delete its free variables. */
        aihc_drop_free_variables(context->capability, context->collected,
                                 thunk);
      }
    }
    object->header |= AIHC_FRAME_PROCESSED;
  }
  unsigned demand = generation == AIHC_GENERATION_STATIC ? 2 : generation;
  if (is_frame) {
    aihc_chunk_note_frame(context, aihc_stack_chunk_of(object), scan.youngest);
    *parent = scan.parent;
  } else if (scan.youngest < demand) {
    aihc_gc_keep(context, object);
  }
}

/* Scan a frame and the live frames below it in its chunk, down to the
   frames an earlier scan of this collection covered. The chunk records the
   highest frame it was scanned from, so a frame reached again costs one
   compare and no mark. The parent of a frame is the highest frame below it
   in the same chunk among its fields. A parent in a lower chunk goes
   through the worklist when its field is evacuated, as every frame does.
   The gen2 marker walks frames the same way in aihc_mark_frames_counted. */
static void aihc_scan_frames(AihcGcContext *context, AihcValue *frame) {
  AihcStackChunk *chunk = aihc_stack_chunk_of(frame);
  uint8_t *limit = aihc_chunk_scanned_from(context, chunk);
  if (limit != NULL && (uint8_t *)frame <= limit) {
    return;
  }
  aihc_chunk_set_scanned_from(context, chunk, frame);
  while (frame != NULL && (limit == NULL || (uint8_t *)frame > limit)) {
    AihcValue *parent = NULL;
    aihc_scan_one(context, frame, AIHC_GENERATION_STATIC, 1, &parent);
    frame = parent;
  }
}

static void aihc_scan_object(AihcGcContext *context, AihcValue *object,
                             unsigned generation) {
  /* Only a frame or a static object is scanned as static, so only those
     need the region lookup. */
  if (generation == AIHC_GENERATION_STATIC &&
      aihc_region_kind(object) == AIHC_REGION_STACK) {
    aihc_scan_frames(context, object);
  } else {
    aihc_scan_one(context, object, generation, 0, NULL);
  }
}

/* The scan of a copied object of a heap generation. The kinds that compiled
   code allocates have only pointer and word fields, so a young collection
   scans their pointer fields here, without the cases of aihc_scan_object
   for frames, static objects, claimed thunks, and runtime records. The tag
   word gives the pointer fields in a program with an enumeration, and the
   info table gives them in each other program. aihc_trace has a version for
   each kind of program, because it is faster when it is small. */
static inline __attribute__((always_inline)) void
aihc_scan_heap_object(AihcGcContext *context, AihcValue *object,
                      unsigned generation, int enumerated) {
  AihcSlot header = object->header;
  if ((header & AIHC_HEADER_EVALUATING) != 0 || context->collected == 2 ||
      context->snapshot) {
    aihc_scan_object(context, object, generation);
    return;
  }
  AihcScanContext scan = {
      .gc = context,
      .target = generation,
      .youngest = AIHC_GENERATION_STATIC,
      .from_frame = 0,
  };
  if (enumerated) {
    unsigned shape = aihc_header_shape(header);
    if (shape == 0) {
      aihc_scan_object(context, object, generation);
      return;
    }
    /* The loop goes from one pointer to the next. */
    for (unsigned pointers = aihc_shape_pointers(shape); pointers != 0;
         pointers &= pointers - 1) {
      aihc_visit_slot(&object->fields[__builtin_ctz(pointers)], aihc_scan_slot,
                      &scan);
    }
  } else {
    const AihcInfo *info = aihc_header_info_table(header);
    const uint8_t *pointers = info->field_is_pointer;
    if (info->object_kind > AIHC_OBJECT_THUNK || pointers == NULL) {
      aihc_scan_object(context, object, generation);
      return;
    }
    uint64_t count = info->field_count;
    for (uint64_t index = 0; index < count; ++index) {
      if (pointers[index]) {
        aihc_visit_slot(&object->fields[index], aihc_scan_slot, &scan);
      }
    }
  }
  if (scan.youngest < generation) {
    aihc_gc_keep(context, object);
  }
}

/* Whether a generation has copied objects its cursor has not scanned. */
static int aihc_generation_scan_pending(AihcGeneration *generation) {
  if (generation->scan_block == NULL) {
    if (generation->first == NULL) {
      return 0;
    }
    generation->scan_block = generation->first;
    generation->scan = generation->first->start;
  }
  while (generation->scan == generation->scan_block->next) {
    if (generation->scan_block->link == NULL) {
      return 0;
    }
    generation->scan_block = generation->scan_block->link;
    generation->scan = generation->scan_block->start;
  }
  return 1;
}

static inline __attribute__((always_inline)) void
aihc_generation_scan_one(AihcGcContext *context, AihcCapability *owner,
                         int enumerated) {
  unsigned generation = 1;
  AihcGeneration *target = &owner->gen1;
  AihcValue *object = (AihcValue *)target->scan;
  /* The scan can make an indirection of an evaluated thunk, so the words
     are read first. */
  uint64_t words = aihc_gc_words(object);
  aihc_scan_heap_object(context, object, generation, enumerated);
  target->scan += sizeof(AihcSlot) * words;
}

/* Copying, marking, and table walking all feed one another, so run every
   worklist to quiescence. */
static inline __attribute__((always_inline)) void
aihc_trace_program(AihcGcContext *context, int enumerated) {
  AihcCapability *capability = context->capability;
  AihcGcWork *work = context->work;
  for (;;) {
    /* Only a full collection walks the static reference tables in its copy
       phase. The tables a younger collection finds on the list are mark
       work of the gen2 cycle, and a slice does it. */
    if (context->collected == 2 && aihc_srt_worklist.count != 0) {
      const AihcSrt *srt = aihc_srt_worklist.items[--aihc_srt_worklist.count];
      for (uintptr_t index = 0; index < srt->object_count; ++index) {
        aihc_mark_static(context->work, aihc_untag(srt->entries[index]));
      }
      for (uintptr_t index = 0; index < srt->child_count; ++index) {
        aihc_walk_srt((const AihcSrt *)srt->entries[srt->object_count + index]);
      }
      continue;
    }
    if (work->statics.count != 0) {
      AihcValue *object = work->statics.items[--work->statics.count];
      aihc_scan_object(context, object, AIHC_GENERATION_STATIC);
      continue;
    }
    if (work->pinned.count != 0) {
      AihcValue *object = work->pinned.items[--work->pinned.count];
      aihc_scan_object(context, object,
                       aihc_pinned_generation(aihc_pinned_block_of(object)));
      continue;
    }
    if (work->gen2.count != 0) {
      /* The scan of a gen2 object mostly adds gen2 objects, so the list is
         empty before the other lists are tested again. */
      do {
        AihcValue *object = work->gen2.items[--work->gen2.count];
        aihc_scan_heap_object(context, object, 2, enumerated);
      } while (work->gen2.count != 0);
      continue;
    }
    int scanned = 0;
    for (uint64_t index = 0; index < capability->machine->capability_count;
         ++index) {
      AihcCapability *other = capability->machine->capabilities[index];
      if (context->local != NULL && other != context->local) {
        continue;
      }
      if (aihc_generation_scan_pending(&other->gen1)) {
        do {
          aihc_generation_scan_one(context, other, enumerated);
        } while (aihc_generation_scan_pending(&other->gen1));
        scanned = 1;
        break;
      }
    }
    if (scanned) {
      continue;
    }
    return;
  }
}

/* The trace of a program whose objects have tag words. */
static __attribute__((noinline)) void
aihc_trace_enumerated(AihcGcContext *context) {
  aihc_trace_program(context, 1);
}

/* The trace of a program whose objects have only info tables. */
static __attribute__((noinline)) void
aihc_trace_tables(AihcGcContext *context) {
  aihc_trace_program(context, 0);
}

static void aihc_trace(AihcGcContext *context) {
  if (aihc_program_infos[0] != NULL) {
    aihc_trace_enumerated(context);
  } else {
    aihc_trace_tables(context);
  }
}

/* Scan the remembered set. An entry in a from-space is dropped: the object
   is copied and scanned if it is live. Another entry is scanned with its own
   generation as the floor of its referents. */
static void aihc_scan_remembered_of(AihcGcContext *context,
                                    AihcCapability *capability) {
  /* The set is not compacted here. A duplicate entry costs one more scan
     of an object whose referents are already copied, and the insertion
     compacts the set when it is full. A sort at each collection cost more
     than the duplicates it removed: in aihc-cpp-stackage it removed 184
     of 330,043 entries. */
  AihcValue **entries = capability->remembered;
  uint64_t count = capability->remembered_count;
  capability->remembered = NULL;
  capability->remembered_count = 0;
  capability->remembered_capacity = 0;
  aihc_remembered_recent_clear(capability);
  for (uint64_t index = 0; index < count; ++index) {
    AihcValue *object = aihc_untag_pointer(entries[index]);
    if (aihc_in_any_nursery(capability->machine, object)) {
      continue;
    }
    unsigned generation;
    AihcRegionKind kind = aihc_region_kind(object);
    switch (kind) {
    case AIHC_REGION_FROM1:
      continue;
    case AIHC_REGION_GEN1:
      generation = 1;
      break;
    case AIHC_REGION_GEN2:
      generation = 2;
      break;
    case AIHC_REGION_LARGE:
    case AIHC_REGION_PINNED:
      generation = aihc_pinned_generation(aihc_pinned_block_of(object));
      break;
    case AIHC_REGION_OUTSIDE:
      generation = aihc_outside_is_pinned(object)
                       ? aihc_pinned_generation(aihc_pinned_block_of(object))
                       : AIHC_GENERATION_STATIC;
      break;
    default:
      aihc_fail("remembered set holds an invalid address");
    }
    if (context->concurrent && kind != AIHC_REGION_GEN1 && generation >= 2 &&
        !(aihc_local_old &&
          aihc_value_is_young(context->capability->machine, object))) {
      /* A global object names no object of a local heap: a store into it
         promotes the value. Another capability can store into it now, so a
         collection without a stop does not scan it, and the entry goes. The
         stacks of the waiting threads are kept stacks, and the queue links
         are thread roots. */
      continue;
    }
    if (generation <= context->collected) {
      /* A young pinned block is marked and scanned when something reaches
         it. */
      continue;
    }
    if (generation == AIHC_GENERATION_STATIC && context->collected == 2) {
      /* A full collection traces the static objects through the static
         reference tables alone, so an evaluated CAF that no live code
         reaches gives its value up. */
      continue;
    }
    if (kind == AIHC_REGION_LARGE &&
        aihc_value_kind(object) == AIHC_OBJECT_ARRAY) {
      aihc_scan_large_array(context, object, generation, 1);
      continue;
    }
    aihc_scan_object(context, object, generation);
  }
  free(entries);
}

/* Scan the remembered set of every capability. */
static void aihc_scan_remembered(AihcGcContext *context) {
  AihcMachine *machine = context->capability->machine;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    aihc_scan_remembered_of(context, machine->capabilities[index]);
  }
}

/* Whether a pinned block survives: it is older than the collected
   generations, or marked. A block of gen2 is governed by the mark of the
   gen2 cycle, a younger one by the mark of the running collection. */
static int aihc_pinned_live(const AihcGcContext *context,
                            const AihcPinnedBlock *block) {
  unsigned generation = aihc_pinned_generation(block);
  if (aihc_pinned_foreign(context, block) || generation > context->collected ||
      (context->finishing && generation < 2)) {
    return 1;
  }
  uint64_t mark = generation == 2 && context->collected == 2
                      ? AIHC_PINNED_CYCLE_MARK
                      : AIHC_PINNED_MARK;
  return (block->bytes & mark) != 0;
}

/* Return the relocated address only if tracing retained the object. */
static AihcValue *aihc_live_value(AihcGcContext *context, AihcValue *value) {
  AihcCapability *capability = context->capability;
  for (;;) {
    if (value == NULL) {
      return NULL;
    }
    AihcCapability *owner = aihc_nursery_owner(capability->machine, value);
    if (owner != NULL && context->local != NULL && owner != context->local) {
      return value;
    }
    if (owner == NULL) {
      switch (aihc_region_kind(value)) {
      case AIHC_REGION_FROM1:
        /* A from-space object: forwarded, followed, or dead, as below. */
        break;
      case AIHC_REGION_GEN2:
        if (context->collected < 2 || aihc_gen2_marked(capability, value) ||
            (aihc_marker_split && !aihc_object_is_shared(value))) {
          /* The cycle does not decide about a private object. */
          return value;
        }
        if (!aihc_follows_to_field_zero(value)) {
          return NULL;
        }
        value = aihc_untag(value->fields[0]);
        continue;
      case AIHC_REGION_GEN1:
      case AIHC_REGION_STACK:
        return value;
      case AIHC_REGION_COMPACT:
        return context->collected < 2 ||
                       aihc_pinned_live(context, aihc_pinned_block_of(
                                                     aihc_compact_owner(value)))
                   ? value
                   : NULL;
      case AIHC_REGION_LARGE:
      case AIHC_REGION_PINNED:
        return aihc_pinned_live(context, aihc_pinned_block_of(value)) ? value
                                                                      : NULL;
      case AIHC_REGION_OUTSIDE:
        if (aihc_outside_is_pinned(value)) {
          return aihc_pinned_live(context, aihc_pinned_block_of(value)) ? value
                                                                        : NULL;
        }
        return context->collected < 2 ||
                       aihc_address_set_contains(&aihc_cycle_statics, value)
                   ? value
                   : NULL;
      default:
        aihc_fail("collector asked the liveness of an invalid address");
      }
    }
    AihcSlot header = value->header;
    if (aihc_header_is_forward(header)) {
      return aihc_header_forward(header);
    }
    if (!aihc_follows_to_field_zero(value)) {
      return NULL;
    }
    value = aihc_untag(value->fields[0]);
  }
}

/* Scan the suspended frames of every stack that the collection keeps. A
   thread record is in gen2 and survives without a trace, and a record does
   not name its stack. The frames of a suspended thread
   are reached only through its resumption or its waiter. When that waiter
   dies, for example with the MVar the thread blocked on, the stack stays
   while its frames hold pointers into the space that the collection frees.
   Thus the walk starts again at the top of each kept stack until no more
   threads become live. The running stack is a root. */
static void aihc_trace_kept_stacks(AihcGcContext *context) {
  AihcCapability *capability = context->capability;
  int scanned;
  do {
    scanned = 0;
    /* A collection without a stop walks the stacks it took under the heap
       lock, because other capabilities add stacks to the machine list. */
    size_t index = 0;
    for (AihcStack *stack =
             context->concurrent
                 ? (context->kept_stack_count == 0 ? NULL
                                                   : context->kept_stacks[0])
                 : capability->machine->stacks;
         stack != NULL;
         stack = context->concurrent ? (++index < context->kept_stack_count
                                            ? context->kept_stacks[index]
                                            : NULL)
                                     : stack->next) {
      if (aihc_running_capability(capability->machine, stack) != NULL ||
          stack->top == NULL ||
          aihc_chunk_generation(aihc_stack_chunk_of(stack->top)) >
              context->collected ||
          aihc_live_value(context, (AihcValue *)stack->thread) == NULL) {
        continue;
      }
      uint8_t *covered =
          aihc_chunk_scanned_from(context, aihc_stack_chunk_of(stack->top));
      if (covered != NULL && (uint8_t *)stack->top <= covered) {
        continue;
      }
      aihc_reach_frame(context, stack->top);
      scanned = 1;
    }
    if (scanned) {
      aihc_trace(context);
    }
  } while (scanned);
}

/* Release the stacks of the threads this collection did not retain, and the
   chunks above the one after the running chunk. Frames above the stack
   pointer are dead, and one spare chunk stops a loop at a chunk boundary
   from allocating a chunk on every push. */
static void aihc_sweep_stacks(AihcGcContext *context) {
  AihcCapability *capability = context->capability;
  /* A thread record is in gen2, so a local collection retains every
     thread. Without a stop, it releases the spare chunks of its own
     capability alone. */
  AihcStack *stack = context->concurrent ? NULL : capability->machine->stacks;
  while (stack != NULL) {
    AihcStack *next = stack->next;
    AihcThread *thread =
        (AihcThread *)aihc_live_value(context, (AihcValue *)stack->thread);
    if (thread == NULL) {
      aihc_stack_release(capability, stack);
    } else {
      stack->thread = thread;
    }
    stack = next;
  }
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    AihcCapability *other = capability->machine->capabilities[index];
    if (other->stack_next == NULL ||
        (context->concurrent && other != context->local)) {
      continue;
    }
    AihcStackChunk *spare = aihc_stack_chunk_of(other->stack_next - 1)->above;
    if (spare == NULL) {
      continue;
    }
    AihcStackChunk *chunk = spare->above;
    spare->above = NULL;
    while (chunk != NULL) {
      AihcStackChunk *above = chunk->above;
      aihc_stack_chunk_free(other, chunk);
      chunk = above;
    }
  }
}

/* The target of a chain of heap indirections. An indirection of an older
   generation outlives its thunk until a collection copies that generation,
   so a weak referent follows it here, as the copy follows the indirections
   of the generations it copies. A name made on a thunk thus names the value
   after the next collection, as it did under the semispace collector. */
static AihcValue *aihc_follow_heap_indirections(AihcValue *value) {
  while (value != NULL && aihc_follows_to_field_zero(value) &&
         aihc_region_kind(value) != AIHC_REGION_OUTSIDE) {
    value = aihc_untag(value->fields[0]);
  }
  return value;
}

/* Rebuild the weak lookup list after strong tracing. Do not retain names
   through this list or retain referents through their names. The referent
   of a name is a raw reference without a tag. */
static void aihc_update_stable_names(AihcGcContext *context) {
  AihcStableName *old = context->capability->machine->stable_names;
  AihcStableName **tail = &context->capability->machine->stable_names;
  *tail = NULL;
  while (old != NULL) {
    AihcStableName *next = old->next;
    AihcStableName *live =
        (AihcStableName *)aihc_live_value(context, (AihcValue *)old);
    if (live != NULL) {
      live->value = aihc_follow_heap_indirections(
          aihc_live_value(context, aihc_untag_pointer(old->value)));
      live->next = NULL;
      if (live->value != NULL) {
        *tail = live;
        tail = &live->next;
      }
    }
    old = next;
  }
}

/* Weak pointers.

   A weak object does not keep its key alive. While the key is alive, the
   weak object, its value, and its finalizers stay alive, also when no other
   object names the weak object. When the key dies, the weak object becomes
   dead: the collector clears the key and the value, keeps the finalizers,
   and puts the weak object on the finalizer queue of a capability. A weak
   object without finalizers becomes finalized at once.

   The weak lists hold each weak object that is live. Each capability has a
   list for the nursery and a list for gen1, and the machine has a list for
   gen2. A collection reads the lists of the heaps that it copies. It copies
   each weak object whose key it found live, with the value and the finalizers,
   and traces again, until it finds no more live keys. The keys of the other
   weak objects are dead. A key in gen2 and a static key are live for this step,
   because only the gen2 cycle knows if they are dead. A full collection is
   different: it reads the old list too, and its marks decide each gen2 key. A
   weak object goes to the old list when it, its key, and its fields are in gen2
   or static.

   The gen2 cycle reads the old list when its mark work is done. See
   aihc_weak_cycle_step. See also
   docs/aihc-manual/src/developers/weak-pointers.md. */

/* The generation of an object that the collector does not move now: zero
   for the nursery, one for gen1, two for gen2, and AIHC_GENERATION_STATIC
   for a static object or a frame. A pinned block has its own generation. */
static unsigned aihc_weak_generation(const AihcMachine *machine,
                                     const void *address) {
  const AihcValue *value = aihc_untag_pointer(address);
  if (value == NULL) {
    return AIHC_GENERATION_STATIC;
  }
  if (aihc_in_any_nursery(machine, value)) {
    return 0;
  }
  switch (aihc_region_kind(value)) {
  case AIHC_REGION_GEN1:
  case AIHC_REGION_FROM1:
    return 1;
  case AIHC_REGION_GEN2:
    return 2;
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    return aihc_pinned_generation(aihc_pinned_block_of(value));
  case AIHC_REGION_COMPACT:
    return aihc_pinned_generation(
        aihc_pinned_block_of(aihc_compact_owner(value)));
  case AIHC_REGION_OUTSIDE:
    return aihc_outside_is_pinned(value)
               ? aihc_pinned_generation(aihc_pinned_block_of(value))
               : AIHC_GENERATION_STATIC;
  default:
    return AIHC_GENERATION_STATIC;
  }
}

/* The copy of a weak object that this collection copied, or the object. */
static AihcWeak *aihc_weak_resolve(AihcWeak *weak) {
  AihcSlot header = weak->header;
  return aihc_header_is_forward(header)
             ? (AihcWeak *)aihc_header_forward(header)
             : weak;
}

/* The key after the trace of a collection, or null when the trace did not
   reach the key. A key that the collection does not free is live. A full
   collection decides a gen2 key by its mark. A key that is an evaluated
   thunk becomes its value. */
static AihcValue *aihc_weak_key_survives(AihcGcContext *context,
                                         AihcValue *key) {
  AihcMachine *machine = context->capability->machine;
  while (key != NULL) {
    AihcCapability *owner = aihc_nursery_owner(machine, key);
    AihcRegionKind kind =
        owner != NULL ? AIHC_REGION_NURSERY : aihc_region_kind(key);
    switch (kind) {
    case AIHC_REGION_NURSERY:
      if (context->local != NULL && owner != context->local) {
        return key;
      }
      /* The nursery of the collection: as a from-space object. */
      __attribute__((fallthrough));
    case AIHC_REGION_FROM1: {
      AihcSlot header = key->header;
      if (aihc_header_is_forward(header)) {
        return aihc_header_forward(header);
      }
      if (!aihc_follows_to_field_zero(key)) {
        return NULL;
      }
      key = aihc_untag(key->fields[0]);
      continue;
    }
    case AIHC_REGION_LARGE:
    case AIHC_REGION_PINNED: {
      AihcPinnedBlock *block = aihc_pinned_block_of(key);
      return (aihc_pinned_generation(block) >= 2 && context->collected < 2) ||
                     aihc_pinned_live(context, block)
                 ? key
                 : NULL;
    }
    case AIHC_REGION_COMPACT: {
      AihcPinnedBlock *block = aihc_pinned_block_of(aihc_compact_owner(key));
      return (aihc_pinned_generation(block) >= 2 && context->collected < 2) ||
                     aihc_pinned_live(context, block)
                 ? key
                 : NULL;
    }
    case AIHC_REGION_OUTSIDE:
      if (aihc_outside_is_pinned(key)) {
        AihcPinnedBlock *block = aihc_pinned_block_of(key);
        return (aihc_pinned_generation(block) >= 2 && context->collected < 2) ||
                       aihc_pinned_live(context, block)
                   ? key
                   : NULL;
      }
      return key;
    case AIHC_REGION_GEN2:
      /* A full collection marks the gen2 objects that it reaches. */
      return context->collected == 2 ? aihc_live_value(context, key) : key;
    default:
      /* Gen1 that the collection does not copy, and frames. */
      return key;
    }
  }
  return NULL;
}

/* Scan the fields of a weak object that the collection keeps. The weak
   object is the floor of the generations of its referents, as for other
   objects. The result is the youngest generation of the referents. */
static unsigned aihc_weak_scan_fields(AihcGcContext *context, AihcWeak *weak) {
  unsigned generation =
      aihc_weak_generation(context->capability->machine, weak);
  AihcScanContext scan = {
      .gc = context,
      .target = generation > 2 ? 2 : generation,
      .youngest = AIHC_GENERATION_STATIC,
      .from_frame = 0,
      .frame = NULL,
      .parent = NULL,
  };
  if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE &&
      weak->value != 0) {
    aihc_visit_slot(&weak->value, aihc_scan_slot, &scan);
  }
  if (weak->finalizer != 0) {
    aihc_visit_slot(&weak->finalizer, aihc_scan_slot, &scan);
  }
  if (weak->foreign_finalizers != 0) {
    aihc_visit_slot(&weak->foreign_finalizers, aihc_scan_slot, &scan);
  }
  return scan.youngest;
}

/* Put a live weak object on its list. The youngest generation is that of its
   fields. A young weak object goes on a list of the capability that owns the
   local heap. */
static void aihc_weak_place(AihcCapability *capability, AihcWeak *weak,
                            unsigned youngest) {
  AihcMachine *machine = capability->machine;
  unsigned own = aihc_weak_generation(machine, weak);
  unsigned key = aihc_weak_generation(machine, weak->key);
  unsigned generation = own < key ? own : key;
  generation = generation < youngest ? generation : youngest;
  weak->state &= ~(uint64_t)(AIHC_WEAK_ON_OLD_LIST | AIHC_WEAK_ON_GEN1_LIST);
  if (generation >= 2) {
    weak->state |= AIHC_WEAK_ON_OLD_LIST;
    aihc_object_lock(machine);
    weak->link = machine->weak_old;
    machine->weak_old = weak;
    aihc_object_unlock(machine);
    return;
  }
  if (generation == 1) {
    weak->state |= AIHC_WEAK_ON_GEN1_LIST;
  }
  weak->link = capability->weak_young[generation];
  capability->weak_young[generation] = weak;
}

/* Put a dead weak object on the finalizer queue of the capability, and ask
   the capability for a switch, so that its scheduler starts a finalizer
   thread. During a cycle, the queue is a root that the snapshot did not see,
   so the weak object and its finalizers are marked. A collection without a
   stop cannot mark. Its dead weak object is local or a new gen2 copy, which
   is marked, and aihc_weak_read shades each finalizer that it gives. */
static void aihc_weak_enqueue(AihcCapability *capability, AihcWeak *weak,
                              int shade) {
  AihcMachine *machine = capability->machine;
  if (capability->weak_queue_count == capability->weak_queue_capacity) {
    size_t capacity = capability->weak_queue_capacity;
    capability->weak_queue = aihc_worklist_grow(
        capability->weak_queue, &capacity, sizeof(*capability->weak_queue));
    capability->weak_queue_capacity = capacity;
  }
  capability->weak_queue[capability->weak_queue_count++] = weak;
  if (shade && machine->gen2_cycle_active) {
    aihc_mark_old(capability, (AihcValue *)weak);
    aihc_mark_old(capability, aihc_untag(weak->finalizer));
    aihc_mark_old(capability, aihc_untag(weak->foreign_finalizers));
  }
  __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
}

/* Make a weak object finalized, and clear its fields. */
static void aihc_weak_clear(AihcWeak *weak, uint64_t state) {
  weak->state =
      (weak->state & ~(uint64_t)(AIHC_WEAK_STATE_MASK | AIHC_WEAK_ON_OLD_LIST |
                                 AIHC_WEAK_ON_GEN1_LIST)) |
      state;
  weak->key = NULL;
  weak->value = 0;
  if (state == AIHC_WEAK_FINALIZED) {
    weak->finalizer = 0;
    weak->foreign_finalizers = 0;
  }
}

/* Move the weak objects of a list to a worklist. */
static void aihc_weak_take_list(AihcWeak **list, AihcValueWorklist *pending) {
  for (AihcWeak *weak = *list; weak != NULL;) {
    AihcWeak *current = aihc_weak_resolve(weak);
    aihc_value_worklist_push(pending, (AihcValue *)weak);
    weak = current->link;
  }
  *list = NULL;
}

/* The weak work at the end of a promotion of a part of the local heap. When
   the promotion moved a weak object or its key into gen2, the other one and
   the fields follow in the same collection. This keeps two invariants of a
   machine with several capabilities:

   - A gen2 weak object names no object of a local heap.
   - A gen2 key has no local weak object. Only the gen2 cycle can find such a
     key dead, and it keeps the keys of the local weak objects.

   The verifier checks both. The check of an escape made sure that this
   collection copies gen1 when an object of this graph is in gen1. */
static void aihc_weak_promote_keys(AihcGcContext *context) {
  AihcCapability *capability = context->local;
  AihcMachine *machine = capability->machine;
  AihcValueWorklist pending = {0};
  unsigned lists = context->collected == 0 ? 1 : 2;
  for (unsigned list = 0; list < lists; ++list) {
    aihc_weak_take_list(&capability->weak_young[list], &pending);
  }
  int found;
  do {
    found = 0;
    size_t kept = 0;
    for (size_t index = 0; index < pending.count; ++index) {
      AihcWeak *original = (AihcWeak *)pending.items[index];
      AihcWeak *weak = aihc_weak_resolve(original);
      if ((weak->state & AIHC_WEAK_STATE_MASK) != AIHC_WEAK_LIVE) {
        continue;
      }
      AihcValue *key = aihc_weak_key_survives(context, weak->key);
      if (aihc_weak_generation(machine, weak) < 2 &&
          (key == NULL || aihc_weak_generation(machine, key) < 2)) {
        pending.items[kept++] = pending.items[index];
        continue;
      }
      unsigned where;
      AihcWeak *copy = (AihcWeak *)(uintptr_t)aihc_evacuate_at(
          context, (AihcSlot)(uintptr_t)weak, 2, &where);
      if (copy == NULL) {
        aihc_fail("a live weak object has no copy");
      }
      copy->key = (AihcValue *)(uintptr_t)aihc_evacuate_at(
          context, (AihcSlot)(uintptr_t)copy->key, 2, &where);
      aihc_weak_place(capability, copy, aihc_weak_scan_fields(context, copy));
      found = 1;
    }
    pending.count = kept;
    if (found) {
      aihc_trace(context);
    }
  } while (found);
  /* The other weak objects did not move. The rest of the collection decides
     them. */
  for (size_t index = 0; index < pending.count; ++index) {
    AihcWeak *weak = (AihcWeak *)pending.items[index];
    unsigned list = (weak->state & AIHC_WEAK_ON_GEN1_LIST) != 0;
    weak->link = capability->weak_young[list];
    capability->weak_young[list] = weak;
  }
  free(pending.items);
}

/* The weak work of a collection after the strong trace: the ephemeron loop
   over the weak lists of the generations that it collects, and then the dead
   weak objects. A local collection reads only the lists of its capability,
   so it needs no stop. The loop reads each weak object one time in its first
   pass. A chain of weak objects where each value is the key of the next one
   makes the loop quadratic in these weak objects, as in GHC. */
static void aihc_weak_trace_young(AihcGcContext *context) {
  AihcMachine *machine = context->capability->machine;
  /* A full collection reads the old list as well. Its copy phase does not
     update a gen2 object that it does not reach, so the end of its cycle
     must not mark such an object. The copy phase thus decides each key. */
  int full = context->collected == 2;
  AihcValueWorklist pending = {0};
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *each = machine->capabilities[index];
    if (context->local != NULL && each != context->local) {
      continue;
    }
    aihc_weak_take_list(&each->weak_young[0], &pending);
    if (context->collected != 0 || each->weak_gen1_changed) {
      aihc_weak_take_list(&each->weak_young[1], &pending);
      each->weak_gen1_changed = 0;
    }
  }
  if (full) {
    aihc_weak_take_list(&machine->weak_old, &pending);
  }
  if (pending.count == 0) {
    free(pending.items);
    return;
  }
  int found;
  do {
    found = 0;
    size_t kept = 0;
    for (size_t index = 0; index < pending.count; ++index) {
      AihcWeak *weak = aihc_weak_resolve((AihcWeak *)pending.items[index]);
      uint64_t state = weak->state & AIHC_WEAK_STATE_MASK;
      if (state == AIHC_WEAK_DEAD) {
        /* A step of an interrupted cycle made this weak object of the old
           list dead. Its finalizers still wait for the queue. */
        pending.items[kept++] = pending.items[index];
        continue;
      }
      if (state != AIHC_WEAK_LIVE) {
        continue;
      }
      AihcValue *key = aihc_weak_key_survives(context, weak->key);
      if (key == NULL) {
        pending.items[kept++] = pending.items[index];
        continue;
      }
      AihcWeak *copy = (AihcWeak *)(uintptr_t)aihc_evacuate_root(
          (AihcSlot)(uintptr_t)weak, context);
      /* The copy of a weak object is not null. The test is explicit for
         the static analyzer, which loses the value through the slot. */
      if (copy == NULL) {
        aihc_fail("a weak object has no copy");
      }
      copy->key = key;
      aihc_weak_place(context->capability, copy,
                      aihc_weak_scan_fields(context, copy));
      found = 1;
    }
    pending.count = kept;
    if (found) {
      aihc_trace(context);
      aihc_trace_kept_stacks(context);
    }
  } while (found);
  /* The keys of the weak objects that stay are dead. A key that only a
     finalizer reaches stays alive for the finalizer, but its weak object is
     dead, as in GHC. */
  int copied = 0;
  for (size_t index = 0; index < pending.count; ++index) {
    AihcWeak *original = (AihcWeak *)pending.items[index];
    AihcWeak *weak = aihc_weak_resolve(original);
    if ((weak->state & AIHC_WEAK_HAS_FINALIZER) != 0) {
      AihcWeak *copy = (AihcWeak *)(uintptr_t)aihc_evacuate_root(
          (AihcSlot)(uintptr_t)weak, context);
      aihc_weak_clear(copy, AIHC_WEAK_DEAD);
      /* The queue does not scan the fields of an old weak object, thus an
         old weak object with a young finalizer goes into the remembered
         set. */
      unsigned youngest = aihc_weak_scan_fields(context, copy);
      if (youngest < aihc_weak_generation(machine, copy)) {
        aihc_gc_keep(context, (AihcValue *)copy);
      }
      aihc_weak_enqueue(context->capability, copy, !context->concurrent);
      copied = 1;
    } else {
      /* The trace of a finalizer can still copy a weak object that is not
         copied now. Its copy must then be finalized too. */
      aihc_weak_clear(weak, AIHC_WEAK_FINALIZED);
    }
  }
  if (copied) {
    aihc_trace(context);
    aihc_trace_kept_stacks(context);
  }
  free(pending.items);
}

/* The start of the allocation of a block. See aihc_pinned_offset. */
static void *aihc_pinned_allocation(AihcPinnedBlock *block) {
  if ((block->bytes & AIHC_PINNED_ALIGNED) == 0) {
    return block;
  }
  return (uint8_t *)block -
         aihc_pinned_offset(aihc_pinned_recorded_alignment(block));
}

/* A pool of small C allocations for pinned blocks, with one free list for
   each size class. A small pinned byte array is common: each pack, concat
   or copy of a short ByteString makes one, and aihc-cpp-stackage makes
   about 250,000 of 256 bytes or less. The C allocator took and freed each
   one. A block that the sweep frees goes back on its list, and the next
   allocation of its class takes it. The pool keeps its memory. Only a block
   without an alignment offset uses the pool, because its allocation starts
   at its header. */
#define AIHC_PINNED_POOL_STEP ((size_t)16)
#define AIHC_PINNED_POOL_LIMIT ((size_t)512)

typedef struct AihcPinnedFree {
  struct AihcPinnedFree *next;
} AihcPinnedFree;

static AihcPinnedFree
    *aihc_pinned_pool[AIHC_PINNED_POOL_LIMIT / AIHC_PINNED_POOL_STEP];
/* The shared lists take a lock. They have the blocks that a full collection
   frees. A block that the sweep of a young list frees goes to the lists of
   its capability, which need no lock: only the thread of the capability or a
   collection that stopped the machine uses them. With one list for all the
   capabilities, four capabilities of the aihc compiler took 4 % of their time
   for the lock. */
static int aihc_pinned_pool_lock;
/* The largest number of blocks that a capability takes from a shared list
   at one time. */
#define AIHC_PINNED_POOL_BATCH 32
static AihcPinnedFree
    *aihc_pinned_own_pool[AIHC_CAPABILITY_MAX]
                         [AIHC_PINNED_POOL_LIMIT / AIHC_PINNED_POOL_STEP];

static size_t aihc_pinned_pool_class(size_t bytes) {
  return (bytes + AIHC_PINNED_POOL_STEP - 1) / AIHC_PINNED_POOL_STEP - 1;
}

static void aihc_pinned_pool_acquire(void) {
  while (__atomic_exchange_n(&aihc_pinned_pool_lock, 1, __ATOMIC_ACQUIRE)) {
    while (__atomic_load_n(&aihc_pinned_pool_lock, __ATOMIC_RELAXED)) {
    }
  }
}

static void aihc_pinned_pool_release(void) {
  __atomic_store_n(&aihc_pinned_pool_lock, 0, __ATOMIC_RELEASE);
}

/* The bytes of the C allocations of small pinned blocks that the runtime
   holds, the pool included, and their maximum. The pool never frees, so
   only a block above the pool limit or with an alignment lowers the
   count. */
static uint64_t aihc_pinned_c_bytes;
static uint64_t aihc_pinned_c_max_bytes;

static void aihc_pinned_c_count(uint64_t bytes) {
  uint64_t now =
      __atomic_add_fetch(&aihc_pinned_c_bytes, bytes, __ATOMIC_RELAXED);
  uint64_t seen = __atomic_load_n(&aihc_pinned_c_max_bytes, __ATOMIC_RELAXED);
  while (now > seen &&
         !__atomic_compare_exchange_n(&aihc_pinned_c_max_bytes, &seen, now, 1,
                                      __ATOMIC_RELAXED, __ATOMIC_RELAXED)) {
  }
}

/* The bytes of the C allocation of a pinned block outside the pool: the
   bytes of the block, which aligned_alloc rounds up to the alignment. */
static uint64_t aihc_pinned_c_size(uint64_t bytes, uint64_t alignment) {
  return alignment <= 1 ? bytes : (bytes + alignment - 1) & ~(alignment - 1);
}

/* A C allocation of at least the given bytes, from the pool when the size
   is small. The content is unspecified. */
static void *aihc_pinned_pool_take(const AihcCapability *capability,
                                   size_t bytes) {
  if (bytes > AIHC_PINNED_POOL_LIMIT) {
    void *allocation = malloc(bytes);
    if (allocation != NULL) {
      aihc_pinned_c_count(bytes);
    }
    return allocation;
  }
  size_t size_class = aihc_pinned_pool_class(bytes);
  AihcPinnedFree **own = &aihc_pinned_own_pool[capability->index][size_class];
  if (*own == NULL && __atomic_load_n(&aihc_pinned_pool[size_class],
                                      __ATOMIC_RELAXED) != NULL) {
    aihc_pinned_pool_acquire();
    AihcPinnedFree **end = &aihc_pinned_pool[size_class];
    *own = *end;
    for (size_t count = 0; count < AIHC_PINNED_POOL_BATCH && *end != NULL;
         ++count) {
      end = &(*end)->next;
    }
    AihcPinnedFree *rest = *end;
    *end = NULL;
    __atomic_store_n(&aihc_pinned_pool[size_class], rest, __ATOMIC_RELAXED);
    aihc_pinned_pool_release();
  }
  AihcPinnedFree *entry = *own;
  if (entry != NULL) {
    *own = entry->next;
    return entry;
  }
  void *allocation = malloc((size_class + 1) * AIHC_PINNED_POOL_STEP);
  if (allocation != NULL) {
    aihc_pinned_c_count((size_class + 1) * AIHC_PINNED_POOL_STEP);
  }
  return allocation;
}

/* An index of the pinned blocks that are C allocations. The IO layer finds
   the byte array that holds a buffer address with it, and does not walk the
   pinned lists. A walk for each read and write makes a program with many
   live pinned blocks quadratic: each chunk of a lazy ByteString is one
   block. A block in a region run needs no index: its run gives its header.

   The index is an open-addressing table with linear probes. The key of a
   block is the page of its header. A C allocation is smaller than
   AIHC_LARGE_OBJECT_BYTES, so the block that holds an address starts in the
   page of the address or in one of the pages before it. Several
   capabilities allocate, and a collection frees, so a table takes a lock.
   The lock is the last lock that a thread takes, and a thread has only one
   of them. The page of a block selects one of many tables, thus two
   capabilities rarely wait for the same lock. */
#define AIHC_PINNED_INDEX_PAGE_SHIFT 12
#define AIHC_PINNED_INDEX_MINIMUM ((size_t)64)
#define AIHC_PINNED_INDEX_TABLE_BITS 6

typedef struct {
  /* Each table has a cache line of its own. */
  _Alignas(64) AihcPinnedBlock **slots;
  /* Zero or a power of two. */
  size_t capacity;
  size_t count;
  int lock;
} AihcPinnedIndex;

static AihcPinnedIndex aihc_pinned_index[1 << AIHC_PINNED_INDEX_TABLE_BITS];

static void aihc_pinned_index_acquire(AihcPinnedIndex *table) {
  while (__atomic_exchange_n(&table->lock, 1, __ATOMIC_ACQUIRE)) {
    while (__atomic_load_n(&table->lock, __ATOMIC_RELAXED)) {
    }
  }
}

static void aihc_pinned_index_release(AihcPinnedIndex *table) {
  __atomic_store_n(&table->lock, 0, __ATOMIC_RELEASE);
}

static uint64_t aihc_pinned_index_page(const void *address) {
  return (uint64_t)(uintptr_t)address >> AIHC_PINNED_INDEX_PAGE_SHIFT;
}

/* The multiplier spreads consecutive pages. */
static uint64_t aihc_pinned_index_hash(uint64_t page) {
  return page * UINT64_C(0x9E3779B97F4A7C15);
}

static AihcPinnedIndex *aihc_pinned_index_table(uint64_t page) {
  return &aihc_pinned_index[aihc_pinned_index_hash(page) >>
                            (64 - AIHC_PINNED_INDEX_TABLE_BITS)];
}

/* The first slot of the probes for a page. */
static size_t aihc_pinned_index_home(uint64_t page, size_t mask) {
  return (size_t)(aihc_pinned_index_hash(page) >> 32) & mask;
}

static void aihc_pinned_index_place(AihcPinnedBlock **slots, size_t mask,
                                    AihcPinnedBlock *block) {
  size_t slot = aihc_pinned_index_home(aihc_pinned_index_page(block), mask);
  while (slots[slot] != NULL) {
    slot = (slot + 1) & mask;
  }
  slots[slot] = block;
}

/* Keep the load at or below one half. */
static void aihc_pinned_index_grow_locked(AihcPinnedIndex *table) {
  size_t capacity =
      table->capacity == 0 ? AIHC_PINNED_INDEX_MINIMUM : 2 * table->capacity;
  if (capacity > SIZE_MAX / sizeof(AihcPinnedBlock *)) {
    aihc_fail("pinned block index is too large");
  }
  AihcPinnedBlock **slots = calloc(capacity, sizeof(AihcPinnedBlock *));
  if (slots == NULL) {
    aihc_fail("out of memory for the pinned block index");
  }
  for (size_t index = 0; index < table->capacity; ++index) {
    if (table->slots[index] != NULL) {
      aihc_pinned_index_place(slots, capacity - 1, table->slots[index]);
    }
  }
  free(table->slots);
  table->slots = slots;
  table->capacity = capacity;
}

static void aihc_pinned_index_insert(AihcPinnedBlock *block) {
  AihcPinnedIndex *table =
      aihc_pinned_index_table(aihc_pinned_index_page(block));
  aihc_pinned_index_acquire(table);
  if (2 * (table->count + 1) > table->capacity) {
    aihc_pinned_index_grow_locked(table);
  }
  aihc_pinned_index_place(table->slots, table->capacity - 1, block);
  ++table->count;
  aihc_pinned_index_release(table);
}

/* Remove a block. The removal moves each later entry of the probe sequence
   back into the empty slot when its first slot is not after the empty
   slot, so a lookup can stop at the first empty slot. */
static void aihc_pinned_index_remove(AihcPinnedBlock *block) {
  AihcPinnedIndex *table =
      aihc_pinned_index_table(aihc_pinned_index_page(block));
  aihc_pinned_index_acquire(table);
  if (table->capacity == 0) {
    aihc_fail("pinned block is not in the pinned block index");
  }
  size_t mask = table->capacity - 1;
  size_t empty = aihc_pinned_index_home(aihc_pinned_index_page(block), mask);
  while (table->slots[empty] != block) {
    if (table->slots[empty] == NULL) {
      aihc_fail("pinned block is not in the pinned block index");
    }
    empty = (empty + 1) & mask;
  }
  table->slots[empty] = NULL;
  for (size_t slot = (empty + 1) & mask; table->slots[slot] != NULL;
       slot = (slot + 1) & mask) {
    size_t home = aihc_pinned_index_home(
        aihc_pinned_index_page(table->slots[slot]), mask);
    if (((slot - home) & mask) >= ((slot - empty) & mask)) {
      table->slots[empty] = table->slots[slot];
      table->slots[slot] = NULL;
      empty = slot;
    }
  }
  --table->count;
  aihc_pinned_index_release(table);
}

/* The byte array of a block when its payload holds an address. The address
   can be the end of the payload. Another capability can initialize the
   object of a new block at the same time, so the loads are atomic. A block
   whose object has no header yet is not initialized, and its object is not
   the buffer. */
static AihcByteArray *aihc_block_array_at(AihcPinnedBlock *block,
                                          uintptr_t address,
                                          uintptr_t *start_out,
                                          uint64_t *size_out) {
  AihcValue *object = (AihcValue *)block->object;
  AihcSlot header = __atomic_load_n(&object->header, __ATOMIC_RELAXED);
  if (header == 0 ||
      aihc_header_info_table(header)->object_kind != AIHC_OBJECT_BYTE_ARRAY) {
    return NULL;
  }
  AihcByteArray *array = (AihcByteArray *)object;
  uintptr_t start = (uintptr_t)aihc_byte_array_payload(array);
  uint64_t size = __atomic_load_n(&array->size, __ATOMIC_RELAXED);
  if (address < start || address - start > size) {
    return NULL;
  }
  *start_out = start;
  *size_out = size;
  return array;
}

AihcByteArray *aihc_pinned_array_containing(const void *buffer,
                                            uintptr_t *start_out,
                                            uint64_t *size_out) {
  uintptr_t address = (uintptr_t)buffer;
  /* The end of a payload can be the first address of the next run, so the
     run of the byte before the address gives the block. */
  const void *probe = (const void *)(address == 0 ? 0 : address - 1);
  switch (aihc_region_kind(probe)) {
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED: {
    uint8_t *base = aihc_region_run_base(probe);
    if (base == NULL) {
      return NULL;
    }
    /* The header of a large block is at the start of its run. An aligned
       block is at an offset, and the run start records the offset. See
       aihc_gc_allocate_pinned_block. */
    AihcPinnedBlock *block = (AihcPinnedBlock *)base;
    uint64_t bytes = __atomic_load_n(&block->bytes, __ATOMIC_RELAXED);
    if ((bytes & AIHC_PINNED_ALIGNED) != 0) {
      block = (AihcPinnedBlock *)(base + (bytes & AIHC_PINNED_BYTES_MASK));
    }
    return aihc_block_array_at(block, address, start_out, size_out);
  }
  case AIHC_REGION_OUTSIDE:
    break;
  default:
    return NULL;
  }
  AihcByteArray *found = NULL;
  uint64_t last = aihc_pinned_index_page(buffer);
  uint64_t first = aihc_pinned_index_page(
      (const void *)(address < AIHC_LARGE_OBJECT_BYTES
                         ? 0
                         : address - AIHC_LARGE_OBJECT_BYTES));
  for (uint64_t page = first; page <= last && found == NULL; ++page) {
    AihcPinnedIndex *table = aihc_pinned_index_table(page);
    aihc_pinned_index_acquire(table);
    if (table->capacity != 0) {
      size_t mask = table->capacity - 1;
      for (size_t slot = aihc_pinned_index_home(page, mask);
           table->slots[slot] != NULL && found == NULL;
           slot = (slot + 1) & mask) {
        AihcPinnedBlock *block = table->slots[slot];
        if (aihc_pinned_index_page(block) == page) {
          found = aihc_block_array_at(block, address, start_out, size_out);
        }
      }
    }
    aihc_pinned_index_release(table);
  }
  return found;
}

/* Give a block back: a region run to the region table, a small C allocation
   to a pool, and another one to the C allocator. The owner is the capability
   whose young list had the block, or NULL. See aihc_pinned_own_pool. */
static void aihc_pinned_block_release(const AihcCapability *owner,
                                      AihcPinnedBlock *block) {
  if (aihc_region_kind(block) == AIHC_REGION_COMPACT) {
    aihc_compact_release_blocks(aihc_region_run_base(block));
    return;
  }
  void *allocation = aihc_pinned_allocation(block);
  if (aihc_region_kind(block) == AIHC_REGION_OUTSIDE) {
    aihc_pinned_index_remove(block);
    size_t bytes = (size_t)aihc_pinned_bytes(block);
    if ((block->bytes & AIHC_PINNED_ALIGNED) == 0 &&
        bytes <= AIHC_PINNED_POOL_LIMIT) {
      AihcPinnedFree *entry = allocation;
      size_t size_class = aihc_pinned_pool_class(bytes);
      if (owner != NULL) {
        AihcPinnedFree **own = &aihc_pinned_own_pool[owner->index][size_class];
        entry->next = *own;
        *own = entry;
        return;
      }
      aihc_pinned_pool_acquire();
      entry->next = aihc_pinned_pool[size_class];
      __atomic_store_n(&aihc_pinned_pool[size_class], entry, __ATOMIC_RELAXED);
      aihc_pinned_pool_release();
      return;
    }
    uint64_t alignment = (block->bytes & AIHC_PINNED_ALIGNED) == 0
                             ? 1
                             : aihc_pinned_recorded_alignment(block);
    __atomic_fetch_sub(&aihc_pinned_c_bytes,
                       aihc_pinned_c_size(bytes, alignment), __ATOMIC_RELAXED);
    free(allocation);
  } else {
    aihc_regions_release(allocation);
  }
}

/* Remove the charge of a fixed block that the sweep frees from the fixed
   byte counts. */
static void aihc_fixed_uncharge(AihcCapability *capability,
                                const AihcPinnedBlock *block) {
  uint64_t bytes = aihc_pinned_bytes(block);
  AihcMachine *machine = capability->machine;
  __atomic_fetch_sub(&machine->fixed_bytes, bytes, __ATOMIC_RELAXED);
  __atomic_fetch_sub(
      &machine->fixed_generation_bytes[aihc_pinned_generation(block)], bytes,
      __ATOMIC_RELAXED);
}

/* The head of a pinned list. See aihc_pinned_list. */
static AihcPinnedBlock **aihc_pinned_list_link(AihcMachine *machine,
                                               uint64_t index) {
  return index < machine->capability_count
             ? &machine->capabilities[index]->young_pinned
             : &machine->pinned_blocks;
}

static const AihcCapability *aihc_pinned_list_owner(const AihcMachine *machine,
                                                    uint64_t index) {
  return index < machine->capability_count ? machine->capabilities[index]
                                           : NULL;
}

/* Free the blocks of one pinned list that are in the collected generations
   and that nothing reached, and clear the marks of the others. On the young
   list of a capability, a block that is now in gen2 moves to the gen2 list.
   The gen2 list has no owner. */
static void aihc_sweep_pinned_list(AihcGcContext *context,
                                   AihcPinnedBlock **link,
                                   const AihcCapability *owner,
                                   const AihcPinnedBlock *stop) {
  AihcCapability *capability = context->capability;
  AihcMachine *machine = capability->machine;
  while (*link != NULL && *link != stop) {
    AihcPinnedBlock *block = *link;
    unsigned generation = aihc_pinned_generation(block);
    if ((block->bytes & AIHC_PINNED_MARK) != 0) {
      block->bytes &= ~AIHC_PINNED_MARK;
    } else if (generation <= context->collected && generation <= 2 &&
               !aihc_pinned_foreign(context, block)) {
      /* A collection collects gen2 at most, so the second test is also
         explicit for the static analyzer, which does not know the bound
         of collected. */
      *link = block->next;
      aihc_fixed_uncharge(capability, block);
      aihc_pinned_block_release(owner, block);
      continue;
    }
    if (owner != NULL && generation == 2) {
      *link = block->next;
      block->next = machine->pinned_blocks;
      machine->pinned_blocks = block;
      continue;
    }
    link = &block->next;
  }
}

/* Sweep the young lists of the collected capabilities. Only a full
   collection marks a gen2 block, so only a full collection sweeps the gen2
   list. A local collection thus walks no block of gen2 and no block of
   another capability. The gen2 list goes first: the sweep of a young list
   clears the mark of a block before it moves the block to that list. */
static void aihc_sweep_pinned(AihcGcContext *context) {
  AihcMachine *machine = context->capability->machine;
  if (context->collected == 2) {
    aihc_sweep_pinned_list(context, &machine->pinned_blocks, NULL, NULL);
  }
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (context->local == NULL || other == context->local) {
      AihcGcWork *work = &aihc_gc_works[other->index];
      aihc_sweep_pinned_list(context, &other->young_pinned, other,
                             context->collected == 0 ? work->pinned_seen
                                                     : NULL);
      work->pinned_seen = other->young_pinned;
    }
  }
}

/* Forget the swept heads of the young pinned lists, after a change of the
   lists outside a sweep of their own: the next sweep walks each list. */
static void aihc_forget_pinned_seen(void) {
  for (size_t index = 0; index < AIHC_CAPABILITY_MAX; ++index) {
    aihc_gc_works[index].pinned_seen = NULL;
  }
}

/* Free the gen2 blocks of the pinned lists the cycle did not mark, and
   clear the cycle marks of the others. A young list can hold a gen2 block
   that a promotion moved into gen2, so the sweep walks every list. */
static void aihc_sweep_pinned_cycle(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_forget_pinned_seen();
  for (uint64_t index = 0; index <= machine->capability_count; ++index) {
    AihcPinnedBlock **link = aihc_pinned_list_link(machine, index);
    while (*link != NULL) {
      AihcPinnedBlock *block = *link;
      if (aihc_pinned_generation(block) != 2) {
        link = &block->next;
      } else if ((block->bytes & AIHC_PINNED_CYCLE_MARK) != 0) {
        block->bytes &= ~AIHC_PINNED_CYCLE_MARK;
        link = &block->next;
      } else {
        *link = block->next;
        aihc_fixed_uncharge(capability, block);
        aihc_pinned_block_release(aihc_pinned_list_owner(machine, index),
                                  block);
      }
    }
  }
}

/* The incremental marking of gen2. See docs/gc-design.md. */

/* Whether an object is one the cycle marks: in gen2, a pinned block of
   gen2, or static. Young objects are newer than the snapshot or are kept
   by the young collections. */
static int aihc_marks_object(const AihcValue *object) {
  switch (aihc_region_kind(object)) {
  case AIHC_REGION_GEN2:
  case AIHC_REGION_COMPACT:
    return 1;
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    return aihc_pinned_generation(aihc_pinned_block_of(object)) == 2;
  case AIHC_REGION_OUTSIDE:
    return !aihc_outside_is_pinned(object) ||
           aihc_pinned_generation(aihc_pinned_block_of(object)) == 2;
  default:
    return 0;
  }
}

/* Whether frame first is above frame second in the same stack. */
static int aihc_frame_above(const AihcValue *first, const AihcValue *second) {
  const AihcStackChunk *first_chunk = aihc_stack_chunk_of(first);
  const AihcStackChunk *second_chunk = aihc_stack_chunk_of(second);
  if (first_chunk != second_chunk) {
    return first_chunk->depth > second_chunk->depth;
  }
  return first > second;
}

/* Whether a frame is live: at or below the top of its stack. The running
   stack ends at the stack pointer, and a suspended one at the frame its
   thread suspended with. */
static int aihc_frame_is_live(const AihcCapability *capability,
                              const AihcValue *frame) {
  AihcStackChunk *chunk = aihc_stack_chunk_of(frame);
  AihcStack *stack = chunk->stack;
  if (stack == NULL) {
    return 0;
  }
  const AihcCapability *running =
      aihc_running_capability(capability->machine, stack);
  if (running != NULL) {
    AihcStackChunk *top = aihc_stack_chunk_of(running->stack_next - 1);
    return chunk->depth < top->depth ||
           (chunk == top && (const uint8_t *)frame < running->stack_next);
  }
  return stack->top != NULL && !aihc_frame_above(frame, stack->top);
}

AihcValue *aihc_top_live_frame(AihcCapability *capability, uint64_t count,
                               const AihcSlot *roots) {
  AihcValue *top = NULL;
  for (uint64_t index = 0; index < count; ++index) {
    AihcValue *value = aihc_untag(roots[index]);
    if (value == NULL || aihc_region_kind(value) != AIHC_REGION_STACK ||
        !aihc_frame_is_live(capability, value)) {
      continue;
    }
    if (top == NULL || aihc_frame_above(value, top)) {
      top = value;
    }
  }
  return top;
}

AihcValue *aihc_safe_call_top_frame(AihcCapability *capability, uint64_t count,
                                    const AihcSlot *roots) {
  if (capability->stack_next == NULL) {
    return NULL;
  }
  AihcValue *top = aihc_top_live_frame(capability, count, roots);
  if (top == NULL || aihc_stack_chunk_of(top) !=
                         aihc_stack_chunk_of(capability->stack_next - 1)) {
    return NULL;
  }
  return top;
}

/* Set the cycle mark of a fixed block. With several capabilities, the
   marker can run while a collection of another capability reads the
   word, so the mark is an atomic OR. */
static inline void aihc_pinned_cycle_mark(const AihcMachine *machine,
                                          AihcPinnedBlock *block) {
  if (machine->capability_count == 1) {
    block->bytes |= AIHC_PINNED_CYCLE_MARK;
  } else {
    __atomic_fetch_or(&block->bytes, AIHC_PINNED_CYCLE_MARK, __ATOMIC_RELAXED);
  }
}

/* Mark one old object and queue it for a scan. A gen2 indirection is
   marked like any object: the marker does not rewrite the fields that
   name it, so it must stay until a copy follows it. A frame is scanned at
   once with the frames below it in its chunk, when it is live and not
   scanned yet. The pointer can carry a tag. */
static inline __attribute__((always_inline)) void
aihc_mark_old(AihcCapability *capability, AihcValue *value) {
  value = aihc_untag_pointer(value);
  if (value == NULL) {
    return;
  }
  AihcRegionLocation location = aihc_region_location(value);
  switch (location.kind) {
  case AIHC_REGION_NURSERY:
    /* The region table identifies every nursery window. No owner lookup
       is necessary because the marker does not scan nursery objects. */
    return;
  case AIHC_REGION_GEN2:
    if (aihc_marker_split && !aihc_object_is_shared(value)) {
      /* The local mark of the owner keeps a private object and shades
         its shared referents. */
      return;
    }
    if (aihc_gen2_set_mark(capability, value, location.base)) {
      /* The marker reads the header when it takes the object from the
         stack, which is soon for most objects. */
      __builtin_prefetch(value);
      aihc_mark_push(value, 0);
    }
    return;
  case AIHC_REGION_COMPACT: {
    AihcPinnedBlock *block = aihc_pinned_block_of(aihc_compact_owner(value));
    aihc_pinned_cycle_mark(capability->machine, block);
    return;
  }
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED: {
    AihcPinnedBlock *block = aihc_pinned_block_of(value);
    if (aihc_marker_split && (block->bytes & AIHC_PINNED_SHARED) == 0) {
      return;
    }
    if (aihc_pinned_generation(block) == 2 &&
        (block->bytes & AIHC_PINNED_CYCLE_MARK) == 0) {
      aihc_pinned_cycle_mark(capability->machine, block);
      aihc_mark_push(value, 0);
    }
    return;
  }
  case AIHC_REGION_OUTSIDE:
    if (aihc_outside_is_pinned(value)) {
      AihcPinnedBlock *block = aihc_pinned_block_of(value);
      if (aihc_marker_split && (block->bytes & AIHC_PINNED_SHARED) == 0) {
        return;
      }
      if (aihc_pinned_generation(block) == 2 &&
          (block->bytes & AIHC_PINNED_CYCLE_MARK) == 0) {
        aihc_pinned_cycle_mark(capability->machine, block);
        aihc_mark_push(value, 0);
      }
    } else if (aihc_address_set_insert(&aihc_cycle_statics, value)) {
      aihc_mark_push(value, 0);
    }
    return;
  case AIHC_REGION_STACK:
    if (aihc_marker_shared) {
      /* The owner of the stack changes its frames now. A stop scans the
         object that names the frame. */
      aihc_marker_saw_frame = 1;
      return;
    }
    if (aihc_frame_is_live(capability, value)) {
      aihc_mark_frames(capability, value);
    }
    return;
  default:
    return;
  }
}

static AihcSlot aihc_mark_slot(AihcSlot slot, void *opaque_machine) {
  aihc_mark_old(opaque_machine, (AihcValue *)(uintptr_t)slot);
  return slot;
}

/* Mark ordinary fields directly. Keep the static references and pointer
   map checks that the general visitors use. */
static int aihc_mark_plain_object(AihcCapability *capability,
                                  AihcValue *object) {
  AihcObjectKind kind = aihc_value_kind(object);
  if (kind == AIHC_OBJECT_NODE || kind == AIHC_OBJECT_CLOSURE ||
      kind == AIHC_OBJECT_THUNK || kind == AIHC_OBJECT_BLACKHOLE) {
    const AihcInfo *info = aihc_value_info_table(object);
    if (kind == AIHC_OBJECT_BLACKHOLE) {
      /* Field zero is the owner or the value. The code and the free
         variables of an evaluated thunk are dead. */
      aihc_mark_old(capability, (AihcValue *)(uintptr_t)object->fields[0]);
      if (aihc_thunk_is_evaluated(object)) {
        return 1;
      }
    }
    aihc_walk_srt(aihc_object_srt(info, object));
    const uint8_t *pointers = info->field_is_pointer;
    if (pointers != NULL) {
      for (uint64_t index = kind == AIHC_OBJECT_BLACKHOLE;
           index < info->field_count; ++index) {
        if (pointers[index]) {
          aihc_mark_old(capability,
                        (AihcValue *)(uintptr_t)object->fields[index]);
        }
      }
    }
    return 1;
  }
  return 0;
}

/* Scan one object from the mark stack: mark its old referents. A boxed
   array is scanned in pieces, so no step depends on its size. Returns the
   bytes the step scanned. */
static uint64_t aihc_mark_scan(AihcCapability *capability, AihcValue *object,
                               uint64_t start) {
  if (aihc_mark_plain_object(capability, object)) {
    return sizeof(AihcSlot) * aihc_gc_words(object);
  }
  if (aihc_visit_runtime_object(object, aihc_mark_slot, capability)) {
    return sizeof(AihcSlot) * aihc_value_words(object);
  }
  const AihcInfo *info = aihc_value_info_table(object);
  aihc_walk_srt(aihc_object_srt(info, object));
  if (info->object_kind == AIHC_OBJECT_ARRAY) {
    uint64_t length = aihc_array_length(object);
    uint64_t end = start + AIHC_MARK_ARRAY_PIECE;
    if (end > length) {
      end = length;
    }
    AihcSlot *elements = aihc_array_elements(object);
    for (uint64_t index = start; index < end; ++index) {
      aihc_mark_old(capability, (AihcValue *)(uintptr_t)elements[index]);
    }
    if (end < length) {
      aihc_mark_push(object, end);
    }
    return sizeof(AihcSlot) * (end - start + (start == 0 ? 2 : 0));
  }
  aihc_visit_plain_fields(object, aihc_mark_slot, capability);
  return sizeof(AihcSlot) * aihc_value_words(object);
}

/* The scan of one frame: the parent is the highest frame below it in the
   same chunk, and below is the frame the chain continues with in a lower
   chunk. */
typedef struct {
  AihcCapability *capability;
  AihcStackChunk *chunk;
  AihcValue *frame;
  AihcValue *parent;
  AihcValue *below;
  /* The scan puts the old referents in the mark buffer of the capability
     and marks nothing: the scan of a barrier. */
  int buffered;
} AihcFrameScan;

static void aihc_shade_old(AihcCapability *capability, AihcValue *value);

static AihcSlot aihc_mark_frame_slot(AihcSlot slot, void *opaque_scan) {
  AihcFrameScan *scan = opaque_scan;
  AihcValue *value = aihc_untag(slot);
  if (value == NULL || aihc_region_kind(value) != AIHC_REGION_STACK) {
    if (scan->buffered) {
      aihc_shade_old(scan->capability, value);
    } else {
      aihc_mark_old(scan->capability, value);
    }
    return slot;
  }
  AihcStackChunk *chunk = aihc_stack_chunk_of(value);
  if (chunk == scan->chunk) {
    if (value < scan->frame && (scan->parent == NULL || value > scan->parent)) {
      scan->parent = value;
    }
  } else if (chunk->stack == scan->chunk->stack &&
             chunk->depth < scan->chunk->depth &&
             (scan->below == NULL || aihc_frame_above(value, scan->below))) {
    scan->below = value;
  }
  return slot;
}

/* Record a frame that a slice must scan in a stack. The frame is the
   highest frame of a chunk below a chunk that the cycle scanned. A frame
   that an earlier scan of this cycle covered needs nothing. Every other
   frame stays on the list. One deferred frame cannot stand for another: a
   scan that starts high in the stack stops at the first chunk the cycle
   scanned, and the chunks below that chunk can still wait for a scan. */
static void aihc_stack_defer(AihcCapability *capability, AihcStack *stack,
                             AihcValue *frame) {
  AihcStackChunk *chunk = aihc_stack_chunk_of(frame);
  if (chunk->scanned_cycle == capability->machine->gen2_epoch &&
      (uint8_t *)frame <= chunk->scanned_from) {
    return;
  }
  if (stack->pending_count != 0 &&
      stack->pending[stack->pending_count - 1] == frame) {
    return;
  }
  if (stack->pending_count == stack->pending_capacity) {
    stack->pending = aihc_worklist_grow(
        stack->pending, &stack->pending_capacity, sizeof(*stack->pending));
  }
  stack->pending[stack->pending_count++] = frame;
}

/* Scan a frame and the frames below it in its chunk, down to the frames an
   earlier scan of this cycle covered. The chunk records the highest frame
   it was scanned from. When the chain leaves the chunk, the frame below is
   deferred to a slice, or to the pop that enters it. Returns the bytes
   scanned. */
static uint64_t aihc_mark_frames_counted(AihcCapability *capability,
                                         AihcValue *frame, int buffered) {
  AihcStackChunk *chunk = aihc_stack_chunk_of(frame);
  uint8_t *limit = NULL;
  if (chunk->scanned_cycle == capability->machine->gen2_epoch) {
    if ((uint8_t *)frame <= chunk->scanned_from) {
      return 0;
    }
    limit = chunk->scanned_from;
  }
  chunk->scanned_cycle = capability->machine->gen2_epoch;
  chunk->scanned_from = (uint8_t *)frame;
  uint64_t scanned = 0;
  AihcFrameScan scan = {
      .capability = capability, .chunk = chunk, .buffered = buffered};
  while (frame != NULL && (limit == NULL || (uint8_t *)frame > limit)) {
    scan.frame = frame;
    scan.parent = NULL;
    scan.below = NULL;
    scanned += sizeof(AihcSlot) * aihc_frame_words(frame);
    /* The code of the frame reaches static objects through its table. */
    if (buffered) {
      aihc_shade_srt(capability, aihc_frame_info_table(frame)->srt);
    } else {
      aihc_walk_srt(aihc_frame_info_table(frame)->srt);
    }
    aihc_visit_frame_fields(frame, aihc_mark_frame_slot, &scan);
    frame = scan.parent;
  }
  if (frame == NULL && scan.below != NULL) {
    aihc_stack_defer(capability, chunk->stack, scan.below);
  }
  return scanned;
}

static void aihc_mark_frames(AihcCapability *capability, AihcValue *frame) {
  (void)aihc_mark_frames_counted(capability, frame, 0);
}

/* The scan of a barrier: the referents go to the mark buffer of the
   capability. The caller holds the mark lock of the stack. */
static void aihc_shade_frames(AihcCapability *capability, AihcValue *frame) {
  (void)aihc_mark_frames_counted(capability, frame, 1);
}

/* The mark buffers. See "Remembered set and mark buffer" in
   docs/multi-threaded-rts-design.md.

   A barrier of a mutator runs while other capabilities run. The mark
   stack, the set of the marked static objects, the stamps of the static
   reference tables, and the epoch of a segment belong to the marker, and
   the heap lock guards them. A barrier that took the heap lock for each
   store made every capability wait for the others while a cycle was
   active.

   Thus a barrier marks nothing. It puts each old referent that the store
   deletes in the mark buffer of its capability, and each static reference
   table that the store makes dead. Only the capability writes its buffer,
   so the barrier takes no lock. A mark slice runs in a stop: it marks the
   entries of every buffer before it does other work, and a cycle ends only
   when every buffer is empty. A buffer that becomes long is marked under
   the heap lock, so a loop of stores cannot make it grow without limit.

   An object in a buffer stays valid until the marker reads it. A gen2
   object and a gen2 fixed block are released only at the end of a cycle,
   and a static object is never released. A young object gets no entry, as
   it gets no mark.

   A referent that is a frame gets no entry: new frames can take its place
   before the marker reads the buffer. The barrier scans the frame before
   it returns, under the heap lock, which keeps the stack from release. The
   scan puts the referents of the frame in the buffer. The mark state of a
   stack is the scanned part of each chunk and the list of the deferred
   frames. The capability that runs a stack scans the entered chunk without
   the heap lock, so each scan outside a stop holds the mark lock of the
   stack. */

/* The length of a buffer that the capability marks under the heap lock. */
#define AIHC_MARK_BUFFER_FLUSH ((size_t)4096)

/* The tag of a buffer entry that is a static reference table. An entry
   without the tag is an untagged object pointer. */
#define AIHC_MARK_BUFFER_SRT ((uintptr_t)1)

typedef struct {
  /* The alignment keeps the buffers of two capabilities on separate cache
     lines. */
  _Alignas(128) uintptr_t *items;
  size_t count;
  size_t capacity;
  /* The frames that the barrier scans before it returns. */
  AihcValue **frames;
  size_t frame_count;
  size_t frame_capacity;
} AihcMarkBuffer;

static AihcMarkBuffer aihc_mark_buffers[AIHC_CAPABILITY_MAX];
/* The entries that capabilities gave to the marker. The heap lock guards
   the buffer. See "The marker thread". */
static AihcMarkBuffer aihc_mark_handoff;
/* The entries that a mark outside a stop took from the handoff buffer. The
   marker flag guards the buffer. */
static AihcMarkBuffer aihc_mark_handoff_taken;

static void aihc_mark_buffer_push(AihcMarkBuffer *buffer, uintptr_t item) {
  if (buffer->count == buffer->capacity) {
    buffer->items = aihc_worklist_grow(buffer->items, &buffer->capacity,
                                       sizeof(*buffer->items));
  }
  buffer->items[buffer->count++] = item;
}

/* Shade one referent: put it in the buffer, when aihc_mark_old marks it. A
   gen2 object that is marked needs no entry. The marker stores the epoch
   of a segment after it clears the bitmap, so a reader that sees the epoch
   of the cycle sees the marks of the cycle. A mark that the reader does
   not see yet gives an entry that the marker ignores. */
static void aihc_shade_old(AihcCapability *capability, AihcValue *value) {
  value = aihc_untag_pointer(value);
  if (value == NULL) {
    return;
  }
  AihcMarkBuffer *buffer = &aihc_mark_buffers[capability->index];
  AihcRegionLocation location = aihc_region_location(value);
  if (aihc_marker_split && location.kind != AIHC_REGION_STACK &&
      location.kind != AIHC_REGION_NURSERY && !aihc_object_is_shared(value)) {
    /* The marker does not mark a private object. Before the local mark of
       the cycle, that mark must scan the object: the store that deletes
       it can be the last reference to a shared object of the snapshot. */
    if (aihc_marks_object(value) &&
        aihc_local_done[capability->index] != capability->machine->gen2_epoch) {
      aihc_value_worklist_push(&aihc_local_pending[capability->index], value);
    }
    return;
  }
  switch (location.kind) {
  case AIHC_REGION_GEN2: {
    AihcSegment *segment = location.base;
    if (__atomic_load_n(&segment->epoch, __ATOMIC_ACQUIRE) ==
            capability->machine->gen2_epoch &&
        aihc_segment_test(segment, aihc_segment_slot_of(segment, value))) {
      return;
    }
    aihc_mark_buffer_push(buffer, (uintptr_t)value);
    return;
  }
  case AIHC_REGION_COMPACT:
    /* The marker marks the block of the owner of the compact region. */
    if ((aihc_pinned_block_of(aihc_compact_owner(value))->bytes &
         AIHC_PINNED_CYCLE_MARK) == 0) {
      aihc_mark_buffer_push(buffer, (uintptr_t)value);
    }
    return;
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    if (aihc_pinned_generation(aihc_pinned_block_of(value)) == 2) {
      aihc_mark_buffer_push(buffer, (uintptr_t)value);
    }
    return;
  case AIHC_REGION_OUTSIDE:
    if (!aihc_outside_is_pinned(value) ||
        aihc_pinned_generation(aihc_pinned_block_of(value)) == 2) {
      aihc_mark_buffer_push(buffer, (uintptr_t)value);
    }
    return;
  case AIHC_REGION_STACK:
    if (buffer->frame_count == buffer->frame_capacity) {
      buffer->frames = aihc_worklist_grow(
          buffer->frames, &buffer->frame_capacity, sizeof(*buffer->frames));
    }
    buffer->frames[buffer->frame_count++] = value;
    return;
  default:
    return;
  }
}

static AihcSlot aihc_shade_slot(AihcSlot slot, void *opaque_capability) {
  aihc_shade_old(opaque_capability, (AihcValue *)(uintptr_t)slot);
  return slot;
}

/* Shade a static reference table: put it in the buffer, when aihc_walk_srt
   puts it on the list of the marker. A table that the cycle walked needs
   no entry. */
static void aihc_shade_srt(AihcCapability *capability, const AihcSrt *srt) {
  if (srt == NULL || __atomic_load_n(&srt->walked, __ATOMIC_RELAXED) != NULL) {
    return;
  }
  aihc_mark_buffer_push(&aihc_mark_buffers[capability->index],
                        (uintptr_t)srt | AIHC_MARK_BUFFER_SRT);
}

/* The deletion barrier: before a store into an old object, the old values
   of its pointer fields are shaded, so the snapshot of the cycle keeps
   what the store deletes. A thunk update deletes every field at once.

   The barrier of an update holds no lock, so another worker can claim the
   thunk now. The header is thus loaded one time, and it is an acquire load:
   the state Claimed then publishes the owner in field zero. In the state
   Claiming, field zero is in transition and can be null. A claim deletes only
   a free variable in field zero, and it shades that variable first. An update
   shades the fields before it takes the state. Thus that state has the fields
   of the state Thunk. Another worker can store field zero now, so its load is
   atomic. */
static void aihc_shade_fields(AihcCapability *capability, AihcValue *object) {
  if (!aihc_marks_object(object)) {
    return;
  }
  aihc_shade_object(capability, object);
}

/* Shade the old referents of an object of any generation. */
static void aihc_shade_object(AihcCapability *capability, AihcValue *object) {
  AihcSlot header = __atomic_load_n(&object->header, __ATOMIC_ACQUIRE);
  const AihcInfo *info = aihc_header_info_table(header);
  AihcObjectKind kind = info->object_kind;
  if (kind == AIHC_OBJECT_NODE || kind == AIHC_OBJECT_CLOSURE ||
      kind == AIHC_OBJECT_THUNK) {
    /* The fields that aihc_mark_plain_object marks. */
    uint64_t first = 0;
    if ((header & AIHC_HEADER_TAG_MASK) == AIHC_HEADER_EVALUATING) {
      AihcSlot field = __atomic_load_n(&object->fields[0], __ATOMIC_ACQUIRE);
      aihc_shade_old(capability, (AihcValue *)(uintptr_t)field);
      if (aihc_thunk_is_evaluated(object)) {
        return;
      }
      first = 1;
    }
    /* A thunk update deletes the code of the thunk as well. The code
       reaches static objects through its table, and the objects that the
       code made after the snapshot can name them, so the table is shaded
       too. After the update, the marker finds an indirection, which has no
       table. */
    aihc_shade_srt(capability, aihc_object_srt(info, object));
    const uint8_t *pointers = info->field_is_pointer;
    if (pointers != NULL) {
      for (uint64_t index = first; index < info->field_count; ++index) {
        if (pointers[index]) {
          AihcSlot field =
              __atomic_load_n(&object->fields[index], __ATOMIC_ACQUIRE);
          aihc_shade_old(capability, (AihcValue *)(uintptr_t)field);
        }
      }
    }
    return;
  }
  if (aihc_visit_runtime_object(object, aihc_shade_slot, capability)) {
    return;
  }
  aihc_shade_srt(capability, aihc_object_srt(info, object));
  aihc_visit_plain_fields(object, aihc_shade_slot, capability);
}

static void aihc_shade_elements(AihcCapability *capability, AihcValue *array,
                                uint64_t first, uint64_t end) {
  if (!aihc_marks_object(array) ||
      aihc_value_kind(array) != AIHC_OBJECT_ARRAY) {
    return;
  }
  uint64_t length = aihc_array_length(array);
  if (end > length) {
    end = length;
  }
  AihcSlot *elements = aihc_array_elements(array);
  for (uint64_t index = first; index < end; ++index) {
    aihc_shade_old(capability, (AihcValue *)(uintptr_t)elements[index]);
  }
}

/* The mark lock of a stack. A holder does bounded work, and only the
   capability that runs the stack and a holder of the heap lock take it,
   so the wait is short. */
static void aihc_stack_mark_lock(AihcStack *stack) {
  unsigned spins = 0;
  while (__atomic_exchange_n(&stack->mark_lock, 1, __ATOMIC_ACQUIRE) != 0) {
    if (++spins >= 1024) {
      aihc_host_sleep_ns(1000);
      spins = 0;
    }
  }
}

static void aihc_stack_mark_unlock(AihcStack *stack) {
  __atomic_store_n(&stack->mark_lock, 0, __ATOMIC_RELEASE);
}

/* Mark the entries of a buffer. The caller holds the marker flag, or it
   leads a stop. Returns whether the buffer had an entry. */
static int aihc_mark_buffer_mark(AihcCapability *capability,
                                 AihcMarkBuffer *buffer) {
  size_t count = buffer->count;
  for (size_t index = 0; index < count; ++index) {
    uintptr_t item = buffer->items[index];
    if ((item & AIHC_MARK_BUFFER_SRT) != 0) {
      aihc_walk_srt((const AihcSrt *)(item & ~AIHC_MARK_BUFFER_SRT));
    } else {
      aihc_mark_old(capability, (AihcValue *)item);
    }
  }
  buffer->count = 0;
  return count != 0;
}

/* Mark the entries of the buffer of each capability. The caller leads a
   stop, so no capability writes its buffer. Returns whether a buffer had
   an entry. */
static int aihc_mark_buffers_mark(AihcCapability *capability) {
  int marked = 0;
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    marked |= aihc_mark_buffer_mark(capability, &aihc_mark_buffers[index]);
  }
  marked |= aihc_mark_buffer_mark(capability, &aihc_mark_handoff);
  marked |= aihc_mark_buffer_mark(capability, &aihc_mark_handoff_taken);
  return marked;
}

static void aihc_mark_buffers_clear(void) {
  for (uint64_t index = 0; index < AIHC_CAPABILITY_MAX; ++index) {
    aihc_mark_buffers[index].count = 0;
    aihc_mark_buffers[index].frame_count = 0;
  }
  aihc_mark_handoff.count = 0;
  aihc_mark_handoff_taken.count = 0;
}

/* The end of a shade. A shade finds a frame seldom, and its buffer is long
   seldom, so this function takes the heap lock seldom. A frame of a stack
   that another capability released is not live. The test only reads the
   stack, and the scan locks a live stack. */
static void aihc_shade_finish(AihcCapability *capability) {
  AihcMarkBuffer *buffer = &aihc_mark_buffers[capability->index];
  if (buffer->frame_count == 0 && buffer->count < AIHC_MARK_BUFFER_FLUSH) {
    return;
  }
  AihcMachine *machine = capability->machine;
  aihc_heap_lock(machine);
  while (buffer->frame_count != 0) {
    AihcValue *frame = buffer->frames[--buffer->frame_count];
    if (!aihc_frame_is_live(capability, frame)) {
      continue;
    }
    AihcStack *stack = aihc_stack_chunk_of(frame)->stack;
    aihc_stack_mark_lock(stack);
    aihc_shade_frames(capability, frame);
    aihc_stack_mark_unlock(stack);
  }
  int wake = 0;
  if (buffer->count >= AIHC_MARK_BUFFER_FLUSH) {
    if (__atomic_exchange_n(&aihc_marker_busy, 1, __ATOMIC_SEQ_CST) == 0) {
      (void)aihc_mark_buffer_mark(capability, buffer);
      wake = aihc_marker_flag_release();
    } else {
      /* The marker thread or another capability marks now. It marks the
         entries later. */
      for (size_t index = 0; index < buffer->count; ++index) {
        aihc_mark_buffer_push(&aihc_mark_handoff, buffer->items[index]);
      }
      buffer->count = 0;
    }
  }
  aihc_heap_unlock(machine);
  if (wake) {
    aihc_marker_wake_up();
  }
}

static AihcSlot aihc_snapshot_root(AihcSlot slot, void *opaque_machine) {
  AihcCapability *capability = opaque_machine;
  AihcValue *value = aihc_untag(slot);
  if (value != NULL && aihc_region_kind(value) == AIHC_REGION_STACK) {
    /* A root names a live frame: the top frame of the running stack, or
       a frame below it. */
    aihc_mark_frames(capability, value);
  } else {
    aihc_mark_old(capability, value);
  }
  return slot;
}

/* Scan one young object at the snapshot: its old referents and the static
   objects its code reaches. */
static void aihc_mark_young_object(AihcCapability *capability,
                                   AihcValue *object) {
  if (aihc_mark_plain_object(capability, object) ||
      aihc_visit_runtime_object(object, aihc_mark_slot, capability)) {
    return;
  }
  aihc_walk_srt(aihc_object_srt(aihc_value_info_table(object), object));
  aihc_visit_plain_fields(object, aihc_mark_slot, capability);
}

/* Scan the objects of one object range at the snapshot. */
static void aihc_mark_range(AihcCapability *capability, uint8_t *start,
                            uint8_t *end) {
  uint8_t *cursor = start;
  while (cursor < end) {
    AihcValue *object = (AihcValue *)cursor;
    if (object->header == 0) {
      cursor += sizeof(AihcSlot);
      continue;
    }
    aihc_mark_young_object(capability, object);
    cursor += sizeof(AihcSlot) * aihc_value_words(object);
  }
}

/* Mark each gen2 copy that a copy table names. */
static void aihc_mark_copies(AihcCapability *capability,
                             const AihcCopyTable *table) {
  for (size_t slot = 0; table->count != 0 && slot < table->capacity; ++slot) {
    if (table->originals[slot] != NULL) {
      aihc_mark_old(capability, table->copies[slot]);
    }
  }
}

/* Scan the local heap of one capability for the snapshot: its gen1, its
   nursery, and its young fixed blocks. The caller leads a stop. */
static void aihc_snapshot_scan(AihcCapability *capability,
                               AihcCapability *other) {
  for (const AihcHeapBlock *block = other->gen1.first; block != NULL;
       block = block->link) {
    aihc_mark_range(capability, block->start, block->next);
  }
  /* After a local collection, the nursery of another capability holds
     young objects, which the snapshot scans as it scans gen1. */
  aihc_mark_range(capability, other->heap_start, other->heap_next);
  /* A young block is only on a young list. */
  for (AihcPinnedBlock *block =
           aihc_pinned_list(capability->machine, other->index);
       block != NULL; block = block->next) {
    if (aihc_pinned_generation(block) < 2) {
      aihc_mark_young_object(capability, (AihcValue *)block->object);
    }
  }
}

/* Take the snapshot of a cycle at the end of a collection that copied gen1
   into gen2. With ragged, the snapshot does not scan the local heap of a
   capability that is not the leader. See "The snapshot of the local
   heaps". The roots and the top chunk of each stack are scanned at
   once, which is bounded. Lower chunks are deferred. The young objects
   that exist at the snapshot are scanned as roots too: the survivors of
   the nursery, which the collection put in gen1, and the pinned blocks
   that are still young. They are older than the snapshot, but the barrier
   does not shade young objects, so they are scanned now. The work is
   bounded by the nursery size. */
static void aihc_cycle_start(AihcCapability *capability, uint64_t root_count,
                             AihcSlot *roots, const AihcSrt *srt, int ragged) {
  AihcMachine *machine = capability->machine;
  machine->gen2_cycle_full = 0;
  aihc_gen2_begin_marking(capability);
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (ragged && other != capability) {
      /* The capability takes this part of the snapshot. See "The snapshot
         of the local heaps". */
      __atomic_store_n(&aihc_snapshot_pending[index], 1, __ATOMIC_RELEASE);
      continue;
    }
    aihc_snapshot_scan(capability, other);
  }
  aihc_visit_roots(capability, root_count, roots, aihc_snapshot_root,
                   capability);
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (other != capability) {
      aihc_visit_roots(other, 0, NULL, aihc_snapshot_root, capability);
    }
  }
  aihc_walk_srt(srt);
  for (size_t index = 0; index < aihc_kept_caf_count; ++index) {
    aihc_mark_old(capability, aihc_kept_cafs[index]);
  }
  if (aihc_local_old) {
    /* A publish that stopped left shared objects for its next step. The
       local mark of the owner scans their fields, so the cycle must not
       free them. */
    for (uint64_t index = 0; index < machine->capability_count; ++index) {
      const AihcValueWorklist *pending =
          &aihc_gc_works[machine->capabilities[index]->index].promote_pending;
      for (size_t item = 0; item < pending->count; ++item) {
        aihc_mark_old(capability, pending->items[item]);
      }
    }
  }
  /* A copy in a copy table can have no other reference yet. A later
     promotion or collection can give it one, so the cycle keeps it. A copy
     that a promotion makes in the cycle is black. */
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcGcWork *work =
        &aihc_gc_works[machine->capabilities[index]->index];
    aihc_mark_copies(capability, &work->promoted_nursery);
    aihc_mark_copies(capability, &work->promoted_gen1);
  }
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    for (AihcForeignFrame *frame = machine->capabilities[index]->foreign_frames;
         frame != NULL; frame = frame->previous) {
      aihc_walk_srt(frame->srt);
    }
  }
  for (AihcStack *stack = capability->machine->stacks; stack != NULL;
       stack = stack->next) {
    if (aihc_running_capability(capability->machine, stack) == NULL &&
        stack->top != NULL) {
      aihc_mark_frames(capability, stack->top);
    }
  }
}

/* Drop the remembered set entries of heap objects the cycle did not mark.
   A dead old object stays in the set while its referents are younger than
   it is, and the cycle frees it, so the next collection must not scan it.
   A static object keeps its entry: it is never freed, and its entry keeps a
   young value that an update after the snapshot gave it alive and in place
   until the value is old. */
static void aihc_remembered_purge(AihcCapability *capability) {
  AihcGcContext context = {.capability = capability,
                           .collected = 2,
                           .finishing = 1,
                           .work = &aihc_gc_works[capability->index]};
  uint64_t kept = 0;
  for (uint64_t index = 0; index < capability->remembered_count; ++index) {
    AihcValue *object = aihc_untag_pointer(capability->remembered[index]);
    int live;
    switch (aihc_region_kind(object)) {
    case AIHC_REGION_GEN2:
      live = aihc_gen2_marked(capability, object) ||
             (aihc_marker_split && !aihc_object_is_shared(object));
      break;
    case AIHC_REGION_LARGE:
    case AIHC_REGION_PINNED:
      live = aihc_pinned_live(&context, aihc_pinned_block_of(object));
      break;
    case AIHC_REGION_OUTSIDE:
      live = !aihc_outside_is_pinned(object) ||
             aihc_pinned_live(&context, aihc_pinned_block_of(object));
      break;
    default:
      live = 1;
      break;
    }
    if (live) {
      capability->remembered[kept++] = object;
    }
  }
  capability->remembered_count = kept;
  aihc_remembered_recent_clear(capability);
}

/* The key of a weak object of the old list at the end of a cycle, or null
   when the cycle did not mark it. A young key and a static key are live: the
   young collections decide about a young key. */
static AihcValue *aihc_weak_key_marked(AihcCapability *capability,
                                       AihcValue *key) {
  if (key == NULL) {
    return NULL;
  }
  if (aihc_weak_generation(capability->machine, key) != 2) {
    return key;
  }
  AihcGcContext context = {.capability = capability,
                           .collected = 2,
                           .finishing = 1,
                           .work = &aihc_gc_works[capability->index]};
  return aihc_live_value(&context, key);
}

/* Mark a weak object and its fields. */
static void aihc_weak_mark(AihcCapability *capability, AihcWeak *weak) {
  aihc_mark_old(capability, (AihcValue *)weak);
  if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE) {
    aihc_mark_old(capability, aihc_untag(weak->value));
  }
  aihc_mark_old(capability, aihc_untag(weak->finalizer));
  aihc_mark_old(capability, aihc_untag(weak->foreign_finalizers));
}

/* Whether the marker has work. */
static int aihc_mark_work_pending(const AihcMachine *machine) {
  if (aihc_mark_stack.count != 0 || aihc_srt_worklist.count != 0 ||
      aihc_mark_rescan.count != 0) {
    return 1;
  }
  for (const AihcStack *stack = machine->stacks; stack != NULL;
       stack = stack->next) {
    if (stack->pending_count != 0) {
      return 1;
    }
  }
  return 0;
}

/* One pass of the weak work of a cycle, when the other mark work is done.
   The result is not zero when the pass gave more mark work or made a weak
   object dead, and the caller then marks again.

   The pass keeps the weak objects of the young lists and of the queues, with
   their fields: the young collections decide about the keys of the young
   lists. A young collection finds a gen2 key live, thus the pass also keeps
   the keys of the young lists. It marks each weak object of the old list whose
   key is marked, with its fields. When no new mark work comes from this, each
   weak object of the old list whose key is not marked is dead: its finalizers
   are marked. aihc_weak_cycle_finish then clears it.

   A key that is not marked at the end was not reachable at the snapshot and
   is older than the snapshot, so no mutator can reach it again. deRefWeak#
   and finalizeWeak# shade what they give to the mutator during a cycle,
   because a store into a young object takes no deletion barrier. */
static int aihc_weak_cycle_step(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcCapability *each = machine->capabilities[index];
    for (unsigned list = 0; list < 2; ++list) {
      for (AihcWeak *weak = each->weak_young[list]; weak != NULL;
           weak = weak->link) {
        aihc_weak_mark(capability, weak);
        if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE) {
          aihc_mark_old(capability, weak->key);
        }
      }
    }
    for (uint64_t item = 0; item < each->weak_queue_count; ++item) {
      aihc_weak_mark(capability, each->weak_queue[item]);
    }
  }
  for (AihcWeak *weak = machine->weak_old; weak != NULL; weak = weak->link) {
    if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE &&
        aihc_weak_key_marked(capability, weak->key) != NULL) {
      aihc_weak_mark(capability, weak);
    }
  }
  if (aihc_mark_work_pending(machine)) {
    return 1;
  }
  int dead = 0;
  for (AihcWeak *weak = machine->weak_old; weak != NULL; weak = weak->link) {
    if ((weak->state & AIHC_WEAK_STATE_MASK) != AIHC_WEAK_LIVE ||
        aihc_weak_key_marked(capability, weak->key) != NULL) {
      continue;
    }
    weak->state =
        (weak->state & ~(uint64_t)AIHC_WEAK_STATE_MASK) | AIHC_WEAK_DEAD;
    if ((weak->state & AIHC_WEAK_HAS_FINALIZER) != 0) {
      aihc_weak_mark(capability, weak);
    }
    dead = 1;
  }
  return dead;
}

/* The end of the weak work of a cycle: rebuild the old list, and put the
   dead weak objects with finalizers on the queue. A dead weak object
   without finalizers becomes finalized. */
static void aihc_weak_cycle_finish(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  AihcWeak *weak = machine->weak_old;
  machine->weak_old = NULL;
  AihcWeak **tail = &machine->weak_old;
  while (weak != NULL) {
    AihcWeak *next = weak->link;
    switch (weak->state & AIHC_WEAK_STATE_MASK) {
    case AIHC_WEAK_LIVE:
      weak->key = aihc_weak_key_marked(capability, weak->key);
      weak->link = NULL;
      *tail = weak;
      tail = &weak->link;
      break;
    case AIHC_WEAK_DEAD:
      if ((weak->state & AIHC_WEAK_HAS_FINALIZER) != 0) {
        AihcCapability *target = capability;
        if (aihc_marker_split && aihc_region_kind(weak) == AIHC_REGION_GEN2 &&
            !aihc_object_is_shared((AihcValue *)weak)) {
          /* The finalizers of a private weak object are private objects
             of its owner. */
          target = machine->capabilities[aihc_segment_of(weak)->owner];
        }
        aihc_weak_clear(weak, AIHC_WEAK_DEAD);
        aihc_weak_enqueue(target, weak, 0);
      } else {
        aihc_weak_clear(weak, AIHC_WEAK_FINALIZED);
      }
      break;
    default:
      weak->state &= ~(uint64_t)AIHC_WEAK_ON_OLD_LIST;
      break;
    }
    weak = next;
  }
}

/* Put the segments that the cycle could fill on the unswept lists. */
static void aihc_gen2_end_reuse(const AihcMachine *machine) {
  aihc_gen2_lock_acquire();
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    AihcSizeClass *class = &aihc_size_classes[index];
    for (uint64_t each = 0; each < machine->capability_count; ++each) {
      AihcSegment *segment = aihc_gen2_current[each][index];
      if (segment != NULL && segment->reused) {
        aihc_gen2_current[each][index] = NULL;
        segment->unswept = 1;
        segment->link = class->unswept;
        class->unswept = segment;
      }
    }
    while (class->available != NULL) {
      AihcSegment *segment = class->available;
      class->available = segment->link;
      segment->unswept = 1;
      segment->link = class->unswept;
      class->unswept = segment;
    }
  }
  aihc_gen2_lock_release();
}

/* End the cycle: drop the weak references to unmarked objects, free the
   unmarked gen2 blocks, and hand the segments to the lazy sweep. */
static void aihc_cycle_finish(AihcCapability *capability) {
  AihcGcContext context = {.capability = capability,
                           .collected = 2,
                           .finishing = 1,
                           .work = &aihc_gc_works[capability->index]};
  /* A local collection empties only the remembered set of its own
     capability, so every set can name an object that the cycle frees. */
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    aihc_remembered_purge(capability->machine->capabilities[index]);
  }
  aihc_weak_cycle_finish(capability);
  aihc_update_stable_names(&context);
  aihc_sweep_stacks(&context);
  aihc_sweep_pinned_cycle(capability);
  for (AihcStack *stack = capability->machine->stacks; stack != NULL;
       stack = stack->next) {
    stack->pending_count = 0;
  }
  aihc_clear_srt_stamps();
  aihc_gen2_end_reuse(capability->machine);
  capability->machine->gen2_cycle_active = 0;
  capability->machine->gen2.bytes = capability->machine->gen2_marked_bytes;
  uint64_t kept_before = capability->machine->gen2_kept_bytes;
  capability->machine->gen2_kept_bytes = aihc_gen2_bytes(capability);
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  if (capability->machine->gen2_cycle_full) {
    capability->machine->gen2_exact_bytes =
        capability->machine->gen2_kept_bytes;
    if (aihc_cycle_before_full) {
      ++profile->exact_count;
      profile->exact_before_bytes += kept_before;
      profile->exact_live_bytes += capability->machine->gen2_kept_bytes;
    }
    aihc_cycle_before_full = 0;
  } else {
    ++profile->cycle_count;
    profile->cycle_start_bytes += capability->machine->gen2_cycle_start_bytes;
    profile->cycle_promoted_bytes +=
        aihc_gen2_copied_bytes(capability->machine) - aihc_cycle_copied_start;
    profile->cycle_kept_bytes += capability->machine->gen2_kept_bytes;
    aihc_cycle_before_full = 1;
  }
  capability->machine->gc_marked_bytes +=
      capability->machine->gen2_marked_bytes;
  /* The factor is at most AIHC_GEN2_FACTOR_MAX, so the product fits when
     the bytes leave the top bits clear. A check against a quotient would
     become a wide multiply that the wasm32 link does not provide. The
     limit grows from the live gen2 fixed blocks too, because the gen2 test
     counts them. */
  uint64_t limit = aihc_gen2_bytes(capability);
  if (limit > (UINT64_MAX >> AIHC_GEN2_FACTOR_BITS)) {
    limit = UINT64_MAX;
  } else {
    limit *= capability->machine->gen2_factor;
  }
  capability->machine->gen2_limit_bytes =
      limit < AIHC_GEN2_MINIMUM_BYTES ? AIHC_GEN2_MINIMUM_BYTES : limit;
  if (capability->machine->gc_full_count == UINT64_MAX) {
    aihc_fail("collection counter overflow");
  }
  ++capability->machine->gc_full_count;
  if (aihc_memory_log_enabled) {
    aihc_memory_log_cycle(capability->machine);
  }
}

/* The local collection of the private old space.

   In the local old space mode with several capabilities, the marker of the
   gen2 cycle marks the shared objects only. Each capability marks its
   private old objects itself, while the other capabilities run. A private
   object is in a segment that its capability fills, and only that
   capability reaches it. Thus the mark needs the roots of the capability
   alone, and it takes a lock only for the lists of the machine.

   The mark gives two results. The first is the local sweep: a private
   slot of a segment of the capability that has no local mark is free. The
   second is for an active gen2 cycle: the mark shades each shared object
   that a private object names. These objects are the roots that the
   private space gives to the cycle. A cycle ends only after each
   capability did this mark for its epoch.

   Between the snapshot of a cycle and the local mark of a capability,
   three barriers keep the snapshot. A store that deletes a private object
   puts that object on the pending list, and the local mark scans it. A
   store of a shared value into a shared object shades the value. A publish
   shades the shared objects that it reaches.

   The mark does not free a private fixed block. It gives each one that it
   reaches the mark of the cycle, and the end of the cycle frees the
   others. It keeps each weak object and each key that are private. */
typedef struct {
  AihcMachine *machine;
  /* The capability whose private objects the mark keeps. */
  AihcCapability *owner;
  /* The capability that runs the mark. Its mark buffer gets the shades. */
  AihcCapability *actor;
  uint64_t epoch;
  /* A gen2 cycle is active, so the shared referents are shaded. */
  int shade;
  /* The actor leads a stop and holds the heap lock, so it marks the
     shared referents at once. */
  int direct;
  AihcValueWorklist stack;
  /* The caller holds the object lock, so the trace takes no heap lock. */
  int locked;
  /* The private fixed blocks and the frames that the mark reached. */
  AihcAddressSet seen;
  /* The static objects that the mark shaded last. */
  AihcValue *statics[1024];
} AihcLocalMark;

static void aihc_local_shade(AihcLocalMark *mark, AihcValue *value) {
  if (!mark->shade) {
    return;
  }
  if (mark->direct) {
    aihc_mark_old(mark->actor, value);
    return;
  }
  if (aihc_region_kind(value) == AIHC_REGION_OUTSIDE &&
      !aihc_outside_is_pinned(value)) {
    /* Many objects name the same static objects. */
    AihcValue **cached = &mark->statics[((uintptr_t)value >> 4) & 1023U];
    if (*cached == value) {
      return;
    }
    *cached = value;
  }
  aihc_shade_old(mark->actor, value);
}

static void aihc_local_shade_srt(AihcLocalMark *mark, const AihcSrt *srt) {
  if (!mark->shade || srt == NULL) {
    return;
  }
  if (mark->direct) {
    aihc_walk_srt(srt);
  } else {
    aihc_shade_srt(mark->actor, srt);
  }
}

static void aihc_local_frames(AihcLocalMark *mark, AihcValue *frame);

static void aihc_local_fixed(AihcLocalMark *mark, AihcValue *value) {
  AihcPinnedBlock *block = aihc_pinned_block_of(value);
  if (aihc_pinned_generation(block) < 2) {
    /* The roots of the mark hold each young block. */
    return;
  }
  if ((__atomic_load_n(&block->bytes, __ATOMIC_RELAXED) & AIHC_PINNED_SHARED) !=
      0) {
    aihc_local_shade(mark, value);
    return;
  }
  if (!aihc_address_set_insert(&mark->seen, value)) {
    return;
  }
  if (mark->shade) {
    __atomic_fetch_or(&block->bytes, AIHC_PINNED_CYCLE_MARK, __ATOMIC_RELAXED);
  }
  aihc_value_worklist_push(&mark->stack, value);
}

/* Mark one value. The pointer can carry a tag. */
static void aihc_local_value(AihcLocalMark *mark, AihcValue *value) {
  value = aihc_untag_pointer(value);
  if (value == NULL) {
    return;
  }
  AihcRegionLocation location = aihc_region_location(value);
  switch (location.kind) {
  case AIHC_REGION_GEN2: {
    AihcSegment *segment = location.base;
    uint32_t slot = aihc_segment_slot_of(segment, value);
    uint64_t bit = UINT64_C(1) << (slot & 63U);
    if ((__atomic_load_n(&segment->shared[slot >> 6], __ATOMIC_RELAXED) &
         bit) != 0) {
      aihc_local_shade(mark, value);
      return;
    }
    if (segment->owner != mark->owner->index) {
      aihc_fail("a capability reached a private object of another capability");
    }
    if (segment->local_epoch != mark->epoch) {
      memset(segment->local, 0, sizeof(segment->local));
      segment->local_epoch = mark->epoch;
    }
    if ((segment->local[slot >> 6] & bit) != 0) {
      return;
    }
    segment->local[slot >> 6] |= bit;
    __builtin_prefetch(value);
    aihc_value_worklist_push(&mark->stack, value);
    return;
  }
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    aihc_local_fixed(mark, value);
    return;
  case AIHC_REGION_OUTSIDE:
    if (aihc_outside_is_pinned(value)) {
      aihc_local_fixed(mark, value);
    } else {
      aihc_local_shade(mark, value);
    }
    return;
  case AIHC_REGION_COMPACT:
    aihc_local_shade(mark, value);
    return;
  case AIHC_REGION_STACK:
    if (aihc_frame_is_live(mark->owner, value)) {
      aihc_local_frames(mark, value);
    }
    return;
  default:
    /* A nursery object is a root of the mark. */
    return;
  }
}

static AihcSlot aihc_local_slot(AihcSlot slot, void *opaque) {
  aihc_local_value(opaque, (AihcValue *)(uintptr_t)slot);
  return slot;
}

/* Mark the referents of the frames of a stack from a frame down. */
static void aihc_local_frames(AihcLocalMark *mark, AihcValue *frame) {
  while (frame != NULL && aihc_region_kind(frame) == AIHC_REGION_STACK) {
    if (!aihc_address_set_insert(&mark->seen, frame)) {
      return;
    }
    const AihcInfo *info = aihc_frame_info_table(frame);
    aihc_local_shade_srt(mark, info->srt);
    if (info->frame_kind == AIHC_FRAME_STOP || info->field_count == 0) {
      return;
    }
    const uint8_t *pointers = info->field_is_pointer;
    for (uint64_t index = 1; pointers != NULL && index < info->field_count;
         ++index) {
      if (pointers[index] && frame->fields[index] != 0) {
        aihc_local_value(mark, (AihcValue *)(uintptr_t)frame->fields[index]);
      }
    }
    frame = aihc_untag(frame->fields[0]);
  }
}

static AihcSlot aihc_local_root(AihcSlot slot, void *opaque) {
  AihcLocalMark *mark = opaque;
  AihcValue *value = aihc_untag(slot);
  if (value != NULL && aihc_region_kind(value) == AIHC_REGION_STACK) {
    aihc_local_frames(mark, value);
  } else {
    aihc_local_value(mark, (AihcValue *)(uintptr_t)slot);
  }
  return slot;
}

/* Mark the referents of one object, as the marker of the cycle scans it. A
   weak object of the old list keeps nothing here: aihc_local_weaks decides
   about its key. Each other weak object keeps its key. */
static void aihc_local_scan(AihcLocalMark *mark, AihcValue *object) {
  AihcObjectKind kind = aihc_value_kind(object);
  if (kind == AIHC_OBJECT_WEAK) {
    AihcWeak *weak = (AihcWeak *)object;
    if (!mark->direct && (weak->state & AIHC_WEAK_ON_OLD_LIST) != 0) {
      return;
    }
    aihc_local_value(mark, weak->key);
    aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->value);
    aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->finalizer);
    aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->foreign_finalizers);
    return;
  }
  if (kind == AIHC_OBJECT_NODE || kind == AIHC_OBJECT_CLOSURE ||
      kind == AIHC_OBJECT_THUNK || kind == AIHC_OBJECT_BLACKHOLE) {
    const AihcInfo *info = aihc_value_info_table(object);
    if (kind == AIHC_OBJECT_BLACKHOLE) {
      aihc_local_value(mark, (AihcValue *)(uintptr_t)object->fields[0]);
      if (aihc_thunk_is_evaluated(object)) {
        return;
      }
    }
    aihc_local_shade_srt(mark, aihc_object_srt(info, object));
    const uint8_t *pointers = info->field_is_pointer;
    if (pointers != NULL) {
      for (uint64_t index = 0; index < info->field_count; ++index) {
        if (pointers[index]) {
          aihc_local_value(mark, (AihcValue *)(uintptr_t)object->fields[index]);
        }
      }
    }
    return;
  }
  if (aihc_visit_runtime_object(object, aihc_local_slot, mark)) {
    return;
  }
  aihc_local_shade_srt(mark,
                       aihc_object_srt(aihc_value_info_table(object), object));
  aihc_visit_plain_fields(object, aihc_local_slot, mark);
}

/* Whether a weak object of a list of the machine is a private object of
   the owner. */
static int aihc_local_owns(const AihcLocalMark *mark, const AihcValue *value) {
  return value != NULL && aihc_region_kind(value) == AIHC_REGION_GEN2 &&
         !aihc_object_is_shared(value) &&
         aihc_segment_of(value)->owner == mark->owner->index;
}

/* Mark the roots of the private space of the owner. The caller holds the
   object lock, or it leads a stop. */
static void aihc_local_roots(AihcLocalMark *mark, uint64_t root_count,
                             AihcSlot *roots) {
  AihcMachine *machine = mark->machine;
  AihcCapability *owner = mark->owner;
  AihcGcWork *work = &aihc_gc_works[owner->index];
  aihc_visit_local_roots(owner, root_count, roots, aihc_local_root, mark);
  for (const AihcStack *stack = machine->stacks; stack != NULL;
       stack = stack->next) {
    /* The roots of the capability give the frames of its stack in
       operation, and the top of that stack is stale. A thread that a push
       moved keeps the chunks of its first capability, so the test reads
       the capability of the thread. */
    if (stack->top != NULL && aihc_running_capability(machine, stack) == NULL &&
        stack->thread->capability == owner->index) {
      aihc_local_frames(mark, stack->top);
    }
  }
  /* The objects that a stopped publish did not visit. The values that
     wait for a publish after a collection are not roots here: the publish
     comes directly after that collection, and a collection that has no
     publish after it leaves stale values in the list. */
  for (size_t index = 0; index < work->promote_pending.count; ++index) {
    aihc_local_scan(mark, work->promote_pending.items[index]);
  }
  AihcValueWorklist *pending = &aihc_local_pending[owner->index];
  for (size_t index = 0; index < pending->count; ++index) {
    aihc_local_value(mark, pending->items[index]);
  }
  pending->count = 0;
  for (unsigned list = 0; list < 2; ++list) {
    for (AihcWeak *weak = owner->weak_young[list]; weak != NULL;
         weak = weak->link) {
      aihc_local_value(mark, (AihcValue *)weak);
    }
  }
  for (uint64_t index = 0; index < owner->weak_queue_count; ++index) {
    aihc_local_value(mark, (AihcValue *)owner->weak_queue[index]);
  }
  /* The young objects are roots: the fixed blocks, and the nursery when a
     collection did not empty it. */
  for (AihcPinnedBlock *block = aihc_pinned_list(machine, owner->index);
       block != NULL; block = block->next) {
    if (aihc_pinned_generation(block) < 2) {
      aihc_local_scan(mark, (AihcValue *)block->object);
    }
  }
  uint8_t *cursor = owner->heap_start;
  while (cursor < owner->heap_next) {
    AihcValue *object = (AihcValue *)cursor;
    if (object->header == 0) {
      cursor += sizeof(AihcSlot);
      continue;
    }
    aihc_local_scan(mark, object);
    cursor += sizeof(AihcSlot) * aihc_value_words(object);
  }
}

/* The weak objects of the old list, for a mark in a stop. Each one keeps
   its key, because that mark has no sweep. */
static void aihc_local_weak_roots(AihcLocalMark *mark) {
  for (AihcWeak *weak = mark->machine->weak_old; weak != NULL;
       weak = weak->link) {
    if (aihc_local_owns(mark, (AihcValue *)weak)) {
      aihc_local_value(mark, (AihcValue *)weak);
    }
  }
}

static void aihc_local_trace(AihcLocalMark *mark) {
  uint64_t steps = 0;
  while (mark->stack.count != 0) {
    aihc_local_scan(mark, mark->stack.items[--mark->stack.count]);
    if (mark->shade && !mark->direct && !mark->locked &&
        (++steps & 1023U) == 0) {
      aihc_shade_finish(mark->actor);
    }
  }
}

/* Whether the local mark reached a private object of the owner. */
static int aihc_local_marked(const AihcLocalMark *mark,
                             const AihcValue *value) {
  AihcSegment *segment = aihc_segment_of(value);
  uint32_t slot = aihc_segment_slot_of(segment, value);
  return segment->local_epoch == mark->epoch &&
         ((segment->local[slot >> 6] >> (slot & 63U)) & 1U) != 0;
}

/* Decide about the private weak objects of the old list, after the trace.
   A weak object whose key is live keeps its value and its finalizers. The
   gen2 cycle decides about a key that is not a private gen2 object of the
   owner. A weak object whose key is dead becomes dead, and its finalizers
   go on the queue of the owner. The caller holds the object lock, which
   guards the old list. */
static void aihc_local_weaks(AihcLocalMark *mark) {
  AihcMachine *machine = mark->machine;
  AihcAddressSet kept = {0};
  int progressed;
  do {
    progressed = 0;
    for (AihcWeak *weak = machine->weak_old; weak != NULL; weak = weak->link) {
      if (!aihc_local_owns(mark, (AihcValue *)weak) ||
          (weak->state & AIHC_WEAK_STATE_MASK) != AIHC_WEAK_LIVE) {
        continue;
      }
      AihcValue *key = weak->key;
      while (aihc_local_owns(mark, key) && !aihc_local_marked(mark, key) &&
             aihc_follows_to_field_zero(key)) {
        key = aihc_untag(key->fields[0]);
      }
      if (aihc_local_owns(mark, key) && !aihc_local_marked(mark, key)) {
        continue;
      }
      if (!aihc_address_set_insert(&kept, (AihcValue *)weak)) {
        continue;
      }
      aihc_local_value(mark, (AihcValue *)weak);
      aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->value);
      aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->finalizer);
      aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->foreign_finalizers);
      progressed = 1;
    }
    aihc_local_trace(mark);
  } while (progressed);
  AihcWeak **link = &machine->weak_old;
  while (*link != NULL) {
    AihcWeak *weak = *link;
    if (!aihc_local_owns(mark, (AihcValue *)weak) ||
        aihc_address_set_contains(&kept, (AihcValue *)weak)) {
      link = &weak->link;
      continue;
    }
    *link = weak->link;
    if ((weak->state & AIHC_WEAK_STATE_MASK) != AIHC_WEAK_LIVE) {
      weak->state &= ~(uint64_t)AIHC_WEAK_ON_OLD_LIST;
    } else if ((weak->state & AIHC_WEAK_HAS_FINALIZER) != 0) {
      aihc_local_value(mark, (AihcValue *)weak);
      aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->finalizer);
      aihc_local_value(mark, (AihcValue *)(uintptr_t)weak->foreign_finalizers);
      aihc_weak_clear(weak, AIHC_WEAK_DEAD);
      aihc_weak_enqueue(mark->owner, weak, 0);
    } else {
      aihc_weak_clear(weak, AIHC_WEAK_FINALIZED);
    }
  }
  aihc_local_trace(mark);
  free(kept.slots);
}

/* Mark the private objects of a capability. With direct, the caller leads
   a stop and holds the heap lock. Without it, the caller is the owner, and
   it holds no lock. */
static void aihc_local_mark(AihcCapability *actor, AihcCapability *owner,
                            int direct, uint64_t root_count, AihcSlot *roots) {
  AihcMachine *machine = actor->machine;
  AihcLocalMark *mark = calloc(1, sizeof(*mark));
  if (mark == NULL) {
    aihc_fail("out of memory");
  }
  mark->machine = machine;
  mark->owner = owner;
  mark->actor = actor;
  mark->epoch = ++aihc_local_epochs[owner->index];
  mark->shade = aihc_marker_split && machine->gen2_cycle_active;
  mark->direct = direct;
  if (direct) {
    aihc_local_roots(mark, root_count, roots);
    aihc_local_weak_roots(mark);
  } else {
    aihc_object_lock(machine);
    aihc_local_roots(mark, root_count, roots);
    aihc_object_unlock(machine);
  }
  aihc_local_trace(mark);
  if (!direct) {
    aihc_object_lock(machine);
    mark->locked = 1;
    aihc_local_weaks(mark);
    mark->locked = 0;
    aihc_object_unlock(machine);
  }
  if (mark->shade) {
    __atomic_store_n(&aihc_local_done[owner->index], machine->gen2_epoch,
                     __ATOMIC_RELEASE);
  }
  free(mark->stack.items);
  free(mark->seen.slots);
  free(mark);
}

/* Free the private slots of one segment that have no local mark. The
   result is the count of the slots that became free. */
static uint32_t aihc_local_sweep_segment(AihcSegment *segment, uint64_t epoch,
                                         uint64_t *live_bytes) {
  int marked = segment->local_epoch == epoch;
  uint32_t freed = 0;
  uint32_t live = 0;
  for (size_t index = 0; index < AIHC_SEGMENT_BITMAP_WORDS; ++index) {
    uint64_t occupied = segment->occupied[index];
    uint64_t shared =
        __atomic_load_n(&segment->shared[index], __ATOMIC_RELAXED);
    uint64_t keep = occupied & (shared | (marked ? segment->local[index] : 0));
    freed += (uint32_t)__builtin_popcountll(occupied & ~keep);
    live += (uint32_t)__builtin_popcountll(keep & ~shared);
    segment->occupied[index] = keep;
  }
  if (freed != 0) {
    segment->cursor = 0;
  }
  *live_bytes += (uint64_t)live * aihc_segment_slot_bytes(segment);
  return freed;
}

/* The local sweep of a capability, after its local mark. A full segment
   that got a free slot becomes available again. */
static void aihc_local_sweep(AihcCapability *owner) {
  uint64_t epoch = aihc_local_epochs[owner->index];
  uint64_t live_bytes = 0;
  uint64_t freed_bytes = 0;
  aihc_gen2_lock_acquire();
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    AihcSizeClass *class = &aihc_size_classes[index];
    AihcSegment *lists[] = {class->available, class->unswept,
                            aihc_gen2_current[owner->index][index]};
    for (size_t list = 0; list < 3; ++list) {
      for (AihcSegment *segment = lists[list]; segment != NULL;
           segment = list == 2 ? NULL : segment->link) {
        if (segment->owner == owner->index) {
          freed_bytes +=
              (uint64_t)aihc_local_sweep_segment(segment, epoch, &live_bytes) *
              aihc_segment_slot_bytes(segment);
        }
      }
    }
    AihcSegment **link = &class->filled;
    while (*link != NULL) {
      AihcSegment *segment = *link;
      uint32_t freed = 0;
      if (segment->owner == owner->index) {
        freed = aihc_local_sweep_segment(segment, epoch, &live_bytes);
        freed_bytes += (uint64_t)freed * aihc_segment_slot_bytes(segment);
      }
      if (freed != 0) {
        *link = segment->link;
        segment->link = class->available;
        class->available = segment;
      } else {
        link = &segment->link;
      }
    }
  }
  aihc_gen2_lock_release();
  aihc_private_bytes[owner->index] = live_bytes;
  aihc_private_limit[owner->index] = live_bytes < AIHC_PRIVATE_MINIMUM_BYTES / 2
                                         ? AIHC_PRIVATE_MINIMUM_BYTES
                                         : 2 * live_bytes;
  AihcGcProfile *profile = &aihc_gc_profiles[owner->index];
  profile->local_live_bytes += live_bytes;
  profile->local_freed_bytes += freed_bytes;
}

/* Collect the private old space of the capability when its private bytes
   are at the limit, or when the active gen2 cycle waits for its mark. The
   caller is the mutator after a collection of its nursery, and it holds no
   lock. */
static void aihc_local_collect(AihcCapability *capability, uint64_t pause_ns,
                               uint64_t root_count, AihcSlot *roots,
                               const AihcSrt *srt) {
  AihcMachine *machine = capability->machine;
  if (!aihc_local_old || machine->capability_count < 2 ||
      capability->stop_depth != 0) {
    return;
  }
  if (aihc_private_limit[capability->index] == 0) {
    aihc_private_limit[capability->index] = AIHC_PRIVATE_MINIMUM_BYTES;
  }
  if (!aihc_local_owes(capability) &&
      aihc_private_bytes[capability->index] <
          aihc_private_limit[capability->index]) {
    return;
  }
  uint64_t started_ns = aihc_host_monotonic_ns();
  ++capability->profile_collecting;
  int owed = aihc_local_owes(capability);
  if (owed) {
    /* The function that runs can reach these static objects. */
    aihc_shade_srt(capability, srt);
  }
  aihc_local_mark(capability, capability, 0, root_count, roots);
  aihc_local_sweep(capability);
  if (owed) {
    /* This mark can be the last one that the end of the cycle waits for. */
    aihc_marker_wake_up();
  }
  --capability->profile_collecting;
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  uint64_t ended_ns = aihc_host_monotonic_ns();
  uint64_t local_ns = ended_ns - started_ns;
  ++profile->local_collection_count;
  profile->local_time_ns += local_ns;
  if (local_ns > profile->local_max_ns) {
    profile->local_max_ns = local_ns;
  }
  /* The pause started with the nursery collection before this one. */
  aihc_histogram_add(&profile->mutator_pause_ns, ended_ns - pause_ns);
  aihc_heap_lock(machine);
  machine->gc_time_ns += local_ns;
  if (local_ns > machine->gc_max_pause_ns) {
    machine->gc_max_pause_ns = local_ns;
  }
  aihc_heap_unlock(machine);
}

#ifndef AIHC_GC_VERIFY
/* Whether a stop can end the cycle: each capability did its local mark, or
   the wait time passed. Before that, the end of the shared mark asks for no
   stop. The caller holds the heap lock. */
static int aihc_local_marks_ready(const AihcMachine *machine) {
  if (!aihc_marker_split ||
      aihc_host_monotonic_ns() - aihc_cycle_started_ns >= AIHC_LOCAL_WAIT_NS) {
    return 1;
  }
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    if (__atomic_load_n(&aihc_local_done[machine->capabilities[index]->index],
                        __ATOMIC_ACQUIRE) != machine->gen2_epoch) {
      return 0;
    }
  }
  return 1;
}
#endif

/* The local marks that the end of a cycle needs. The caller leads a stop
   and holds the heap lock. With force, or after the wait time, the caller
   does the mark of each capability that has not done it. The result is
   one when the caller did a mark, two when the cycle must wait, and zero
   when each capability did its mark. */
static int aihc_local_marks_finish(AihcCapability *capability, int force) {
  AihcMachine *machine = capability->machine;
  if (!aihc_marker_split) {
    return 0;
  }
  int late = force || aihc_host_monotonic_ns() - aihc_cycle_started_ns >=
                          AIHC_LOCAL_WAIT_NS;
  int result = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (aihc_local_done[other->index] == machine->gen2_epoch) {
      continue;
    }
    if (!late || other == capability) {
      /* The roots of the caller are not known here, so the leader marks
         its own private objects after its next collection. */
      result = result == 1 ? 1 : 2;
      continue;
    }
    uint64_t started_ns = aihc_host_monotonic_ns();
    aihc_local_mark(capability, other, 1, 0, NULL);
    ++aihc_gc_profiles[capability->index].local_behalf_count;
    aihc_gc_profiles[capability->index].local_behalf_ns +=
        aihc_host_monotonic_ns() - started_ns;
    result = 1;
  }
  return result;
}

/* Start a cycle, and add the time to the phase of the stop. The start can
   sweep all of gen2, and the sweep adds its own time. */
static void aihc_cycle_start_timed(AihcCapability *capability,
                                   uint64_t root_count, AihcSlot *roots,
                                   const AihcSrt *srt, int ragged) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  uint64_t sweep_ns = capability->gc_sweep_time_ns;
  aihc_cycle_start(capability, root_count, roots, srt, ragged);
  aihc_stop_phase_add(capability, AIHC_STOP_PHASE_CYCLE_START,
                      aihc_host_monotonic_ns() - started_ns -
                          (capability->gc_sweep_time_ns - sweep_ns));
}

static int aihc_snapshot_resolve_all(AihcCapability *capability);

/* Do mark work up to a budget of scanned bytes, and end the cycle when
   nothing is left: the mark stack, the static reference tables, and the
   deferred frames of every stack. The result is the time of the end of
   the cycle. */
static uint64_t aihc_mark_slice_work(AihcCapability *capability,
                                     uint64_t budget) {
  uint64_t done = 0;
  aihc_remark_wanted = 0;
  /* The slice runs in a stop when the machine has workers, so no barrier
     writes a mark buffer now. */
  (void)aihc_mark_buffers_mark(capability);
  while (done < budget) {
    if (aihc_srt_worklist.count != 0) {
      const AihcSrt *srt = aihc_srt_worklist.items[--aihc_srt_worklist.count];
      for (uintptr_t index = 0; index < srt->object_count; ++index) {
        aihc_mark_old(capability, aihc_untag(srt->entries[index]));
      }
      for (uintptr_t index = 0; index < srt->child_count; ++index) {
        aihc_walk_srt((const AihcSrt *)srt->entries[srt->object_count + index]);
      }
      done += sizeof(AihcSlot) * (srt->object_count + srt->child_count + 1);
      continue;
    }
    if (aihc_mark_stack.count != 0) {
      AihcMarkEntry entry = aihc_mark_stack.items[--aihc_mark_stack.count];
      AihcValue *object = entry.object;
      unsigned shape = aihc_header_shape(object->header);
      if (shape != 0 && (object->header & AIHC_HEADER_EVALUATING) == 0) {
        /* The tag word gives the pointer fields. */
        if ((object->header & AIHC_HEADER_HAS_SRT) != 0) {
          aihc_walk_srt(aihc_value_info_table(object)->srt);
        }
        for (unsigned pointers = aihc_shape_pointers(shape); pointers != 0;
             pointers &= pointers - 1) {
          aihc_mark_old(
              capability,
              (AihcValue *)(uintptr_t)object->fields[__builtin_ctz(pointers)]);
        }
        done +=
            sizeof(AihcSlot) * (1 + aihc_shape_count(shape) + AIHC_ERA_WORDS);
        continue;
      }
      const AihcInfo *info = aihc_value_info_table(object);
      AihcObjectKind kind = info->object_kind;
      const uint8_t *pointers = info->field_is_pointer;
      if ((object->header & AIHC_HEADER_EVALUATING) == 0 && pointers != NULL &&
          (kind == AIHC_OBJECT_NODE || kind == AIHC_OBJECT_CLOSURE ||
           kind == AIHC_OBJECT_THUNK)) {
        /* The ordinary objects of compiled code, as aihc_mark_plain_object
           marks them, without a call for each object. */
        aihc_walk_srt(aihc_object_srt(info, object));
        uint64_t count = info->field_count;
        for (uint64_t index = 0; index < count; ++index) {
          if (pointers[index]) {
            aihc_mark_old(capability,
                          (AihcValue *)(uintptr_t)object->fields[index]);
          }
        }
        done += sizeof(AihcSlot) * aihc_gc_words(object);
        continue;
      }
      done += aihc_mark_scan(capability, object, entry.start);
      continue;
    }
    if (aihc_mark_rescan.count != 0) {
      /* An object that the mark without a stop left for a stop. */
      AihcValue *object =
          aihc_mark_rescan.items[--aihc_mark_rescan.count].object;
      done += aihc_mark_scan(capability, object, 0);
      continue;
    }
    AihcStack *stack = capability->machine->stacks;
    while (stack != NULL && stack->pending_count == 0) {
      stack = stack->next;
    }
    if (stack != NULL) {
      AihcValue *frame = stack->pending[--stack->pending_count];
      done += aihc_mark_frames_counted(capability, frame, 0);
      continue;
    }
    if (aihc_mark_buffers_mark(capability)) {
      continue;
    }
    if (aihc_snapshot_resolve_all(capability)) {
      continue;
    }
    int local = aihc_local_marks_finish(capability, budget == UINT64_MAX);
    if (local == 1) {
      continue;
    }
    if (local == 2) {
      /* A capability has not marked its private objects. */
      return 0;
    }
    if (aihc_weak_cycle_step(capability)) {
      continue;
    }
    uint64_t finish_started_ns = aihc_host_monotonic_ns();
    aihc_cycle_finish(capability);
    return aihc_host_monotonic_ns() - finish_started_ns;
  }
  return 0;
}

/* Do a mark slice, and add its time to the statistics of the capability. */
static void aihc_mark_slice(AihcCapability *capability, uint64_t budget) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  uint64_t finish_ns = aihc_mark_slice_work(capability, budget);
  uint64_t slice_ns = aihc_host_monotonic_ns() - started_ns;
  capability->gc_mark_time_ns += slice_ns;
  aihc_stop_phase_add(capability, AIHC_STOP_PHASE_MARK, slice_ns - finish_ns);
  aihc_stop_phase_add(capability, AIHC_STOP_PHASE_CYCLE_FINISH, finish_ns);
}

#ifndef AIHC_GC_VERIFY
/* Scan one object from the mark stack while the mutators run. See "The
   mark without a stop". The header is loaded one time. The result is the
   bytes that the step scanned, or zero for an object that a stop must
   scan. */
static uint64_t aihc_mark_scan_shared(AihcCapability *capability,
                                      AihcValue *object, uint64_t start) {
  AihcSlot header = __atomic_load_n(&object->header, __ATOMIC_ACQUIRE);
  unsigned shape = aihc_header_shape(header);
  if (shape != 0 && (header & AIHC_HEADER_EVALUATING) == 0) {
    /* The tag word gives the pointer fields. */
    if ((header & AIHC_HEADER_HAS_SRT) != 0) {
      aihc_walk_srt(aihc_header_info_table(header)->srt);
    }
    for (unsigned pointers = aihc_shape_pointers(shape); pointers != 0;
         pointers &= pointers - 1) {
      aihc_mark_old(
          capability,
          (AihcValue *)(uintptr_t)object->fields[__builtin_ctz(pointers)]);
    }
    return sizeof(AihcSlot) * (1 + aihc_shape_count(shape) + AIHC_ERA_WORDS);
  }
  const AihcInfo *info = aihc_header_info_table(header);
  switch (info->object_kind) {
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_CLOSURE:
  case AIHC_OBJECT_THUNK:
    break;
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
  case AIHC_OBJECT_INDIRECTION:
  case AIHC_OBJECT_ARRAY:
  case AIHC_OBJECT_BYTE_ARRAY:
  case AIHC_OBJECT_IO_HANDLE:
  case AIHC_OBJECT_STABLE_NAME:
    /* No store changes the header of these objects, and each store into
       them changes one pointer field. */
    return aihc_mark_scan(capability, object, start);
  default:
    return 0;
  }
  if ((header & AIHC_HEADER_TAG_MASK) == AIHC_HEADER_EVALUATING) {
    /* Field zero is the owner or the value. An update can store the
       value now, so the word is loaded one time. The update shaded the
       free variables before its store. */
    AihcSlot word = __atomic_load_n(&object->fields[0], __ATOMIC_ACQUIRE);
    aihc_mark_old(capability, (AihcValue *)(uintptr_t)word);
    if (aihc_owner_word_is_value(word)) {
      return 2 * sizeof(AihcSlot);
    }
  }
  aihc_walk_srt(aihc_object_srt(info, object));
  const uint8_t *pointers = info->field_is_pointer;
  if (pointers != NULL) {
    for (uint64_t index = 0; index < info->field_count; ++index) {
      if (pointers[index]) {
        aihc_mark_old(capability,
                      (AihcValue *)(uintptr_t)object->fields[index]);
      }
    }
  }
  return sizeof(AihcSlot) * (1 + info->field_count + AIHC_ERA_WORDS);
}

/* The steps of the mark without a stop between two tests for a stop
   request. */
#define AIHC_SHARED_MARK_POLL 64U

/* Mark outside a stop, up to a budget of scanned bytes. See "The mark
   without a stop". The caller holds the marker flag and no lock. The
   result is not zero when no work is left. */
static int aihc_mark_shared_work(AihcCapability *capability, uint64_t budget,
                                 uint64_t *done_bytes,
                                 uint64_t *deferred_count) {
  AihcMachine *machine = capability->machine;
  uint64_t done = 0;
  int finished = 0;
  /* Take the entries that the capabilities gave. */
  aihc_heap_lock(machine);
  for (size_t index = 0; index < aihc_mark_handoff.count; ++index) {
    aihc_mark_buffer_push(&aihc_mark_handoff_taken,
                          aihc_mark_handoff.items[index]);
  }
  aihc_mark_handoff.count = 0;
  aihc_heap_unlock(machine);
  aihc_marker_shared = 1;
  (void)aihc_mark_buffer_mark(capability, &aihc_mark_handoff_taken);
  unsigned poll = 0;
  while (done < budget) {
    if (++poll == AIHC_SHARED_MARK_POLL) {
      poll = 0;
      /* A stop waits for this mark. */
      if (__atomic_load_n(&machine->stop_requested, __ATOMIC_RELAXED)) {
        break;
      }
    }
    if (aihc_srt_worklist.count != 0) {
      const AihcSrt *srt = aihc_srt_worklist.items[--aihc_srt_worklist.count];
      for (uintptr_t index = 0; index < srt->object_count; ++index) {
        aihc_mark_old(capability, aihc_untag(srt->entries[index]));
      }
      for (uintptr_t index = 0; index < srt->child_count; ++index) {
        aihc_walk_srt((const AihcSrt *)srt->entries[srt->object_count + index]);
      }
      done += sizeof(AihcSlot) * (srt->object_count + srt->child_count + 1);
      continue;
    }
    if (aihc_mark_stack.count == 0) {
      finished = 1;
      break;
    }
    AihcMarkEntry entry = aihc_mark_stack.items[--aihc_mark_stack.count];
    aihc_marker_saw_frame = 0;
    uint64_t scanned =
        aihc_mark_scan_shared(capability, entry.object, entry.start);
    done += scanned;
    if (scanned == 0 || aihc_marker_saw_frame) {
      if (aihc_mark_rescan.count == aihc_mark_rescan.capacity) {
        aihc_mark_rescan.items = aihc_worklist_grow(
            aihc_mark_rescan.items, &aihc_mark_rescan.capacity,
            sizeof(*aihc_mark_rescan.items));
      }
      aihc_mark_rescan.items[aihc_mark_rescan.count++] =
          (AihcMarkEntry){.object = entry.object, .start = 0};
      ++*deferred_count;
      /* The step read the header of the object. */
      done += sizeof(AihcSlot);
    }
  }
  aihc_marker_shared = 0;
  *done_bytes = done;
  return finished;
}

/* Do the deferred mark work of a capability outside a stop. See "The mark
   without a stop". The caller holds no lock and leads no stop. */
static void aihc_mark_shared(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (__atomic_exchange_n(&aihc_marker_busy, 1, __ATOMIC_SEQ_CST) != 0) {
    /* The marker thread or another capability marks now. The deferred work
       stays. */
    return;
  }
  uint64_t started_ns = aihc_host_monotonic_ns();
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  aihc_heap_lock(machine);
  uint64_t budget = machine->deferred_mark_bytes;
  int active = machine->gen2_cycle_active && !aihc_remark_wanted;
  if (active) {
    machine->deferred_mark_bytes = 0;
  }
  aihc_heap_unlock(machine);
  uint64_t done = 0;
  if (active) {
    aihc_marker_shared = 1;
    (void)aihc_mark_buffer_mark(capability,
                                &aihc_mark_buffers[capability->index]);
    aihc_marker_shared = 0;
    int finished = aihc_mark_shared_work(capability, budget, &done,
                                         &profile->shared_mark_deferred_count);
    aihc_heap_lock(machine);
    if (finished) {
      aihc_remark_wanted = aihc_local_marks_ready(machine);
    } else if (done < budget) {
      uint64_t left = budget - done;
      uint64_t deferred = machine->deferred_mark_bytes;
      machine->deferred_mark_bytes =
          left > UINT64_MAX - deferred ? UINT64_MAX : deferred + left;
    }
    aihc_heap_unlock(machine);
  }
  uint64_t mark_ns = aihc_host_monotonic_ns() - started_ns;
  capability->gc_mark_time_ns += mark_ns;
  ++profile->shared_mark_count;
  profile->shared_mark_ns += mark_ns;
  profile->shared_mark_bytes += done;
  if (aihc_marker_flag_release()) {
    aihc_marker_wake_up();
  }
}

/* The bytes that the marker thread scans before it releases the marker
   flag. */
#define AIHC_MARKER_PIECE_BYTES ((uint64_t)1 << 20)

/* Mark one piece on the marker thread. The caller holds the marker flag
   and no lock. The result is not zero when the thread can mark one more
   piece immediately. */
static int aihc_marker_piece(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_heap_lock(machine);
  int active = machine->gen2_cycle_active && !aihc_remark_wanted;
  aihc_heap_unlock(machine);
  if (!active) {
    return 0;
  }
  uint64_t started_ns = aihc_host_monotonic_ns();
  uint64_t done = 0;
  uint64_t deferred = 0;
  int finished = aihc_mark_shared_work(capability, AIHC_MARKER_PIECE_BYTES,
                                       &done, &deferred);
  aihc_heap_lock(machine);
  if (finished) {
    /* A mark slice in a stop does the work that is left, and it ends the
       cycle. */
    aihc_remark_wanted = aihc_local_marks_ready(machine);
  }
  /* The capabilities owe less mark work. */
  machine->deferred_mark_bytes = machine->deferred_mark_bytes > done
                                     ? machine->deferred_mark_bytes - done
                                     : 0;
  aihc_heap_unlock(machine);
  __atomic_fetch_add(&aihc_marker_thread_count, 1, __ATOMIC_RELAXED);
  __atomic_fetch_add(&aihc_marker_thread_ns,
                     aihc_host_monotonic_ns() - started_ns, __ATOMIC_RELAXED);
  __atomic_fetch_add(&aihc_marker_thread_bytes, done, __ATOMIC_RELAXED);
  __atomic_fetch_add(&aihc_marker_thread_deferred, deferred, __ATOMIC_RELAXED);
  return !finished &&
         !__atomic_load_n(&machine->stop_requested, __ATOMIC_RELAXED);
}

/* The function of the marker thread. See "The marker thread". The first
   capability gives the machine to the mark functions. The thread uses no
   other state of that capability. */
void aihc_gc_marker_main(AihcMachine *machine) {
  AihcCapability *capability = machine->capabilities[0];
  aihc_host_lock_acquire(aihc_marker_lock);
  for (;;) {
    while (!aihc_marker_wake) {
      aihc_host_condition_wait(aihc_marker_condition, aihc_marker_lock);
    }
    aihc_marker_wake = 0;
    __atomic_store_n(&aihc_marker_blocked, 0, __ATOMIC_SEQ_CST);
    for (;;) {
      /* The leader of a stop requests the stop before it takes the marker
         lock. Thus the thread starts no piece in a stop. */
      if (__atomic_load_n(&machine->stop_requested, __ATOMIC_ACQUIRE)) {
        break;
      }
      if (__atomic_exchange_n(&aihc_marker_busy, 1, __ATOMIC_SEQ_CST) != 0) {
        /* A capability marks now. It wakes the thread when it releases the
           flag and sees that the thread waits. */
        __atomic_store_n(&aihc_marker_blocked, 1, __ATOMIC_SEQ_CST);
        if (__atomic_load_n(&aihc_marker_busy, __ATOMIC_SEQ_CST) != 0) {
          break;
        }
        __atomic_store_n(&aihc_marker_blocked, 0, __ATOMIC_SEQ_CST);
        continue;
      }
      aihc_marker_marking = 1;
      aihc_host_lock_release(aihc_marker_lock);
      int more = aihc_marker_piece(capability);
      __atomic_store_n(&aihc_marker_busy, 0, __ATOMIC_SEQ_CST);
      aihc_host_lock_acquire(aihc_marker_lock);
      aihc_marker_marking = 0;
      /* The leader of a stop can wait for the end of the piece. */
      aihc_host_condition_broadcast(aihc_marker_condition);
      if (!more) {
        break;
      }
    }
  }
}

void aihc_gc_marker_start(AihcMachine *machine) {
  aihc_marker_lock = aihc_host_lock_new();
  aihc_marker_condition = aihc_host_condition_new();
  aihc_marker_thread = 1;
  aihc_host_marker_start(machine);
}

void aihc_gc_stop_ended(AihcCapability *capability) {
  /* The stop can have started a cycle, or it can have left mark work. */
  if (capability->machine->gen2_cycle_active) {
    aihc_marker_wake_up();
  }
}
#endif

/* The budget of the slice at the end of a collection: the work the
   promotions since the last slice owe, within the floor and the cap. A
   collection that copied more than the cap may mark as much as it copied:
   the slice then adds at most the time of the copy to the pause, and a
   gen1 collection that copied gen1 into gen2 marks the data it added. */
static uint64_t aihc_slice_budget(AihcCapability *capability, uint64_t copied) {
  uint64_t budget = capability->machine->mark_debt;
  uint64_t cap = capability->machine->mark_slice_cap;
  if (copied > cap) {
    cap = copied;
  }
  if (budget < capability->machine->mark_slice_floor) {
    budget = capability->machine->mark_slice_floor;
  }
  if (budget > cap) {
    budget = cap;
  }
  capability->machine->mark_debt = capability->machine->mark_debt > budget
                                       ? capability->machine->mark_debt - budget
                                       : 0;
  return budget;
}

/* The gen2 segments at their largest after a collection, and the bytes of
   their occupied slots at that time. The ratio is the fragmentation of
   gen2: free slots in segments that hold an occupied slot, and the dead
   slots of segments that the lazy sweep has not reached. The caller holds
   the heap lock. */
static uint64_t aihc_gen2_peak_segment_bytes;
static uint64_t aihc_gen2_peak_slot_bytes;

static void aihc_gen2_note_peak(const AihcMachine *machine) {
  uint64_t segments = aihc_regions_account_bytes(AIHC_ACCOUNT_GEN2);
  if (segments > aihc_gen2_peak_segment_bytes) {
    aihc_gen2_peak_segment_bytes = segments;
    aihc_gen2_peak_slot_bytes =
        __atomic_load_n(&machine->gen2.bytes, __ATOMIC_RELAXED);
  }
}

void aihc_memory_accounts(AihcMemoryAccounts *accounts) {
  aihc_regions_accounts(&accounts->regions);
  accounts->pinned_c_bytes =
      __atomic_load_n(&aihc_pinned_c_bytes, __ATOMIC_RELAXED);
  accounts->pinned_c_max_bytes =
      __atomic_load_n(&aihc_pinned_c_max_bytes, __ATOMIC_RELAXED);
  accounts->gen2_peak_segment_bytes = aihc_gen2_peak_segment_bytes;
  accounts->gen2_peak_slot_bytes = aihc_gen2_peak_slot_bytes;
}

void aihc_heap_account(AihcCapability *capability) {
  size_t taken = (size_t)(capability->heap_next - capability->heap_alloc_base);
  if ((uint64_t)taken > UINT64_MAX - capability->heap_allocated_bytes) {
    aihc_fail("allocated byte counter overflow");
  }
  capability->heap_allocated_bytes += (uint64_t)taken;
  capability->heap_alloc_base = capability->heap_next;
}

void aihc_gc_record_peak(AihcCapability *capability) {
  uint64_t used = aihc_occupied_bytes(capability);
  if (used > capability->machine->heap_peak_bytes) {
    capability->machine->heap_peak_bytes = used;
  }
}

/* Whether the last cycle kept more than two times the bytes that the last
   full collection found live.

   An incremental cycle also keeps garbage: all promotions of the cycle, and
   all objects that a dead young object names at the snapshot. One dead cell
   of a lazy list keeps the consumed part of the list after it. The next
   limit is a multiple of the kept bytes, so this garbage makes the next
   limit larger, and gen2 grows without limit. Thus the next collection is a
   full one. It finds the exact live bytes, so a program whose live data
   grows has one such pause for each doubling of the data.

   The rule applies only with one capability. */
static int aihc_gen2_inflated(const AihcMachine *machine) {
  if (machine->capability_count > 1) {
    /* Each capability collects its local heap for the snapshot, so a dead
       young object keeps no gen2 object. See "The snapshot of the local
       heaps". */
    return 0;
  }
  uint64_t exact = machine->gen2_exact_bytes < AIHC_EXACT_MINIMUM_BYTES
                       ? AIHC_EXACT_MINIMUM_BYTES
                       : machine->gen2_exact_bytes;
  return machine->gen2_kept_bytes / 2 > exact;
}

/* The soft memory limit. See "Soft memory limit" in docs/gc-design.md.

   The -Ms option gives the limit. Without the option, the limit is the
   memory limit of the host less one tenth. That part is for the copy of
   one more collection, and for the memory that is not heap. */
uint64_t aihc_gc_soft_limit(void) {
  if (aihc_rts_soft_limit_set() != 0) {
    return aihc_rts_soft_limit_bytes();
  }
  uint64_t limit = aihc_host_memory_limit_bytes();
  return limit - limit / 10;
}

/* Whether the process is at its soft limit when it gets the extra bytes.
   The call reads a figure of the host, so a caller first does each test
   that needs no such read. */
static int aihc_soft_limit_near(const AihcMachine *machine, uint64_t extra) {
  uint64_t limit = machine->soft_limit_bytes;
  if (limit == 0) {
    return 0;
  }
  uint64_t used = aihc_host_private_bytes();
  return used != 0 && (extra >= limit || used >= limit - extra);
}

/* The room that a generation gets above the bytes that its last
   collection kept, while the process is at its soft limit. The minimum
   stops a collection after each small allocation. */
static uint64_t aihc_soft_limit_room(uint64_t kept, uint64_t minimum) {
  return kept / 8 < minimum ? minimum : kept / 8;
}

/* The gen2 bytes that start a cycle. This is the limit of the growth
   factor. At the soft limit, it is the bytes that the last cycle kept and
   a small room, when that is less. */
static uint64_t aihc_gen2_cycle_limit(const AihcCapability *capability,
                                      int *soft) {
  const AihcMachine *machine = capability->machine;
  uint64_t limit = machine->gen2_limit_bytes;
  uint64_t kept = machine->gen2_kept_bytes;
  uint64_t room = aihc_soft_limit_room(kept, AIHC_GEN2_MINIMUM_BYTES);
  *soft = 0;
  if (kept < limit && room < limit - kept &&
      aihc_gen2_bytes(capability) >= kept + room &&
      aihc_soft_limit_near(machine, 0)) {
    *soft = 1;
    return kept + room;
  }
  return limit;
}

/* The oldest generation the next collection copies. Gen1 goes when its
   survivors have stayed for the -B count of collections, gen2 when it has
   grown past its limit, and everything when the -M limit is near. The size
   of gen2 includes its fixed blocks. */
static unsigned aihc_choose_generation(const AihcCapability *capability,
                                       uint64_t required_bytes) {
  /* A local collection copies gen1 when the capability itself reached the
     -B count. With several capabilities, gen2 is global, and a survivor
     that aged into gen2 would make every value that it later gets an
     escape: a lazy list that a thread produces then promotes each new
     cell. Thus gen1 keeps the local survivors, and a collection copies it
     when it has also doubled since the last copy, or when it is at its
     upper limit. The default is no upper limit. Thus a thread with much live
     data keeps all of it in gen1, and each copy of gen1 copies all of it in
     one pause. */
  unsigned generation =
      capability->gen1_age >= capability->machine->gen1_collections ? 1 : 0;
  AihcFullCause cause = AIHC_FULL_CAUSE_OTHER;
  if (capability->machine->capability_count > 1) {
    uint64_t limit = capability->gen1_limit_bytes;
    if (limit < capability->nursery_bytes) {
      limit = capability->nursery_bytes;
    }
    if (capability->gen1.bytes < limit) {
      generation = 0;
    }
    if (capability->gen1.bytes >= capability->machine->gen1_maximum_bytes) {
      generation = 1;
    }
    if (generation == 0) {
      /* At the soft limit, gen1 does not wait until it has doubled. Its
         copy needs the bytes that it keeps one more time, so the copy
         comes while the process has that room. */
      uint64_t kept = capability->gen1_limit_bytes / 2;
      uint64_t room =
          aihc_soft_limit_room(kept, 4 * (uint64_t)capability->nursery_bytes);
      if (capability->gen1.bytes >= kept + room &&
          aihc_soft_limit_near(capability->machine,
                               kept + capability->nursery_bytes)) {
        generation = 1;
        __atomic_fetch_add(&capability->machine->gc_soft_limit_count, 1,
                           __ATOMIC_RELAXED);
      }
    }
  }
  int soft = 0;
  uint64_t limit = aihc_gen2_cycle_limit(capability, &soft);
  if (aihc_gen2_bytes(capability) >= limit &&
      !capability->machine->gen2_cycle_active) {
    /* Gen2 is above its limit. A gen1 collection copies gen1 into gen2,
       and a cycle starts at its end. */
    if (generation == 0) {
      /* The caller holds no lock yet. */
      __atomic_fetch_add(&capability->machine->gc_gen2_limit_count, 1,
                         __ATOMIC_RELAXED);
    }
    generation = aihc_gen2_inflated(capability->machine) ? 2 : 1;
    if (generation == 2) {
      cause = AIHC_FULL_CAUSE_INFLATED;
    }
  }
  if (capability->machine->gen2_cycle_active) {
    /* A cycle that has not finished when gen2 has doubled since its
       snapshot, and is above twice its limit, is finished in one pause:
       this is the degradation mode. The second bound matters for a cycle
       that a test started below the limit. */
    uint64_t start = capability->machine->gen2_cycle_start_bytes;
    if (start < limit) {
      start = limit;
    }
    uint64_t doubled = start > UINT64_MAX / 2 ? UINT64_MAX : 2 * start;
    if (aihc_gen2_bytes(capability) >= doubled) {
      generation = 2;
      cause = AIHC_FULL_CAUSE_DEGRADED;
    }
  }
  if (capability->machine->heap_limit_enabled &&
      aihc_old_bytes(capability) + required_bytes >
          capability->machine->heap_max_bytes) {
    generation = 2;
    cause = AIHC_FULL_CAUSE_LIMIT;
  }
  /* A heap profile takes its census in a full collection. When the census
     interval ended, the next collection is a full collection. */
  if (aihc_heap_profile_mode != AIHC_HEAP_PROFILE_NONE &&
      aihc_heap_profile_due()) {
    generation = 2;
  }
  /* The next collection of the capability reads the cause. */
  aihc_gc_profiles[capability->index].full_cause = cause;
  return generation;
}

/* Collect the generations up to collected. A full collection also runs a
   whole gen2 cycle in this pause. With start_cycle, or when gen2 is above
   its limit, a gen1 collection starts an incremental cycle at its end. */
/* With promote_all, every survivor goes into gen2, so the local heaps are
   empty after the collection. A promotion that reaches a mutable object
   uses this collection. */
/* With local, a collection of the young generations copies the local heap
   of the capability alone: its nursery and its gen1. Its roots are the
   roots of the capability, the roots of the machine, and the remembered set
   of the capability. Every other local heap stays as it is. A full
   collection is always a bridge collection. See "Local heaps" in
   docs/multi-threaded-rts-design.md. */
static int aihc_collect_stopped(AihcCapability *capability, AihcGcReason reason,
                                unsigned collected, int start_cycle,
                                int promote_all, int local, int concurrent,
                                uint64_t root_count, AihcSlot *roots,
                                const AihcSrt *srt);

static int aihc_promote_is_young(const AihcMachine *machine,
                                 const AihcValue *value);

/* The census of a heap profile, after a full collection. */
static void aihc_heap_census(AihcCapability *capability);

/* The gen2 steps after a local collection without a stop. The start of a
   cycle and a mark slice need a stop. The mark without a stop needs
   none. */
enum {
  AIHC_FOLLOW_CYCLE_START = 1,
  AIHC_FOLLOW_MARK_SLICE = 2,
  AIHC_FOLLOW_MARK_SHARED = 4
};

#ifndef AIHC_GC_VERIFY
static void aihc_collect_follow(AihcCapability *capability, int follow,
                                uint64_t root_count, AihcSlot *roots,
                                const AihcSrt *srt);
#endif

/* Every collection stops the other capabilities for now, so no mutator
   runs while the collector moves or marks. The collector holds the heap
   lock too, after the stop, because no parked capability holds it. */
static void aihc_collect_marked(AihcCapability *capability, AihcGcReason reason,
                                unsigned collected, int start_cycle,
                                int promote_all, int local, uint64_t root_count,
                                AihcSlot *roots, const AihcSrt *srt);

/* The cost-centre profiler gives a sample in a collection its own cost
   centre.

   A local collection of a gen1 that is at its upper limit records the live
   objects that were in gen1 before. If much of gen1 is live, a second
   collection moves the graphs of these old objects into gen2. It keeps the
   other objects local. A promotion of all survivors would make the producer
   of each lazy list global: the unevaluated tail of the list would be in
   gen2, so the update of the tail, and of each later tail, would be an
   escape. The tail of a list in production is new, so usually it is not an
   old object, and no old object names it. The first collection finds the
   live old objects, because a dead old cell of the list can name the
   tail. */
static void aihc_collect(AihcCapability *capability, AihcGcReason reason,
                         unsigned collected, int start_cycle, int promote_all,
                         int local, uint64_t root_count, AihcSlot *roots,
                         const AihcSrt *srt) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  ++capability->profile_collecting;
  AihcGcWork *work = &aihc_gc_works[capability->index];
  uint64_t maximum = capability->machine->gen1_maximum_bytes;
  work->record_old = local && collected == 1 && promote_all != 1 &&
                     capability->machine->capability_count > 1 &&
                     capability->gen1.bytes >= maximum;
  aihc_collect_marked(capability, reason, collected, start_cycle, promote_all,
                      local, root_count, roots, srt);
  if (work->record_old) {
    work->record_old = 0;
    if (work->old_objects.count != 0 && capability->gen1.bytes >= maximum / 2) {
      aihc_collect_marked(capability, reason, 1, 0, AIHC_PROMOTE_OLD, 1,
                          root_count, roots, srt);
    }
    /* The list can be large, and it is not necessary until gen1 is at the
       limit again. */
    free(work->old_objects.items);
    work->old_objects = (AihcValueWorklist){0};
  }
  /* The free list keeps the regions that the collection freed, with their
     pages. At the soft limit, the pages go back to the host. */
  if (collected >= 1 &&
      aihc_regions_account_bytes(AIHC_ACCOUNT_FREE) >=
          AIHC_SOFT_LIMIT_TRIM_BYTES &&
      aihc_soft_limit_near(capability->machine, 0)) {
    aihc_regions_trim();
  }
  --capability->profile_collecting;
  aihc_histogram_add(&aihc_gc_profiles[capability->index].mutator_pause_ns,
                     aihc_host_monotonic_ns() - started_ns);
}

/* Whether a local collection of the capability runs without a stop. With
   workers, it does. The stamps of the stack chunks wrap near UINT32_MAX
   collections, and the clear of the stamps walks every stack, so that
   collection stops. The verifier walks every heap, so it stops too. */
static int aihc_collects_without_stop(const AihcCapability *capability) {
#ifdef AIHC_GC_VERIFY
  (void)capability;
  return 0;
#else
  const AihcMachine *machine = capability->machine;
  return machine->capability_count > 1 && machine->stop_lock != NULL &&
         capability->stop_depth == 0 &&
         (uint32_t)(__atomic_load_n(&machine->gc_count, __ATOMIC_RELAXED) +
                    64) > 64;
#endif
}

static void aihc_collect_marked(AihcCapability *capability, AihcGcReason reason,
                                unsigned collected, int start_cycle,
                                int promote_all, int local, uint64_t root_count,
                                AihcSlot *roots, const AihcSrt *srt) {
  AihcMachine *machine = capability->machine;
#ifndef AIHC_GC_VERIFY
  if (local && collected < 2 && aihc_collects_without_stop(capability)) {
    aihc_heap_lock(machine);
    int wanted = aihc_snapshot_wanted[capability->index];
    aihc_snapshot_wanted[capability->index] = 0;
    int snapshot = 0;
    if (wanted) {
      /* The capability took the lock with no park, so no stop came after
         the test of its caller, and the cycle is the same. */
      snapshot = machine->gen2_cycle_active != 0;
      aihc_snapshot_collecting[capability->index] = (uint8_t)snapshot;
    }
    int follow =
        aihc_collect_stopped(capability, reason, collected, start_cycle,
                             promote_all, local, 1, root_count, roots, srt);
    if (wanted) {
      aihc_snapshot_collecting[capability->index] = 0;
      if (snapshot) {
        aihc_shade_finish(capability);
      }
      /* The mark goes before a stop can come. The collection of a
         different capability in a stop then moves objects of this local
         heap, and it does no shade. */
      __atomic_store_n(&aihc_snapshot_pending[capability->index], 0,
                       __ATOMIC_RELEASE);
    }
    aihc_heap_unlock(machine);
    if ((follow & (AIHC_FOLLOW_CYCLE_START | AIHC_FOLLOW_MARK_SLICE)) == 0) {
      if (follow != 0) {
        aihc_mark_shared(capability);
      }
      return;
    }
    aihc_stop_begin(capability, AIHC_STOP_CAUSE_GEN2_STEP, root_count, roots);
    aihc_heap_lock(machine);
    aihc_collect_follow(capability, follow, root_count, roots, srt);
    aihc_heap_unlock(machine);
    aihc_stop_end(capability);
    return;
  }
#endif
  aihc_stop_begin(capability,
                  collected == 2 ? AIHC_STOP_CAUSE_FULL
                                 : AIHC_STOP_CAUSE_COLLECTION,
                  root_count, roots);
  aihc_heap_lock(machine);
  (void)aihc_collect_stopped(capability, reason, collected, start_cycle,
                             promote_all, local, 0, root_count, roots, srt);
  aihc_heap_unlock(machine);
  aihc_stop_end(capability);
}

#ifndef AIHC_GC_VERIFY
/* The gen2 steps after a local collection without a stop. The caller
   stopped the other capabilities and holds the heap lock. */
static void aihc_collect_follow(AihcCapability *capability, int follow,
                                uint64_t root_count, AihcSlot *roots,
                                const AihcSrt *srt) {
  AihcMachine *machine = capability->machine;
  if (__atomic_load_n(&aihc_snapshot_pending[capability->index],
                      __ATOMIC_ACQUIRE)) {
    /* This capability parked in the stop that started the cycle, on its
       way to this stop. It ran no program code after that stop, so its
       local heap is as it was at the start of the cycle. */
    if (machine->gen2_cycle_active) {
      /* The time is in the time of the stop. */
      aihc_snapshot_scan(capability, capability);
    }
    __atomic_store_n(&aihc_snapshot_pending[capability->index], 0,
                     __ATOMIC_RELEASE);
  }
  if ((follow & AIHC_FOLLOW_CYCLE_START) != 0 && !machine->gen2_cycle_active) {
    aihc_cycle_start_timed(capability, root_count, roots, srt, 1);
  }
  if (machine->gen2_cycle_active) {
    uint64_t budget = machine->deferred_mark_bytes;
    machine->deferred_mark_bytes = 0;
    if (budget < machine->mark_slice_floor) {
      budget = machine->mark_slice_floor;
    }
    if (budget > machine->mark_slice_cap) {
      /* The slice is in a stop, so it has the cap as its bound. The mark
         without a stop does the other work. */
      machine->deferred_mark_bytes = budget - machine->mark_slice_cap;
      budget = machine->mark_slice_cap;
    }
    aihc_mark_slice(capability, budget);
  } else {
    machine->deferred_mark_bytes = 0;
  }
  if (!machine->gen2_cycle_active) {
    aihc_sweep_slice(capability);
  }
}
#endif

/* The end of a collection on the local heaps it copied: the ages of the
   scanned chunks, the release of the copied gen1 blocks, the reset of the
   nurseries, and the remembered objects. A local collection without a stop
   does these steps before it takes the heap lock again, because no other
   capability reads this state. */
static void aihc_collect_finish_heaps(AihcGcContext *context,
                                      AihcHeapBlock **from1) {
  AihcCapability *capability = context->capability;
  AihcMachine *machine = capability->machine;
  uint64_t capability_count = machine->capability_count;
  AihcCapability *only = context->local;
  unsigned collected = context->collected;
  aihc_age_chunks(context);
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    aihc_blocks_recycle(other, from1[index]);
    if (only != NULL && other != only) {
      continue;
    }
    other->heap_next = other->heap_start;
    other->nursery_taken = other->nursery_block_bytes < other->nursery_bytes
                               ? other->nursery_block_bytes
                               : other->nursery_bytes;
    other->heap_limit = other->heap_start + other->nursery_taken;
    aihc_heap_limit_rearm(other);
    other->heap_alloc_base = other->heap_next;
    other->fixed_since_gc = 0;
    other->barrier_work = 0;
  }
  free(from1);
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (only != NULL && other != only) {
      continue;
    }
    aihc_gen1_note_used(other);
    if (collected >= 1) {
      other->gen1_limit_bytes = other->gen1.bytes > UINT64_MAX / 2
                                    ? UINT64_MAX
                                    : 2 * other->gen1.bytes;
    }
  }
  for (size_t index = 0; index < context->kept_count; ++index) {
    aihc_remember_unique(capability, context->kept[index]);
  }
  free(context->kept);
}

/* Whether a thread of the capability has a young blackhole queue. The caller
   holds the heap lock. */
static int aihc_has_young_queue(const AihcCapability *capability) {
  const AihcMachine *machine = capability->machine;
  for (const AihcStack *stack = machine->stacks; stack != NULL;
       stack = stack->next) {
    if (stack->thread->capability != capability->index) {
      continue;
    }
    for (const AihcBlackholeQueue *queue = stack->thread->queues; queue != NULL;
         queue = queue->next) {
      if (aihc_promote_is_young(machine, (const AihcValue *)queue)) {
        return 1;
      }
    }
  }
  return 0;
}

static int aihc_collect_stopped(AihcCapability *capability, AihcGcReason reason,
                                unsigned collected, int start_cycle,
                                int promote_all, int local, int concurrent,
                                uint64_t root_count, AihcSlot *roots,
                                const AihcSrt *srt) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  uint64_t sweep_before_ns = capability->gc_sweep_time_ns;
  AihcMachine *machine = capability->machine;
  uint64_t capability_count = machine->capability_count;
  AihcCapability *only = local && collected < 2 ? capability : NULL;
  if (aihc_eventlog_gc_enabled) {
    aihc_eventlog_gc_start(capability, only == NULL && capability_count > 1);
  }
  /* The machine has its capabilities. The test is explicit for the static
     analyzer, which follows the loops below with no capability. */
  if (capability_count == 0) {
    aihc_fail("a collection without capabilities");
  }
  /* The escape value of this collection, and the clear of the values that
     it moves: its own, or every value for a bridge collection. */
  const AihcSlot *escape_values = NULL;
  unsigned escape_value_count = 0;
  AihcThread **promote_threads = NULL;
  uint64_t promote_thread_count = 0;
  if (promote_all == AIHC_PROMOTE_ESCAPE) {
    AihcGcWork *own = &aihc_gc_works[capability->index];
    if (only != NULL && capability_count > 1) {
      escape_values = own->escape_values;
      escape_value_count = own->escape_value_count;
      promote_threads = own->promote_threads;
      promote_thread_count = own->promote_thread_count;
    }
    promote_all = escape_value_count == 0 && promote_thread_count == 0;
  }
  int promote_old = promote_all == AIHC_PROMOTE_OLD;
  if (promote_old) {
    /* The global queues of a thread must come before its young queues. A
       promotion of a part of the graph can break this order, so with a young
       queue every survivor goes into gen2. */
    promote_all = aihc_has_young_queue(capability);
    promote_old = !promote_all;
  }
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (only == NULL || other == only) {
      AihcGcWork *work = &aihc_gc_works[other->index];
      work->escape_value_count = 0;
      if (!promote_old) {
        work->old_objects.count = 0;
      }
    }
  }
  /* A bridge collection with several capabilities promotes every young
     survivor into gen2, and gen1 too. A minor collection would leave gen1
     in place, and a promoted nursery survivor can name a gen1 object of
     another capability. That capability does not scan the gen2 referrer,
     so its next local collection would leave the referrer stale. */
  if (only == NULL && capability_count > 1 && collected == 0) {
    collected = 1;
  }
  aihc_gc_record_peak(capability);
  /* Everything the mutators took from the nurseries they are about to
     leave. */
  for (uint64_t index = 0; index < capability_count; ++index) {
    if (only == NULL || machine->capabilities[index] == only) {
      aihc_heap_account(machine->capabilities[index]);
    }
  }
  if (capability->machine->gc_count == UINT64_MAX) {
    aihc_fail("collection counter overflow");
  }
  ++capability->machine->gc_count;
  /* Clear old charge stamps before the 32-bit counter repeats. */
  if ((uint32_t)capability->machine->gc_count == UINT32_MAX) {
    for (AihcStack *stack = capability->machine->stacks; stack != NULL;
         stack = stack->next) {
      for (AihcStackChunk *chunk = stack->base; chunk != NULL;
           chunk = chunk->above) {
        chunk->charged_gc = UINT32_MAX;
      }
    }
  }
  capability->machine->gc_last_generation = collected;
  ++capability->machine->gc_reason_counts[reason];
  if (collected == 0) {
    ++capability->machine->gc_minor_count;
  } else if (collected == 1) {
    ++capability->machine->gc_gen1_count;
  }
  /* After a collection that copies gen1, gen1 holds the survivors of this
     collection alone. A count of zero leaves gen1 empty. */
  uint64_t gen1_collections = capability->machine->gen1_collections;
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (only != NULL && other != only) {
      continue;
    }
    if (collected >= 1) {
      other->gen1_age = gen1_collections == 0 ? 0 : 1;
    } else if (other->gen1_age != UINT64_MAX) {
      ++other->gen1_age;
    }
  }
  /* A local collection with several capabilities keeps its survivors
     local, unless it promotes everything. See aihc_choose_generation. */
  /* In the local old space mode, each survivor goes into gen2 as a private
     object. */
  int keep_local =
      only != NULL && capability_count > 1 && !promote_all && !aihc_local_old;
  /* A bridge collection with several capabilities promotes every young
     survivor. A survivor in gen1 can have a referrer in gen2, and the
     remembered set of the leader would hold that referrer. The owner of the
     survivor does not scan that set, and its local collections skip each
     gen2 entry. Thus a later local collection would move the survivor and
     leave the referrer with a stale pointer. */
  int bridge_promotes = only == NULL && capability_count > 1;
  AihcGcContext context = {
      .capability = capability,
      .work = &aihc_gc_works[capability->index],
      .number = capability->machine->gc_count,
      .record_old = keep_local && aihc_gc_works[capability->index].record_old,
      .collected = collected,
      .young_target = keep_local ? 1
                      : promote_all || bridge_promotes ||
                              gen1_collections == 0 || aihc_local_old
                          ? 2
                          : 1,
      .gen1_target = keep_local ? 1 : 2,
      .local = only,
      .concurrent = concurrent && only != NULL,
      .snapshot = aihc_snapshot_collecting[capability->index]};
  AihcCapability *young = only != NULL            ? only
                          : capability_count == 1 ? capability
                                                  : NULL;
  if (young != NULL) {
    context.young_start = (uintptr_t)young->heap_start;
    context.young_bytes = young->nursery_bytes;
    context.young_owner = young;
  }
  /* The copy tables of the local heaps that the collection copies. */
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    const AihcGcWork *work = &aihc_gc_works[other->index];
    if ((only == NULL || other == only) &&
        (work->promoted_nursery.count != 0 ||
         (collected >= 1 && work->promoted_gen1.count != 0))) {
      context.promoted_lookup = 1;
    }
  }

  /* Detach the gen1 blocks this collection copies away, so gen1 fills fresh
     blocks. A full collection marks gen2 in place. The first version copies
     the gen1 of every capability together. */
  AihcHeapBlock **from1 = calloc(capability_count, sizeof(*from1));
  if (from1 == NULL) {
    aihc_fail("out of memory");
  }
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcGeneration *gen1 = &machine->capabilities[index]->gen1;
    if (collected >= 1 &&
        (only == NULL || machine->capabilities[index] == only)) {
      aihc_gc_profiles[capability->index].gen1_collected_bytes += gen1->bytes;
      aihc_blocks_set_kind(gen1->first, AIHC_REGION_FROM1);
      from1[index] = gen1->first;
      gen1->first = NULL;
      gen1->last = NULL;
      gen1->bytes = 0;
    }
    if (only == NULL || machine->capabilities[index] == only) {
      gen1->scan_block = gen1->last;
      gen1->scan = gen1->last == NULL ? NULL : gen1->last->next;
    }
  }
  if (collected == 2) {
    machine->gen2_cycle_full = 1;
    aihc_gen2_begin_marking(capability);
  }

  /* The static reference tables waiting for a walk belong to the gen2
     cycle, which keeps them across collections. A full collection started
     a new cycle above and walks them in its copy phase. */
  aihc_address_set_clear(&context.work->marked_statics);
  context.work->statics.count = 0;
  context.work->pinned.count = 0;
  context.work->gen2.count = 0;
  if (collected == 2) {
    /* The table of the code that requested the collection, or NULL when
       that code reaches no static object of its own. */
    aihc_walk_srt(srt);
    for (uint64_t index = 0; index < capability_count; ++index) {
      for (AihcForeignFrame *frame =
               machine->capabilities[index]->foreign_frames;
           frame != NULL; frame = frame->previous) {
        aihc_walk_srt(frame->srt);
      }
    }
    for (size_t index = 0; index < aihc_kept_caf_count; ++index) {
      aihc_mark_static(context.work, aihc_kept_cafs[index]);
    }
  }
  if (aihc_local_old) {
    /* A publish that stopped left shared objects with fields that it
       did not visit. They can name nursery objects, and no remembered
       set holds them. */
    for (uint64_t index = 0; index < capability_count; ++index) {
      AihcCapability *other = machine->capabilities[index];
      if (only != NULL && other != only) {
        continue;
      }
      const AihcValueWorklist *pending =
          &aihc_gc_works[other->index].promote_pending;
      for (size_t item = 0; item < pending->count; ++item) {
        aihc_scan_one(&context, pending->items[item], 2, 0, NULL);
      }
    }
  }
  if (escape_value_count != 0 || promote_thread_count != 0 || promote_old) {
    /* The young graph of the escape value, or of each old object, goes into
       gen2 before any other root is visited, so no object of it is in gen1
       first. A gen2 copy is scanned with gen2 as the floor of its referents.
       The targets of a promotion of everything apply, so a frame that the graph
       reaches also moves its referents. After that, the other survivors stay
       local. */
    unsigned young_target = context.young_target;
    unsigned gen1_target = context.gen1_target;
    context.young_target = 2;
    context.gen1_target = 2;
    for (unsigned index = 0; index < escape_value_count; ++index) {
      unsigned where;
      AihcSlot moved =
          aihc_evacuate_at(&context, escape_values[index], 2, &where);
      if (aihc_local_old) {
        context.work->published[index] = moved;
        context.work->published_count = index + 1;
      }
    }

    if (promote_old) {
      AihcValueWorklist *old = &context.work->old_objects;
      while (old->count != 0) {
        AihcValue *object = old->items[--old->count];
        unsigned where;
        (void)aihc_evacuate_at(&context, (AihcSlot)(uintptr_t)object, 2,
                               &where);
      }
    }
    /* A thread that a push moves: the roots of its record and its stack. */
    for (uint64_t index = 0; index < promote_thread_count; ++index) {
      AihcThread *thread = promote_threads[index];
      aihc_visit_one_thread_roots(machine, thread, aihc_evacuate_root,
                                  &context);
      for (AihcStack *stack = machine->stacks; stack != NULL;
           stack = stack->next) {
        if (stack->thread == thread && stack->top != NULL &&
            aihc_chunk_generation(aihc_stack_chunk_of(stack->top)) <=
                context.collected) {
          aihc_reach_frame(&context, stack->top);
        }
      }
    }
    aihc_trace(&context);
    aihc_weak_promote_keys(&context);
    /* The graph went into gen2, so the copied bytes are its size. */
    if (escape_value_count != 0) {
      aihc_histogram_add(
          &aihc_gc_profiles[capability->index].escape_collection_bytes,
          context.copied_bytes);
    } else if (promote_thread_count != 0 && !aihc_local_old) {
      aihc_histogram_add(
          &aihc_gc_profiles[capability->index].push_collection_bytes,
          context.copied_bytes);
    }
    context.young_target = young_target;
    context.gen1_target = gen1_target;
  }
  if (context.concurrent) {
    aihc_visit_local_roots(capability, root_count, roots, aihc_evacuate_root,
                           &context);
  } else {
    aihc_visit_roots(capability, root_count, roots, aihc_evacuate_root,
                     &context);
  }
  if (only != NULL && capability_count > 1) {
    aihc_update_local_waits(&context, only);
  }
  /* A bridge collection stops the other capabilities. Their roots are their
     own records, and the visit of the machine roots again finds them
     updated. A local collection needs only the roots of its capability: the
     other capabilities reach no object of its local heap. */
  for (uint64_t index = 0; index < capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (other != capability && only == NULL) {
      aihc_visit_capability_roots(other, aihc_evacuate_root, &context);
    }
  }
  /* The test of only is explicit for the static analyzer. */
  int unlocked = context.concurrent && only != NULL;
  if (unlocked) {
    /* The rest of the trace reads and writes the local heap of this
       capability alone, so it runs without the heap lock. Other
       capabilities add stacks to the machine list under the lock, so the
       stacks of this capability are taken first. */
    for (AihcStack *stack = machine->stacks; stack != NULL;
         stack = stack->next) {
      if (stack->thread->capability != only->index) {
        continue;
      }
      if (context.kept_stack_count == context.kept_stack_capacity) {
        context.kept_stacks = aihc_worklist_grow(context.kept_stacks,
                                                 &context.kept_stack_capacity,
                                                 sizeof(*context.kept_stacks));
      }
      context.kept_stacks[context.kept_stack_count++] = stack;
    }
    aihc_heap_unlock(machine);
  }
  if (only != NULL) {
    aihc_scan_remembered_of(&context, only);
  } else {
    aihc_scan_remembered(&context);
  }
  aihc_trace(&context);
  aihc_trace_kept_stacks(&context);
  aihc_weak_trace_young(&context);
  if (aihc_local_old && capability_count > 1) {
    /* The survivors are private. They count for the local collection of
       the capability, and not for the gen2 cycle. */
    aihc_private_bytes[capability->index] += context.gen2_slot_bytes;
  } else {
    aihc_gen2_account(machine, context.gen2_slot_bytes);
  }
  if (context.promoted_lookup) {
    for (uint64_t index = 0; index < capability_count; ++index) {
      AihcCapability *other = machine->capabilities[index];
      if (only == NULL || other == only) {
        AihcGcWork *work = &aihc_gc_works[other->index];
        aihc_copy_table_clear(&work->promoted_nursery);
        if (collected >= 1) {
          aihc_copy_table_clear(&work->promoted_gen1);
        }
      }
    }
  }
  if (unlocked) {
    aihc_collect_finish_heaps(&context, from1);
    from1 = NULL;
    aihc_heap_lock(machine);
    for (size_t index = 0; index < context.claim_count; index += 2) {
      aihc_shade_claimed_field(capability, collected, context.claims[index]);
      aihc_thunk_claim(context.claims[index],
                       (AihcThread *)context.claims[index + 1]);
    }
    free(context.claims);
    free(context.kept_stacks);
  }
  /* With several capabilities, every stable name and its referent are
     global, so a local collection changes no name. */
  if (!context.concurrent) {
    aihc_update_stable_names(&context);
  }
  aihc_sweep_stacks(&context);
  aihc_sweep_pinned(&context);
  if (from1 != NULL) {
    aihc_collect_finish_heaps(&context, from1);
  }
  /* A full collection can sweep all of gen2 before it marks, and the
     sweep adds its own time. */
  aihc_stop_phase_add(capability, AIHC_STOP_PHASE_COPY,
                      aihc_host_monotonic_ns() - started_ns -
                          (capability->gc_sweep_time_ns - sweep_before_ns));
  int follow = 0;
  int soft = 0;
  if (collected == 1 && !capability->machine->gen2_cycle_active &&
      (start_cycle || aihc_gen2_bytes(capability) >=
                          aihc_gen2_cycle_limit(capability, &soft))) {
    if (soft) {
      /* A cycle that the soft limit started. */
      __atomic_fetch_add(&capability->machine->gc_soft_limit_count, 1,
                         __ATOMIC_RELAXED);
    }
    if (context.concurrent) {
      /* The start scans every local heap and every stack. */
      follow |= AIHC_FOLLOW_CYCLE_START;
    } else {
      aihc_cycle_start_timed(capability, root_count, roots, srt, 0);
    }
  }
  if (capability->machine->gen2_cycle_active) {
    /* A full collection marked everything it reached: the slice runs the
       cycle to its end. */
    uint64_t budget = collected == 2
                          ? UINT64_MAX
                          : aihc_slice_budget(capability, context.copied_bytes);
    uint64_t deferred = capability->machine->deferred_mark_bytes;
    budget = budget > UINT64_MAX - deferred ? UINT64_MAX : budget + deferred;
    if (context.concurrent) {
      /* The mark work is deferred. Usually the mark without a stop does
         it, when the work is one slice cap at least. When that mark has
         no work, a slice in a stop does the work that needs a stop and
         ends the cycle. */
      capability->machine->deferred_mark_bytes = budget;
      if (aihc_remark_wanted && !aihc_local_owes(capability)) {
        follow |= AIHC_FOLLOW_MARK_SLICE;
      } else if (budget >= capability->machine->mark_slice_cap) {
        follow |= AIHC_FOLLOW_MARK_SHARED;
      }
    } else {
      capability->machine->deferred_mark_bytes = 0;
      aihc_mark_slice(capability, budget);
    }
  }
  if (!capability->machine->gen2_cycle_active) {
    aihc_sweep_slice(capability);
  }
  capability->machine->heap_live_bytes = aihc_occupied_bytes(capability);
  aihc_gen2_note_peak(capability->machine);
  if (capability->machine->heap_live_bytes >
      capability->machine->heap_max_live_bytes) {
    capability->machine->heap_max_live_bytes =
        capability->machine->heap_live_bytes;
  }
#ifdef AIHC_GC_VERIFY
  aihc_gc_verify(capability, root_count, roots, srt, only);
#endif
  if (aihc_eventlog_gc_enabled) {
    aihc_eventlog_gc_end(capability, collected, context.copied_bytes);
  }
  uint64_t pause_ns = aihc_host_monotonic_ns() - started_ns;
  capability->machine->gc_time_ns += pause_ns;
  capability->gc_kind_time_ns[collected < 2 ? collected : 2] += pause_ns;
  if (pause_ns > capability->machine->gc_max_pause_ns) {
    capability->machine->gc_max_pause_ns = pause_ns;
  }
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  aihc_histogram_add(&profile->collection_ns[collected < 2 ? collected : 2],
                     pause_ns);
  aihc_histogram_add(&profile->survivor_bytes, context.copied_bytes);
  profile->gen1_survivor_bytes += context.gen1_copied_bytes;
  profile->nursery_survivor_bytes +=
      context.copied_bytes - context.gen1_copied_bytes;
  if (collected == 2) {
    ++profile->full_cause_counts[profile->full_cause];
  }
  profile->full_cause = AIHC_FULL_CAUSE_OTHER;
  /* A full collection ran a whole gen2 cycle, so the heap holds only live
     objects. The census is not in the collection time. */
  if (collected == 2 && !capability->machine->gen2_cycle_active &&
      aihc_heap_profile_mode != AIHC_HEAP_PROFILE_NONE &&
      aihc_heap_profile_due()) {
    aihc_heap_census(capability);
  }
  return follow;
}

/* Shade the old referents of the objects of one range of a local heap. */
static void aihc_shade_range(AihcCapability *capability, uint8_t *start,
                             uint8_t *end) {
  uint8_t *cursor = start;
  while (cursor < end) {
    AihcValue *object = (AihcValue *)cursor;
    if (object->header == 0) {
      cursor += sizeof(AihcSlot);
      continue;
    }
    aihc_shade_object(capability, object);
    cursor += sizeof(AihcSlot) * aihc_value_words(object);
  }
  /* The buffer does not grow with the size of the local heap. */
  aihc_shade_finish(capability);
}

/* Take the part of the snapshot of a capability with the pending mark. See
   "The snapshot of the local heaps". The capability is at a safepoint, and
   it ran no program code after the stop that started the cycle. The roots
   are those of the safepoint. See "The snapshot of the local heaps". */
void aihc_gc_snapshot_resume(AihcCapability *capability, uint64_t root_count,
                             AihcSlot *roots) {
  if (!__atomic_load_n(&aihc_snapshot_pending[capability->index],
                       __ATOMIC_ACQUIRE)) {
    return;
  }
  uint64_t started_ns = aihc_host_monotonic_ns();
  AihcMachine *machine = capability->machine;
  if (aihc_collects_without_stop(capability)) {
    /* The collection takes the snapshot and removes the mark. Then it can
       lead a stop for a gen2 step, as each local collection can. */
    aihc_snapshot_wanted[capability->index] = 1;
    aihc_collect(capability, AIHC_GC_REASON_REQUEST, 1, 0, 0, 1, root_count,
                 roots, NULL);
    aihc_snapshot_wanted[capability->index] = 0;
  }
  /* A collection that needs a stop does not take the snapshot. The
     capability does not park in the scan, so no stop comes after the test
     below, and the cycle is the same. */
  if (__atomic_load_n(&aihc_snapshot_pending[capability->index],
                      __ATOMIC_ACQUIRE) &&
      machine->gen2_cycle_active) {
    for (const AihcHeapBlock *block = capability->gen1.first; block != NULL;
         block = block->link) {
      aihc_shade_range(capability, block->start, block->next);
    }
    aihc_shade_range(capability, capability->heap_start, capability->heap_next);
    for (AihcPinnedBlock *block = aihc_pinned_list(machine, capability->index);
         block != NULL; block = block->next) {
      if (aihc_pinned_generation(block) < 2) {
        aihc_shade_object(capability, (AihcValue *)block->object);
      }
    }
    aihc_shade_finish(capability);
  }
  __atomic_store_n(&aihc_snapshot_pending[capability->index], 0,
                   __ATOMIC_RELEASE);
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  uint64_t duration_ns = aihc_host_monotonic_ns() - started_ns;
  ++profile->snapshot_own_count;
  profile->snapshot_own_ns += duration_ns;
  if (duration_ns > profile->snapshot_own_max_ns) {
    profile->snapshot_own_max_ns = duration_ns;
  }
}

/* The leader of a stop takes the snapshot for each capability that still
   has the pending mark. Such a capability is parked or does not run, and
   it ran no program code after the stop that started the cycle. The leader
   scans its local heap as it is. The caller holds the heap lock. The
   result is not zero when a capability had the mark. */
static int aihc_snapshot_resolve_all(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  int any = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *other = machine->capabilities[index];
    if (!__atomic_load_n(&aihc_snapshot_pending[other->index],
                         __ATOMIC_ACQUIRE)) {
      continue;
    }
    any = 1;
    if (machine->gen2_cycle_active) {
      uint64_t started_ns = aihc_host_monotonic_ns();
      aihc_snapshot_scan(capability, other);
      AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
      ++profile->snapshot_leader_count;
      profile->snapshot_leader_ns += aihc_host_monotonic_ns() - started_ns;
    }
    __atomic_store_n(&aihc_snapshot_pending[other->index], 0, __ATOMIC_RELEASE);
  }
  return any;
}

/* The start of a stop, for its leader. A stop that is not a gen2 step can
   move the objects of every local heap, so the leader first takes each
   pending snapshot. */
void aihc_gc_stop_started(AihcCapability *capability, AihcStopCause cause) {
  if (aihc_marker_thread) {
    /* The marker thread ends its piece when it sees the request of the
       stop. See "The marker thread". */
    aihc_host_lock_acquire(aihc_marker_lock);
    while (aihc_marker_marking) {
      aihc_host_condition_wait(aihc_marker_condition, aihc_marker_lock);
    }
    aihc_host_lock_release(aihc_marker_lock);
  }
  if (cause == AIHC_STOP_CAUSE_GEN2_STEP) {
    return;
  }
  AihcMachine *machine = capability->machine;
  aihc_heap_lock(machine);
  (void)aihc_snapshot_resolve_all(capability);
  aihc_heap_unlock(machine);
}

static _Noreturn void aihc_heap_exhausted(void) {
  aihc_fail("heap limit exceeded");
}

/* Collect for a reservation, escalating to a full collection when the -M
   limit demands it, and stop the program when even that does not fit. */
static void aihc_collect_for(AihcCapability *capability, AihcGcReason reason,
                             size_t required_bytes, uint64_t root_count,
                             AihcSlot *roots, const AihcSrt *srt) {
  unsigned collected = aihc_choose_generation(capability, required_bytes);
  uint64_t started_ns = aihc_host_monotonic_ns();
  aihc_collect(capability, reason, collected, 0, 0, 1, root_count, roots, srt);
  aihc_local_collect(capability, started_ns, root_count, roots, srt);
  if (capability->machine->heap_limit_enabled &&
      aihc_old_bytes(capability) + required_bytes >
          capability->machine->heap_max_bytes) {
    if (collected < 2) {
      aihc_gc_profiles[capability->index].full_cause = AIHC_FULL_CAUSE_LIMIT;
      aihc_collect(capability, AIHC_GC_REASON_HEAP_LIMIT, 2, 0, 0, 0,
                   root_count, roots, srt);
    }
    if (aihc_old_bytes(capability) + required_bytes >
        capability->machine->heap_max_bytes) {
      aihc_heap_exhausted();
    }
  }
}

/* Free the storage of an empty worklist. The next push allocates again. */
static void aihc_worklist_release(AihcValueWorklist *list) {
  if (list->count == 0) {
    free(list->items);
    *list = (AihcValueWorklist){0};
  }
}

/* Free the storage of the empty worklists of each capability, and of the
   mark stack when no gen2 cycle is active. A worklist keeps its storage
   between collections, and one large promotion or mark can make it
   hundreds of megabytes. The caller holds the heap lock. */
static void aihc_worklists_release(AihcMachine *machine) {
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcGcWork *work = &aihc_gc_works[machine->capabilities[index]->index];
    aihc_worklist_release(&work->statics);
    aihc_worklist_release(&work->pinned);
    aihc_worklist_release(&work->gen2);
    aihc_worklist_release(&work->promote_originals);
    aihc_worklist_release(&work->promote_pending);
  }
  if (!machine->gen2_cycle_active && aihc_mark_stack.count == 0) {
    free(aihc_mark_stack.items);
    aihc_mark_stack = (AihcMarkStack){0};
  }
}

/* A program asks for a minor collection with performMinorGC. GHC then
   collects all of generation 0, and that includes the survivors that age
   there. Thus this collection uses the policy of an automatic minor
   collection, and it also copies gen1 when gen1 has aged. If it copied the
   nursery alone, a value that survives one request would stay in gen1
   until an automatic collection occurs. */
void aihc_gc_collect_minor(AihcCapability *capability, uint64_t root_count,
                           AihcSlot *roots, const AihcSrt *srt) {
  aihc_collect(capability, AIHC_GC_REASON_REQUEST,
               aihc_choose_generation(capability, 0), 0, 0, 0, root_count,
               roots, srt);
}

/* A program asks for a full collection when it needs the memory of its
   dead data, as before it starts a large child process. The collection
   sweeps only one slice of gen2, and the free list keeps the free regions.
   Thus the step after the collection sweeps all of gen2 and gives the free
   memory back to the host, as GHC does after a major collection. The
   empty worklists of the collector give back their storage too. */
void aihc_gc_collect_generation(AihcCapability *capability, unsigned generation,
                                uint64_t root_count, AihcSlot *roots,
                                const AihcSrt *srt) {
  aihc_collect(capability, AIHC_GC_REASON_REQUEST,
               generation > 2 ? 2 : generation, 0, 0, 0, root_count, roots,
               srt);
  if (generation < 2) {
    return;
  }
  AihcMachine *machine = capability->machine;
  aihc_stop_begin(capability, AIHC_STOP_CAUSE_SWEEP, root_count, roots);
  aihc_heap_lock(machine);
  if (!machine->gen2_cycle_active) {
    aihc_sweep_all(capability);
  }
  aihc_worklists_release(machine);
  aihc_regions_trim();
  aihc_heap_unlock(machine);
  aihc_stop_end(capability);
}

void aihc_gc_start_cycle(AihcCapability *capability, uint64_t root_count,
                         AihcSlot *roots, const AihcSrt *srt) {
  aihc_collect(capability, AIHC_GC_REASON_REQUEST, 1, 1, 0, 0, root_count,
               roots, srt);
}

/* Promotion. See "Local heaps" in docs/multi-threaded-rts-design.md. An
   escape copies a local value and the local objects it reaches into gen2,
   so that another capability can reach the copy. A young object is local:
   an object of a nursery, of gen1, or a young pinned block. */

static int aihc_promote_is_young(const AihcMachine *machine,
                                 const AihcValue *value) {
  if (value == NULL) {
    return 0;
  }
  if (aihc_in_any_nursery(machine, value)) {
    return 1;
  }
  switch (aihc_region_kind(value)) {
  case AIHC_REGION_GEN1:
    return 1;
  case AIHC_REGION_GEN2:
    /* A private old object is local to its capability, as a young object
       is. */
    return aihc_local_old && !aihc_object_is_shared(value);
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
    return aihc_pinned_generation(aihc_pinned_block_of(value)) < 2 ||
           (aihc_local_old && !aihc_object_is_shared(value));
  case AIHC_REGION_OUTSIDE:
    return aihc_outside_is_pinned(value) &&
           (aihc_pinned_generation(aihc_pinned_block_of(value)) < 2 ||
            (aihc_local_old && !aihc_object_is_shared(value)));
  default:
    return 0;
  }
}

int aihc_value_is_young(const AihcMachine *machine, const void *value) {
  return aihc_promote_is_young(machine, value);
}

AihcValue *aihc_record_allocate(AihcCapability *capability,
                                const AihcValue *container, uint64_t words) {
  if (capability->machine->capability_count > 1 &&
      !aihc_promote_is_young(capability->machine,
                             aihc_untag_pointer(container))) {
    return aihc_gc_allocate_global(capability, words);
  }
  return aihc_gc_allocate(capability, words);
}

static const AihcInfo aihc_weak_info = {.object_kind = AIHC_OBJECT_WEAK};

/* Whether a value is in a local heap. With several capabilities, a global
   object must not name such a value. */
static int aihc_weak_is_local(const AihcMachine *machine, const void *value) {
  return aihc_promote_is_young(machine, aihc_untag_pointer(value));
}

/* Record young values as the graph that the next escape collection of the
   capability moves into gen2. */
static void aihc_escape_request(AihcCapability *capability,
                                const AihcSlot *values, unsigned count,
                                int copy_thunks);

/* Whether a key is in a local heap and a promotion by a copy never copies
   it. A MutVar# and a TVar# are arrays. */
static int aihc_weak_key_is_local(const AihcMachine *machine, const void *key) {
  const AihcValue *value = aihc_untag_pointer(key);
  if (!aihc_promote_is_young(machine, value) ||
      (value->header & AIHC_HEADER_TAG_MASK) != 0) {
    return 0;
  }
  AihcObjectKind kind = aihc_value_info_table(value)->object_kind;
  return kind == AIHC_OBJECT_ARRAY || kind == AIHC_OBJECT_MVAR;
}

void *aihc_weak_new(AihcCapability *capability, void *key, void *value,
                    void *finalizer, void *foreign_finalizers,
                    uint64_t has_finalizer) {
  AihcMachine *machine = capability->machine;
  capability->pause_top = NULL;
  /* With several capabilities, a weak object is local when its key is a
     local mutable object. Only a collection moves such a key into gen2, and
     that collection moves the weak object too. See aihc_weak_promote_keys.
     Each other weak object is global, so its key and its fields must be
     global too. The caller collects, which moves only their graph into gen2,
     and calls again. A copy is not sufficient: the program keeps the original
     key, and the weak object would name the copy. */
  int local =
      machine->capability_count == 1 || aihc_weak_key_is_local(machine, key);
  if (!local) {
    const void *const fields[AIHC_ESCAPE_VALUES] = {key, value, finalizer,
                                                    foreign_finalizers};
    AihcSlot young[AIHC_ESCAPE_VALUES];
    unsigned count = 0;
    for (unsigned index = 0; index < AIHC_ESCAPE_VALUES; ++index) {
      if (aihc_weak_is_local(machine, fields[index])) {
        young[count++] = (AihcSlot)(uintptr_t)fields[index];
      }
    }
    if (count != 0) {
      aihc_escape_request(capability, young, count, 0);
      return NULL;
    }
  }
  AihcWeak *weak =
      (AihcWeak *)(local
                       ? aihc_gc_allocate(capability, AIHC_WEAK_WORDS)
                       : aihc_gc_allocate_global(capability, AIHC_WEAK_WORDS));
  weak->header = (AihcSlot)(uintptr_t)&aihc_weak_info;
  weak->key = aihc_untag_pointer(key);
  weak->value = (AihcSlot)(uintptr_t)value;
  weak->finalizer = (AihcSlot)(uintptr_t)finalizer;
  weak->foreign_finalizers = (AihcSlot)(uintptr_t)foreign_finalizers;
  weak->state =
      AIHC_WEAK_LIVE | (has_finalizer != 0 ? AIHC_WEAK_HAS_FINALIZER : 0);
  unsigned youngest = AIHC_GENERATION_STATIC;
  const void *fields[] = {value, finalizer, foreign_finalizers};
  for (size_t index = 0; index < sizeof(fields) / sizeof(fields[0]); ++index) {
    unsigned generation = aihc_weak_generation(machine, fields[index]);
    if (generation < youngest) {
      youngest = generation;
    }
  }
  aihc_weak_place(capability, weak, youngest);
  return weak;
}

int64_t aihc_weak_state(void *opaque_weak) {
  AihcWeak *weak = (AihcWeak *)aihc_untag_pointer(opaque_weak);
  return (int64_t)(__atomic_load_n(&weak->state, __ATOMIC_ACQUIRE) &
                   AIHC_WEAK_STATE_MASK);
}

/* The read barrier of a weak object. During a cycle, the mutator can store
   the result into a young object, where a store takes no deletion barrier.
   Thus the result is shaded, as GHC shades it in its non-moving collector. */
void *aihc_weak_read(AihcCapability *capability, void *opaque_weak,
                     int64_t field) {
  AihcWeak *weak = (AihcWeak *)aihc_untag_pointer(opaque_weak);
  /* deRefWeak# reads the value before the state. A kill clears the value
     after it changes the state, thus a value of zero has a dead state. */
  AihcSlot slot = field == 0   ? __atomic_load_n(&weak->value, __ATOMIC_ACQUIRE)
                  : field == 1 ? weak->finalizer
                               : weak->foreign_finalizers;
  if (slot != 0 && capability->machine->gen2_cycle_active) {
    aihc_shade_old(capability, aihc_untag(slot));
    aihc_barrier_finish(capability);
  }
  return (void *)(uintptr_t)slot;
}

int64_t aihc_weak_kill(AihcCapability *capability, void *opaque_weak,
                       void *foreign_finalizers) {
  AihcMachine *machine = capability->machine;
  AihcWeak *weak = (AihcWeak *)aihc_untag_pointer(opaque_weak);
  /* The lock orders the kill and aihc_weak_set_foreign_finalizers. */
  aihc_object_lock(machine);
  uint64_t state = weak->state;
  if ((state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_FINALIZED) {
    aihc_object_unlock(machine);
    return AIHC_WEAK_FINALIZED;
  }
  /* The caller read the finalizers before the kill. When another thread
     added a foreign finalizer since then, the caller reads again. */
  if (aihc_untag(weak->foreign_finalizers) !=
      aihc_untag_pointer(foreign_finalizers)) {
    aihc_object_unlock(machine);
    return AIHC_WEAK_KILL_AGAIN;
  }
  __atomic_store_n(&weak->state,
                   (state & ~(uint64_t)AIHC_WEAK_STATE_MASK) |
                       AIHC_WEAK_FINALIZED,
                   __ATOMIC_SEQ_CST);
  /* The caller read the finalizers with the read barrier. The weak lists
     drop the object at their next pass. */
  weak->key = NULL;
  __atomic_store_n(&weak->value, 0, __ATOMIC_RELEASE);
  weak->finalizer = 0;
  weak->foreign_finalizers = 0;
  aihc_object_unlock(machine);
  return (int64_t)(state & AIHC_WEAK_STATE_MASK);
}

int64_t aihc_weak_set_foreign_finalizers(AihcCapability *capability,
                                         void *opaque_weak, void *expected,
                                         void *finalizers) {
  AihcMachine *machine = capability->machine;
  capability->pause_top = NULL;
  AihcWeak *weak = (AihcWeak *)aihc_untag_pointer(opaque_weak);
  aihc_object_lock(machine);
  uint64_t state = weak->state;
  if ((state & AIHC_WEAK_STATE_MASK) != AIHC_WEAK_LIVE) {
    aihc_object_unlock(machine);
    return 0;
  }
  /* The new finalizers contain the finalizers that the caller read. When
     another thread changed them since then, the caller reads again. */
  if (aihc_untag(weak->foreign_finalizers) != aihc_untag_pointer(expected)) {
    aihc_object_unlock(machine);
    return AIHC_WEAK_SET_AGAIN;
  }
  /* A weak object of the old list names only old objects, and a global
     weak object names only global objects. The collection of the caller
     promotes the finalizers. */
  if (((state & AIHC_WEAK_ON_OLD_LIST) != 0 &&
       aihc_weak_generation(machine, finalizers) < 2) ||
      (machine->capability_count > 1 && !aihc_weak_is_local(machine, weak) &&
       aihc_weak_is_local(machine, finalizers))) {
    aihc_object_unlock(machine);
    AihcSlot young = (AihcSlot)(uintptr_t)finalizers;
    aihc_escape_request(capability, &young, 1, 0);
    return 2;
  }
  if (machine->gen2_cycle_active) {
    aihc_shade_old(capability, aihc_untag(weak->foreign_finalizers));
  }
  weak->foreign_finalizers = (AihcSlot)(uintptr_t)finalizers;
  if ((state & AIHC_WEAK_ON_GEN1_LIST) != 0 &&
      aihc_weak_generation(machine, finalizers) == 0) {
    capability->weak_gen1_changed = 1;
  }
  __atomic_store_n(&weak->state, state | AIHC_WEAK_HAS_FINALIZER,
                   __ATOMIC_SEQ_CST);
  aihc_object_unlock(machine);
  if (machine->gen2_cycle_active) {
    aihc_barrier_finish(capability);
  }
  return 1;
}

int64_t aihc_weak_set_dispatch(AihcCapability *capability, void *action) {
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  if (machine->weak_dispatch == NULL) {
    machine->weak_dispatch = (AihcValue *)action;
    if (machine->gen2_cycle_active) {
      aihc_shade_old(capability, aihc_untag_pointer(action));
    }
  }
  aihc_object_unlock(machine);
  if (machine->gen2_cycle_active) {
    aihc_barrier_finish(capability);
  }
  return 1;
}

int64_t aihc_weak_pending(AihcCapability *capability) {
  if (capability->weak_queue_count == 0) {
    /* The finalizer thread stops. The next collection that finds a dead
       weak object starts another one. */
    capability->weak_thread = 0;
  }
  return (int64_t)capability->weak_queue_count;
}

void *aihc_weak_take(AihcCapability *capability) {
  if (capability->weak_queue_count == 0) {
    aihc_fail("the finalizer queue is empty");
  }
  return capability->weak_queue[--capability->weak_queue_count];
}

int aihc_weak_batch_waiting(const AihcCapability *capability) {
  return capability->weak_queue_count != 0 && capability->weak_thread == 0 &&
         __atomic_load_n(&capability->machine->weak_dispatch,
                         __ATOMIC_ACQUIRE) != NULL;
}

int64_t aihc_stable_name_escapes(AihcCapability *capability,
                                 const AihcValue *value) {
  int64_t escapes =
      capability->machine->capability_count > 1 &&
      aihc_promote_is_young(capability->machine, aihc_untag_pointer(value));
  capability->pause_top = NULL;
  if (escapes) {
    AihcSlot young = (AihcSlot)(uintptr_t)value;
    aihc_escape_request(capability, &young, 1, 0);
  }
  return escapes;
}

/* A copy into a global array with several capabilities promotes each
   element. The first pass promotes into a buffer and stores nothing, so a
   promotion that needs a collection leaves the target as it was, and the
   copy runs again after the collection. The second pass stores. Another
   capability can read the target now. The release fence orders the stores
   into the promoted copies before each store of the second pass, as the
   release store of writeArray# does for one element. An element that needed
   no promotion was published before, and its data dependency gives the
   order.

   The memcpy needs one assumption that the C standard does not give: it
   writes each element as one unit, so a reader never finds a part of a new
   element. The source, the target, and the size are multiples of eight
   bytes. See "Access rules" in docs/multi-threaded-rts-design.md. */
int64_t aihc_array_copy_escaping(AihcCapability *capability, AihcValue *source,
                                 uint64_t source_offset, AihcValue *target,
                                 uint64_t target_offset, uint64_t count) {
  source = aihc_untag_pointer(source);
  target = aihc_untag_pointer(target);
  AihcValue *top = capability->pause_top;
  capability->pause_top = NULL;
  if (capability->machine->capability_count < 2 ||
      aihc_promote_is_young(capability->machine, target) || count == 0) {
    return 0;
  }
  if (source_offset > aihc_array_length(source) ||
      count > aihc_array_length(source) - source_offset ||
      target_offset > aihc_array_length(target) ||
      count > aihc_array_length(target) - target_offset) {
    aihc_fail("boxed-array copy range is invalid");
  }
  AihcSlot *buffer = malloc(count * sizeof(*buffer));
  if (buffer == NULL) {
    aihc_fail("out of memory");
  }
  const AihcSlot *from = aihc_array_elements(source) + source_offset;
  for (uint64_t index = 0; index < count; ++index) {
    capability->pause_top = top;
    buffer[index] = aihc_escape(
        capability, target, __atomic_load_n(&from[index], __ATOMIC_ACQUIRE));
    if (buffer[index] == AIHC_ESCAPE_COLLECT) {
      free(buffer);
      return 2;
    }
  }
  aihc_write_barrier_range(capability, target, target_offset, count);
  __atomic_thread_fence(__ATOMIC_RELEASE);
  memcpy(aihc_array_elements(target) + target_offset, buffer,
         count * sizeof(*buffer));
  free(buffer);
  return 1;
}

AihcSlot aihc_escape_in_operation(AihcCapability *capability,
                                  const AihcValue *object, AihcSlot value,
                                  AihcValue *continuation) {
  capability->pause_top = continuation;
  AihcSlot stored = aihc_escape(capability, object, value);
  if (stored != AIHC_ESCAPE_COLLECT) {
    return stored;
  }
  AihcSlot roots[2] = {value, (AihcSlot)(uintptr_t)continuation};
  aihc_escape_collect(capability, 2, roots, NULL);
  return roots[0];
}

/* A reference to a young indirection or a young evaluated thunk goes to its
   target. A global object is never followed: a static indirection can name
   itself. The result keeps the pointer tag of the last field read. */
static AihcSlot aihc_promote_follow(const AihcMachine *machine, AihcSlot slot) {
  AihcValue *value = aihc_untag(slot);
  while (aihc_promote_is_young(machine, value) &&
         aihc_follows_to_field_zero(value)) {
    slot = value->fields[0];
    value = aihc_untag(slot);
  }
  return slot;
}

/* What a promotion does with one young object. */
typedef enum {
  /* An immutable object: the promotion copies it and leaves the original
     as it is. An unclaimed thunk is copied as well, and the original
     becomes an indirection to the copy, so the evaluation is shared. */
  AIHC_PROMOTE_COPY,
  /* A young pinned block without pointer fields: the block moves into gen2
     in place. */
  AIHC_PROMOTE_IN_PLACE,
  /* A mutable object or a claimed thunk: a write or an update through a
     stale pointer must reach the copy, so the promotion runs a collection
     that updates every reference. */
  AIHC_PROMOTE_COLLECT,
} AihcPromoteRule;

/* An unclaimed thunk is copied only after the pause walk: otherwise it can
   be under evaluation, and its update would not reach the copy. */
static AihcPromoteRule aihc_promote_rule(const AihcValue *value,
                                         int copy_thunks) {
  if ((value->header & AIHC_HEADER_TAG_MASK) != 0) {
    return AIHC_PROMOTE_COLLECT;
  }
  AihcObjectKind kind = aihc_value_info_table(value)->object_kind;
  switch (kind) {
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_CLOSURE:
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
    return AIHC_PROMOTE_COPY;
  case AIHC_OBJECT_THUNK:
    return copy_thunks ? AIHC_PROMOTE_COPY : AIHC_PROMOTE_COLLECT;
  case AIHC_OBJECT_BYTE_ARRAY: {
    AihcRegionKind region = aihc_region_kind(value);
    if (region == AIHC_REGION_LARGE || region == AIHC_REGION_PINNED ||
        (region == AIHC_REGION_OUTSIDE && aihc_outside_is_pinned(value))) {
      return AIHC_PROMOTE_IN_PLACE;
    }
    /* No thread writes a frozen byte array, so a stale pointer to the
       original reads the same bytes as the copy. */
    return aihc_value_info_table(value) == &aihc_frozen_byte_array_info
               ? AIHC_PROMOTE_COPY
               : AIHC_PROMOTE_COLLECT;
  }
  default:
    return AIHC_PROMOTE_COLLECT;
  }
}

/* The state of one check of a young graph before an escape collection. */
typedef struct {
  AihcMachine *machine;
  /* The young objects the check reached, and the check result. */
  AihcAddressSet seen;
  AihcValueWorklist check;
  /* Whether the pause walk ran, so an unclaimed thunk is not under
     evaluation. */
  int copy_thunks;
  /* Whether the check reached a young object outside the nurseries: an
     object of gen1 or a young pinned block of gen1. */
  int reaches_gen1;
  /* Whether the check reached a blackhole queue. The global queues of a
     thread come before its young queues, so a collection that moves only
     part of a queue list into gen2 could break that order. The escape
     collection then moves every young survivor. */
  int reaches_queue;
  /* The capability of the promotion. An original with a copy in its copy
     tables is not checked: the escape collection sends it to its copy. */
  const AihcCapability *capability;
} AihcPromotion;

/* The check: a visitor that queues each young object it has not seen. */
static AihcSlot aihc_promote_check_slot(AihcSlot slot, void *opaque) {
  AihcPromotion *promotion = opaque;
  /* A collection of the nursery alone does not follow an indirection or
     an evaluated thunk of gen1, so the walk notes each one it follows. */
  for (AihcValue *each = aihc_untag(slot);
       aihc_promote_is_young(promotion->machine, each) &&
       aihc_follows_to_field_zero(each);
       each = aihc_untag(each->fields[0])) {
    if (!aihc_in_any_nursery(promotion->machine, each)) {
      promotion->reaches_gen1 = 1;
    }
  }
  AihcValue *value = aihc_untag(aihc_promote_follow(promotion->machine, slot));
  if (!aihc_promote_is_young(promotion->machine, value)) {
    return slot;
  }
  /* A collection of the nursery alone does not send a gen1 original to its
     copy, so an original with a copy in gen1 also needs gen1. */
  if (!aihc_in_any_nursery(promotion->machine, value)) {
    promotion->reaches_gen1 = 1;
  }
  if (aihc_promoted_copy(promotion->capability, value) == NULL &&
      aihc_address_set_insert(&promotion->seen, value)) {
    aihc_value_worklist_push(&promotion->check, value);
  }
  return slot;
}

/* Whether the young graph of a value holds an object that a copy cannot
   promote. When it does, the walk still visits the whole young graph, so
   reaches_gen1 tells the escape collection whether it must copy gen1. */
static int aihc_promote_needs_collection(AihcPromotion *promotion,
                                         AihcValue *value) {
  (void)aihc_promote_check_slot((AihcSlot)(uintptr_t)value, promotion);
  int collect = 0;
  while (promotion->check.count != 0) {
    AihcValue *object = promotion->check.items[--promotion->check.count];
    AihcPromoteRule rule = aihc_promote_rule(object, promotion->copy_thunks);
    if (rule == AIHC_PROMOTE_COPY &&
        aihc_value_kind(object) != AIHC_OBJECT_BYTE_ARRAY) {
      aihc_visit_plain_fields(object, aihc_promote_check_slot, promotion);
    } else if (rule == AIHC_PROMOTE_COLLECT) {
      collect = 1;
      AihcObjectKind kind = aihc_value_info_table(object)->object_kind;
      if ((object->header & AIHC_HEADER_TAG_MASK) == 0 &&
          (kind == AIHC_OBJECT_THUNK || kind == AIHC_OBJECT_BYTE_ARRAY)) {
        /* A young thunk before the pause walk has plain fields, and a
           mutable byte array has none. */
        if (kind == AIHC_OBJECT_THUNK) {
          aihc_visit_plain_fields(object, aihc_promote_check_slot, promotion);
        }
      } else if ((object->header & AIHC_HEADER_TAG_MASK) == 0 &&
                 (kind == AIHC_OBJECT_ARRAY || kind == AIHC_OBJECT_MVAR)) {
        /* The object is local, so no other capability changes it now. A
           mutable variable with a small young graph in the nursery is a
           usual key of a weak object, and gen1 can be large. */
        if (kind == AIHC_OBJECT_ARRAY) {
          aihc_visit_plain_fields(object, aihc_promote_check_slot, promotion);
        } else {
          (void)aihc_visit_runtime_object(object, aihc_promote_check_slot,
                                          promotion);
        }
      } else if ((object->header & AIHC_HEADER_TAG_MASK) == 0 &&
                 kind == AIHC_OBJECT_WEAK) {
        /* A weak object goes into gen2 with its key and its fields. */
        const AihcWeak *weak = (const AihcWeak *)object;
        const AihcSlot fields[] = {(AihcSlot)(uintptr_t)weak->key, weak->value,
                                   weak->finalizer, weak->foreign_finalizers};
        for (size_t index = 0; index < sizeof(fields) / sizeof(*fields);
             ++index) {
          (void)aihc_promote_check_slot(fields[index], promotion);
        }
      } else {
        /* The walk does not know the fields of the other objects and of a
           claimed thunk, so the escape collection copies gen1. */
        promotion->reaches_gen1 = 1;
        AihcObjectKind word_kind =
            (object->header & AIHC_HEADER_TAG_MASK) != 0 &&
                    object->fields[0] != 0
                ? aihc_value_kind(aihc_untag(object->fields[0]))
                : kind;
        if (kind == AIHC_OBJECT_BLACKHOLE_QUEUE ||
            kind == AIHC_OBJECT_BLACKHOLE_WAITER ||
            word_kind == AIHC_OBJECT_BLACKHOLE_QUEUE) {
          promotion->reaches_queue = 1;
        }
      }
    }
  }
  return collect;
}

/* The state of one promotion by a copy. Each original that the copy
   reached has a forwarding header to its copy until the promotion ends, so
   a second reference finds the copy without a table. No other capability
   reaches a local object, and the promotion runs no collection, so no
   other code reads these headers. */
typedef struct {
  AihcMachine *machine;
  /* The capability whose gen2 segments take the copies, and the slot bytes
     the copies took. */
  AihcCapability *capability;
  uint64_t gen2_slot_bytes;
  /* The bytes of the copies, and the part whose original was in the
     nursery of the capability. */
  uint64_t copied_bytes;
  uint64_t nursery_bytes;
  AihcValueWorklist *originals;
  AihcValueWorklist *pending;
  /* Whether the pause walk ran, so an unclaimed thunk is not under
     evaluation. */
  int copy_thunks;
  /* Whether the copy reached an object that only a collection promotes. */
  int blocked;
} AihcPromoteCopy;

/* A reference to a young indirection or a young evaluated thunk goes to its
   target, as in aihc_promote_follow. A forwarded original is a copied
   object, which is neither. */
static AihcSlot aihc_promote_copy_follow(const AihcMachine *machine,
                                         AihcSlot slot) {
  AihcValue *value = aihc_untag(slot);
  while (aihc_promote_is_young(machine, value) &&
         !aihc_header_is_forward(value->header) &&
         aihc_follows_to_field_zero(value)) {
    slot = value->fields[0];
    value = aihc_untag(slot);
  }
  return slot;
}

/* Promote one young object and return its global copy. An object that
   only a collection promotes blocks the copy, and the result is then the
   original. */
static AihcValue *aihc_promote_object(AihcPromoteCopy *state,
                                      AihcValue *original) {
  AihcSlot header = original->header;
  if (aihc_header_is_forward(header)) {
    return aihc_header_forward(header);
  }
  if (state->blocked) {
    return original;
  }
  /* An earlier promotion copied the original. Its copy has the same value,
     so the graph takes that copy, and the original is not copied again. */
  AihcValue *known = aihc_promoted_copy(state->capability, original);
  if (known != NULL) {
    return known;
  }
  AihcPromoteRule rule = aihc_promote_rule(original, state->copy_thunks);
  if (rule == AIHC_PROMOTE_COLLECT) {
    state->blocked = 1;
    return original;
  }
  AihcMachine *machine = state->machine;
  if (rule == AIHC_PROMOTE_IN_PLACE) {
    /* The block has no pointer fields, so it can stay in gen2 when a later
       object blocks the copy. In gen2, the block is no longer young, and a
       second reference does not reach this function. */
    AihcPinnedBlock *block = aihc_pinned_block_of(original);
    unsigned generation = aihc_pinned_generation(block);
    aihc_fixed_move(machine, generation, 2, aihc_pinned_bytes(block));
    aihc_pinned_set_generation(block, 2);
    if (machine->gen2_cycle_active) {
      block->bytes |= AIHC_PINNED_CYCLE_MARK;
    }
    if (aihc_local_old) {
      aihc_object_share(original);
    }
    return original;
  }
  uint64_t words = aihc_gc_words(original);
  int byte_array = aihc_value_kind(original) == AIHC_OBJECT_BYTE_ARRAY;
  size_t bytes = sizeof(AihcSlot) * words;
  AihcValue *copy;
  /* Most objects have a few words, as in aihc_copy. */
  if (words <= 8) {
    copy = (AihcValue *)aihc_gen2_allocate_small(state->capability, words,
                                                 &state->gen2_slot_bytes);
    AihcSlot *to = (AihcSlot *)copy;
    const AihcSlot *from = (const AihcSlot *)original;
    for (uint64_t index = 0; index < words; ++index) {
      to[index] = from[index];
    }
  } else {
    copy = (AihcValue *)aihc_gen2_allocate(state->capability, bytes,
                                           &state->gen2_slot_bytes);
    memcpy(copy, original, bytes);
  }
  if (aihc_local_old) {
    aihc_object_share(copy);
  }
  state->capability->gc_copied_bytes[2] += bytes;
  state->copied_bytes += bytes;
  if (aihc_in_nursery(state->capability, original)) {
    state->nursery_bytes += bytes;
  }
  original->header = (AihcSlot)(uintptr_t)copy | AIHC_HEADER_FORWARD |
                     AIHC_HEADER_FORWARD_GEN2;
  aihc_value_worklist_push(state->originals, original);
  if (!byte_array) {
    /* A byte array has no pointer fields. */
    aihc_value_worklist_push(state->pending, copy);
  }
  return copy;
}

static AihcSlot aihc_promote_slot(AihcSlot slot, void *opaque) {
  AihcPromoteCopy *state = opaque;
  AihcSlot followed = aihc_promote_copy_follow(state->machine, slot);
  AihcValue *value = aihc_untag(followed);
  if (!aihc_promote_is_young(state->machine, value)) {
    return followed;
  }
  return aihc_tag_pointer(aihc_promote_object(state, value),
                          aihc_tag_of(followed));
}

/* Give back the gen2 slot of a copy that a blocked promotion made. The
   slot is in a segment that this capability took for its allocation, and
   a sweep reaches only the segments of a finished cycle, so no other
   capability changes the occupied map of the segment now. A mutator can
   shade a slot of the segment, so the mark is cleared with an atomic AND.
   Every slot below the cursor stays occupied. The result is the bytes of
   the slot. */
static uint64_t aihc_gen2_release_copy(AihcValue *copy) {
  AihcSegment *segment = aihc_segment_of(copy);
  uint32_t slot = aihc_segment_slot_of(segment, copy);
  uint64_t bit = UINT64_C(1) << (slot & 63U);
  segment->occupied[slot >> 6] &= ~bit;
  __atomic_fetch_and(&segment->bitmap[slot >> 6], ~bit, __ATOMIC_RELAXED);
  __atomic_fetch_and(&segment->shared[slot >> 6], ~bit, __ATOMIC_RELAXED);
  if (slot < segment->cursor) {
    segment->cursor = slot;
  }
  return aihc_segment_slot_bytes(segment);
}

/* The end of a promotion by a copy: each original gets its header back.
   After a complete copy, an unclaimed thunk becomes an indirection to its
   copy, so the evaluation is shared. The rest of the thunk becomes slop,
   which reads as zero words. Each other original stays, because compiled
   code reads its fields, and the copy table records its copy. After a
   blocked copy, each copy goes, so the escape collection finds the heap as
   the promotion found it. */
static void aihc_promote_restore(AihcPromoteCopy *state) {
  AihcValueWorklist *originals = state->originals;
  for (size_t index = 0; index < originals->count; ++index) {
    AihcValue *original = originals->items[index];
    AihcValue *copy = aihc_header_forward(original->header);
    uint64_t words = aihc_gc_words(copy) - AIHC_ERA_WORDS;
    if (state->blocked) {
      original->header = copy->header;
      state->gen2_slot_bytes -= aihc_gen2_release_copy(copy);
    } else if (aihc_value_info_table(copy)->object_kind == AIHC_OBJECT_THUNK) {
      original->header = (AihcSlot)(uintptr_t)&aihc_indirection_info;
      original->fields[0] = (AihcSlot)(uintptr_t)copy;
      for (uint64_t field = 1; field + 1 < words; ++field) {
        original->fields[field] = 0;
      }
      aihc_era_indirection(original, words);
    } else {
      original->header = copy->header;
      /* A thaw gives a frozen byte array a mutable header again, in place.
         Thus the table records only objects that stay immutable. A byte
         array has no pointer fields, so its copy is not shared work. */
      if (aihc_value_kind(original) != AIHC_OBJECT_BYTE_ARRAY) {
        aihc_copy_table_insert(aihc_copy_table_for(state->capability, original),
                               original, copy);
      }
    }
  }
  originals->count = 0;
  state->pending->count = 0;
}

/* The check walks the whole young graph, so the escape collection knows
   whether the graph reaches gen1 or a blackhole queue. */
static void aihc_escape_request(AihcCapability *capability,
                                const AihcSlot *values, unsigned count,
                                int copy_thunks) {
  AihcGcWork *work = &aihc_gc_works[capability->index];
  if (aihc_local_old) {
    /* The publish after the collection shares the values. */
    for (unsigned index = 0; index < count; ++index) {
      work->escape_values[index] = values[index];
    }
    work->escape_value_count = count;
    work->escape_reaches_gen1 = 0;
    work->publish_all = 0;
    return;
  }
  AihcPromotion promotion = {.machine = capability->machine,
                             .copy_thunks = copy_thunks,
                             .capability = capability};
  for (unsigned index = 0; index < count; ++index) {
    (void)aihc_promote_needs_collection(&promotion, aihc_untag(values[index]));
    work->escape_values[index] = values[index];
  }
  /* The weak objects of the keys follow. A key of the second list is in gen1,
     or the escape does not reach it. */
  int found;
  do {
    found = 0;
    for (int list = 0; list <= promotion.reaches_gen1; ++list) {
      for (AihcWeak *weak = capability->weak_young[list]; weak != NULL;
           weak = weak->link) {
        if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE &&
            aihc_address_set_contains(&promotion.seen, weak->key) &&
            !aihc_address_set_contains(&promotion.seen, (AihcValue *)weak)) {
          (void)aihc_promote_needs_collection(&promotion, (AihcValue *)weak);
          found = 1;
        }
      }
    }
  } while (found);
  free(promotion.seen.slots);
  free(promotion.check.items);
  work->escape_value_count = promotion.reaches_queue ? 0 : count;
  work->escape_reaches_gen1 = promotion.reaches_gen1;
}

static AihcSlot aihc_publish_value(AihcCapability *capability, AihcSlot slot,
                                   int copy_thunks);

/* Promote a value by a copy, or give zero when the promotion needs a
   collection. The result keeps the pointer tag of the value. With
   no_evaluations, no young thunk of the graph is under evaluation, and the
   copy needs no pause walk. */
static AihcSlot aihc_promote_copy(AihcCapability *capability, AihcSlot slot,
                                  int no_evaluations) {
  AihcMachine *machine = capability->machine;
  AihcValue *top = capability->pause_top;
  capability->pause_top = NULL;
  slot = aihc_promote_follow(machine, slot);
  AihcValue *value = aihc_untag(slot);
  if (!aihc_promote_is_young(machine, value)) {
    if (aihc_local_owes(capability)) {
      /* As in aihc_escape_unlocked. */
      aihc_shade_old(capability, value);
      aihc_shade_finish(capability);
    }
    return slot;
  }
  /* The pause walk claims each thunk under evaluation, so the copy finds
     it claimed, and copies each unclaimed thunk. */
  int copy_thunks = no_evaluations || top != NULL;
  if (!no_evaluations && top != NULL) {
    aihc_pause(capability, capability->current_thread, top);
  }
  if (aihc_local_old) {
    return aihc_publish_value(capability, slot, copy_thunks);
  }
  AihcGcWork *work = &aihc_gc_works[capability->index];
  AihcPromoteCopy state = {.machine = machine,
                           .capability = capability,
                           .originals = &work->promote_originals,
                           .pending = &work->promote_pending,
                           .copy_thunks = copy_thunks};
  AihcValue *copy = aihc_promote_object(&state, value);
  while (!state.blocked && state.pending->count != 0) {
    AihcValue *object = state.pending->items[--state.pending->count];
    aihc_visit_plain_fields(object, aihc_promote_slot, &state);
  }
  aihc_promote_restore(&state);
  aihc_gen2_account(machine, state.gen2_slot_bytes);
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  if (state.blocked) {
    ++profile->promotion_blocked_count;
    aihc_escape_request(capability, &slot, 1, copy_thunks);
    return 0;
  }
  aihc_histogram_add(&profile->promotion_bytes, state.copied_bytes);
  profile->promotion_nursery_bytes += state.nursery_bytes;
  profile->promotion_gen1_bytes += state.copied_bytes - state.nursery_bytes;
  /* The verifier of the next collection checks the copies. The nursery is
     not empty here, so the verifier cannot run now. */
  return aihc_tag_pointer(copy, aihc_tag_of(slot));
}

/* The local old space mode: publish in place.

   A private object is in the nursery of the capability or it is an old
   object without the shared bit. A publish makes the private graph of a
   value reachable for the other capabilities. It sets the shared bit of
   each private old object, which does not move. It copies each nursery
   object that a promotion by a copy can take, and the copy is shared. A
   field of a shared object then names only shared objects.

   A publish stops at a nursery object that only a collection promotes. It
   does not undo its work. The objects whose fields it did not visit stay
   in the pending list of the capability. The collection that follows
   scans them, and the publish after the collection visits them. The
   nursery is then empty, so that publish does not stop. */
typedef struct {
  AihcPromoteCopy copy;
  /* The publish reached a blackhole queue. The global queues of a thread
     come before its private queues, so the capability then shares each
     object that it reaches. */
  int reaches_queue;
  /* Not zero while the capability shares each object that it reaches. */
  int all;
  uint64_t shared_bytes;
  /* The slot bytes of the private objects that became shared. */
  uint64_t shared_slot_bytes;
} AihcPublish;

/* A private old object became shared. The gen2 cycle decides about it
   from now on. In an active cycle, the object is black when its slot got a
   mark at its allocation. If not, the marker gets the object. After a
   cycle, a segment that waits for its sweep keeps only the marked shared
   slots, so the object gets a mark. */
static void aihc_publish_note(AihcPublish *publish, AihcValue *value) {
  AihcCapability *capability = publish->copy.capability;
  AihcMachine *machine = publish->copy.machine;
  if (machine->capability_count < 2) {
    return;
  }
  if (aihc_region_kind(value) != AIHC_REGION_GEN2) {
    if (machine->gen2_cycle_active) {
      __atomic_fetch_or(&aihc_pinned_block_of(value)->bytes,
                        AIHC_PINNED_CYCLE_MARK, __ATOMIC_RELAXED);
    }
    return;
  }
  AihcSegment *segment = aihc_segment_of(value);
  uint32_t slot = aihc_segment_slot_of(segment, value);
  uint64_t slot_bytes = aihc_segment_slot_bytes(segment);
  publish->shared_slot_bytes += slot_bytes;
  if (machine->gen2_cycle_active) {
    if (__atomic_load_n(&segment->epoch, __ATOMIC_ACQUIRE) ==
            machine->gen2_epoch &&
        aihc_segment_test(segment, slot)) {
      __atomic_fetch_add(&machine->gen2_marked_bytes, slot_bytes,
                         __ATOMIC_RELAXED);
    } else {
      aihc_mark_buffer_push(&aihc_mark_buffers[capability->index],
                            (uintptr_t)value);
    }
  } else if (__atomic_load_n(&segment->unswept, __ATOMIC_RELAXED)) {
    aihc_gen2_lock_acquire();
    if (segment->unswept) {
      if (segment->epoch != machine->gen2_epoch) {
        memset(segment->bitmap, 0, sizeof(segment->bitmap));
        __atomic_store_n(&segment->epoch, machine->gen2_epoch,
                         __ATOMIC_RELEASE);
      }
      aihc_segment_set(machine, segment, slot);
    }
    aihc_gen2_lock_release();
  }
}

static AihcPublish aihc_publish_begin(AihcCapability *capability,
                                      int copy_thunks, int all) {
  AihcGcWork *work = &aihc_gc_works[capability->index];
  return (AihcPublish){.copy = {.machine = capability->machine,
                                .capability = capability,
                                .originals = &work->promote_originals,
                                .pending = &work->promote_pending,
                                .copy_thunks = copy_thunks},
                       .all = all};
}

/* Publish one object, with no step through an indirection. The result is
   the shared object: the object itself or its copy. */
static AihcValue *aihc_publish_object(AihcPublish *publish, AihcValue *value) {
  AihcPromoteCopy *state = &publish->copy;
  AihcMachine *machine = state->machine;
  if (!aihc_promote_is_young(machine, value)) {
    if (aihc_marker_split && machine->gen2_cycle_active) {
      /* The shared object that the publish reaches can have its only
         reference of the snapshot in a private object. */
      aihc_shade_old(state->capability, value);
    }
    return value;
  }
  if (aihc_header_is_forward(value->header)) {
    return aihc_header_forward(value->header);
  }
  if (state->blocked) {
    return value;
  }
  if (aihc_in_any_nursery(machine, value)) {
    return aihc_promote_object(state, value);
  }
  AihcRegionKind region = aihc_region_kind(value);
  int tagged = (value->header & AIHC_HEADER_TAG_MASK) != 0;
  AihcObjectKind kind = aihc_value_info_table(value)->object_kind;
  if (region != AIHC_REGION_GEN2 &&
      aihc_pinned_generation(aihc_pinned_block_of(value)) < 2) {
    /* A young fixed block. A byte array moves into gen2 in place. A
       collection moves each other block. */
    if (!tagged && kind == AIHC_OBJECT_BYTE_ARRAY) {
      return aihc_promote_object(state, value);
    }
    state->blocked = 1;
    return value;
  }
  if (!tagged && kind == AIHC_OBJECT_THUNK && !state->copy_thunks) {
    /* The running thread can have entered the thunk without a claim. */
    state->blocked = 1;
    return value;
  }
  if (!publish->all && (kind == AIHC_OBJECT_BLACKHOLE_QUEUE ||
                        kind == AIHC_OBJECT_BLACKHOLE_WAITER)) {
    publish->reaches_queue = 1;
    state->blocked = 1;
    return value;
  }
  aihc_object_share(value);
  aihc_publish_note(publish, value);
  publish->shared_bytes += sizeof(AihcSlot) * aihc_gc_words(value);
  if (tagged || kind != AIHC_OBJECT_BYTE_ARRAY) {
    aihc_value_worklist_push(state->pending, value);
  }
  return value;
}

static AihcSlot aihc_publish_slot(AihcSlot slot, void *opaque) {
  AihcPublish *publish = opaque;
  AihcSlot followed = aihc_promote_copy_follow(publish->copy.machine, slot);
  AihcValue *value = aihc_untag(followed);
  if (value == NULL) {
    return followed;
  }
  return aihc_tag_pointer(aihc_publish_object(publish, value),
                          aihc_tag_of(followed));
}

/* Visit the fields of a shared object. */
static void aihc_publish_fields(AihcPublish *publish, AihcValue *object) {
  if (aihc_follows_to_field_zero(object)) {
    aihc_visit_slot(&object->fields[0], aihc_publish_slot, publish);
    return;
  }
  AihcObjectKind kind = aihc_value_kind(object);
  if (kind == AIHC_OBJECT_BLACKHOLE) {
    /* A claimed thunk. Its entry loaded the free variables before the
       claim, and no other capability reached the thunk until now. */
    aihc_drop_free_variables(publish->copy.capability, 0, object);
    aihc_visit_slot(&object->fields[0], aihc_publish_slot, publish);
    return;
  }
  if (kind == AIHC_OBJECT_WEAK) {
    /* A weak object is shared with its key and its fields. The key stays
       the same object. */
    AihcWeak *weak = (AihcWeak *)object;
    if (weak->key != NULL) {
      (void)aihc_publish_slot((AihcSlot)(uintptr_t)weak->key, publish);
    }
    aihc_visit_slot(&weak->value, aihc_publish_slot, publish);
    aihc_visit_slot(&weak->finalizer, aihc_publish_slot, publish);
    aihc_visit_slot(&weak->foreign_finalizers, aihc_publish_slot, publish);
    return;
  }
  if (!aihc_visit_runtime_object(object, aihc_publish_slot, publish)) {
    aihc_visit_plain_fields(object, aihc_publish_slot, publish);
  }
}

static void aihc_publish_drain(AihcPublish *publish) {
  AihcValueWorklist *pending = publish->copy.pending;
  while (!publish->copy.blocked && pending->count != 0) {
    AihcValue *object = pending->items[--pending->count];
    aihc_publish_fields(publish, object);
    if (publish->copy.blocked) {
      /* The visit did not publish each field. */
      aihc_value_worklist_push(pending, object);
    }
  }
}

/* Publish the frames of a stack from a frame down. The thunk of an update
   frame stays the same object, because the frame updates it. */
static void aihc_publish_frames(AihcPublish *publish, AihcValue *frame) {
  while (frame != NULL && aihc_region_kind(frame) == AIHC_REGION_STACK &&
         !publish->copy.blocked) {
    const AihcInfo *info = aihc_frame_info_table(frame);
    if (aihc_marker_split && publish->copy.machine->gen2_cycle_active) {
      aihc_shade_srt(publish->copy.capability, info->srt);
    }
    if (info->frame_kind == AIHC_FRAME_STOP || info->field_count == 0) {
      return;
    }
    const uint8_t *pointers = info->field_is_pointer;
    for (uint64_t index = 1; pointers != NULL && index < info->field_count;
         ++index) {
      if (!pointers[index] || frame->fields[index] == 0) {
        continue;
      }
      if (index == 1 && info->frame_kind == AIHC_FRAME_UPDATE) {
        AihcValue *thunk = aihc_untag(frame->fields[1]);
        if (aihc_publish_object(publish, thunk) != thunk) {
          /* A nursery thunk of an update frame moves in a collection. */
          publish->copy.blocked = 1;
        }
      } else {
        aihc_visit_slot(&frame->fields[index], aihc_publish_slot, publish);
      }
    }
    frame = aihc_untag(frame->fields[0]);
  }
}

/* The visitor for a root. A root can be a frame. */
static AihcSlot aihc_publish_root(AihcSlot slot, void *opaque) {
  AihcPublish *publish = opaque;
  AihcValue *value = aihc_untag(slot);
  if (value != NULL && aihc_region_kind(value) == AIHC_REGION_STACK) {
    aihc_publish_frames(publish, value);
    return slot;
  }
  return aihc_publish_slot(slot, publish);
}

/* The end of a publish. Each nursery original gets its header back, and
   the copy table records its copy. The result is zero when the publish
   stopped. The pending list then keeps its objects for the collection. */
static int aihc_publish_end(AihcPublish *publish) {
  AihcPromoteCopy *state = &publish->copy;
  int blocked = state->blocked;
  size_t pending = state->pending->count;
  state->blocked = 0;
  aihc_promote_restore(state);
  state->blocked = blocked;
  state->pending->count = pending;
  aihc_gen2_account(state->machine, state->gen2_slot_bytes);
  if (publish->shared_slot_bytes != 0) {
    /* The bytes move from the private count of the capability to the
       count of the gen2 cycle. */
    uint64_t *private = &aihc_private_bytes[state->capability->index];
    *private = *private > publish->shared_slot_bytes
                   ? *private - publish->shared_slot_bytes
                   : 0;
    __atomic_fetch_add(&state->machine->gen2.bytes, publish->shared_slot_bytes,
                       __ATOMIC_RELAXED);
  }
  if (state->machine->gen2_cycle_active) {
    aihc_shade_finish(state->capability);
  }
  AihcGcProfile *profile = &aihc_gc_profiles[state->capability->index];
  aihc_histogram_add(&profile->promotion_bytes, state->copied_bytes);
  profile->promotion_nursery_bytes += state->nursery_bytes;
  aihc_histogram_add(&profile->publish_bytes, publish->shared_bytes);
  if (blocked) {
    ++profile->promotion_blocked_count;
  }
  return !blocked;
}

/* Publish the roots and the stacks of threads. The caller holds the object
   lock, which guards the list of stacks. */
static void aihc_publish_threads(AihcPublish *publish, AihcThread **threads,
                                 uint64_t count) {
  AihcMachine *machine = publish->copy.machine;
  for (uint64_t index = 0; index < count; ++index) {
    AihcThread *thread = threads[index];
    aihc_visit_one_thread_roots(machine, thread, aihc_publish_root, publish);
    for (const AihcStack *stack = machine->stacks; stack != NULL;
         stack = stack->next) {
      /* A stack in operation has a stale top. Its frames are roots of
         its capability. */
      if (stack->thread == thread &&
          aihc_running_capability(machine, stack) == NULL) {
        aihc_publish_frames(publish, stack->top);
      }
    }
  }
  aihc_publish_drain(publish);
}

/* Share each object that the capability reaches. The nursery is empty: a
   collection ran before the call. */
static void aihc_publish_all(AihcCapability *capability, uint64_t root_count,
                             AihcSlot *roots) {
  AihcMachine *machine = capability->machine;
  AihcPublish publish = aihc_publish_begin(capability, 1, 1);
  aihc_object_lock(machine);
  aihc_publish_drain(&publish);
  aihc_visit_local_roots(capability, root_count, roots, aihc_publish_root,
                         &publish);
  for (const AihcStack *stack = machine->stacks; stack != NULL;
       stack = stack->next) {
    /* The roots of the capability give the frames of its stack in
       operation, and the top of that stack is stale. */
    if (stack->top != NULL && aihc_running_capability(machine, stack) == NULL &&
        aihc_stack_chunk_of(stack->top)->capability == capability) {
      aihc_publish_frames(&publish, stack->top);
    }
  }
  aihc_publish_drain(&publish);
  aihc_object_unlock(machine);
  if (!aihc_publish_end(&publish)) {
    aihc_fail("a publish of all objects stopped");
  }
  ++aihc_gc_profiles[capability->index].publish_all_count;
}

/* Publish the escape values after their collection. */
static void aihc_publish_after_collection(AihcCapability *capability) {
  AihcGcWork *work = &aihc_gc_works[capability->index];
  AihcPublish publish = aihc_publish_begin(capability, 1, 0);
  aihc_publish_drain(&publish);
  for (unsigned index = 0; index < work->published_count; ++index) {
    (void)aihc_publish_slot(work->published[index], &publish);
  }
  aihc_publish_drain(&publish);
  work->published_count = 0;
  if (!aihc_publish_end(&publish)) {
    if (!publish.reaches_queue) {
      aihc_fail("a publish after a collection stopped");
    }
    aihc_publish_all(capability, 0, NULL);
  }
}

/* The promotion of a value in the local old space mode. */
static AihcSlot aihc_publish_value(AihcCapability *capability, AihcSlot slot,
                                   int copy_thunks) {
  AihcGcWork *work = &aihc_gc_works[capability->index];
  AihcPublish publish = aihc_publish_begin(capability, copy_thunks, 0);
  aihc_publish_drain(&publish);
  AihcSlot shared = aihc_publish_slot(slot, &publish);
  aihc_publish_drain(&publish);
  if (aihc_publish_end(&publish)) {
    return shared;
  }
  work->escape_values[0] = slot;
  work->escape_value_count = publish.reaches_queue ? 0 : 1;
  work->escape_reaches_gen1 = 0;
  work->publish_all = publish.reaches_queue;
  return 0;
}

/* The most bytes of frames and of copies for the promotion of a pushed
   thread by a copy. A larger graph takes the collection. */
#define AIHC_PUSH_COPY_BYTES (UINT64_C(1) << 20)

/* The state of the promotion of a pushed thread by a copy. */
typedef struct {
  AihcPromoteCopy copy;
  /* The frames of the young chunks of the stack, each one time. The
     first pass visits the frames from next. */
  AihcAddressSet seen;
  AihcValueWorklist frames;
  size_t next;
  uint64_t frame_bytes;
  /* Zero in the first pass, which copies the young graph and changes no
     root. Not zero in the second pass, which gives each root its copy. */
  int rewrite;
} AihcPushCopy;

/* Stop the copy before an object that it must not take: an object with
   pointer fields in a large or pinned block, which has no gen2 slot, and an
   object that makes the copies larger than the limit. Thus the limit is
   also the limit of the work under the lock. */
static void aihc_push_copy_guard(AihcPushCopy *push, AihcSlot slot) {
  AihcMachine *machine = push->copy.machine;
  AihcValue *value = aihc_untag(aihc_promote_copy_follow(machine, slot));
  if (!aihc_promote_is_young(machine, value) ||
      aihc_header_is_forward(value->header) ||
      (value->header & AIHC_HEADER_TAG_MASK) != 0 ||
      aihc_promote_rule(value, push->copy.copy_thunks) != AIHC_PROMOTE_COPY ||
      aihc_promoted_copy(push->copy.capability, value) != NULL) {
    /* Not young, forwarded or claimed, or not for a copy into a slot. */
    return;
  }
  AihcRegionKind region = aihc_region_kind(value);
  uint64_t bytes = sizeof(AihcSlot) * aihc_gc_words(value);
  if (region == AIHC_REGION_LARGE || region == AIHC_REGION_PINNED ||
      region == AIHC_REGION_OUTSIDE ||
      push->copy.copied_bytes + push->frame_bytes + bytes >
          AIHC_PUSH_COPY_BYTES) {
    push->copy.blocked = 1;
  }
}

/* The visitor for the fields of a copy. */
static AihcSlot aihc_push_copy_child(AihcSlot slot, void *opaque) {
  AihcPushCopy *push = opaque;
  if (!push->copy.blocked) {
    aihc_push_copy_guard(push, slot);
  }
  return push->copy.blocked ? slot : aihc_promote_slot(slot, &push->copy);
}

static AihcSlot aihc_push_copy_slot(AihcSlot slot, void *opaque) {
  AihcPushCopy *push = opaque;
  AihcValue *value = aihc_untag(slot);
  if (value == NULL || push->copy.blocked) {
    return slot;
  }
  if (aihc_region_kind(value) == AIHC_REGION_STACK) {
    /* A frame does not move. The frames of an old chunk name no young
       object. */
    if (!push->rewrite &&
        aihc_chunk_generation(aihc_stack_chunk_of(value)) < 2 &&
        aihc_address_set_insert(&push->seen, value)) {
      aihc_value_worklist_push(&push->frames, value);
    }
    return slot;
  }
  if (!push->rewrite) {
    aihc_push_copy_guard(push, slot);
    if (push->copy.blocked) {
      return slot;
    }
  }
  AihcSlot promoted = aihc_promote_slot(slot, &push->copy);
  return push->rewrite ? promoted : slot;
}

static void aihc_push_copy_frame(AihcPushCopy *push, AihcValue *frame) {
  const AihcInfo *info = aihc_frame_info_table(frame);
  if (info->frame_kind == AIHC_FRAME_STOP || info->field_count == 0) {
    return;
  }
  if (!push->rewrite) {
    /* The pause of the thread marked each frame and claimed the thunk of
       each update frame. A frame without the mark can have a thunk under
       evaluation that no claim protects. The thunk field of an update
       frame is not shortened, and a young thunk there is claimed or
       evaluated, so the collection takes it. */
    if ((frame->header & AIHC_FRAME_PROCESSED) == 0 ||
        (info->frame_kind == AIHC_FRAME_UPDATE &&
         aihc_promote_is_young(push->copy.machine,
                               aihc_untag(frame->fields[1])))) {
      push->copy.blocked = 1;
      return;
    }
    push->frame_bytes += sizeof(AihcSlot) * aihc_frame_words(frame);
  }
  aihc_visit_frame_fields(frame, aihc_push_copy_slot, push);
}

static void aihc_push_copy_roots(AihcPushCopy *push, AihcThread *thread) {
  aihc_visit_one_thread_roots(push->copy.machine, thread, aihc_push_copy_slot,
                              push);
  for (const AihcStack *stack = push->copy.machine->stacks; stack != NULL;
       stack = stack->next) {
    if (stack->thread == thread) {
      (void)aihc_push_copy_slot((AihcSlot)(uintptr_t)stack->top, push);
    }
  }
}

/* Promote the young graph of a suspended thread by a copy, before a push
   of the thread to another capability. The result is zero when the graph
   needs a collection, and the call then changed nothing. Most pushed
   threads reach few young objects or none, and the collection of a push
   copies the gen1 of the capability. See "Thread movement" in
   docs/multi-threaded-rts-design.md.

   The roots are the fields of the thread record and the frames of the
   young chunks of its stack. The first pass copies the graph into gen2, as
   aihc_promote_copy does for a store. It stops at an object that only a
   collection promotes, and at the byte limit. The second pass gives each
   root its copy. Each original has its forwarding header until the end of
   the second pass.

   When the capability runs no thread, each of its threads has paused and
   claimed the thunks of its update frames. Thus an unclaimed thunk is not
   under evaluation, and the copy can take it. A running thread can have
   entered an unclaimed thunk, so the copy then stops at each thunk. */
int aihc_promote_thread_copy(AihcCapability *capability, AihcThread *thread) {
  AihcMachine *machine = capability->machine;
  if (machine->capability_count < 2 || aihc_local_old) {
    /* The local old space mode publishes the pushed threads as one group.
       See aihc_promote_threads. */
    return 0;
  }
  AihcGcWork *work = &aihc_gc_works[capability->index];
  AihcPushCopy push = {
      .copy = {.machine = machine,
               .capability = capability,
               .originals = &work->promote_originals,
               .pending = &work->promote_pending,
               .copy_thunks = capability->current_thread == NULL}};
  /* Other capabilities add stacks to the machine list under the lock. */
  aihc_object_lock(machine);
  aihc_push_copy_roots(&push, thread);
  while (!push.copy.blocked) {
    if (push.copy.copied_bytes + push.frame_bytes > AIHC_PUSH_COPY_BYTES) {
      push.copy.blocked = 1;
    } else if (push.next < push.frames.count) {
      aihc_push_copy_frame(&push, push.frames.items[push.next++]);
    } else if (push.copy.pending->count != 0) {
      AihcValue *object = push.copy.pending->items[--push.copy.pending->count];
      aihc_visit_plain_fields(object, aihc_push_copy_child, &push);
    } else {
      break;
    }
  }
  int copied = !push.copy.blocked;
  if (copied) {
    push.rewrite = 1;
    aihc_push_copy_roots(&push, thread);
    for (size_t index = 0; index < push.frames.count; ++index) {
      aihc_push_copy_frame(&push, push.frames.items[index]);
    }
  }
  aihc_promote_restore(&push.copy);
  aihc_object_unlock(machine);
  aihc_gen2_account(machine, push.copy.gen2_slot_bytes);
  free(push.seen.slots);
  free(push.frames.items);
  AihcGcProfile *profile = &aihc_gc_profiles[capability->index];
  if (copied) {
    aihc_histogram_add(&profile->push_copy_bytes, push.copy.copied_bytes);
  } else {
    ++profile->push_copy_blocked_count;
  }
  return copied;
}

/* The escape collection after a promotion that needed one. It moves the
   young graph of that value into gen2 and keeps the other survivors local,
   so the rest of the local heap does not become global. Otherwise each
   later store into an object of the old local heap escapes too. It copies
   gen1 when the graph reaches gen1. Also, it collects each generation that
   a usual collection collects at this time. Otherwise gen1 has no limit,
   and no pause completes a late gen2 cycle, in a thread that collects only
   for escapes. A full collection moves every young survivor into gen2, and
   thus also the values. Without the values, for example after another
   collection, a gen1 collection does the same. */
void aihc_escape_collect(AihcCapability *capability, uint64_t root_count,
                         AihcSlot *roots, const AihcSrt *srt) {
  AihcGcWork *work = &aihc_gc_works[capability->index];
  if (work->escape_value_count == 0 ||
      capability->machine->capability_count < 2) {
    aihc_promote_all(capability, AIHC_GC_REASON_ESCAPE, root_count, roots, srt);
    return;
  }
  unsigned collected = aihc_choose_generation(capability, 0);
  if (collected == 0 && work->escape_reaches_gen1) {
    collected = 1;
  }
  work->published_count = 0;
  aihc_collect(capability, AIHC_GC_REASON_ESCAPE, collected, 0,
               AIHC_PROMOTE_ESCAPE, 1, root_count, roots, srt);
  if (aihc_local_old) {
    aihc_publish_after_collection(capability);
  }
}

/* The state of the check of the threads of a push. */
typedef struct {
  AihcPromotion promotion;
  AihcThread *thread;
} AihcPushCheck;

static AihcSlot aihc_push_check_slot(AihcSlot slot, void *opaque) {
  AihcPushCheck *check = opaque;
  AihcPromotion *promotion = &check->promotion;
  AihcValue *value = aihc_untag(slot);
  if (value == NULL || promotion->reaches_gen1 ||
      aihc_region_kind(value) == AIHC_REGION_STACK) {
    return slot;
  }
  if (!aihc_in_any_nursery(promotion->machine, value)) {
    /* The check does not walk gen1, which can be large. */
    promotion->reaches_gen1 = aihc_promote_is_young(promotion->machine, value);
    return slot;
  }
  return aihc_promote_check_slot(slot, promotion);
}

/* Visit the fields of one nursery object of the check. */
static void aihc_push_check_object(AihcPushCheck *check, AihcValue *object) {
  AihcPromotion *promotion = &check->promotion;
  if ((object->header & AIHC_HEADER_TAG_MASK) != 0) {
    /* A claimed thunk: the check does not know its fields. */
    promotion->reaches_gen1 = 1;
    return;
  }
  switch (aihc_value_info_table(object)->object_kind) {
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_CLOSURE:
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
  case AIHC_OBJECT_THUNK:
  case AIHC_OBJECT_ARRAY:
    aihc_visit_plain_fields(object, aihc_push_check_slot, check);
    break;
  case AIHC_OBJECT_BYTE_ARRAY:
    break;
  case AIHC_OBJECT_MVAR:
    (void)aihc_visit_runtime_object(object, aihc_push_check_slot, check);
    break;
  case AIHC_OBJECT_WEAK: {
    const AihcWeak *weak = (const AihcWeak *)object;
    const AihcSlot fields[] = {(AihcSlot)(uintptr_t)weak->key, weak->value,
                               weak->finalizer, weak->foreign_finalizers};
    for (size_t index = 0; index < sizeof(fields) / sizeof(*fields); ++index) {
      (void)aihc_push_check_slot(fields[index], check);
    }
    break;
  }
  default:
    promotion->reaches_gen1 = 1;
    break;
  }
}

/* Whether the collection of a push must copy gen1. A collection of the
   nursery alone moves the young graphs of the threads into gen2 when they
   hold no object of gen1 and no frame of an older chunk. The check stops
   at the first such object, so its work has the nursery as its limit. It
   is conservative: it also reports an object whose fields it does not
   know. Most pushed threads hold a mutable object, which only a
   collection promotes, and a collection of gen1 for each push copied the
   gen1 of the capability again and again. */
static int aihc_push_reaches_gen1(AihcCapability *capability,
                                  AihcThread **threads, uint64_t count) {
  AihcMachine *machine = capability->machine;
  AihcPushCheck check = {
      .promotion = {.machine = machine, .capability = capability}};
  AihcPromotion *promotion = &check.promotion;
  aihc_object_lock(machine);
  for (uint64_t index = 0; index < count && !promotion->reaches_gen1; ++index) {
    AihcThread *thread = threads[index];
    aihc_visit_one_thread_roots(machine, thread, aihc_push_check_slot, &check);
    for (const AihcStack *stack = machine->stacks; stack != NULL;
         stack = stack->next) {
      if (stack->thread != thread) {
        continue;
      }
      AihcValue *frame = stack->top;
      while (frame != NULL && aihc_region_kind(frame) == AIHC_REGION_STACK &&
             !promotion->reaches_gen1) {
        unsigned generation = aihc_chunk_generation(aihc_stack_chunk_of(frame));
        const AihcInfo *info = aihc_frame_info_table(frame);
        if (generation >= 2 || info->frame_kind == AIHC_FRAME_STOP ||
            info->field_count == 0) {
          break;
        }
        if (generation == 1) {
          /* A collection of the nursery does not scan this chunk. */
          promotion->reaches_gen1 = 1;
          break;
        }
        aihc_visit_frame_fields(frame, aihc_push_check_slot, &check);
        frame = aihc_untag(frame->fields[0]);
      }
    }
  }
  int found;
  do {
    while (promotion->check.count != 0 && !promotion->reaches_gen1) {
      aihc_push_check_object(&check,
                             promotion->check.items[--promotion->check.count]);
    }
    /* The weak objects of the keys follow, as in aihc_escape_request. */
    found = 0;
    for (AihcWeak *weak = capability->weak_young[0];
         weak != NULL && !promotion->reaches_gen1; weak = weak->link) {
      if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE &&
          aihc_address_set_contains(&promotion->seen, weak->key) &&
          aihc_address_set_insert(&promotion->seen, (AihcValue *)weak)) {
        aihc_value_worklist_push(&promotion->check, (AihcValue *)weak);
        found = 1;
      }
    }
  } while (found && !promotion->reaches_gen1);
  aihc_object_unlock(machine);
  int reaches_gen1 = promotion->reaches_gen1;
  free(promotion->seen.slots);
  free(promotion->check.items);
  return reaches_gen1;
}

void aihc_promote_threads(AihcCapability *capability, AihcThread **threads,
                          uint64_t count) {
  if (capability->machine->capability_count < 2 || count == 0) {
    aihc_promote_all(capability, AIHC_GC_REASON_PUSH, 0, NULL, NULL);
    return;
  }
  AihcGcWork *work = &aihc_gc_works[capability->index];
  if (aihc_local_old) {
    AihcMachine *machine = capability->machine;
    AihcPublish publish =
        aihc_publish_begin(capability, capability->current_thread == NULL, 0);
    aihc_object_lock(machine);
    aihc_publish_drain(&publish);
    aihc_publish_threads(&publish, threads, count);
    aihc_object_unlock(machine);
    if (aihc_publish_end(&publish)) {
      ++aihc_gc_profiles[capability->index].publish_push_count;
      return;
    }
    if (publish.reaches_queue) {
      aihc_promote_all(capability, AIHC_GC_REASON_PUSH, 0, NULL, NULL);
      return;
    }
    work->promote_threads = threads;
    work->promote_thread_count = count;
    aihc_collect(capability, AIHC_GC_REASON_PUSH, 0, 0, AIHC_PROMOTE_ESCAPE, 1,
                 0, NULL, NULL);
    work->promote_threads = NULL;
    work->promote_thread_count = 0;
    publish = aihc_publish_begin(capability, 1, 0);
    aihc_object_lock(machine);
    aihc_publish_drain(&publish);
    aihc_publish_threads(&publish, threads, count);
    aihc_object_unlock(machine);
    if (!aihc_publish_end(&publish)) {
      if (!publish.reaches_queue) {
        aihc_fail("a publish of a pushed thread stopped");
      }
      aihc_publish_all(capability, 0, NULL);
    }
    return;
  }
  /* The push does not use the generation rule of the other collections:
     a full collection would make each young survivor global. */
  unsigned collected = aihc_push_reaches_gen1(capability, threads, count);
  work->promote_threads = threads;
  work->promote_thread_count = count;
  aihc_collect(capability, AIHC_GC_REASON_PUSH, collected, 0,
               AIHC_PROMOTE_ESCAPE, 1, 0, NULL, NULL);
  work->promote_threads = NULL;
  work->promote_thread_count = 0;
}

void aihc_promote_all(AihcCapability *capability, AihcGcReason reason,
                      uint64_t root_count, AihcSlot *roots,
                      const AihcSrt *srt) {
  aihc_collect(capability, reason, 1, 0, 1, 1, root_count, roots, srt);
  if (aihc_local_old && capability->machine->capability_count > 1) {
    aihc_gc_works[capability->index].publish_all = 0;
    aihc_publish_all(capability, root_count, roots);
  }
}

static AihcSlot aihc_escape_unlocked(AihcCapability *capability,
                                     const AihcValue *object, AihcSlot value,
                                     int no_evaluations) {
  AihcMachine *machine = capability->machine;
  if (machine->capability_count < 2 ||
      aihc_promote_is_young(machine, aihc_untag_pointer(object)) ||
      !aihc_promote_is_young(machine, aihc_untag(value))) {
    if (aihc_local_owes(capability) &&
        !aihc_promote_is_young(machine, aihc_untag_pointer(object))) {
      /* Before the local mark of the cycle, a shared value can have its
         only reference of the snapshot in a private object. The store
         gives it a reference that the marker does not scan again. */
      aihc_shade_old(capability, aihc_untag(value));
    }
    capability->pause_top = NULL;
    return value;
  }
  AihcSlot copy = aihc_promote_copy(capability, value, no_evaluations);
  return copy == 0 ? AIHC_ESCAPE_COLLECT : copy;
}

/* A promotion takes no heap lock. It reads and changes the local heap of
   its capability alone, which no other capability reaches, and it copies
   into the gen2 segments of its capability. The pause walk takes the object
   lock for its claims, and the segment lists take the gen2 lock. */
AihcSlot aihc_escape(AihcCapability *capability, const AihcValue *object,
                     AihcSlot value) {
  return aihc_escape_unlocked(capability, object, value, 0);
}

/* The update of a global thunk with its value. The free variables of the
   thunk are global, and a global object names no young object. Thus each
   young object of the value is new since the evaluation of the thunk
   started. A young thunk under evaluation has an update frame above the
   frame of this update, and the update comes after that frame returned.
   So no young thunk of the value is under evaluation, and a copy of an
   unclaimed thunk needs no pause walk. The walk would also claim each
   global thunk under evaluation under the object lock, and the update of
   each claimed thunk takes the lock again. */
AihcSlot aihc_escape_update(AihcCapability *capability, const AihcValue *object,
                            AihcSlot value) {
  return aihc_escape_unlocked(capability, object, value, 1);
}

AihcValue *aihc_promote(AihcCapability *capability, AihcValue *value,
                        uint64_t root_count, AihcSlot *roots,
                        const AihcSrt *srt) {
  AihcValue *copy = (AihcValue *)(uintptr_t)aihc_promote_copy(
      capability, (AihcSlot)(uintptr_t)value, 0);
  if (copy == NULL) {
    /* The value is one more root of a collection that moves every young
       survivor into gen2. */
    if (root_count == UINT64_MAX) {
      aihc_fail("too many roots");
    }
    AihcSlot *extended = malloc((root_count + 1) * sizeof(*extended));
    if (extended == NULL) {
      aihc_fail("out of memory");
    }
    if (root_count != 0) {
      memcpy(extended, roots, root_count * sizeof(*extended));
    }
    extended[root_count] = (AihcSlot)(uintptr_t)value;
    aihc_escape_collect(capability, root_count + 1, extended, srt);
    if (root_count != 0) {
      memcpy(roots, extended, root_count * sizeof(*extended));
    }
    AihcValue *promoted = (AihcValue *)(uintptr_t)extended[root_count];
    free(extended);
    return promoted;
  }
  return copy;
}

/* Round the nursery window without overflow on native hosts or wasm32. */
static size_t aihc_nursery_size(uint64_t bytes) {
  size_t rounded = 1;
  while (rounded < bytes) {
    if (rounded > SIZE_MAX / 2) {
      aihc_fail("nursery size is too large");
    }
    rounded *= 2;
  }
  return rounded;
}

/* Map the arena: one aligned window of the stride for each capability. Each
   capability gets the nursery budget of the given bytes in its window. */
static void aihc_nursery_acquire(AihcCapability *capability, size_t bytes) {
  AihcMachine *machine = capability->machine;
  size_t stride = aihc_nursery_size(bytes);
  size_t regions = aihc_regions_for_bytes(stride);
  machine->nursery_arena = aihc_regions_acquire_aligned(
      regions * machine->capability_count, regions, AIHC_REGION_NURSERY);
  machine->nursery_stride_bytes = stride;
  machine->gen1_maximum_bytes = AIHC_GEN1_MAXIMUM_BYTES;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *window = machine->capabilities[index];
    /* The heap limit and collector tests can use a smaller allocation
       budget. The arena window retains its power-of-two size and
       alignment. */
    window->nursery_bytes = bytes;
    window->heap_start = machine->nursery_arena + index * stride;
    window->heap_next = window->heap_start;
    window->heap_alloc_base = window->heap_start;
    window->nursery_taken = window->nursery_block_bytes < bytes
                                ? window->nursery_block_bytes
                                : bytes;
    window->heap_limit = window->heap_start + window->nursery_taken;
    aihc_heap_limit_rearm(window);
  }
}

void aihc_machine_set_capabilities(AihcCapability *capability, uint64_t count) {
  AihcMachine *machine = capability->machine;
  if (count == 0 || count > AIHC_CAPABILITY_MAX) {
    aihc_fail("invalid capability count");
  }
  if (count > aihc_ticky_rows()) {
    aihc_fail("the ticky counters have fewer rows than the capabilities");
  }
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *each = machine->capabilities[index];
    if (each->heap_next != each->heap_start) {
      aihc_fail("a change of the capability count needs empty nurseries");
    }
  }
  AihcCapability *first = machine->capabilities[0];
  AihcCapability **array = malloc(count * sizeof(*array));
  if (array == NULL) {
    aihc_fail("out of memory");
  }
  for (uint64_t index = 0; index < count; ++index) {
    if (index < machine->capability_count) {
      array[index] = machine->capabilities[index];
      array[index]->index = index;
      continue;
    }
    AihcCapability *added = calloc(1, sizeof(*added));
    if (added == NULL) {
      aihc_fail("out of memory");
    }
    added->machine = machine;
    added->exit_code = first->exit_code;
    added->nursery_block_bytes = first->nursery_block_bytes;
    added->index = index;
    array[index] = added;
  }
  /* A removed capability is idle. Its gen1 blocks, its remembered set, and
     its young pinned blocks go to the first capability. Its current gen2
     segments become available segments. */
  for (uint64_t index = count; index < machine->capability_count; ++index) {
    AihcCapability *removed = machine->capabilities[index];
    for (unsigned size_class = 0; size_class < AIHC_SIZE_CLASS_COUNT;
         ++size_class) {
      AihcSegment *segment = aihc_gen2_current[index][size_class];
      if (segment != NULL) {
        aihc_gen2_current[index][size_class] = NULL;
        segment->link = aihc_size_classes[size_class].available;
        aihc_size_classes[size_class].available = segment;
      }
    }
    aihc_forget_pinned_seen();
    aihc_blocks_release_spare(removed);
    while (removed->young_pinned != NULL) {
      AihcPinnedBlock *block = removed->young_pinned;
      removed->young_pinned = block->next;
      aihc_pinned_set_owner(block, 0);
      block->next = first->young_pinned;
      first->young_pinned = block;
    }
  }
  for (uint64_t index = count; index < machine->capability_count; ++index) {
    AihcCapability *removed = machine->capabilities[index];
    if (removed->current_thread != NULL || removed->run_queue_head != NULL ||
        removed->io_requests_head != NULL || removed->foreign_frames != NULL ||
        removed->root_frames != NULL || removed->weak_thread != 0) {
      aihc_fail("a removed capability is not idle");
    }
    if (removed->gen1.first != NULL) {
      if (first->gen1.last == NULL) {
        first->gen1.first = removed->gen1.first;
      } else {
        first->gen1.last->link = removed->gen1.first;
      }
      first->gen1.last = removed->gen1.last;
      first->gen1.bytes += removed->gen1.bytes;
    }
    for (uint64_t entry = 0; entry < removed->remembered_count; ++entry) {
      aihc_remember_unique(first, removed->remembered[entry]);
    }
    for (unsigned list = 0; list < 2; ++list) {
      while (removed->weak_young[list] != NULL) {
        AihcWeak *weak = removed->weak_young[list];
        removed->weak_young[list] = weak->link;
        weak->link = first->weak_young[list];
        first->weak_young[list] = weak;
      }
    }
    first->weak_gen1_changed |= removed->weak_gen1_changed;
    while (removed->weak_queue_count != 0) {
      aihc_weak_enqueue(first, removed->weak_queue[--removed->weak_queue_count],
                        0);
    }
    free(removed->weak_queue);
    free(removed->remembered);
    free(removed);
  }
  if (machine->capabilities_owned) {
    free(machine->capabilities);
  }
  if (aihc_local_old && machine->capability_count == 1 && count > 1) {
    /* With one capability, no object is shared, and the roots of the
       machine name old objects without the shared bit. Each old object
       becomes shared now, because a new capability can reach it. */
    aihc_gen2_lock_acquire();
    for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
      AihcSizeClass *class = &aihc_size_classes[index];
      AihcSegment *lists[] = {class->available, class->filled, class->unswept,
                              aihc_gen2_current[0][index]};
      for (size_t list = 0; list < 4; ++list) {
        for (AihcSegment *segment = lists[list]; segment != NULL;
             segment = list == 3 ? NULL : segment->link) {
          for (size_t word = 0; word < AIHC_SEGMENT_BITMAP_WORDS; ++word) {
            segment->shared[word] |= segment->occupied[word];
          }
        }
      }
    }
    aihc_gen2_lock_release();
    for (uint64_t index = 0; index <= machine->capability_count; ++index) {
      for (AihcPinnedBlock *block = aihc_pinned_list(machine, index);
           block != NULL; block = block->next) {
        if (aihc_pinned_generation(block) == 2) {
          block->bytes |= AIHC_PINNED_SHARED;
        }
      }
    }
    __atomic_fetch_add(&machine->gen2.bytes, aihc_private_bytes[0],
                       __ATOMIC_RELAXED);
    aihc_private_bytes[0] = 0;
  }
  machine->capabilities = array;
  machine->capabilities_owned = 1;
  machine->capability_count = count;
  for (uint64_t index = 0; index < AIHC_CAPABILITY_MAX; ++index) {
    aihc_gen1_used[index] = 0;
  }
  for (uint64_t index = 0; index < count; ++index) {
    aihc_gen1_note_used(array[index]);
  }
  aihc_regions_release(machine->nursery_arena);
  aihc_nursery_acquire(first, first->nursery_bytes);
}

void aihc_nursery_replace(AihcCapability *capability, size_t bytes) {
  if (bytes == 0) {
    aihc_fail("the nursery needs at least one byte");
  }
  if (capability->machine->nursery_arena != NULL) {
    aihc_regions_release(capability->machine->nursery_arena);
  }
  aihc_nursery_acquire(capability, bytes);
}

void aihc_heap_reset(AihcCapability *capability, size_t nursery_bytes) {
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    AihcCapability *each = capability->machine->capabilities[index];
    aihc_blocks_release(each->gen1.first);
    aihc_blocks_release_spare(each);
    each->gen1 = (AihcGeneration){0};
    aihc_gen1_note_used(each);
    each->fixed_since_gc = 0;
    each->barrier_work = 0;
    free(each->remembered);
    each->remembered = NULL;
    each->remembered_count = 0;
    each->remembered_capacity = 0;
    each->remembered_repeatable = 0;
    aihc_remembered_recent_clear(each);
    each->weak_young[0] = NULL;
    each->weak_young[1] = NULL;
    each->weak_queue_count = 0;
  }
  capability->machine->weak_old = NULL;
  aihc_gen2_release(capability);
  for (uint64_t index = 0; index < AIHC_CAPABILITY_MAX; ++index) {
    aihc_gc_works[index].gen2.count = 0;
    /* The copies and the originals of the table were in the released
       heap. */
    aihc_copy_table_free(&aihc_gc_works[index].promoted_nursery);
    aihc_copy_table_free(&aihc_gc_works[index].promoted_gen1);
  }
  aihc_mark_stack.count = 0;
  aihc_mark_rescan.count = 0;
  aihc_remark_wanted = 0;
  aihc_mark_buffers_clear();
  aihc_address_set_clear(&aihc_cycle_statics);
  aihc_clear_srt_stamps();
  aihc_srt_worklist.count = 0;
  capability->machine->gen2_kept_bytes = 0;
  capability->machine->gen2_exact_bytes = 0;
  capability->machine->gen2_cycle_active = 0;
  capability->machine->gen2_marked_bytes = 0;
  capability->machine->mark_debt = 0;
  for (AihcStack *stack = capability->machine->stacks; stack != NULL;
       stack = stack->next) {
    stack->pending_count = 0;
  }
  aihc_forget_pinned_seen();
  for (uint64_t index = 0; index <= capability->machine->capability_count;
       ++index) {
    AihcPinnedBlock **link = aihc_pinned_list_link(capability->machine, index);
    while (*link != NULL) {
      AihcPinnedBlock *block = *link;
      *link = block->next;
      aihc_pinned_block_release(NULL, block);
    }
  }
  capability->machine->fixed_bytes = 0;
  memset(capability->machine->fixed_generation_bytes, 0,
         sizeof(capability->machine->fixed_generation_bytes));
  aihc_nursery_replace(capability, nursery_bytes);
  capability->machine->gen2_limit_bytes = AIHC_GEN2_MINIMUM_BYTES;
}

/* Keep the block size within the address space of the target. A block does
   not need alignment because each refill extends one contiguous range. */
static void aihc_apply_block_option(AihcCapability *capability) {
  uint64_t bytes = aihc_rts_nursery_block_bytes();
  if (bytes == 0) {
    bytes = AIHC_NURSERY_BLOCK_BYTES;
  }
  if (bytes > SIZE_MAX) {
    aihc_fail("nursery block size is too large");
  }
  capability->nursery_block_bytes = bytes;
}

/* The barrier budget is the -R option, or the nursery size by default. */
static void aihc_apply_barrier_budget(AihcCapability *capability) {
  uint64_t budget = aihc_rts_barrier_budget_bytes();
  capability->machine->barrier_budget =
      budget != 0 ? budget : capability->nursery_bytes;
}

void aihc_gc_init(AihcCapability *capability) {
  aihc_apply_block_option(capability);
  uint64_t nursery = aihc_rts_nursery_bytes();
  aihc_nursery_acquire(
      capability,
      aihc_nursery_size(nursery == 0 ? AIHC_NURSERY_BYTES : nursery));
  capability->machine->gen1_collections = AIHC_GEN1_COLLECTIONS;
  capability->machine->gen2_limit_bytes = AIHC_GEN2_MINIMUM_BYTES;
  capability->machine->gen2_sparse_bytes = AIHC_SPARSE_MINIMUM_BYTES;
  capability->machine->gen2_factor = AIHC_GEN2_FACTOR;
  capability->machine->mark_factor = AIHC_MARK_FACTOR;
  capability->machine->mark_slice_floor = AIHC_MARK_SLICE_FLOOR;
  capability->machine->mark_slice_cap = AIHC_MARK_SLICE_CAP;
  aihc_apply_barrier_budget(capability);
}

void aihc_gc_apply_options(AihcCapability *capability) {
  aihc_apply_block_option(capability);
  uint64_t nursery = aihc_rts_nursery_bytes();
  if (nursery != 0) {
    nursery = aihc_nursery_size(nursery);
  }
  if (nursery != 0 && nursery != capability->nursery_bytes &&
      capability->heap_next == capability->heap_start) {
    aihc_nursery_replace(capability, nursery);
  }
  if (aihc_rts_gen1_collections_set()) {
    capability->machine->gen1_collections = aihc_rts_gen1_collections();
  }
  uint64_t factor = aihc_rts_gen2_factor();
  if (factor != 0) {
    capability->machine->gen2_factor =
        factor > AIHC_GEN2_FACTOR_MAX ? AIHC_GEN2_FACTOR_MAX : factor;
  }
  uint64_t mark_factor = aihc_rts_mark_factor();
  if (mark_factor != 0) {
    capability->machine->mark_factor =
        mark_factor > AIHC_GEN2_FACTOR_MAX ? AIHC_GEN2_FACTOR_MAX : mark_factor;
  }
  aihc_apply_barrier_budget(capability);
  /* The -N count. Every Haskell thread runs on the first capability until
     the workers of step 4 exist, but the stores between the local heaps of
     the capabilities already promote. See "Build order" in
     docs/multi-threaded-rts-design.md. A host without threads keeps one
     capability. */
  uint64_t capabilities = aihc_rts_capabilities();
#if defined(__wasm__)
  capabilities = 1;
#endif
  if (capabilities > AIHC_CAPABILITY_MAX) {
    capabilities = AIHC_CAPABILITY_MAX;
  }
  if (capabilities > 1 &&
      capabilities != capability->machine->capability_count) {
    aihc_machine_set_capabilities(capability, capabilities);
  }
}

void aihc_gc_apply_limit(AihcCapability *capability) {
  if (capability->machine->heap_limit_enabled &&
      capability->nursery_bytes > capability->machine->heap_max_bytes &&
      capability->heap_next == capability->heap_start) {
    aihc_nursery_replace(capability,
                         capability->machine->heap_max_bytes == 0
                             ? 1
                             : (size_t)capability->machine->heap_max_bytes);
  }
}

/* The bytes of a reservation, which a request the address space or the heap
   limit cannot hold does not return from. */
static size_t aihc_reservation_bytes(const AihcCapability *capability,
                                     uint64_t words) {
  if (words > SIZE_MAX / sizeof(AihcSlot)) {
    aihc_fail("heap reservation is too large");
  }
  size_t bytes = sizeof(AihcSlot) * words;
  if (capability->machine->heap_limit_enabled &&
      bytes > capability->machine->heap_max_bytes) {
    aihc_heap_exhausted();
  }
  /* In a profile build, each object of the reservation has one more word,
     its era word. Each object has one word or more, so the reservation of
     the words holds at most that many objects, and twice the words hold
     the objects with their era words. */
  if (AIHC_ERA_WORDS != 0) {
    if (bytes > SIZE_MAX / 2) {
      aihc_fail("heap reservation is too large");
    }
    bytes *= 2;
  }
  return bytes;
}

/* Whether a block gets regions of its own and therefore takes no room in
   the nursery. The size is the whole block: the object and the header that
   puts it on the pinned list. */
static int aihc_block_is_large(size_t block_bytes) {
  return block_bytes >= AIHC_LARGE_OBJECT_BYTES;
}

/* Whether a movable reservation names an object that gets regions of its
   own. The reservation names the object alone, and the block header comes
   on top of it. A pinned reservation already names the whole block, so it
   uses aihc_block_is_large instead. */
static int aihc_reservation_is_large(size_t bytes) {
  return bytes >= AIHC_LARGE_OBJECT_BYTES - sizeof(AihcPinnedBlock);
}

/* Give a large request its collection when the fixed allocations since the
   last collection have reached the size of a nursery, or when the limit is
   near. */
static void aihc_ensure_large(AihcCapability *capability, size_t bytes,
                              uint64_t root_count, AihcSlot *roots,
                              const AihcSrt *srt) {
  int limit_near =
      capability->machine->heap_limit_enabled &&
      aihc_old_bytes(capability) + bytes > capability->machine->heap_max_bytes;
  if (capability->fixed_since_gc + bytes > capability->nursery_bytes ||
      limit_near) {
    aihc_collect_for(capability, AIHC_GC_REASON_LARGE, bytes, root_count, roots,
                     srt);
  }
}

/* Extend the block limit without a gap or a collection. Fixed allocation
   and stack charges use the same nursery budget as movable objects. */
static int aihc_nursery_refill(AihcCapability *capability, size_t bytes) {
  size_t used = (size_t)(capability->heap_next - capability->heap_start);
  uint64_t room = capability->nursery_bytes - used;
  if (capability->fixed_since_gc != 0 && capability->fixed_since_gc >= room) {
    return 0;
  }
  room -= capability->fixed_since_gc;
  if (bytes > room) {
    return 0;
  }
  uint64_t required = used + capability->fixed_since_gc + bytes;
  uint64_t taken = capability->nursery_taken;
  if (required > taken) {
    uint64_t block = capability->nursery_block_bytes;
    uint64_t extra = required - taken;
    uint64_t count = extra / block + (extra % block != 0);
    uint64_t left = capability->nursery_bytes - taken;
    taken += count > left / block ? left : count * block;
    capability->nursery_taken = taken;
  }
  capability->heap_limit =
      capability->heap_start + (taken - capability->fixed_since_gc);
  aihc_heap_limit_rearm(capability);
  return 1;
}

/* Set the heap limit to the end of the taken nursery blocks, also when a
   tick or a message waits. The caller made a reservation with
   aihc_gc_refill and cannot stop the thread at this heap check. */
void aihc_heap_limit_open(AihcCapability *capability) {
  __atomic_store_n(&capability->heap_limit,
                   capability->heap_start +
                       (capability->nursery_taken - capability->fixed_since_gc),
                   __ATOMIC_SEQ_CST);
}

/* Whether the nursery of another capability holds objects. */
static int aihc_other_nurseries_used(const AihcCapability *capability) {
  const AihcMachine *machine = capability->machine;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcCapability *other = machine->capabilities[index];
    if (other != capability && other->heap_next != other->heap_start) {
      return 1;
    }
  }
  return 0;
}

/* Collect and reserve the requested space. Startup also uses this function
   to collect temporary imports before the heap limit applies. */
static void aihc_gc_collect_stopped(AihcCapability *capability, uint64_t words,
                                    uint64_t root_count, AihcSlot *roots,
                                    const AihcSrt *srt);

/* The collection is local and needs no stop. A growth of the nursery arena
   affects every capability, so it stops them. */
static void aihc_gc_collect_for(AihcCapability *capability, AihcGcReason reason,
                                uint64_t words, uint64_t root_count,
                                AihcSlot *roots, const AihcSrt *srt) {
  size_t bytes = aihc_reservation_bytes(capability, words);
  aihc_collect_for(capability, reason, bytes, root_count, roots, srt);
  if (bytes > aihc_nursery_room(capability)) {
    aihc_stop_begin(capability, AIHC_STOP_CAUSE_NURSERY, root_count, roots);
    aihc_gc_collect_stopped(capability, words, root_count, roots, srt);
    aihc_stop_end(capability);
    return;
  }
  aihc_nursery_refill(capability, bytes);
}

void aihc_gc_collect(AihcCapability *capability, uint64_t words,
                     uint64_t root_count, AihcSlot *roots, const AihcSrt *srt) {
  aihc_gc_collect_for(capability, AIHC_GC_REASON_REQUEST, words, root_count,
                      roots, srt);
}

static void aihc_gc_collect_stopped(AihcCapability *capability, uint64_t words,
                                    uint64_t root_count, AihcSlot *roots,
                                    const AihcSrt *srt) {
  size_t bytes = aihc_reservation_bytes(capability, words);
  if (bytes > aihc_nursery_room(capability)) {
    /* The nursery is empty after the collection of aihc_gc_collect. A batch can
       exceed the large-object threshold, but each object in the batch still
       uses the nursery. */
    /* Arena replacement affects every capability. Empty the other nurseries
     * first. */
    if (aihc_other_nurseries_used(capability)) {
      aihc_collect(capability, AIHC_GC_REASON_NURSERY, 0, 0, 0, 0, root_count,
                   roots, srt);
    }
    aihc_nursery_replace(capability, bytes);
  }
  aihc_nursery_refill(capability, bytes);
}

/* Reserve nursery space for a batch of objects. Refill before a collection. */
void aihc_gc_refill(AihcCapability *capability, uint64_t words,
                    uint64_t root_count, AihcSlot *roots, const AihcSrt *srt) {
  /* The cost-centre profiler samples the allocation at a refill, before
     a collection can change the stack of the thread. */
  if (aihc_cost_profile_allocation != NULL) {
    aihc_cost_profile_allocation(capability);
  }
  /* The refill of a nursery block is a safepoint of the mutator. */
  aihc_safepoint(capability, root_count, roots);
  size_t bytes = aihc_reservation_bytes(capability, words);
  if (capability->barrier_work >= capability->machine->barrier_budget) {
    aihc_gc_collect_for(capability, AIHC_GC_REASON_BARRIER, words, root_count,
                        roots, srt);
  } else if (!aihc_nursery_refill(capability, bytes)) {
    aihc_gc_collect_for(capability, AIHC_GC_REASON_NURSERY, words, root_count,
                        roots, srt);
  }
}

/* Reserve for a request of the given kind. A pinned reservation names the
   whole block, because the charge of the block covers its header too. A
   movable reservation names the object alone. Thus the two kinds reach the
   large-object size at different reservation sizes, and each needs its own
   test. The allocator then makes the same decision from the same count: a
   request that the reservation calls large must not ask the nursery for
   room afterwards, and a request that the reservation calls small must get
   that room. */
static void aihc_gc_ensure_kind(AihcCapability *capability, uint64_t words,
                                int pinned, uint64_t root_count,
                                AihcSlot *roots, const AihcSrt *srt) {
  size_t bytes = aihc_reservation_bytes(capability, words);
  /* The allocation decides from the size of the object with its era word,
     so the reservation does too. */
  size_t object_bytes = sizeof(AihcSlot) * (words + AIHC_ERA_WORDS);
  if (pinned ? aihc_block_is_large(object_bytes)
             : aihc_reservation_is_large(object_bytes)) {
    aihc_ensure_large(capability, object_bytes, root_count, roots, srt);
    return;
  }
  if (capability->heap_next > capability->heap_limit ||
      bytes > (size_t)(capability->heap_limit - capability->heap_next)) {
    aihc_gc_refill(capability, words, root_count, roots, srt);
  }
}

/* Reserve for a caller that has not compared anything: the capability start-up
   path, the runtime units, and the C programs of the tests. */
void aihc_gc_ensure(AihcCapability *capability, uint64_t words,
                    uint64_t root_count, AihcSlot *roots, const AihcSrt *srt) {
  aihc_gc_ensure_kind(capability, words, 0, root_count, roots, srt);
}

/* Put a block on the pinned list and charge it to the budget. The charge
   also shortens the nursery, so fixed allocation brings the next collection
   closer as nursery allocation does. Compiled code reserves a large object
   with one compare against the heap limit and allocates it through the
   runtime, so this is the only pressure a large object below the nursery
   size puts on the collector. */
static AihcValue *aihc_pinned_block_adopt_unlocked(AihcCapability *capability,
                                                   AihcPinnedBlock *block,
                                                   size_t charge_bytes) {
  /* The cast keeps the compare meaningful on a 32-bit host. */
  if ((uint64_t)charge_bytes > AIHC_PINNED_BYTES_MASK) {
    aihc_fail("pinned allocation is too large");
  }
  aihc_heap_account(capability);
  if (charge_bytes > UINT64_MAX - capability->heap_allocated_bytes) {
    aihc_fail("allocated byte counter overflow");
  }
  block->bytes = charge_bytes;
  aihc_pinned_set_owner(block, capability->index);
  /* Another capability can find the block, in the list or in the index,
     before the caller initializes the object. A zero header tells it to
     skip the object. The release store of the list head publishes the
     block with its link and its header. See aihc_pinned_array_containing. */
  __atomic_store_n(&((AihcValue *)block->object)->header, 0, __ATOMIC_RELAXED);
  block->next = capability->young_pinned;
  __atomic_store_n(&capability->young_pinned, block, __ATOMIC_RELEASE);
  AihcMachine *machine = capability->machine;
  __atomic_fetch_add(&machine->fixed_bytes, (uint64_t)charge_bytes,
                     __ATOMIC_RELAXED);
  /* A new fixed block is young, as a new object in the nursery is. */
  __atomic_fetch_add(&machine->fixed_generation_bytes[0],
                     (uint64_t)charge_bytes, __ATOMIC_RELAXED);
  aihc_charge_fixed(capability, charge_bytes);
  capability->heap_allocated_bytes += charge_bytes;
  if (aihc_region_kind(block) == AIHC_REGION_OUTSIDE) {
    aihc_pinned_index_insert(block);
  }
  return (AihcValue *)block->object;
}

/* Only its capability changes a young list outside a stop, and the
   counters are atomic, so the adoption takes no heap lock. */
static AihcValue *aihc_pinned_block_adopt(AihcCapability *capability,
                                          AihcPinnedBlock *block,
                                          size_t charge_bytes) {
  return aihc_pinned_block_adopt_unlocked(capability, block, charge_bytes);
}

/* The region map identifies the owner from every object in a compact.
   Only the owner is on the pinned list. Its fields contain no heap pointers. */
#define AIHC_COMPACT_MAX_BLOCK ((size_t)1024 * 1024)

static size_t aihc_compact_capacity(uint64_t bytes, size_t overhead) {
  if (bytes >= AIHC_COMPACT_MAX_BLOCK - overhead) {
    return AIHC_COMPACT_MAX_BLOCK;
  }
  return aihc_regions_for_bytes((size_t)bytes + overhead) * AIHC_REGION_BYTES;
}

static size_t aihc_compact_prefix(int first) {
  return sizeof(AihcCompactBlock) +
         (first ? sizeof(AihcPinnedBlock) + sizeof(AihcCompact) : 0);
}

static AihcCompactBlock *aihc_compact_block_new(size_t capacity, int first,
                                                AihcRegionKind kind) {
  AihcCompactBlock *block =
      aihc_regions_acquire(aihc_regions_for_bytes(capacity), kind);
  size_t offset = aihc_compact_prefix(first);
  *block = (AihcCompactBlock){.used = offset + sizeof(AihcCompactImage),
                              .capacity = capacity,
                              .image_offset = offset};
  aihc_compact_write_image(block, 0);
  return block;
}

static AihcValue *aihc_compact_adopt(AihcCapability *capability,
                                     AihcCompactBlock *first,
                                     AihcCompactBlock *last, size_t capacity,
                                     size_t next_capacity) {
  AihcPinnedBlock *pinned = (AihcPinnedBlock *)(first + 1);
  AihcCompact *owner =
      (AihcCompact *)aihc_pinned_block_adopt(capability, pinned, capacity);
  first->owner = (AihcValue *)owner;
  owner->header = (AihcSlot)(uintptr_t)&aihc_compact_info;
  owner->next_capacity = next_capacity;
  aihc_compact_image(first)->next_capacity = next_capacity;
  owner->last = last;
  owner->capacity = capacity;

  /* A compact region can have users on different capabilities. Its objects
     never need promotion, and the next full collection can free the region. */
  aihc_fixed_move(capability->machine, 0, 2, capacity);
  aihc_pinned_set_generation(pinned, 2);
  pinned->bytes |= AIHC_PINNED_SHARED;
  if (capability->machine->gen2_cycle_active) {
    pinned->bytes |= AIHC_PINNED_CYCLE_MARK;
  }
  return (AihcValue *)owner;
}

AihcValue *aihc_compact_new(AihcCapability *capability, uint64_t bytes) {
  size_t capacity = aihc_compact_capacity(bytes, aihc_compact_prefix(1) +
                                                     sizeof(AihcCompactImage));
  AihcCompactBlock *first =
      aihc_compact_block_new(capacity, 1, AIHC_REGION_COMPACT);
  return aihc_compact_adopt(capability, first, first, capacity, capacity);
}

static AihcCompactBlock *aihc_compact_append(AihcCapability *capability,
                                             AihcCompact *owner,
                                             size_t capacity) {
  AihcPinnedBlock *pinned = aihc_pinned_block_of((AihcValue *)owner);
  uint64_t old_capacity = __atomic_load_n(&owner->capacity, __ATOMIC_RELAXED);
  if (capacity > AIHC_PINNED_BYTES_MASK - old_capacity ||
      capacity > UINT64_MAX - capability->heap_allocated_bytes) {
    aihc_fail("compact region is too large");
  }
  AihcCompactBlock *block =
      aihc_compact_block_new(capacity, 0, AIHC_REGION_COMPACT);
  block->owner = (AihcValue *)owner;
  owner->last->next = block;
  owner->last = block;
  AihcMachine *machine = capability->machine;
  int locked = machine->gen2_cycle_active != 0;
  if (locked) {
    aihc_heap_lock(machine);
  }
  pinned->bytes += capacity;
  if (locked) {
    aihc_heap_unlock(machine);
  }
  __atomic_fetch_add(&machine->fixed_bytes, capacity, __ATOMIC_RELAXED);
  __atomic_fetch_add(&machine->fixed_generation_bytes[2], capacity,
                     __ATOMIC_RELAXED);
  aihc_heap_account(capability);
  aihc_charge_fixed(capability, capacity);
  capability->heap_allocated_bytes += capacity;
  __atomic_store_n(&owner->capacity, old_capacity + capacity, __ATOMIC_RELAXED);
  return block;
}

uint64_t aihc_compact_resize(AihcCapability *capability, AihcValue *compact,
                             uint64_t bytes) {
  AihcCompact *owner = (AihcCompact *)compact;
  size_t capacity = aihc_compact_capacity(bytes, aihc_compact_prefix(0) +
                                                     sizeof(AihcCompactImage));
  aihc_compact_append(capability, owner, capacity);
  owner->next_capacity = capacity;
  aihc_compact_image(aihc_compact_block(compact))->next_capacity = capacity;
  return 0;
}

uint64_t aihc_compact_size(AihcValue *owner) {
  return __atomic_load_n(&((AihcCompact *)owner)->capacity, __ATOMIC_RELAXED);
}

int64_t aihc_compact_contains(AihcValue *owner, AihcValue *value) {
  value = aihc_untag_pointer(value);
  if (aihc_region_kind(value) != AIHC_REGION_COMPACT) {
    return 0;
  }
  AihcValue *actual = aihc_compact_owner(value);
  return value != actual && (owner == NULL || actual == owner);
}

int64_t aihc_compact_contains_any(AihcValue *value) {
  return aihc_compact_contains(NULL, value);
}

/* The closure type numbers of GHC, from
   rts/include/rts/storage/ClosureTypes.h. The constructors of ClosureType in
   GHC.Internal.ClosureTypes have the same order. */
enum {
  AIHC_CLOSURE_INVALID = 0,
  AIHC_CLOSURE_CONSTR = 1,
  AIHC_CLOSURE_FUN = 8,
  AIHC_CLOSURE_THUNK = 15,
  AIHC_CLOSURE_PAP = 25,
  AIHC_CLOSURE_IND = 27,
  AIHC_CLOSURE_BLACKHOLE = 38,
  AIHC_CLOSURE_MVAR = 39,
  AIHC_CLOSURE_ARR_WORDS = 42,
  AIHC_CLOSURE_ARRAY = 43,
  AIHC_CLOSURE_FROZEN_ARRAY = 46,
  AIHC_CLOSURE_WEAK = 49,
  AIHC_CLOSURE_TSO = 52,
};

typedef struct {
  AihcSlot header;
  int64_t type;
  uint64_t count;
  const uint8_t *pointers;
  /* The first field, or the first element. */
  const AihcSlot *fields;
} AihcClosureView;

/* Read an object of which another thread can change the header. A claimed
   thunk has no fields that a reader can use: field zero is the owner, and a
   pause deletes the free variables. */
static AihcClosureView aihc_closure_view(const AihcValue *value) {
  value = aihc_untag_pointer(value);
  AihcSlot header = __atomic_load_n(&value->header, __ATOMIC_ACQUIRE);
  const AihcInfo *info = aihc_header_info_table(header);
  AihcClosureView view = {
      .header = header, .type = AIHC_CLOSURE_INVALID, .fields = value->fields};
  if ((header & AIHC_HEADER_TAG_MASK) != 0) {
    if ((header & AIHC_HEADER_TAG_MASK) == AIHC_HEADER_EVALUATING &&
        aihc_owner_word_is_value(
            __atomic_load_n(&value->fields[0], __ATOMIC_ACQUIRE))) {
      view.type = AIHC_CLOSURE_IND;
      view.count = 1;
    } else {
      view.type = AIHC_CLOSURE_BLACKHOLE;
    }
    return view;
  }
  switch (info->object_kind) {
  case AIHC_OBJECT_NODE:
    /* A runtime record can have the kind of a node. */
    if (info->constructor_index == AIHC_INFO_NO_CONSTRUCTOR_INDEX) {
      return view;
    }
    view.type = AIHC_CLOSURE_CONSTR;
    break;
  case AIHC_OBJECT_CLOSURE:
    if (info->frame_kind != AIHC_FRAME_NONE) {
      return view;
    }
    view.type = AIHC_CLOSURE_FUN;
    break;
  case AIHC_OBJECT_THUNK:
    view.type = AIHC_CLOSURE_THUNK;
    break;
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
    view.type = AIHC_CLOSURE_PAP;
    view.count = aihc_partial_applied(value);
    view.pointers = info->field_is_pointer;
    view.fields = aihc_partial_fields_const(value);
    return view;
  case AIHC_OBJECT_INDIRECTION:
    view.type = AIHC_CLOSURE_IND;
    view.count = 1;
    return view;
  case AIHC_OBJECT_ARRAY:
    view.type = info == &aihc_frozen_array_info ? AIHC_CLOSURE_FROZEN_ARRAY
                                                : AIHC_CLOSURE_ARRAY;
    view.count = aihc_array_length(value);
    view.fields = value->fields + 1;
    return view;
  case AIHC_OBJECT_BYTE_ARRAY:
    view.type = AIHC_CLOSURE_ARR_WORDS;
    view.count = ((const AihcByteArray *)value)->size;
    return view;
  case AIHC_OBJECT_MVAR:
    view.type = AIHC_CLOSURE_MVAR;
    return view;
  case AIHC_OBJECT_WEAK:
    view.type = AIHC_CLOSURE_WEAK;
    return view;
  case AIHC_OBJECT_THREAD:
    view.type = AIHC_CLOSURE_TSO;
    return view;
  default:
    return view;
  }
  view.count = info->field_count;
  view.pointers = info->field_is_pointer;
  return view;
}

int64_t aihc_closure_shape(const AihcValue *value) {
  AihcClosureView view = aihc_closure_view(value);
  return view.type | (int64_t)(view.count << 8);
}

int64_t aihc_closure_field_is_pointer(const AihcValue *value, uint64_t field) {
  AihcClosureView view = aihc_closure_view(value);
  return field < view.count && view.pointers != NULL &&
         view.pointers[field] != 0;
}

AihcValue *aihc_closure_pointer(AihcValue *value, uint64_t field) {
  AihcClosureView view = aihc_closure_view(value);
  if (field >= view.count) {
    return value;
  }
  switch (view.type) {
  case AIHC_CLOSURE_IND:
  case AIHC_CLOSURE_ARRAY:
  case AIHC_CLOSURE_FROZEN_ARRAY:
    break;
  default:
    if (view.pointers == NULL || view.pointers[field] == 0) {
      return value;
    }
  }
  AihcSlot slot = __atomic_load_n(&view.fields[field], __ATOMIC_ACQUIRE);
  /* A claim of a thunk changes the header before it changes field zero. */
  if (view.type == AIHC_CLOSURE_THUNK &&
      __atomic_load_n(&aihc_untag_pointer(value)->header, __ATOMIC_ACQUIRE) !=
          view.header) {
    return value;
  }
  return slot == 0 ? value : (AihcValue *)(uintptr_t)slot;
}

uint64_t aihc_closure_word(const AihcValue *value, uint64_t field) {
  AihcClosureView view = aihc_closure_view(value);
  if (view.type == AIHC_CLOSURE_ARR_WORDS) {
    uint64_t word = 0;
    if (field < view.count / sizeof(word) + (view.count % sizeof(word) != 0)) {
      uint64_t start = field * sizeof(word);
      uint64_t rest = view.count - start;
      memcpy(&word,
             aihc_byte_array_payload(
                 (const AihcByteArray *)aihc_untag_pointer(value)) +
                 start,
             rest < sizeof(word) ? (size_t)rest : sizeof(word));
    }
    return word;
  }
  return field < view.count && view.pointers != NULL ? view.fields[field] : 0;
}

int64_t aihc_compact_can_copy(AihcValue *value) {
  value = aihc_untag_pointer(value);
  const AihcInfo *info = aihc_value_info_table(value);
  return (info->object_kind == AIHC_OBJECT_NODE && info != &aihc_compact_info &&
          info->srt == NULL) ||
         info == &aihc_frozen_array_info ||
         info == &aihc_frozen_byte_array_info;
}

int64_t aihc_compact_next_pointer(AihcValue *value, uint64_t start) {
  value = aihc_untag_pointer(value);
  const AihcInfo *info = aihc_value_info_table(value);
  if (info == &aihc_frozen_array_info) {
    uint64_t field = start > 0 ? start : 1;
    return field <= aihc_array_length(value) ? (int64_t)field : -1;
  }
  if (info->field_is_pointer != NULL) {
    for (uint64_t field = start; field < info->field_count; ++field) {
      if (info->field_is_pointer[field]) {
        return (int64_t)field;
      }
    }
  }
  return -1;
}

AihcValue *aihc_compact_get_pointer(AihcValue *value, uint64_t field) {
  return (AihcValue *)(uintptr_t)aihc_untag_pointer(value)->fields[field];
}

uint64_t aihc_compact_set_pointer(AihcValue *copy, uint64_t field,
                                  AihcValue *child) {
  aihc_untag_pointer(copy)->fields[field] = (AihcSlot)(uintptr_t)child;
  return 0;
}

AihcValue *aihc_compact_clone(AihcCapability *capability, AihcValue *compact,
                              AihcValue *tagged) {
  AihcCompact *owner = (AihcCompact *)compact;
  AihcValue *source = aihc_untag_pointer(tagged);
  uint64_t words = aihc_value_words(source);
  size_t overhead = aihc_compact_prefix(0) + sizeof(AihcCompactImage);
  if (words > (SIZE_MAX - overhead) / sizeof(AihcSlot)) {
    aihc_fail("compact object is too large");
  }
  size_t bytes = (size_t)words * sizeof(AihcSlot);
  AihcCompactBlock *block = owner->last;
  if (bytes > block->capacity - block->used) {
    size_t minimum =
        aihc_regions_for_bytes(bytes + overhead) * AIHC_REGION_BYTES;
    size_t capacity = owner->next_capacity;
    block = aihc_compact_append(capability, owner,
                                minimum > capacity ? minimum : capacity);
  }
  AihcValue *copy = (AihcValue *)((uint8_t *)block + block->used);
  block->used += bytes;
  aihc_compact_image(block)->used = block->used - block->image_offset;
  memcpy(copy, source, bytes);
  if (aihc_value_info_table(copy) == &aihc_frozen_byte_array_info) {
    size_t end = sizeof(AihcByteArray) + ((AihcByteArray *)copy)->size;
    memset((uint8_t *)copy + end, 0, bytes - end);
  }
  /* The caller can collect while it evaluates each field. It replaces
     each empty slot with a pointer to a member of this region. */
  for (int64_t field = aihc_compact_next_pointer(copy, 0); field >= 0;
       field = aihc_compact_next_pointer(copy, (uint64_t)field + 1)) {
    copy->fields[field] = 0;
  }
  return (AihcValue *)(uintptr_t)aihc_tag_pointer(
      copy, aihc_tag_of((AihcSlot)(uintptr_t)tagged));
}

static void *aihc_compact_export(AihcCompactBlock *block, uint64_t *used) {
  *used = block == NULL ? 0 : block->used - block->image_offset;
  return block == NULL ? NULL : aihc_compact_image(block);
}

/* An incoming address must point to the first byte of a block image. */
static AihcCompactBlock *aihc_compact_find_image(const void *image,
                                                 AihcRegionKind kind) {
  AihcRegionLocation region = aihc_region_location(image);
  if (region.kind != kind) {
    return NULL;
  }
  AihcCompactBlock *block = region.base;
  return aihc_compact_image(block) == image ? block : NULL;
}

void *aihc_compact_get_first_block(AihcValue *compact, uint64_t *used) {
  return aihc_compact_export(aihc_compact_block(compact), used);
}

void *aihc_compact_get_next_block(AihcValue *compact, const void *previous,
                                  uint64_t *used) {
  AihcCompactBlock *block =
      aihc_compact_find_image(previous, AIHC_REGION_COMPACT);
  return aihc_compact_export(
      block != NULL && block->owner == compact ? block->next : NULL, used);
}

void *aihc_compact_allocate_block(uint64_t bytes, const void *previous) {
  int first = previous == NULL;
  AihcCompactBlock *before =
      aihc_compact_find_image(previous, AIHC_REGION_COMPACT_IMPORT);
  if (!first && (before == NULL || before->next != NULL)) {
    aihc_fail("invalid previous compact import block");
  }
  size_t offset = aihc_compact_prefix(first);
  if (bytes > SIZE_MAX - offset) {
    aihc_fail("compact import block is too large");
  }
  size_t capacity =
      aihc_regions_for_bytes(offset + (size_t)bytes) * AIHC_REGION_BYTES;
  AihcCompactBlock *block =
      aihc_compact_block_new(capacity, first, AIHC_REGION_COMPACT_IMPORT);
  block->used = offset + (size_t)bytes;
  if (before != NULL) {
    before->next = block;
  }
  return aihc_compact_image(block);
}

typedef struct {
  AihcCompactBlock *block;
  uintptr_t old_start;
  size_t used;
  uint8_t *starts;
} AihcCompactRelocation;

static int aihc_compact_relocation_order(const void *left, const void *right) {
  uintptr_t a = ((const AihcCompactRelocation *)left)->old_start;
  uintptr_t b = ((const AihcCompactRelocation *)right)->old_start;
  return (a > b) - (a < b);
}

/* Check a serialized header before the runtime reads the info table. */
static size_t aihc_compact_import_words(AihcValue *value, size_t words,
                                        uintptr_t slide) {
  if ((value->header & AIHC_HEADER_TAG_MASK) != 0) {
    return 0;
  }
  const AihcInfo *info;
  if (aihc_header_is_tag_word(value->header)) {
    /* The number of a tag word does not depend on the address of the
       executable. */
    AihcSlot number = value->header >> AIHC_HEADER_NUMBER_SHIFT;
    if (number == 0 || number > (uintptr_t)aihc_program_infos[0]) {
      return 0;
    }
    info = aihc_program_infos[number];
    if (info == NULL || aihc_info_header(info) != value->header) {
      return 0;
    }
  } else {
    if (value->header > UINTPTR_MAX) {
      return 0;
    }
    uintptr_t address = (uintptr_t)value->header + slide;
    if (address % _Alignof(AihcInfo) != 0) {
      return 0;
    }
    value->header = (AihcSlot)address;
    info = (const AihcInfo *)address;
  }
  /* A copy in a compact has the era word of a profile build. */
  if (info == &aihc_frozen_array_info) {
    return words >= 2 + AIHC_ERA_WORDS &&
                   value->fields[0] <= words - 2 - AIHC_ERA_WORDS
               ? (size_t)value->fields[0] + 2 + AIHC_ERA_WORDS
               : 0;
  }
  if (info == &aihc_frozen_byte_array_info) {
    return words >= 3 + AIHC_ERA_WORDS &&
                   value->fields[0] <=
                       (words - 2 - AIHC_ERA_WORDS) * sizeof(AihcSlot)
               ? (size_t)aihc_byte_array_object_words(value->fields[0]) +
                     AIHC_ERA_WORDS
               : 0;
  }
  if (!aihc_host_image_contains(&aihc_compact_info, (uintptr_t)info,
                                sizeof(*info)) ||
      info->identity != (uintptr_t)info ||
      info->object_kind != AIHC_OBJECT_NODE ||
      info->needs_eval != AIHC_NEEDS_EVAL_NONE || info->srt != NULL ||
      info->frame_kind != AIHC_FRAME_NONE ||
      (info->backend_entry != NULL &&
       !aihc_header_is_tag_word(value->header)) ||
      info->remaining_arity != 0 ||
      info->field_count + AIHC_ERA_WORDS >= words) {
    return 0;
  }
  if (info->field_is_pointer != NULL && info->field_count != 0 &&
      !aihc_host_image_contains(&aihc_compact_info,
                                (uintptr_t)info->field_is_pointer,
                                info->field_count)) {
    return 0;
  }
  return (size_t)info->field_count + 1 + AIHC_ERA_WORDS;
}

static int aihc_compact_read_image(AihcCompactRelocation *entry,
                                   AihcCompactBlock *block) {
  size_t used = block->used - block->image_offset;
  if (used < sizeof(AihcCompactImage) || used % sizeof(AihcSlot) != 0) {
    return 0;
  }
  const AihcCompactImage *image = aihc_compact_image(block);
  if (image->magic != AIHC_COMPACT_IMAGE_MAGIC || image->used != used ||
      image->executable == 0 || image->executable > UINTPTR_MAX ||
      (image->executable & AIHC_HEADER_TAG_MASK) != 0 || image->address == 0 ||
      image->address > UINTPTR_MAX - used ||
      image->address % sizeof(AihcSlot) != 0) {
    return 0;
  }
  uintptr_t slide =
      (uintptr_t)&aihc_compact_info - (uintptr_t)image->executable;
  size_t slots = used / sizeof(AihcSlot);
  uint8_t *starts = calloc(slots, sizeof(*starts));
  if (starts == NULL) {
    aihc_fail("out of memory for compact pointer fixup");
  }
  *entry = (AihcCompactRelocation){.block = block,
                                   .old_start = (uintptr_t)image->address,
                                   .used = used,
                                   .starts = starts};
  for (size_t index = sizeof(*image) / sizeof(AihcSlot); index < slots;) {
    AihcValue *value = (AihcValue *)((AihcSlot *)image + index);
    size_t words = aihc_compact_import_words(value, slots - index, slide);
    if (words == 0) {
      return 0;
    }
    starts[index] = 1;
    index += words;
  }
  return 1;
}

static AihcSlot aihc_compact_relocate(const AihcCompactRelocation *table,
                                      size_t count, AihcSlot old) {
  if (old > UINTPTR_MAX) {
    return 0;
  }
  uintptr_t address = (uintptr_t)aihc_untag(old);
  size_t low = 0;
  while (low < count) {
    size_t middle = low + (count - low) / 2;
    const AihcCompactRelocation *entry = &table[middle];
    if (address < entry->old_start) {
      count = middle;
    } else {
      size_t offset = address - entry->old_start;
      if (offset >= entry->used) {
        low = middle + 1;
      } else {
        return entry->starts[offset / sizeof(AihcSlot)]
                   ? aihc_tag_pointer(
                         (AihcValue *)((uint8_t *)aihc_compact_image(
                                           entry->block) +
                                       offset),
                         aihc_tag_of(old))
                   : 0;
      }
    }
  }
  return 0;
}

static int aihc_compact_fixup_fields(const AihcCompactRelocation *table,
                                     size_t count, int *has_empty_fields) {
  for (size_t index = 0; index < count; ++index) {
    const AihcCompactRelocation *entry = &table[index];
    AihcSlot *slots = (AihcSlot *)aihc_compact_image(entry->block);
    for (size_t slot = sizeof(AihcCompactImage) / sizeof(AihcSlot);
         slot < entry->used / sizeof(*slots); ++slot) {
      if (!entry->starts[slot]) {
        continue;
      }
      AihcValue *object = (AihcValue *)(slots + slot);
      for (int64_t field = aihc_compact_next_pointer(object, 0); field >= 0;
           field = aihc_compact_next_pointer(object, (uint64_t)field + 1)) {
        AihcSlot old = object->fields[field];
        if (old == 0) {
          *has_empty_fields = 1;
        } else {
          AihcSlot relocated = aihc_compact_relocate(table, count, old);
          if (relocated == 0) {
            return 0;
          }
          object->fields[field] = relocated;
        }
      }
    }
  }
  return 1;
}

/* A failed compactAdd can leave an incomplete object. A root must not reach
   an empty field, but an unused object can contain one. */
static int aihc_compact_complete(AihcValue *root) {
  AihcAddressSet seen = {0};
  AihcValueWorklist pending = {0};
  aihc_address_set_insert(&seen, root);
  aihc_value_worklist_push(&pending, root);
  int complete = 1;
  while (complete && pending.count != 0) {
    AihcValue *value = pending.items[--pending.count];
    for (int64_t field = aihc_compact_next_pointer(value, 0); field >= 0;
         field = aihc_compact_next_pointer(value, (uint64_t)field + 1)) {
      AihcValue *child = aihc_untag(value->fields[field]);
      if (child == NULL) {
        complete = 0;
        break;
      }
      if (aihc_address_set_insert(&seen, child)) {
        aihc_value_worklist_push(&pending, child);
      }
    }
  }
  free(pending.items);
  free(seen.slots);
  return complete;
}

AihcValue *aihc_compact_fixup_pointers(AihcCapability *capability,
                                       const void *first_image,
                                       const void *old_root,
                                       AihcSlot *new_root) {
  *new_root = 0;
  AihcCompactBlock *first =
      aihc_compact_find_image(first_image, AIHC_REGION_COMPACT_IMPORT);
  if (first == NULL || first->image_offset != aihc_compact_prefix(1)) {
    return NULL;
  }

  AihcCompactBlock *last = first;
  size_t count = 0;
  size_t capacity = 0;
  for (AihcCompactBlock *block = first; block != NULL; block = block->next) {
    if (block->capacity > SIZE_MAX - capacity) {
      aihc_fail("compact region is too large");
    }
    capacity += block->capacity;
    last = block;
    ++count;
  }
  AihcCompactRelocation *table = calloc(count, sizeof(*table));
  if (table == NULL) {
    aihc_fail("out of memory for compact pointer fixup");
  }
  size_t index = 0;
  uint64_t executable = aihc_compact_image(first)->executable;
  uint64_t preferred = aihc_compact_image(first)->next_capacity;
  int valid = preferred != 0 && preferred <= AIHC_COMPACT_MAX_BLOCK &&
              preferred % AIHC_REGION_BYTES == 0;
  for (AihcCompactBlock *block = first; valid && block != NULL;
       block = block->next) {
    if (aihc_compact_image(block)->executable != executable ||
        !aihc_compact_read_image(&table[index++], block)) {
      valid = 0;
      break;
    }
  }
  AihcSlot root = 0;
  if (valid) {
    qsort(table, count, sizeof(*table), aihc_compact_relocation_order);
    for (size_t i = 1; i < count; ++i) {
      if (table[i].old_start < table[i - 1].old_start + table[i - 1].used) {
        valid = 0;
        break;
      }
    }
  }
  if (valid) {
    int has_empty_fields = 0;
    root = aihc_compact_relocate(table, count, (uintptr_t)old_root);
    valid = root != 0 &&
            aihc_compact_fixup_fields(table, count, &has_empty_fields) &&
            (!has_empty_fields || aihc_compact_complete(aihc_untag(root)));
  }
  for (size_t i = 0; i < count; ++i) {
    free(table[i].starts);
  }
  free(table);
  if (!valid) {
    aihc_compact_release_blocks(first);
    return NULL;
  }

  AihcValue *owner =
      aihc_compact_adopt(capability, first, last, capacity, (size_t)preferred);
  for (AihcCompactBlock *block = first; block != NULL; block = block->next) {
    block->owner = owner;
    aihc_compact_write_image(block, block == first ? (size_t)preferred : 0);
    aihc_regions_set_kind(block, AIHC_REGION_COMPACT);
  }
  *new_root = root;
  return owner;
}

/* A large object or a large pinned block gets regions of its own. Its
   pinned block header puts it on the pinned list, so the sweep, the owner
   lookup of the IO layer, and the budget treat it like a pinned block. */
static AihcPinnedBlock *aihc_fixed_block_new(size_t bytes,
                                             AihcRegionKind kind) {
  AihcPinnedBlock *block =
      aihc_regions_acquire(aihc_regions_for_bytes(bytes), kind);
  /* The content of a run is unspecified, so the header is set here. */
  block->next = NULL;
  block->bytes = 0;
  return block;
}

AihcValue *aihc_gc_allocate(AihcCapability *capability, uint64_t words) {
  if (words > SIZE_MAX / sizeof(AihcSlot) - AIHC_ERA_WORDS) {
    aihc_fail("heap allocation is too large");
  }
  /* The object gets its era word after the words of the caller. */
  words += AIHC_ERA_WORDS;
  size_t bytes = sizeof(AihcSlot) * words;
  if (aihc_reservation_is_large(bytes)) {
    /* The card table of a boxed array follows the object. The runtime does
       not know the kind of the object yet, so every large object gets the
       room, which is below a thousandth of its size. */
    size_t card_bytes = aihc_card_table_bytes(bytes);
    if (bytes > SIZE_MAX - sizeof(AihcPinnedBlock) - card_bytes) {
      aihc_fail("heap allocation is too large");
    }
    AihcPinnedBlock *block = aihc_fixed_block_new(
        sizeof(AihcPinnedBlock) + bytes + card_bytes, AIHC_REGION_LARGE);
#ifdef DEBUG
    memset(block->object, 0, bytes);
#endif
    memset((uint8_t *)block->object + bytes, 0, card_bytes);
    AihcValue *large = aihc_pinned_block_adopt(capability, block, bytes);
    aihc_era_store(large, words);
    return large;
  }
  if (bytes > aihc_nursery_room(capability)) {
    aihc_fail("unchecked allocation exceeded reserved heap");
  }
  AihcValue *value = (AihcValue *)capability->heap_next;
  capability->heap_next += bytes;
#ifdef DEBUG
  memset(value, 0, bytes);
#endif
  aihc_era_store(value, words);
  return value;
}

/* Allocate one object. The returned address owns its space immediately.
   The caller must initialize the object before another collection. */
AihcValue *aihc_heap_allocate(AihcCapability *capability, uint64_t words,
                              uint64_t pinned, uint64_t root_count,
                              AihcSlot *roots, const AihcSrt *srt) {
  uint64_t overhead = pinned ? sizeof(AihcPinnedBlock) / sizeof(AihcSlot) : 0;
  if (words < overhead) {
    aihc_fail("invalid pinned allocation size");
  }
  aihc_gc_ensure_kind(capability, words, pinned != 0, root_count, roots, srt);
  /* A nonzero pinned operand is the payload alignment of a pinned byte
     array, and one is the natural alignment of a block. */
  return pinned ? aihc_gc_allocate_pinned_aligned(capability, words - overhead,
                                                  pinned)
                : aihc_gc_allocate(capability, words);
}

static AihcValue *aihc_gc_allocate_global_unlocked(AihcCapability *capability,
                                                   uint64_t words) {
  if (words > SIZE_MAX / sizeof(AihcSlot) - AIHC_ERA_WORDS) {
    aihc_fail("global allocation is too large");
  }
  words += AIHC_ERA_WORDS;
  size_t bytes = sizeof(AihcSlot) * words;
  if (bytes > aihc_nursery_room(capability)) {
    aihc_fail("unchecked global allocation exceeded reserved heap");
  }
  aihc_heap_account(capability);
  if (bytes > UINT64_MAX - capability->heap_allocated_bytes) {
    aihc_fail("allocated byte counter overflow");
  }
  /* The slot is black while a cycle is active, so the cycle keeps it. */
  uint64_t slot_bytes = 0;
  uint8_t *object = aihc_gen2_allocate(capability, bytes, &slot_bytes);
  aihc_gen2_account(capability->machine, slot_bytes);
  if (aihc_local_old) {
    aihc_object_share((AihcValue *)object);
  }
  memset(object, 0, bytes);
  aihc_era_store(object, words);
  aihc_charge_fixed(capability, bytes);
  capability->heap_allocated_bytes += bytes;
  return (AihcValue *)object;
}

/* A global allocation takes a slot of a gen2 segment of the capability,
   as a promotion does, so it takes no heap lock. */
AihcValue *aihc_gc_allocate_global(AihcCapability *capability, uint64_t words) {
  return aihc_gc_allocate_global_unlocked(capability, words);
}

static AihcValue *aihc_gc_allocate_pinned_block(AihcCapability *capability,
                                                uint64_t words,
                                                uint64_t alignment,
                                                int zero_payload,
                                                uint64_t era_words);

/* Consume a prior reservation. The allocation list is not a root. The
   object reads as zero, because the runtime objects that take this path,
   such as an IO request, rely on fields that they do not set. */
AihcValue *aihc_gc_allocate_pinned(AihcCapability *capability, uint64_t words) {
  return aihc_gc_allocate_pinned_block(capability, words, 1, 1, AIHC_ERA_WORDS);
}

/* Consume a prior reservation for a pinned byte array whose payload starts
   two words after the object, at an alignment. The words include the
   offset of the block in its allocation, as aihc_byte_array_words charges
   it. The payload of a new byte array is unspecified, as in GHC, so only
   the block header and the two words of the object read as zero. */
AihcValue *aihc_gc_allocate_pinned_aligned(AihcCapability *capability,
                                           uint64_t words, uint64_t alignment) {
  return aihc_gc_allocate_pinned_block(capability, words, alignment, 0,
                                       AIHC_ERA_WORDS);
}

/* The object ends at the end of the allocation. In a profile build, the
   allocation gets the era words after the words of the caller, so the era
   word is the last word of the object. A host buffer gives no era words:
   it puts its era word itself. */
static AihcValue *aihc_gc_allocate_pinned_block(AihcCapability *capability,
                                                uint64_t words,
                                                uint64_t alignment,
                                                int zero_payload,
                                                uint64_t era_words) {
  if (words >
      (SIZE_MAX - sizeof(AihcPinnedBlock)) / sizeof(AihcSlot) - era_words) {
    aihc_fail("pinned allocation is too large");
  }
  words += era_words;
  size_t bytes = sizeof(AihcPinnedBlock) + words * sizeof(AihcSlot);
  if (bytes < sizeof(AihcPinnedBlock)) {
    aihc_fail("pinned allocation is too large");
  }
  if (alignment == 0 || (alignment & (alignment - 1)) != 0) {
    aihc_fail("invalid pinned alignment");
  }
  uint64_t offset = aihc_pinned_offset(alignment);
  if (offset >= bytes - sizeof(AihcPinnedBlock)) {
    aihc_fail("pinned allocation is too small for its alignment");
  }
  uint8_t *allocation;
  if (aihc_block_is_large(bytes)) {
    size_t regions = aihc_regions_for_bytes(bytes);
    size_t region_alignment =
        alignment > AIHC_REGION_BYTES ? alignment / AIHC_REGION_BYTES : 1;
    allocation = aihc_regions_acquire_aligned(regions, region_alignment,
                                              AIHC_REGION_PINNED);
  } else {
    if (bytes > aihc_nursery_room(capability)) {
      aihc_fail("unchecked pinned allocation exceeded reserved heap");
    }
    if (offset == 0) {
      allocation = aihc_pinned_pool_take(capability, bytes);
      if (allocation != NULL && zero_payload) {
        memset(allocation, 0, bytes);
      }
    } else {
      /* aligned_alloc takes a size that is a multiple of the alignment. */
      size_t rounded = (size_t)aihc_pinned_c_size(bytes, alignment);
      allocation = aligned_alloc(alignment, rounded);
      if (allocation != NULL) {
        aihc_pinned_c_count(rounded);
      }
      if (allocation != NULL && zero_payload) {
        memset(allocation, 0, rounded);
      }
    }
    if (allocation == NULL) {
      aihc_fail("out of memory");
    }
  }
  /* The block header and the first two words of the object read as zero:
     a block whose object has no header yet is not initialized. A runtime
     object reads as zero in full. */
  size_t zeroed = offset + sizeof(AihcPinnedBlock) + 2 * sizeof(AihcSlot);
  if (zero_payload || zeroed > bytes) {
    zeroed = bytes;
  }
  /* A small runtime object is zero already: calloc or memset above made
     it so. */
  if (aihc_block_is_large(bytes) || !zero_payload) {
    memset(allocation, 0, zeroed);
  }
  AihcPinnedBlock *block = (AihcPinnedBlock *)(allocation + offset);
  if (offset != 0) {
    aihc_pinned_record_alignment(block, alignment);
    if (aihc_block_is_large(bytes)) {
      /* The run start is in the zero space before the block. The second
         word, where the header of a block at the run start keeps its
         bytes, records the offset with the aligned bit, which a block at
         the run start does not have. aihc_pinned_array_containing reads
         it. The offset is at least 32 bytes, so the record and the
         alignment in the word before the block do not overlap. */
      uint64_t record = AIHC_PINNED_ALIGNED | offset;
      memcpy(allocation + sizeof(AihcSlot), &record, sizeof(record));
    }
  }
  AihcValue *object = aihc_pinned_block_adopt(capability, block, bytes);
  if (offset != 0) {
    block->bytes |= AIHC_PINNED_ALIGNED;
  }
  if (era_words != 0) {
    *(AihcSlot *)(allocation + bytes - sizeof(AihcSlot)) =
        __atomic_load_n(&aihc_heap_era, __ATOMIC_RELAXED);
  }
  return object;
}

/* The verifier. Under AIHC_GC_VERIFY, every collection ends with a walk of
   the objects the roots reach, and each step of the walk checks the
   invariants the collector relies on: a reachable object is in an occupied
   slot of a live block, its header names an info table, a reachable frame
   is live in a registered chunk, the remembered set and the blackhole
   table hold valid objects, the pending frames of a cycle are live, and the
   chunks of a stack grow older from its top. A violation stops the
   program at the collection that caused it. The test runtimes enable the
   flag; a release runtime does not pay for the walk. */

#ifdef AIHC_GC_VERIFY

static AihcAddressSet aihc_verify_seen;
static AihcAddressSet aihc_verify_pinned;
static AihcAddressSet aihc_verify_srts;
static AihcValueWorklist aihc_verify_work;
static AihcSrtWorklist aihc_verify_srt_work;
static const AihcCapability *aihc_verify_machine;
/* The capability of a local collection that the verifier checks, or NULL
   after a bridge collection. */
static const AihcCapability *aihc_verify_local;
/* The object whose fields the walk scans, for the report of a violation. */
static const AihcValue *aihc_verify_parent;
/* The index of the capability whose local heap holds the parent, or -1
   when the parent is global or the machine has one capability. */
static int64_t aihc_verify_parent_owner = -1;

/* The index of the capability whose local heap holds an object: its
   nursery, its gen1 blocks, or a young pinned block that it owns. A global
   object gives -1. */
static int64_t aihc_verify_owner(const AihcValue *value) {
  const AihcMachine *machine = aihc_verify_machine->machine;
  switch (aihc_region_kind(value)) {
  case AIHC_REGION_NURSERY: {
    const AihcCapability *owner = aihc_nursery_owner(machine, value);
    return owner == NULL ? -1 : (int64_t)owner->index;
  }
  case AIHC_REGION_GEN1:
    for (uint64_t index = 0; index < machine->capability_count; ++index) {
      for (const AihcHeapBlock *block =
               machine->capabilities[index]->gen1.first;
           block != NULL; block = block->link) {
        if ((const uint8_t *)value >= block->start &&
            (const uint8_t *)value < block->next) {
          return (int64_t)index;
        }
      }
    }
    return -1;
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED: {
    const AihcPinnedBlock *block = aihc_pinned_block_of(value);
    return aihc_pinned_generation(block) < 2 ? (int64_t)aihc_pinned_owner(block)
                                             : -1;
  }
  case AIHC_REGION_OUTSIDE:
    if (aihc_outside_is_pinned(value)) {
      const AihcPinnedBlock *block = aihc_pinned_block_of(value);
      return aihc_pinned_generation(block) < 2
                 ? (int64_t)aihc_pinned_owner(block)
                 : -1;
    }
    return -1;
  default:
    return -1;
  }
}

/* The info table of a reachable object or stack frame. */
static const AihcInfo *aihc_verify_info(const AihcValue *value) {
  return aihc_region_kind(value) == AIHC_REGION_STACK
             ? aihc_frame_info_table(value)
             : aihc_value_info_table(value);
}

static _Noreturn void aihc_verify_fail(const char *message,
                                       const AihcValue *value) {
  const AihcInfo *info =
      aihc_verify_parent == NULL ? NULL : aihc_verify_info(aihc_verify_parent);
  fprintf(stderr,
          "aihc verifier: %s: value %p (region kind %d) reached from %p (kind "
          "%d, frame kind %d, identity %" PRIuPTR ")\n",
          message, (const void *)value, (int)aihc_region_kind(value),
          (const void *)aihc_verify_parent,
          info == NULL ? -1 : (int)info->object_kind,
          info == NULL ? -1 : (int)info->frame_kind,
          info == NULL ? (uintptr_t)0 : info->identity);
  aihc_fail(message);
}

static void aihc_verify_srt(const AihcSrt *srt) {
  if (srt == NULL || !aihc_address_set_insert(&aihc_verify_srts,
                                              (AihcValue *)(uintptr_t)srt)) {
    return;
  }
  if (aihc_verify_srt_work.count == aihc_verify_srt_work.capacity) {
    aihc_verify_srt_work.items = aihc_worklist_grow(
        aihc_verify_srt_work.items, &aihc_verify_srt_work.capacity,
        sizeof(*aihc_verify_srt_work.items));
  }
  aihc_verify_srt_work.items[aihc_verify_srt_work.count++] = srt;
}

/* Check one reachable value and queue it for a scan when it is new. */
static void aihc_verify_value(AihcValue *value) {
  const AihcCapability *capability = aihc_verify_machine;
  if (value == NULL) {
    return;
  }
  switch (aihc_region_kind(value)) {
  case AIHC_REGION_NURSERY: {
    /* After a local collection, the nursery of another capability holds
       its live objects. */
    const AihcCapability *owner =
        aihc_nursery_owner(capability->machine, value);
    if (owner != NULL && aihc_verify_local != NULL &&
        owner != aihc_verify_local &&
        (const uint8_t *)value < owner->heap_next) {
      break;
    }
    if (owner != NULL) {
      aihc_fail("verifier: a reachable object is in the empty nursery");
    }
    aihc_fail("verifier: a reachable object is in a released nursery");
  }
  case AIHC_REGION_FROM1:
    aihc_verify_fail("verifier: a reachable object is in a released gen1 block",
                     value);
  case AIHC_REGION_FREE:
    aihc_verify_fail("verifier: a reachable object is in a free region", value);
  case AIHC_REGION_GEN1: {
    /* Gen1 blocks of every capability. */
    int inside = 0;
    const AihcMachine *machine = capability->machine;
    for (uint64_t index = 0; index < machine->capability_count && !inside;
         ++index) {
      for (const AihcHeapBlock *block =
               machine->capabilities[index]->gen1.first;
           block != NULL; block = block->link) {
        if ((const uint8_t *)value >= block->start &&
            (const uint8_t *)value < block->next) {
          inside = 1;
          break;
        }
      }
    }
    if (!inside) {
      aihc_fail("verifier: a reachable gen1 address is outside every block");
    }
    break;
  }
  case AIHC_REGION_GEN2: {
    AihcSegment *segment = aihc_segment_of(value);
    size_t offset =
        (size_t)((const uint8_t *)value - aihc_segment_slots(segment));
    if (offset % aihc_segment_slot_bytes(segment) != 0) {
      aihc_fail("verifier: a reachable gen2 address is not a slot start");
    }
    uint32_t slot = aihc_segment_slot_of(segment, value);
    if (slot >= segment->slot_count) {
      aihc_fail("verifier: a reachable gen2 address is past its segment");
    }
    if (!aihc_segment_occupied(segment, slot)) {
      aihc_fail("verifier: a reachable gen2 object is in a free slot");
    }
    break;
  }
  case AIHC_REGION_COMPACT:
    if (!aihc_address_set_contains(
            &aihc_verify_pinned,
            (AihcValue *)aihc_pinned_block_of(aihc_compact_owner(value)))) {
      aihc_fail("verifier: a compact region has no owner");
    }
    break;
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED: {
    AihcPinnedBlock *block = aihc_pinned_block_of(value);
    if (!aihc_address_set_contains(&aihc_verify_pinned, (AihcValue *)block)) {
      aihc_fail("verifier: a reachable fixed object is not on the pinned list");
    }
    if (aihc_pinned_generation(block) > 2) {
      aihc_fail("verifier: a reachable fixed object has an invalid generation");
    }
    break;
  }
  case AIHC_REGION_OUTSIDE:
    if (aihc_outside_is_pinned(value)) {
      AihcPinnedBlock *block = aihc_pinned_block_of(value);
      if (!aihc_address_set_contains(&aihc_verify_pinned, (AihcValue *)block)) {
        aihc_fail(
            "verifier: a reachable pinned object is not on the pinned list");
      }
    }
    break;
  case AIHC_REGION_STACK: {
    AihcStackChunk *chunk = aihc_stack_chunk_of(value);
    if (chunk->stack == NULL) {
      aihc_fail("verifier: a reachable frame is in a released chunk");
    }
    if ((const uint8_t *)value < aihc_stack_chunk_frames(chunk)) {
      aihc_fail("verifier: a reachable frame starts in a chunk header");
    }
    if (!aihc_frame_is_live(capability, value)) {
      aihc_fail("verifier: a reachable frame is popped");
    }
    break;
  }
  default:
    aihc_fail("verifier: a reachable address has an invalid region kind");
  }
  /* A processed frame can have the bit pattern of a forwarding header, and
     frames never move. */
  if (aihc_region_kind(value) != AIHC_REGION_STACK &&
      aihc_header_is_forward(value->header)) {
    aihc_fail("verifier: a reachable object has a forwarding header");
  }
  const AihcInfo *info = aihc_verify_info(value);
  AihcObjectKind kind = info->object_kind;
  if (kind > AIHC_OBJECT_WEAK || kind == AIHC_OBJECT_RUNTIME) {
    aihc_fail("verifier: a reachable object has an invalid kind");
  }
  if (aihc_region_kind(value) == AIHC_REGION_STACK &&
      (kind != AIHC_OBJECT_CLOSURE || info->frame_kind == AIHC_FRAME_NONE)) {
    aihc_fail("verifier: a reachable frame is not a continuation");
  }
  /* The local heaps invariant: no local heap names an object of another
     local heap. */
  if (aihc_verify_parent_owner >= 0) {
    int64_t owner = aihc_verify_owner(value);
    if (owner >= 0 && owner != aihc_verify_parent_owner) {
      aihc_verify_fail(
          "verifier: a local object names an object of another local heap",
          value);
    }
  }
  /* With several capabilities, gen2 is global, so no plain object there
     names an object of a local heap. */
  if (aihc_verify_machine->machine->capability_count > 1 &&
      aihc_verify_parent != NULL &&
      aihc_region_kind(aihc_verify_parent) == AIHC_REGION_GEN2 &&
      (aihc_value_kind(aihc_verify_parent) == AIHC_OBJECT_NODE ||
       aihc_value_kind(aihc_verify_parent) == AIHC_OBJECT_CLOSURE) &&
      aihc_verify_owner(value) >= 0) {
    aihc_verify_fail("verifier: a global object names a local object", value);
  }
  if (aihc_address_set_insert(&aihc_verify_seen, value)) {
    aihc_value_worklist_push(&aihc_verify_work, value);
  }
}

static AihcSlot aihc_verify_slot(AihcSlot slot, void *context) {
  (void)context;
  AihcValue *value = aihc_untag(slot);
  aihc_verify_value(value);
#if defined(AIHC_POINTER_TAGS)
  /* Compiled code selects a case and a field offset from the tag. Thus a
     pointer with a wrong tag can give a wrong result with no crash. A replay
     closure is a record of the runtime, and only the runtime names it. */
  if (value != NULL) {
    const AihcInfo *info = aihc_verify_info(value);
    if (info->object_kind == AIHC_OBJECT_CLOSURE &&
        info->frame_kind == AIHC_FRAME_NONE && info->remaining_arity == 0) {
      aihc_verify_fail("verifier: a function closure wants no argument", value);
    }
    unsigned expected = info->srt == &aihc_replay_srt ? 0 : aihc_info_tag(info);
    /* A thunk that updates itself became this value in place. Compiled code
       reads the table of a value whose pointer has no tag. */
    if (aihc_tag_of(slot) != expected && aihc_tag_of(slot) != 0) {
      fprintf(stderr, "aihc verifier: tag %u, expected tag %u, kind %d\n",
              aihc_tag_of(slot), expected, (int)info->object_kind);
      aihc_verify_fail("verifier: a pointer has the wrong tag", value);
    }
  }
#endif
  return slot;
}

/* Whether the verifier checks that each key of a young weak list is local.
   The fuzz driver clears it after a direct store of a local object into a
   global object. Compiled code promotes such an object first. */
int aihc_verify_local_keys = 1;

/* Check a weak object of a list. The flag is that of the list. */
static void aihc_verify_weak(AihcWeak *weak, uint64_t flag) {
  if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE &&
      (weak->state & (AIHC_WEAK_ON_OLD_LIST | AIHC_WEAK_ON_GEN1_LIST)) !=
          flag) {
    aihc_fail("verifier: a weak object is on the wrong weak list");
  }
  aihc_verify_value((AihcValue *)weak);
}

/* Scan one reachable object: its pointer fields, the static objects its
   code reaches, and for a frame the parent link. */
static void aihc_verify_scan(AihcValue *object) {
  if (aihc_region_kind(object) == AIHC_REGION_COMPACT) {
    return;
  }
  aihc_verify_parent = object;
  aihc_verify_parent_owner = aihc_verify_machine->machine->capability_count > 1
                                 ? aihc_verify_owner(object)
                                 : -1;
  if (aihc_region_kind(object) == AIHC_REGION_STACK) {
    const AihcInfo *info = aihc_frame_info_table(object);
    aihc_verify_srt(info->srt);
    aihc_visit_frame_fields(object, aihc_verify_slot, NULL);
    /* A frame pointer carries no tag, so the parent link is read as it
       is. */
    AihcValue *parent = info->field_count == 0
                            ? NULL
                            : (AihcValue *)(uintptr_t)object->fields[0];
    if (parent != NULL && (aihc_region_kind(parent) != AIHC_REGION_STACK ||
                           aihc_stack_chunk_of(parent)->stack !=
                               aihc_stack_chunk_of(object)->stack ||
                           !aihc_frame_above(object, parent))) {
      aihc_fail("verifier: a frame's parent is not below it in its stack");
    }
    return;
  }
  if (aihc_value_kind(object) == AIHC_OBJECT_WEAK) {
    /* The collector does not trace a live weak object strongly, but each
       field of a live weak object must still be valid. */
    AihcWeak *weak = (AihcWeak *)object;
    if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE) {
      if (weak->key == NULL) {
        aihc_fail("verifier: a live weak object has no key");
      }
      aihc_verify_value(weak->key);
      aihc_verify_slot(weak->value, NULL);
      aihc_verify_slot(weak->finalizer, NULL);
      aihc_verify_value(aihc_untag(weak->foreign_finalizers));
      aihc_verify_parent = object;
    }
  }
  if (aihc_visit_runtime_object(object, aihc_verify_slot, NULL)) {
    return;
  }
  const AihcInfo *info = aihc_value_info_table(object);
  /* The code of an evaluated thunk is dead, as aihc_mark_plain_object and
     aihc_scan_one find it. Thus its table keeps no static object. A gen2
     cycle can free the value of a static thunk that only this table
     names, and the static thunk then keeps a stale address. */
  if (aihc_value_kind(object) != AIHC_OBJECT_BLACKHOLE ||
      !aihc_thunk_is_evaluated(object)) {
    aihc_verify_srt(aihc_object_srt(info, object));
  }
  aihc_visit_plain_fields(object, aihc_verify_slot, NULL);
}

/* Check one entry of the remembered set: an allocated old object. */
static void aihc_verify_remembered(const AihcValue *object) {
  switch (aihc_region_kind(object)) {
  case AIHC_REGION_GEN1:
  case AIHC_REGION_LARGE:
  case AIHC_REGION_PINNED:
  case AIHC_REGION_OUTSIDE:
    break;
  case AIHC_REGION_GEN2: {
    AihcSegment *segment = aihc_segment_of(object);
    if (!aihc_segment_occupied(segment,
                               aihc_segment_slot_of(segment, object))) {
      aihc_fail("verifier: the remembered set holds a freed gen2 object");
    }
    break;
  }
  default:
    aihc_fail("verifier: the remembered set holds an invalid address");
  }
  if (aihc_header_is_forward(object->header)) {
    aihc_fail("verifier: the remembered set holds a forwarded object");
  }
  if (aihc_value_info_table(object)->object_kind > AIHC_OBJECT_WEAK) {
    aihc_fail("verifier: the remembered set holds an invalid object kind");
  }
}

/* Check the stacks: every pending frame is live in its stack, and the
   chunks of a stack grow older from its top, so the walk of a collection
   that stops at the first older chunk misses nothing. */
static void aihc_verify_stacks(const AihcCapability *capability) {
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    const AihcCapability *other = capability->machine->capabilities[index];
    if (other->stack_next != NULL &&
        aihc_stack_chunk_of(other->stack_next - 1)->stack == NULL) {
      aihc_fail("verifier: the stack pointer is in a released chunk");
    }
  }
  for (AihcStack *stack = capability->machine->stacks; stack != NULL;
       stack = stack->next) {
    for (size_t index = 0; index < stack->pending_count; ++index) {
      const AihcValue *frame = stack->pending[index];
      if (aihc_region_kind(frame) != AIHC_REGION_STACK ||
          aihc_stack_chunk_of(frame)->stack != stack) {
        aihc_fail("verifier: a pending frame is not in its stack");
      }
      if (!aihc_frame_is_live(capability, frame)) {
        aihc_fail("verifier: a pending frame is popped");
      }
    }
    AihcStackChunk *top = NULL;
    const AihcCapability *running =
        aihc_running_capability(capability->machine, stack);
    if (running != NULL) {
      top = aihc_stack_chunk_of(running->stack_next - 1);
    } else if (stack->top != NULL) {
      top = aihc_stack_chunk_of(stack->top);
    }
    unsigned generation = 0;
    for (AihcStackChunk *chunk = top; chunk != NULL; chunk = chunk->below) {
      if (chunk->stack != stack) {
        aihc_fail("verifier: a chunk of a stack names another stack");
      }
      if (aihc_chunk_generation(chunk) < generation) {
        aihc_fail("verifier: a chunk is younger than the chunk above it");
      }
      generation = aihc_chunk_generation(chunk);
    }
  }
}

/* Each original in a copy table is in the local heap of the capability of
   the table, and in the generation of the table. */
static void aihc_verify_copy_tables(const AihcCapability *owner) {
  const AihcGcWork *work = &aihc_gc_works[owner->index];
  for (size_t slot = 0; slot < work->promoted_nursery.capacity; ++slot) {
    const AihcValue *original = work->promoted_nursery.originals[slot];
    if (original != NULL && !aihc_in_nursery(owner, original)) {
      aihc_verify_fail("verifier: a copy table names an object outside the "
                       "nursery of its capability",
                       original);
    }
  }
  for (size_t slot = 0; slot < work->promoted_gen1.capacity; ++slot) {
    const AihcValue *original = work->promoted_gen1.originals[slot];
    if (original != NULL &&
        (aihc_region_kind(original) != AIHC_REGION_GEN1 ||
         aihc_verify_owner(original) != (int64_t)owner->index)) {
      aihc_verify_fail("verifier: a copy table names an object outside the "
                       "gen1 of its capability",
                       original);
    }
  }
}

static void aihc_gc_verify(AihcCapability *capability, uint64_t root_count,
                           AihcSlot *roots, const AihcSrt *srt,
                           const AihcCapability *local) {
  aihc_verify_machine = capability;
  aihc_verify_local = local;
  aihc_verify_parent = NULL;
  aihc_verify_parent_owner = -1;
  aihc_address_set_clear(&aihc_verify_seen);
  aihc_address_set_clear(&aihc_verify_pinned);
  aihc_address_set_clear(&aihc_verify_srts);
  aihc_verify_work.count = 0;
  aihc_verify_srt_work.count = 0;
  uint64_t fixed[3] = {0, 0, 0};
  for (uint64_t index = 0; index <= capability->machine->capability_count;
       ++index) {
    for (AihcPinnedBlock *block = aihc_pinned_list(capability->machine, index);
         block != NULL; block = block->next) {
      (void)aihc_address_set_insert(&aihc_verify_pinned, (AihcValue *)block);
      if (aihc_pinned_generation(block) > 2) {
        aihc_fail("verifier: a fixed block has an invalid generation");
      }
      if (index < capability->machine->capability_count &&
          aihc_pinned_generation(block) < 2 &&
          aihc_pinned_owner(block) != index) {
        aihc_fail("verifier: a young fixed block is on another young list");
      }
      if (index == capability->machine->capability_count &&
          aihc_pinned_generation(block) < 2) {
        aihc_fail("verifier: a young fixed block is on the gen2 list");
      }
      fixed[aihc_pinned_generation(block)] += aihc_pinned_bytes(block);
    }
  }
  /* The counts of each generation must agree with the pinned list. */
  for (unsigned generation = 0; generation < 3; ++generation) {
    if (fixed[generation] !=
        capability->machine->fixed_generation_bytes[generation]) {
      aihc_fail("verifier: the fixed bytes of a generation are wrong");
    }
  }
  if (fixed[0] + fixed[1] + fixed[2] != capability->machine->fixed_bytes) {
    aihc_fail("verifier: the fixed bytes are wrong");
  }
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    aihc_verify_copy_tables(capability->machine->capabilities[index]);
  }
  aihc_verify_stacks(capability);
  aihc_visit_roots(capability, root_count, roots, aihc_verify_slot, NULL);
  aihc_verify_srt(srt);
  for (uint64_t other = 0; other < capability->machine->capability_count;
       ++other) {
    AihcCapability *each = capability->machine->capabilities[other];
    for (uint64_t index = 0; index < each->remembered_count; ++index) {
      aihc_verify_remembered(aihc_untag_pointer(each->remembered[index]));
    }
    if (each != capability) {
      aihc_visit_roots(each, 0, NULL, aihc_verify_slot, NULL);
    }
    for (const AihcForeignFrame *frame = each->foreign_frames; frame != NULL;
         frame = frame->previous) {
      aihc_verify_srt(frame->srt);
    }
  }
  for (AihcStableName *name = capability->machine->stable_names; name != NULL;
       name = name->next) {
    aihc_verify_value((AihcValue *)name);
    aihc_verify_value(aihc_untag_pointer(name->value));
  }
  /* Each weak object of a list is live, and aihc_verify_scan checks its
     fields. */
  for (AihcWeak *weak = capability->machine->weak_old; weak != NULL;
       weak = weak->link) {
    aihc_verify_weak(weak, AIHC_WEAK_ON_OLD_LIST);
  }
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    AihcCapability *each = capability->machine->capabilities[index];
    for (unsigned list = 0; list < 2; ++list) {
      for (AihcWeak *weak = each->weak_young[list]; weak != NULL;
           weak = weak->link) {
        aihc_verify_weak(weak, list == 0 ? 0 : AIHC_WEAK_ON_GEN1_LIST);
        /* See aihc_weak_promote_keys. */
        if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_LIVE &&
            capability->machine->capability_count > 1 &&
            (aihc_verify_owner((AihcValue *)weak) != (int64_t)index ||
             (aihc_verify_local_keys &&
              aihc_verify_owner(weak->key) != (int64_t)index))) {
          aihc_fail("verifier: a young weak list names a global object");
        }
      }
    }
  }
  for (;;) {
    if (aihc_verify_srt_work.count != 0) {
      const AihcSrt *table_entry =
          aihc_verify_srt_work.items[--aihc_verify_srt_work.count];
      /* A static reference table belongs to no local heap. */
      aihc_verify_parent_owner = -1;
      for (uintptr_t index = 0; index < table_entry->object_count; ++index) {
        aihc_verify_value(aihc_untag(table_entry->entries[index]));
      }
      for (uintptr_t index = 0; index < table_entry->child_count; ++index) {
        aihc_verify_srt((const AihcSrt *)table_entry
                            ->entries[table_entry->object_count + index]);
      }
      continue;
    }
    if (aihc_verify_work.count != 0) {
      aihc_verify_scan(aihc_verify_work.items[--aihc_verify_work.count]);
      continue;
    }
    break;
  }
}

#endif

/* The heap walk of the test drivers. */

static void aihc_walk_range(uint8_t *start, uint8_t *end,
                            AihcObjectVisitor visitor, void *context) {
  uint8_t *cursor = start;
  while (cursor < end) {
    AihcValue *object = (AihcValue *)cursor;
    if (object->header == 0) {
      /* The slop behind a thunk that an update turned into an indirection. */
      cursor += sizeof(AihcSlot);
      continue;
    }
    visitor(object, context);
    cursor += sizeof(AihcSlot) * aihc_value_words(object);
  }
  if (cursor != end) {
    aihc_fail("object sizes do not end at the allocation pointer");
  }
}

static void aihc_walk_segments(const AihcCapability *capability,
                               AihcSegment *segments, AihcObjectVisitor visitor,
                               void *context) {
  (void)capability;
  for (AihcSegment *segment = segments; segment != NULL;
       segment = segment->link) {
    for (uint32_t slot = 0; slot < segment->slot_count; ++slot) {
      if (aihc_segment_occupied(segment, slot)) {
        visitor((AihcValue *)(aihc_segment_slots(segment) +
                              (size_t)slot * aihc_segment_slot_bytes(segment)),
                context);
      }
    }
  }
}

void aihc_gc_walk_objects(AihcCapability *capability, AihcObjectVisitor visitor,
                          void *context) {
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    const AihcCapability *each = capability->machine->capabilities[index];
    aihc_walk_range(each->heap_start, each->heap_next, visitor, context);
    for (const AihcHeapBlock *block = each->gen1.first; block != NULL;
         block = block->link) {
      aihc_walk_range(block->start, block->next, visitor, context);
    }
  }
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    const AihcSizeClass *class = &aihc_size_classes[index];
    for (uint64_t each = 0; each < capability->machine->capability_count;
         ++each) {
      aihc_walk_segments(capability, aihc_gen2_current[each][index], visitor,
                         context);
    }
    aihc_walk_segments(capability, class->available, visitor, context);
    aihc_walk_segments(capability, class->filled, visitor, context);
    aihc_walk_segments(capability, class->unswept, visitor, context);
  }
  for (uint64_t index = 0; index <= capability->machine->capability_count;
       ++index) {
    for (AihcPinnedBlock *block = aihc_pinned_list(capability->machine, index);
         block != NULL; block = block->next) {
      if (aihc_region_kind(block) == AIHC_REGION_LARGE) {
        visitor((AihcValue *)block->object, context);
      }
    }
  }
}

/* The census of a heap profile. The caller is a full collection that ran
   a whole gen2 cycle, and all other capabilities are stopped. The nurseries
   are empty. Gen1 holds only the survivors of this collection. A gen2 slot
   is live when the segment has the epoch of the last cycle and the mark of
   the slot is set: the lazy sweep has not yet freed the other slots. The
   pinned blocks and large objects that the cycle did not mark are already
   free. Thus each object that the census counts is live. */
static void aihc_census_object(AihcValue *object, void *context) {
  (void)context;
  aihc_heap_profile_count(object, sizeof(AihcSlot) * aihc_gc_words(object));
}

static void aihc_census_segments(const AihcMachine *machine,
                                 AihcSegment *segments) {
  for (AihcSegment *segment = segments; segment != NULL;
       segment = segment->link) {
    if (segment->epoch != machine->gen2_epoch) {
      continue;
    }
    for (uint32_t slot = 0; slot < segment->slot_count; ++slot) {
      if (aihc_segment_test(segment, slot)) {
        aihc_census_object(
            (AihcValue *)(aihc_segment_slots(segment) +
                          (size_t)slot * aihc_segment_slot_bytes(segment)),
            NULL);
      }
    }
  }
}

static void aihc_heap_census(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_heap_profile_begin();
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    const AihcCapability *each = machine->capabilities[index];
    for (const AihcHeapBlock *block = each->gen1.first; block != NULL;
         block = block->link) {
      aihc_walk_range(block->start, block->next, aihc_census_object, NULL);
    }
  }
  for (unsigned index = 0; index < AIHC_SIZE_CLASS_COUNT; ++index) {
    const AihcSizeClass *class = &aihc_size_classes[index];
    for (uint64_t each = 0; each < machine->capability_count; ++each) {
      aihc_census_segments(machine, aihc_gen2_current[each][index]);
    }
    aihc_census_segments(machine, class->available);
    aihc_census_segments(machine, class->filled);
    aihc_census_segments(machine, class->unswept);
  }
  for (uint64_t index = 0; index <= machine->capability_count; ++index) {
    for (AihcPinnedBlock *block = aihc_pinned_list(machine, index);
         block != NULL; block = block->next) {
      AihcValue *object = (AihcValue *)block->object;
      if (object->header != 0) {
        aihc_census_object(object, NULL);
      }
    }
  }
  aihc_heap_profile_end();
}

void aihc_roots_enter(AihcCapability *capability, AihcRootFrame *frame,
                      uint64_t count, AihcSlot *roots) {
  *frame = (AihcRootFrame){
      .next = capability->root_frames, .roots = roots, .count = count};
  capability->root_frames = frame;
}

void aihc_roots_leave(AihcCapability *capability, AihcRootFrame *frame) {
  AihcRootFrame **link = &capability->root_frames;
  while (*link != frame) {
    if (*link == NULL) {
      aihc_fail("host scope is not active");
    }
    link = &(*link)->next;
  }
  *link = frame->next;
}

void aihc_visit_host_roots(AihcCapability *capability, AihcRootVisitor visitor,
                           void *context) {
  for (AihcRootFrame *frame = capability->root_frames; frame;
       frame = frame->next) {
    for (uint64_t index = 0; index < frame->count; ++index) {
      frame->roots[index] = visitor(frame->roots[index], context);
    }
    for (AihcHostBuffer *buffer = frame->buffers; buffer;
         buffer = aihc_host_buffer_next(buffer)) {
      (void)visitor((AihcSlot)(uintptr_t)buffer, context);
    }
  }
}

void *aihc_host_byte_array(AihcCapability *capability, AihcRootFrame *frame,
                           uint64_t bytes) {
  AihcRootFrame *active = capability->root_frames;
  while (active != NULL && active != frame) {
    active = active->next;
  }
  if (active == NULL) {
    aihc_fail("host allocation requires an active root scope");
  }
  size_t overhead = sizeof(AihcHostBuffer) + sizeof(AihcPinnedBlock) +
                    sizeof(AihcHostBuffer *);
  if (bytes > SIZE_MAX - overhead - sizeof(AihcSlot)) {
    aihc_fail("host buffer is too large");
  }
  /* The payload, the era word of a profile build, and then the link to the
     next buffer. The link stays the last word of the block. */
  uint64_t object_words = aihc_byte_array_object_words(bytes) + AIHC_ERA_WORDS;
  uint64_t words = object_words + 1;
  aihc_gc_ensure_kind(capability,
                      words - AIHC_ERA_WORDS +
                          sizeof(AihcPinnedBlock) / sizeof(AihcSlot),
                      1, 0, NULL, NULL);
  AihcHostBuffer *buffer = (AihcHostBuffer *)aihc_gc_allocate_pinned_block(
      capability, words, 1, 1, 0);
  buffer->array.header = (AihcSlot)(uintptr_t)&aihc_pinned_byte_array_info;
  buffer->array.size = bytes;
  aihc_era_store(buffer, object_words);
  /* The word after the object of a new buffer is the last word of its
     block, which aihc_host_buffer_link names. */
  AihcHostBuffer *next = frame->buffers;
  memcpy((uint8_t *)buffer + object_words * sizeof(AihcSlot), &next,
         sizeof(AihcHostBuffer *));
  frame->buffers = buffer;
  return buffer;
}

#ifdef AIHC_GC_VERIFY
/* The verifier build stops for each collection, so it has no marker
   thread. */
void aihc_gc_marker_main(AihcMachine *machine) { (void)machine; }
void aihc_gc_marker_start(AihcMachine *machine) { (void)machine; }
void aihc_gc_stop_ended(AihcCapability *capability) { (void)capability; }
#endif
