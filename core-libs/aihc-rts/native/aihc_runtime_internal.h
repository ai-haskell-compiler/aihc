#ifndef AIHC_RUNTIME_INTERNAL_H
#define AIHC_RUNTIME_INTERNAL_H

#include "aihc_runtime.h"

#include <errno.h>
#include <stdbool.h>
#include <stddef.h>
#include <string.h>

typedef struct AihcBlackholeWaiter AihcBlackholeWaiter;
typedef struct AihcMVarWaiter AihcMVarWaiter;

typedef enum {
  AIHC_IO_READ,
  AIHC_IO_WRITE,
  AIHC_IO_OPEN,
  AIHC_IO_TIMER,
  /* A wait until the descriptor of the handle is ready, or until the
     deadline. The mode is zero for input and one for output. The result is
     one when the descriptor is ready and zero at the deadline. The wait
     transfers no data. */
  AIHC_IO_WAIT,
} AihcIoKind;

typedef enum {
  AIHC_IO_READABLE = 1U << 0,
  AIHC_IO_WRITABLE = 1U << 1,
} AihcIoCapability;

typedef enum {
  AIHC_IO_ERROR_IO = EIO,
  AIHC_IO_ERROR_BAD_DESCRIPTOR = EBADF,
  AIHC_IO_ERROR_INVALID_ARGUMENT = EINVAL,
  AIHC_IO_ERROR_NOT_SUPPORTED = ENOSYS,
} AihcIoError;

typedef enum {
  AIHC_IO_SUBMITTED,
  AIHC_IO_PENDING,
  AIHC_IO_COMPLETED,
  AIHC_IO_CONSUMED,
} AihcIoState;

typedef enum {
  AIHC_IO_POLL_PROGRESS,
  AIHC_IO_POLL_SUSPENDED,
} AihcIoPollOutcome;

struct AihcThread {
  AihcSlot header;
  /* The number that identifies the thread. The field is directly after the
     header, and both are eight bytes on every target. Thus compiled code can
     read it at one offset. Refer to docs/native-runtime-objects.md. */
  uint64_t id;
  /* An AihcResumeKind. Its four bytes leave room for saved_errno. */
  uint32_t resume_kind;
  /* The errno of the thread while it does not run. errno belongs to the OS
     thread, and the runtime can switch to another Haskell thread or poll
     between a foreign call and the read of errno that follows it. The
     schedule saves errno when the thread stops, and it restores errno when
     the thread runs again. */
  int32_t saved_errno;
  AihcValue *resume_function;
  AihcValue *resume_continuation;
  AihcSlot resume_value;
  /* The commit count of the machine when the last transaction of this
     thread that retried was still valid. The ticker can switch to another
     thread between the abort and the wait of a retry, and that thread can
     abort a transaction too. Thus the count belongs to the thread and not
     to the capability. AIHC_STM_INTERRUPTED marks a transaction in which an
     asynchronous exception was raised. See aihc_stm_wait_request and
     aihc_stm_abort. */
  uint64_t stm_retry_token;
  AihcThread *next;
  AihcTransaction *transaction;
  /* The blackhole queues of the thunks that this thread claimed. */
  AihcBlackholeQueue *queues;
  /* The index of the capability whose run queue holds the thread, or that
     runs it or will wake it. Only that capability changes the field, when
     it pushes the thread to another capability. */
  uint64_t capability;
  /* The masking state, with the values of getMaskingState#. */
  uint8_t mask_state;
  /* What the thread waits for. The object lock guards the wait fields. */
  uint8_t blocked_kind;
  /* Whether the thread is on the async_targets list of its capability. */
  uint8_t async_listed;
  /* The number of values of the resumption: zero or one. */
  uint8_t resume_count;
  /* The number of cancelled waits. A waiter record keeps the epoch of its
     wait, so the record of a cancelled wait does not match the thread. The
     thread names no waiter record: a dead thread in gen2 then keeps no
     young waiter and no frame of its wait alive. */
  uint32_t wait_epoch;
  /* The object of the wait: the IO request of an IO wait, the MVar of an
     MVar wait, the thunk of a blackhole wait, or the target of a throwTo.
     A cancel of the wait reads it, to do the wait again later. See
     aihc_cancel_wait_locked. */
  AihcValue *blocked_on;
  /* The queued throwTo messages, oldest first. Each is an MVar waiter
     record: the sending thread, its continuation, and the exception. A
     message whose thread is null was cancelled. The object lock guards the
     queue. */
  AihcMVarWaiter *pending_head;
  AihcMVarWaiter *pending_tail;
  /* The exception that the capability of the thread raises in it when it
     runs next. The delivery takes it from the queue. */
  AihcValue *async_exception;
  /* The link of the async_targets list of the capability. */
  AihcThread *async_next;
};

/* A value of stm_retry_token that is never a commit count. */
#define AIHC_STM_INTERRUPTED UINT64_MAX

enum {
  AIHC_MASK_UNMASKED = 0,
  AIHC_MASK_UNINTERRUPTIBLE = 1,
  AIHC_MASK_INTERRUPTIBLE = 2,
};

enum {
  AIHC_BLOCKED_NONE = 0,
  AIHC_BLOCKED_MVAR,
  AIHC_BLOCKED_BLACKHOLE,
  AIHC_BLOCKED_IO,
  AIHC_BLOCKED_STM,
  AIHC_BLOCKED_THROW_TO,
  /* The thread ended. A throwTo to it does nothing. */
  AIHC_BLOCKED_FINISHED,
};

/* Match the fork# reservation in Aihc.Grin.Primitive. */
_Static_assert(sizeof(AihcThread) <= 17 * sizeof(AihcSlot),
               "thread exceeds the GRIN reservation");

typedef struct AihcTransactionWrite AihcTransactionWrite;

/* One entry of a transaction log: a write with its new value, or a read
   with the value that it saw. */
struct AihcTransactionWrite {
  AihcSlot header;
  AihcValue *variable;
  AihcSlot value;
  AihcTransactionWrite *next;
};

/* The timer of a variable of registerDelay. The machine keeps its pending
   timers in a binary heap that the deadlines order. The variable is a
   boxed array of two elements: the value, and this timer. Thus a
   transaction that reads the variable finds the deadline of its timer. An
   expiry sets the deadline to UINT64_MAX. See aihc_tvar_delay. */
struct AihcTransactionTimer {
  AihcSlot header;
  AihcValue *variable;
  AihcSlot final;
  uint64_t deadline;
};

/* A transaction is optimistic: it logs its reads and its writes, and its
   commit checks the reads and then applies the writes. Each log has its
   newest entry first. See "STM" in docs/multi-threaded-rts-design.md. */
struct AihcTransaction {
  AihcSlot header;
  AihcTransactionWrite *writes;
  AihcTransaction *parent;
  AihcTransactionWrite *reads;
};

/* Match the fixed allocation bounds in Aihc.Grin.Primitive.
   Heap slots have eight bytes on both 32-bit and 64-bit targets. */
_Static_assert(sizeof(AihcTransaction) <= 4 * sizeof(AihcSlot),
               "transaction exceeds the GRIN reservation");
_Static_assert(sizeof(AihcTransactionWrite) <= 4 * sizeof(AihcSlot),
               "write log exceeds the GRIN reservation");
/* newDelayTVar# reserves eight slots: four for the variable, an array of
   two elements, and four for the timer. */
_Static_assert(sizeof(AihcTransactionTimer) <= 4 * sizeof(AihcSlot),
               "timer exceeds the GRIN reservation");

struct AihcBlackholeWaiter {
  AihcSlot header;
  AihcThread *thread;
  AihcValue *continuation;
  AihcBlackholeWaiter *next;
  /* The wait_epoch of the thread when it started the wait. An asynchronous
     exception cancels the wait by a change of the epoch of the thread. */
  uint64_t epoch;
};

/* A claimed thunk with waiters names a blackhole queue in field zero. The
   queue names the owner thread, the thunk, and the waiters in wake order.
   The owner keeps its queues on a list, so it can wake them when it updates
   or abandons the thunk. */
struct AihcBlackholeQueue {
  AihcSlot header;
  AihcThread *owner;
  AihcValue *thunk;
  AihcBlackholeWaiter *head;
  AihcBlackholeWaiter *tail;
  AihcBlackholeQueue *next;
};

/* Match the evaluation reservation in aihc_constants.lir. */
_Static_assert(sizeof(AihcBlackholeWaiter) <= 5 * sizeof(AihcSlot),
               "blackhole waiter exceeds the GRIN reservation");
_Static_assert(sizeof(AihcBlackholeWaiter) + sizeof(AihcBlackholeQueue) <=
                   11 * sizeof(AihcSlot),
               "blackhole queue exceeds the GRIN reservation");

struct AihcMVarWaiter {
  AihcSlot header;
  AihcThread *thread;
  AihcValue *continuation;
  AihcSlot value;
  AihcMVarWaiter *next;
  /* The wait_epoch of the thread when it started the wait. See
     AihcBlackholeWaiter. */
  uint64_t epoch;
};

struct AihcMVar {
  AihcSlot header;
  uint8_t full;
  AihcSlot value;
  AihcMVarWaiter *readers_head;
  AihcMVarWaiter *readers_tail;
  AihcMVarWaiter *takers_head;
  AihcMVarWaiter *takers_tail;
  AihcMVarWaiter *putters_head;
  AihcMVarWaiter *putters_tail;
};

_Static_assert(sizeof(AihcMVar) <= 9 * sizeof(AihcSlot),
               "MVar exceeds the GRIN reservation");
_Static_assert(sizeof(AihcMVarWaiter) <= 6 * sizeof(AihcSlot),
               "MVar waiter exceeds the GRIN reservation");

/* aihc_stable_name.lir allocates and links these, so every field starts one
   eight-byte slot after the last on every target. The static assertions in
   aihc_runtime.c hold the two descriptions together. */
/* The referent and lookup link are weak. Neither field retains an object. */
struct AihcStableName {
  AihcSlot header;
  AihcValue *value;
  uint64_t hash;
  AihcStableName *next;
};

/* A weak pointer. The collector does not trace the key. It traces the
   value and the finalizers of a live weak object only through the weak
   lists. It traces the finalizers of a dead weak object through the object
   too, because the finalizer queue names the object. Compiled code reads no
   field: the runtime calls of aihc_gc.c read and write them. The record
   takes at most AIHC_WEAK_WORDS slots on every target. */
struct AihcWeak {
  AihcSlot header;
  /* The key, without a pointer tag. Null when the weak object is not live. */
  AihcValue *key;
  /* The value. Zero when the weak object is not live. */
  AihcSlot value;
  /* The Haskell finalizer, a WeakFinalizer value of GHC.Prim. */
  AihcSlot finalizer;
  /* The foreign finalizers, a function from the state to the state. */
  AihcSlot foreign_finalizers;
  /* The link of the weak list. The collector rebuilds the lists. */
  AihcWeak *link;
  /* AIHC_WEAK_LIVE, AIHC_WEAK_DEAD, or AIHC_WEAK_FINALIZED, and the flags. */
  uint64_t state;
};

#define AIHC_WEAK_WORDS 7
_Static_assert(sizeof(AihcWeak) <= AIHC_WEAK_WORDS * sizeof(AihcSlot),
               "weak object exceeds the GRIN reservation");

/* The states of a weak object. A dead weak object waits for its finalizers.
   A finalized weak object has no fields. */
enum {
  AIHC_WEAK_LIVE = 0,
  AIHC_WEAK_DEAD = 1,
  AIHC_WEAK_FINALIZED = 2,
  AIHC_WEAK_STATE_MASK = 3,
  /* The weak object has a Haskell finalizer or foreign finalizers. */
  AIHC_WEAK_HAS_FINALIZER = 4,
  /* The weak object is on the old list. */
  AIHC_WEAK_ON_OLD_LIST = 8,
  /* The weak object is on the gen1 list of a capability. */
  AIHC_WEAK_ON_GEN1_LIST = 16,
};

/* The results of aihc_weak_kill and aihc_weak_set_foreign_finalizers when
   another thread changed the foreign finalizers. */
enum {
  AIHC_WEAK_KILL_AGAIN = 3,
  AIHC_WEAK_SET_AGAIN = 3,
};

struct AihcIoHandle {
  AihcSlot header;
  int64_t error;
  uintptr_t backend_token;
  uint64_t position;
  uint32_t capabilities;
  uint8_t append;
  uint8_t closed;
  /* The runtime opened the descriptor itself with O_NONBLOCK. Another
     process does not share it, so a request needs no readiness check. The
     runtime does not change the flags of other descriptors. */
  uint8_t nonblocking;
};

struct AihcIoRequest {
  AihcSlot header;
  AihcCapability *capability;
  AihcIoKind kind;
  AihcIoState state;
  AihcIoHandle *handle;
  uint8_t *buffer;
  AihcValue *buffer_owner;
  union {
    /* The bytes of a read or a write. */
    struct {
      size_t offset;
      size_t length;
    };
    /* The record of a transaction that waits in retry, while the request
       is in the list of waiters. The collector does not visit it. See
       aihc_stm_wait_request. */
    struct AihcStmWaiter *stm_waiter;
  };
  int64_t mode;
  uint64_t deadline;
  AihcThread *thread;
  AihcValue *continuation;
  int64_t result;
  AihcIoRequest *next;
};

/* A transaction that retries waits in a timer request. The mode of the
   request tells why the wait ended. A wait that a commit or a timer ends
   gives one, and the transaction runs again. An abandoned wait gives zero,
   and the transaction raises BlockedIndefinitelyOnSTM. */
enum {
  AIHC_STM_WAIT_TIMER = 0,
  AIHC_STM_WAIT_WOKEN = 1,
  AIHC_STM_WAIT_ABANDONED = 2
};

/* Sixteen slots include the two pinned metadata slots. */
_Static_assert(sizeof(AihcIoRequest) <= 14 * sizeof(AihcSlot),
               "IO request exceeds the GRIN reservation");

struct AihcIoBackend {
  int (*prepare)(AihcIoRequest *request);
  int (*try_request)(AihcIoRequest *request, int64_t *result);
  int64_t (*finish_request)(AihcIoRequest *request, int64_t result);
  AihcIoPollOutcome (*poll)(AihcCapability *capability, int may_block);
};

typedef AihcSlot (*AihcRootVisitor)(AihcSlot root, void *context);

/* Visit one slot of an object, and store the result only when it is not
   the value that the visit read. The marker and the shade of a gen2 cycle
   give each value back, and a local collection gives back each value that
   is not of its local heap. These visits run while other capabilities run,
   and a capability can change the slot between the read and the store. A
   store of the value that the visit read would then delete the new value,
   for example the result of a casMutVar#. A visit changes a value only
   when it moves the object that the value names, and then no other
   capability can store into the slot. The load is relaxed: a visitor
   reaches the object only through the value, and AMD64 and AArch64 order
   loads with an address dependency. An acquire load makes the scan loops of
   the collector longer on AArch64. */
static inline void aihc_visit_slot(AihcSlot *slot, AihcRootVisitor visitor,
                                   void *context) {
  AihcSlot value = __atomic_load_n(slot, __ATOMIC_RELAXED);
  AihcSlot visited = visitor(value, context);
  if (visited != value) {
    *slot = visited;
  }
}

int aihc_visit_runtime_object(AihcValue *object, AihcRootVisitor visitor,
                              void *context);

_Noreturn void aihc_fail(const char *message);
void aihc_record_allocation(AihcCapability *capability);
/* The info tables of a movable mutable byte array, of a movable frozen byte
   array, and of a pinned byte array. A pinned array never moves, thus it has
   one table for both states. See aihc_byte_array.lir. */
extern const AihcInfo aihc_byte_array_info;
extern const AihcInfo aihc_frozen_byte_array_info;
extern const AihcInfo aihc_pinned_byte_array_info;
/* Two fixed slots precede the inline byte payload, as in GHC: the info
   table and the size. The info table tells whether the array is pinned. The
   payload is always at the same offset, thus compiled code computes its
   address without a load. The object has the words of the current size: a
   shrink zeroes the words it frees, and a heap walk skips zero words. */
typedef struct {
  AihcSlot header;
  uint64_t size;
} AihcByteArray;

/* The payload of a byte array. */
static inline uint8_t *aihc_byte_array_payload(const AihcByteArray *array) {
  return (uint8_t *)(uintptr_t)(array + 1);
}

/* The era words of each heap object: one in a build with --profile, whose C
   sources have the define AIHC_HEAP_ERAS, and zero otherwise. The era word
   is the last word of the object. See docs/aihc-manual/src/developers/
   heap-eras.md. */
#if defined(AIHC_HEAP_ERAS)
#define AIHC_ERA_WORDS 1U
#else
#define AIHC_ERA_WORDS 0U
#endif

/* The era of the next allocation. setUserEra, getUserEra, and
   incrementUserEra read and write it. */
extern uint64_t aihc_heap_era;

/* Store the era in the era word of a new object of the given words, the
   era word included. A build without eras stores nothing. */
static inline void aihc_era_store(void *object, uint64_t words) {
  if (AIHC_ERA_WORDS != 0) {
    ((AihcSlot *)object)[words - 1] =
        __atomic_load_n(&aihc_heap_era, __ATOMIC_RELAXED);
  }
}

/* Move the era word of an object that shrinks in place from its old end to
   its new end. Both counts include the era word. The old era word becomes
   zero, which a heap walk skips. */
static inline void aihc_era_move(void *object, uint64_t old_words,
                                 uint64_t new_words) {
  if (AIHC_ERA_WORDS != 0 && old_words != new_words) {
    AihcSlot *slots = (AihcSlot *)object;
    AihcSlot era = slots[old_words - 1];
    slots[old_words - 1] = 0;
    slots[new_words - 1] = era;
  }
}

/* The words of a byte array of a size. An empty array keeps one payload
   byte. */
static inline uint64_t aihc_byte_array_object_words(uint64_t size) {
  return (sizeof(AihcByteArray) + (size == 0 ? 1 : size) + 7) /
         sizeof(AihcSlot);
}

/* Whether a byte array is pinned. */
static inline int aihc_byte_array_pinned(const AihcByteArray *array) {
  return aihc_value_info_table((const AihcValue *)array) ==
         &aihc_pinned_byte_array_info;
}

/* Two metadata slots precede each pinned object on both target word sizes.
   The second slot packs the charge of the block with its owner, its
   generation, and its marks: the low 48 bits are the bytes, bits 48 to 55
   the index of the capability that allocated the block, bits 56 to 59 the
   generation, and bit 63 the mark of the running collection. A young block
   belongs to the local heap of its owner. */
typedef struct AihcPinnedBlock {
  union {
    struct AihcPinnedBlock *next;
    AihcSlot next_slot;
  };
  uint64_t bytes;
  AihcSlot object[];
} AihcPinnedBlock;

#define AIHC_PINNED_BYTES_MASK ((UINT64_C(1) << 48) - 1)
#define AIHC_PINNED_OWNER_SHIFT 48
#define AIHC_PINNED_OWNER_MASK (UINT64_C(255) << AIHC_PINNED_OWNER_SHIFT)
#define AIHC_PINNED_GENERATION_SHIFT 56
#define AIHC_PINNED_GENERATION_MASK                                            \
  (UINT64_C(15) << AIHC_PINNED_GENERATION_SHIFT)
#define AIHC_PINNED_MARK (UINT64_C(1) << 63)
/* A block of generation two that other capabilities can reach. Only the
   local old space mode reads it. See aihc_local_old. */
#define AIHC_PINNED_SHARED (UINT64_C(1) << 60)
/* The mark of the gen2 cycle: a block of generation two is live at the end
   of the cycle when it is set. */
#define AIHC_PINNED_CYCLE_MARK (UINT64_C(1) << 62)
/* A block that does not start its allocation. The payload of a pinned byte
   array follows its block header and its array header at a fixed offset.
   For an alignment above that of the allocator, the allocation puts the
   block at an offset, and the word before the block holds the alignment.
   See aihc_pinned_offset. */
#define AIHC_PINNED_ALIGNED (UINT64_C(1) << 61)

/* The payload alignment that every pinned block has without an offset: the
   allocators give at least this alignment, and the block header and the
   array header are a multiple of it. */
#define AIHC_PINNED_NATURAL_ALIGNMENT 16

/* The offset of a block in its allocation for a payload alignment. The
   payload is 32 bytes after the block, and the offset leaves one word
   before the block for the alignment. */
static inline uint64_t aihc_pinned_offset(uint64_t alignment) {
  if (alignment <= AIHC_PINNED_NATURAL_ALIGNMENT) {
    return 0;
  }
  uint64_t header = 2 * sizeof(AihcSlot) + 2 * sizeof(AihcSlot);
  uint64_t before = header + sizeof(AihcSlot);
  return ((before + alignment - 1) & ~(alignment - 1)) - header;
}

/* The alignment in the word before a block at an offset. */
static inline uint64_t
aihc_pinned_recorded_alignment(const AihcPinnedBlock *block) {
  uint64_t alignment;
  memcpy(&alignment, (const uint8_t *)block - sizeof(alignment),
         sizeof(alignment));
  return alignment;
}

static inline void aihc_pinned_record_alignment(AihcPinnedBlock *block,
                                                uint64_t alignment) {
  memcpy((uint8_t *)block - sizeof(alignment), &alignment, sizeof(alignment));
}

static inline uint64_t aihc_pinned_bytes(const AihcPinnedBlock *block) {
  return block->bytes & AIHC_PINNED_BYTES_MASK;
}

static inline uint64_t aihc_pinned_owner(const AihcPinnedBlock *block) {
  return (block->bytes & AIHC_PINNED_OWNER_MASK) >> AIHC_PINNED_OWNER_SHIFT;
}

static inline void aihc_pinned_set_owner(AihcPinnedBlock *block,
                                         uint64_t owner) {
  block->bytes = (block->bytes & ~AIHC_PINNED_OWNER_MASK) |
                 (owner << AIHC_PINNED_OWNER_SHIFT);
}

static inline unsigned aihc_pinned_generation(const AihcPinnedBlock *block) {
  return (unsigned)((block->bytes & AIHC_PINNED_GENERATION_MASK) >>
                    AIHC_PINNED_GENERATION_SHIFT);
}

static inline void aihc_pinned_set_generation(AihcPinnedBlock *block,
                                              unsigned generation) {
  block->bytes = (block->bytes & ~AIHC_PINNED_GENERATION_MASK) |
                 ((uint64_t)generation << AIHC_PINNED_GENERATION_SHIFT);
}

/* The pinned lists of a machine: the young list of each capability at the
   indexes below the capability count, and the gen2 list of the machine at
   the capability count. */
static inline AihcPinnedBlock *aihc_pinned_list(const AihcMachine *machine,
                                                uint64_t index) {
  /* A capability adopts a block at the head of its young list without the
     heap lock, so the head is an acquire load. */
  return index < machine->capability_count
             ? __atomic_load_n(&machine->capabilities[index]->young_pinned,
                               __ATOMIC_ACQUIRE)
             : machine->pinned_blocks;
}

/* The block of a pinned object or a large object. */
static inline AihcPinnedBlock *aihc_pinned_block_of(const AihcValue *object) {
  return (AihcPinnedBlock *)((uint8_t *)(uintptr_t)object -
                             offsetof(AihcPinnedBlock, object));
}

_Static_assert(sizeof(AihcByteArray) == 16, "byte-array descriptor size");
_Static_assert(offsetof(AihcPinnedBlock, object) == 16,
               "pinned allocation metadata size");

AihcValue *aihc_gc_allocate_pinned(AihcCapability *capability, uint64_t words);
AihcValue *aihc_gc_allocate_pinned_aligned(AihcCapability *capability,
                                           uint64_t words, uint64_t alignment);
/* Compact regions use fixed blocks. The copy operations do not collect. */
AihcValue *aihc_compact_new(AihcCapability *capability, uint64_t bytes);
uint64_t aihc_compact_resize(AihcCapability *capability, AihcValue *compact,
                             uint64_t bytes);
void *aihc_compact_get_first_block(AihcValue *compact, uint64_t *used);
void *aihc_compact_get_next_block(AihcValue *compact, const void *previous,
                                  uint64_t *used);
void *aihc_compact_allocate_block(uint64_t bytes, const void *previous);
AihcValue *aihc_compact_fixup_pointers(AihcCapability *capability,
                                       const void *first, const void *old_root,
                                       AihcSlot *new_root);
uint64_t aihc_compact_size(AihcValue *compact);
int64_t aihc_compact_contains(AihcValue *compact, AihcValue *value);
int64_t aihc_compact_contains_any(AihcValue *value);
int64_t aihc_compact_can_copy(AihcValue *value);
/* The view of one heap object for GHC.Exts.Heap. The object is not evaluated,
   and the functions do not allocate. The shape has the GHC closure type
   number in its low eight bits. The other bits are the number of fields, of
   array elements, or of the bytes of a byte array. */
int64_t aihc_closure_shape(const AihcValue *value);
/* Whether a field of a constructor, a function, or a thunk is a pointer. */
int64_t aihc_closure_field_is_pointer(const AihcValue *value, uint64_t field);
/* The pointer in a field or in an array element. Another thread can change
   the object after the caller read its shape. If the field is then not a
   pointer, the result is the object itself. */
AihcValue *aihc_closure_pointer(AihcValue *value, uint64_t field);
/* The word in a field that is not a pointer, or a word of a byte array. The
   bytes after the end of a byte array are zero. */
uint64_t aihc_closure_word(const AihcValue *value, uint64_t field);
int64_t aihc_compact_next_pointer(AihcValue *value, uint64_t start);
AihcValue *aihc_compact_get_pointer(AihcValue *value, uint64_t field);
uint64_t aihc_compact_set_pointer(AihcValue *copy, uint64_t field,
                                  AihcValue *child);
AihcValue *aihc_compact_clone(AihcCapability *capability, AihcValue *compact,
                              AihcValue *tagged);

/* The byte array of a fixed block whose payload holds an address, or NULL.
   The address can be the end of the payload. The result gives the payload
   address and the size as the test read them. The time does not depend on
   the number of pinned blocks. */
AihcByteArray *aihc_pinned_array_containing(const void *address,
                                            uintptr_t *start_out,
                                            uint64_t *size_out);

/* Heap regions. Every managed allocation lives in a run of regions of
   AIHC_REGION_BYTES that the runtime takes from the host one mapping at a
   time. A two-level table gives the kind of the region that holds an
   address. An address outside every mapping has the kind
   AIHC_REGION_OUTSIDE: it names a static object, a C allocation, or the
   memory of another allocator. */
typedef enum {
  AIHC_REGION_OUTSIDE = 0,
  AIHC_REGION_FREE,
  AIHC_REGION_NURSERY,
  AIHC_REGION_GEN1,
  AIHC_REGION_GEN2,
  /* The blocks of gen1 that the running collection copies away. */
  AIHC_REGION_FROM1,
  AIHC_REGION_LARGE,
  AIHC_REGION_PINNED,
  AIHC_REGION_STACK,
  AIHC_REGION_COMPACT,
  AIHC_REGION_COMPACT_IMPORT,
} AihcRegionKind;

/* The groups of region kinds that the memory accounts count. The blocks
   that a collection copies away (AIHC_REGION_FROM1) are gen1, and an
   imported compact region is a compact region. */
typedef enum {
  AIHC_ACCOUNT_FREE = 0,
  AIHC_ACCOUNT_NURSERY,
  AIHC_ACCOUNT_GEN1,
  AIHC_ACCOUNT_GEN2,
  AIHC_ACCOUNT_LARGE,
  AIHC_ACCOUNT_PINNED,
  AIHC_ACCOUNT_STACK,
  AIHC_ACCOUNT_COMPACT,
  AIHC_ACCOUNT_COUNT,
} AihcRegionAccount;

/* The memory accounts of the region table, in bytes. The table counts the
   regions of each group when a run changes its kind, so a read walks
   nothing. mapped is the memory that the host gave and the table did not
   give back: the sum of all groups. A maximum is the largest value since
   the start of the process. Each maximum is separate, so the maxima need
   not occur at the same time. */
typedef struct {
  uint64_t mapped_bytes;
  uint64_t mapped_max_bytes;
  uint64_t bytes[AIHC_ACCOUNT_COUNT];
  uint64_t max_bytes[AIHC_ACCOUNT_COUNT];
} AihcRegionAccounts;

void aihc_regions_accounts(AihcRegionAccounts *accounts);
/* The bytes of the regions of one group now. */
uint64_t aihc_regions_account_bytes(AihcRegionAccount account);

/* The memory accounts of the statistics and of the memory log: the region
   table, the small pinned blocks that are C allocations, and the gen2
   segments at their maximum after a collection with the bytes of the
   occupied slots at that time. See aihc_gc.c. */
typedef struct {
  AihcRegionAccounts regions;
  uint64_t pinned_c_bytes;
  uint64_t pinned_c_max_bytes;
  uint64_t gen2_peak_segment_bytes;
  uint64_t gen2_peak_slot_bytes;
} AihcMemoryAccounts;

void aihc_memory_accounts(AihcMemoryAccounts *accounts);

/* The memory log of the RTS option -om<file>: one line for each gen2
   cycle that ends. See aihc_heap_profile.c. */
extern int aihc_memory_log_enabled;
void aihc_memory_log_request(const char *path);
void aihc_memory_log_cycle(const AihcMachine *machine);
void aihc_memory_log_finish(const AihcMachine *machine);

/* The number of regions that hold the given bytes. */
size_t aihc_regions_for_bytes(size_t bytes);
/* Acquire a run of consecutive regions with the given kind. The run starts
   at a region boundary. The function does not return when the host has no
   room for the run. */
void *aihc_regions_acquire(size_t count, AihcRegionKind kind);
/* Acquire a run whose start is a multiple of alignment regions.
   The alignment must be a power of two. Unused regions remain available. */
void *aihc_regions_acquire_aligned(size_t count, size_t alignment,
                                   AihcRegionKind kind);
/* Give a run back. The address is the start of a run that acquire gave. */
void aihc_regions_release(void *base);
/* Give the memory of each free region back to the host. A mapping whose
   regions are all free is unmapped. The other free runs keep their
   addresses, and the host takes their pages. */
void aihc_regions_trim(void);
/* Change the kind of every region of an acquired run. */
void aihc_regions_set_kind(void *base, AihcRegionKind kind);
/* Change the kind of an acquired run without the region lock. Only the
   owner of the run may call it, and the run keeps its place in the table. */
void aihc_regions_relabel(void *base, AihcRegionKind kind);
/* The kind and run base from one region table lookup. */
typedef struct {
  AihcRegionKind kind;
  void *base;
} AihcRegionLocation;

/* The region table is a two-level map from an address to the state of its
   region. The top level is indexed by the address bits above the leaf, and a
   leaf covers 4 GiB: one entry for each 64 KiB region. The lookups are
   inline, because the collector does one for each old referent that it
   reaches. aihc_heap_regions.c changes the table. */
#define AIHC_REGION_LEAF_BITS 16
#define AIHC_REGION_LEAF_COUNT ((size_t)1 << AIHC_REGION_LEAF_BITS)
#define AIHC_REGION_LEAF_MASK (AIHC_REGION_LEAF_COUNT - 1)

struct AihcRegionMapping;

typedef struct {
  /* The mapping that holds the region, or null outside every mapping. */
  struct AihcRegionMapping *mapping;
  /* The length of the run that starts here, or zero elsewhere. */
  uint32_t run;
  /* The position of the region in its run. */
  uint32_t offset;
  uint8_t kind;
} AihcRegionEntry;

typedef struct {
  AihcRegionEntry entries[AIHC_REGION_LEAF_COUNT];
} AihcRegionLeaf;

/* The top level holds its own count. A worker can read the table while
   another worker grows it, so a larger table replaces the top level with
   one release store, and the old table stays allocated. Leaves are never
   freed. The changes take the region lock. */
typedef struct {
  size_t count;
  AihcRegionLeaf *leaves[];
} AihcRegionTop;

extern AihcRegionTop *aihc_region_top;

/* The two shifts of sixteen keep the top index defined on a 32-bit host,
   where one shift of thirty-two would be undefined. */
static inline size_t aihc_region_top_index(const void *address) {
  return (size_t)(((uintptr_t)address >> AIHC_REGION_SHIFT) >>
                  AIHC_REGION_LEAF_BITS);
}

static inline size_t aihc_region_leaf_index(const void *address) {
  return (size_t)(((uintptr_t)address >> AIHC_REGION_SHIFT) &
                  AIHC_REGION_LEAF_MASK);
}

/* The entry of the region that holds an address, or null when the table
   has no leaf for it. */
static inline const AihcRegionEntry *aihc_region_lookup(const void *address) {
  size_t top = aihc_region_top_index(address);
  AihcRegionTop *table = __atomic_load_n(&aihc_region_top, __ATOMIC_ACQUIRE);
  if (table == NULL || top >= table->count) {
    return NULL;
  }
  AihcRegionLeaf *leaf = __atomic_load_n(&table->leaves[top], __ATOMIC_ACQUIRE);
  return leaf == NULL ? NULL : &leaf->entries[aihc_region_leaf_index(address)];
}

/* The start of the run of an entry with a mapping. */
static inline void *aihc_region_entry_base(const AihcRegionEntry *entry,
                                           const void *address) {
  uintptr_t region = (uintptr_t)address & ~(uintptr_t)(AIHC_REGION_BYTES - 1);
  return (void *)(region - ((size_t)entry->offset << AIHC_REGION_SHIFT));
}

static inline AihcRegionLocation aihc_region_location(const void *address) {
  const AihcRegionEntry *entry = aihc_region_lookup(address);
  if (entry == NULL || entry->mapping == NULL) {
    return (AihcRegionLocation){AIHC_REGION_OUTSIDE, NULL};
  }
  return (AihcRegionLocation){(AihcRegionKind)entry->kind,
                              aihc_region_entry_base(entry, address)};
}

/* The kind of the region that holds an address. */
static inline AihcRegionKind aihc_region_kind(const void *address) {
  const AihcRegionEntry *entry = aihc_region_lookup(address);
  return entry == NULL ? AIHC_REGION_OUTSIDE : (AihcRegionKind)entry->kind;
}

/* Keep the era of a thunk that became an indirection in place. The thunk
   had the given words without its era word, and its slop is zero. The era
   word of a heap thunk moves to the era word of the indirection, which has
   two words without it. A static thunk has no era word. */
static inline void aihc_era_indirection(void *object, uint64_t thunk_words) {
  if (AIHC_ERA_WORDS != 0 && aihc_region_kind(object) != AIHC_REGION_OUTSIDE) {
    AihcSlot *slots = (AihcSlot *)object;
    AihcSlot era = slots[thunk_words];
    slots[thunk_words] = 0;
    slots[2] = era;
  }
}

/* The start of the acquired run that holds an address, or null outside every
   mapping. */
static inline void *aihc_region_run_base(const void *address) {
  const AihcRegionEntry *entry = aihc_region_lookup(address);
  if (entry == NULL || entry->mapping == NULL) {
    return NULL;
  }
  return aihc_region_entry_base(entry, address);
}

/* Visit every object of the heap: the nursery, the blocks of gen1, the
   occupied slots of gen2, and the large objects. The visitor must not
   allocate. The test drivers use this walk. */
typedef void (*AihcObjectVisitor)(AihcValue *object, void *context);
void aihc_gc_walk_objects(AihcCapability *capability, AihcObjectVisitor visitor,
                          void *context);

/* The host side of the region table. Map count regions at a region
   boundary, or give null when the host has no room. The content of the
   mapping is unspecified. */
/* Test whether the executable image contains the complete range. */
int aihc_host_image_contains(const void *anchor, uintptr_t address,
                             size_t size);
/* Write the start and the end of each readable segment of the executable
   image, at most capacity of them, and give their number. The POSIX hosts
   define it. */
size_t aihc_host_image_ranges(uintptr_t *starts, uintptr_t *ends,
                              size_t capacity);

/* Give the region table its lock on a machine with workers. */
void aihc_regions_set_lock(void *lock);
uint8_t *aihc_host_map_regions(size_t count);
/* Give a mapping back to the host. The result is zero when the memory is
   unmapped, or nonzero when the host keeps it, as linear memory does. */
int aihc_host_unmap_regions(void *base, size_t count);
/* Give the memory of a run of free regions back to the host, and keep the
   address range. A later use of the run reads zeros or the old bytes. */
void aihc_host_discard_regions(void *base, size_t count);
/* The resident memory of the process now, and its maximum since the start
   of the process, in bytes. A host that cannot tell gives zero. */
uint64_t aihc_host_resident_bytes(void);
uint64_t aihc_host_resident_max_bytes(void);
/* The resident bytes that the host cannot drop: the resident bytes without
   the pages of files. Zero when the host does not give the figure. */
uint64_t aihc_host_private_bytes(void);
/* The most memory that the host lets the process use, or zero when the
   host sets no such limit or does not give it. */
uint64_t aihc_host_memory_limit_bytes(void);

/* Add an object to the remembered set. */
void aihc_remember(AihcCapability *capability, AihcValue *object);
/* The write barrier of an update. A blackhole is updated once, so its
   remembered-set entry cannot repeat and needs no compaction. */
void aihc_write_barrier_update(AihcCapability *capability, AihcValue *object);
/* The same barrier for a thunk of the local heap of the capability. */
void aihc_write_barrier_update_local(AihcCapability *capability,
                                     AihcValue *object);
/* Replace the nursery of a capability with an empty one of the given bytes.
   The collector fuzz driver uses it to force frequent collections. */
void aihc_nursery_replace(AihcCapability *capability, size_t bytes);
/* Change the number of capabilities. All nurseries must be empty. A removed
   capability must be idle. Its gen1 blocks go to the first capability. */
void aihc_machine_set_capabilities(AihcCapability *capability, uint64_t count);
/* Empty the heap of a capability: release every block, every pinned block,
   and the remembered set, and give the capability an empty nursery of the
   given bytes. The caller holds no pointer into the old heap afterwards. */
void aihc_heap_reset(AihcCapability *capability, size_t nursery_bytes);
/* Run one minor collection that performMinorGC asks for. The -B policy
   selects the generations that it collects. */
void aihc_gc_collect_minor(AihcCapability *capability, uint64_t root_count,
                           AihcSlot *roots, const AihcSrt *srt);
/* Run one collection of the generations up to the given one. */
void aihc_gc_collect_generation(AihcCapability *capability, unsigned generation,
                                uint64_t root_count, AihcSlot *roots,
                                const AihcSrt *srt);

/* Thread stacks. Each thread owns a doubly linked list of chunks, and the
   continuation frames of the thread live in them. A chunk has
   AIHC_STACK_CHUNK_BYTES bytes and the same alignment, so the chunk of any
   address in it is the address with the low bits cleared. The frames of a
   chunk start after its header.

   Frames are pushed and popped in stack order. A push writes the frame at
   the stack pointer. When the frame does not fit in the rest of the chunk,
   the push continues at the start of the next chunk. Compiled code keeps
   the stack pointer and the stack limit, the end of the chunk of the stack
   pointer, in registers. capability->stack_next holds a copy of the stack
   pointer only while a runtime function can read it: compiled code stores
   the stack pointer before it calls such a function. A runtime function
   that changes the stack pointer of a thread, such as the scheduler, writes
   capability->stack_next, and compiled code loads it again. A new chunk
   comes from the C allocator and not from the managed heap, so a push never
   collects. But a growth charges the new chunk to the nursery, and a
   reservation after it collects when the charges use the nursery. See
   aihc_stack_grow. A chunk after the first one of a stack starts with a
   forward frame whose parent is the continuation in the chunk below, and
   the frame that grew the stack takes the forward frame as its parent.
   Thus a frame with an entry is always in the chunk of the frame that
   returns to it, and a return across a chunk boundary goes through a
   continue helper, which follows the forward frame.

   Frames never move. The collector finds a live frame through a pointer to
   it, as it finds a static object, and scans it in place. A stack stays
   while the collector retains its thread.

   Both sizes must agree with aihc_constants.lir and with stackChunkBytes
   and stackChunkHeaderBytes in Aihc.Lir.Lower. */
#define AIHC_STACK_CHUNK_BYTES ((size_t)4096)
#define AIHC_STACK_CHUNK_HEADER_BYTES ((size_t)64)
/* The forward frame at the start of each chunk after the first one of a
   stack: a header and the parent in the chunk below. */
#define AIHC_STACK_CHUNK_FORWARD_BYTES ((size_t)16)

typedef struct AihcStack AihcStack;
typedef struct AihcStackChunk AihcStackChunk;

struct AihcStackChunk {
  AihcStack *stack;
  AihcStackChunk *below;
  AihcStackChunk *above;
  /* The highest frame the marking of cycle scanned_cycle has scanned in
     this chunk. Every frame of the chunk at or below it is scanned. */
  uint8_t *scanned_from;
  /* The age of the frames in the chunk, packed with the bookkeeping of the
     running collection: bits 0 to 7 hold the generation, bits 8 to 15 the
     youngest generation a referent of a scanned frame ended in, and the
     rest the number of the collection those bits belong to. See
     docs/gc-design.md. */
  uint64_t state;
  uint64_t scanned_cycle;
  /* The number of chunks below this one in its stack. */
  uint32_t depth;
  /* The low 32 bits of one plus the collection count at the last charge.
     The collector clears old stamps before the counter repeats. */
  uint32_t charged_gc;
  AihcCapability *capability;
};

_Static_assert(offsetof(AihcStackChunk, capability) == 4 * sizeof(void *) + 24,
               "stack capability ABI");

_Static_assert(sizeof(AihcStackChunk) <= AIHC_STACK_CHUNK_HEADER_BYTES,
               "stack chunk header exceeds its reserved bytes");

struct AihcStack {
  /* The thread that owns the stack. The collector updates this pointer
     and releases the stack when the thread is not retained. */
  AihcThread *thread;
  AihcStackChunk *base;
  /* The links of the machine list of stacks. With the link to the stack
     before it, a release of one stack does not walk the list. */
  AihcStack *next;
  AihcStack *previous;
  /* The top frame of the stack when its thread suspended last. The frames
     at or below it are live while the thread is not running. */
  AihcValue *top;
  /* The frames the marking of the active gen2 cycle deferred. Each one is
     the highest frame of a chunk below a chunk that the cycle scanned. A
     slice takes them. The list is empty when the cycle scanned every frame
     below the ones it scanned. */
  AihcValue **pending;
  size_t pending_count;
  size_t pending_capacity;
  /* The lock of the scanned parts of the chunks and of the list above,
     for a scan outside a stop. Only an atomic exchange changes it. */
  uint32_t mark_lock;
};

/* Make the stack of a new thread. */
AihcStack *aihc_stack_new(AihcCapability *capability, AihcThread *thread);
/* The address of the first frame of a stack. */
uint8_t *aihc_stack_base(const AihcStack *stack);
/* The stack that holds a frame. */
AihcStack *aihc_stack_of(const void *frame);
/* Record the top frame of a stack whose thread suspends with the given
   continuation. The incremental marking reads frames of a suspended thread
   only at or below this frame. */
void aihc_stack_note_top(AihcValue *continuation);
/* The pause of the running thread before another thread runs: claim the
   thunk of each update frame of its stack that no pause processed. See
   "Blackholing" in docs/multi-threaded-rts-design.md. A collection is a
   pause too, and the collector claims the thunks of the frames it scans. */
void aihc_thread_pause(AihcCapability *capability, AihcValue *continuation);
/* Claim a thunk for a thread when the thunk is in the state Thunk: field
   zero names the owner, and the header gets bit zero. The caller takes the
   write barrier first when the thunk can be old and a mutator runs. */
void aihc_thunk_claim(AihcValue *thunk, AihcThread *owner);
/* The C runtime reads the fields of a live frame it will pop: an exception
   walk or a continuation capture. The marking of the active gen2 cycle
   scans the frame and the frames below it in its chunk first. */
void aihc_gc_frame_read(AihcCapability *capability, AihcValue *frame);
/* Collect the nursery and gen1 and start an incremental gen2 cycle. The
   test drivers use this entry. */
void aihc_gc_start_cycle(AihcCapability *capability, uint64_t root_count,
                         AihcSlot *roots, const AihcSrt *srt);
/* Promote an escaping value: copy it and the local objects it reaches into
   gen2, and return the global value. A value that reaches a mutable object
   runs a collection that moves every young survivor into gen2, with the
   value as one more root, so the caller passes its roots. See "Local heaps"
   in docs/multi-threaded-rts-design.md. */
AihcValue *aihc_promote(AihcCapability *capability, AihcValue *value,
                        uint64_t root_count, AihcSlot *roots,
                        const AihcSrt *srt);
/* The value that a store of value into object stores. When the machine has
   several capabilities, the object is global, and the value is young, the
   store is an escape and the result is the global copy of the value. The
   result is AIHC_ESCAPE_COLLECT when the promotion needs a collection. */
AihcSlot aihc_escape(AihcCapability *capability, const AihcValue *object,
                     AihcSlot value);
/* The escape of the update of a global thunk with its value, which is
   evaluated: see aihc_escape_update in aihc_gc.c. */
AihcSlot aihc_escape_update(AihcCapability *capability, const AihcValue *object,
                            AihcSlot value);
/* Whether a value is young: in a nursery, in gen1, or a young pinned block.
   Until local collection is enforced, every young object counts as
   local. */
int aihc_value_is_young(const AihcMachine *machine, const void *value);
/* Allocate a runtime record that a runtime operation links into the given
   object. With several capabilities and a global object, the record goes
   into gen2, so no global object names a local record. The words come from
   the reservation of the caller in both cases. */
AihcValue *aihc_record_allocate(AihcCapability *capability,
                                const AihcValue *container, uint64_t words);
/* The value that a scheduler operation stores into an object, promoted when
   the store is an escape. A scheduler operation has its live values in its
   continuation, so the promotion can collect. The continuation is also the
   top frame of the pause walk. */
AihcSlot aihc_escape_in_operation(AihcCapability *capability,
                                  const AihcValue *object, AihcSlot value,
                                  AihcValue *continuation);
/* Whether makeStableName# of a value must collect first: the machine has
   several capabilities, and the value is young. */
int64_t aihc_stable_name_escapes(AihcCapability *capability,
                                 const AihcValue *value);
/* Whether dead weak objects of the capability wait for a finalizer thread
   that did not start. The scheduler then starts the thread. */
int aihc_weak_batch_waiting(const AihcCapability *capability);
/* The copy of a run into a global array with several capabilities: zero when
   the copy is not an escape, one when this function copied, and two when a
   promotion needs a collection and nothing was stored. */
int64_t aihc_array_copy_escaping(AihcCapability *capability, AihcValue *source,
                                 uint64_t source_offset, AihcValue *target,
                                 uint64_t target_offset, uint64_t count);
/* The collection of an escape: it moves every young survivor into gen2. */
void aihc_escape_collect(AihcCapability *capability, uint64_t root_count,
                         AihcSlot *roots, const AihcSrt *srt);
/* The same collection for another reason, which the statistics count. */
/* Before a push of threads to other capabilities: a local collection that
   moves the young graphs of the threads into gen2, and keeps the other
   survivors local. */
void aihc_promote_threads(AihcCapability *capability, AihcThread **threads,
                          uint64_t count);
/* Promote the young graph of a suspended thread by a copy. The result is
   zero when the graph needs a collection. */
int aihc_promote_thread_copy(AihcCapability *capability, AihcThread *thread);
void aihc_promote_all(AihcCapability *capability, AihcGcReason reason,
                      uint64_t root_count, AihcSlot *roots, const AihcSrt *srt);
/* Give the chunks of a stack back. No frame of the stack can be live. */
void aihc_stack_release(AihcCapability *capability, AihcStack *stack);
/* Give each chunk of the stack of a thread to another capability, which
   runs the thread from now on. */
void aihc_stack_move(AihcThread *thread, AihcCapability *capability);
/* Push one frame of the given words on the stack of the running thread.
   The caller writes the header and every field. parent names the parent
   the caller will store in field zero, or is NULL for a frame without one.
   When the push starts a new chunk, *parent becomes the forward frame of
   that chunk, whose parent is the given one. */
AihcValue *aihc_stack_push(AihcCapability *capability, uint64_t words,
                           AihcValue **parent);
/* The slow path of a push: the frame does not fit in the chunk of the
   given stack pointer. Write a forward frame with the given parent at the
   start of the next chunk, AIHC_STACK_CHUNK_HEADER_BYTES after the start of
   the chunk, and give back the frame after it, AIHC_STACK_CHUNK_FORWARD_BYTES
   later. Compiled code computes the forward frame from this rule. The
   function sets capability->stack_limit to the end of the new chunk. It
   does not change capability->stack_next, because compiled code keeps the
   stack pointer itself. */
AihcValue *aihc_stack_grow(AihcCapability *capability, uint8_t *stack_next,
                           uint64_t words, AihcValue *parent);
/* The highest live frame among roots, or null when no root names a live
   frame of the running stack. */
AihcValue *aihc_top_live_frame(AihcCapability *capability, uint64_t count,
                               const AihcSlot *roots);
/* The highest live frame among roots when it is in the chunk of the stack
   pointer, or null. A safe call that saves the context of its thread needs
   this frame: the thread can then continue from it at the same stack
   pointer. */
AihcValue *aihc_safe_call_top_frame(AihcCapability *capability, uint64_t count,
                                    const AihcSlot *roots);
/* Store zero to the heap limit again when the capability has an interrupt
   to take. Each writer of the heap limit calls it after the write. */
void aihc_heap_limit_rearm(AihcCapability *capability);
/* Set the heap limit to the end of the taken nursery blocks. See
   aihc_heap_collect_replay. */
void aihc_heap_limit_open(AihcCapability *capability);
/* Set the stack limit of the capability from its stack pointer. */
void aihc_stack_set_limit(AihcCapability *capability);
/* Set the stack pointer to the first byte after a frame. The frame must be
   the topmost live frame of its stack. */
void aihc_stack_resume_after(AihcCapability *capability,
                             const AihcValue *frame);

/* A host scope publishes all live C references before a host call can collect.
   Pinned ABI buffers remain roots until the scope ends. */
typedef struct AihcHostBuffer AihcHostBuffer;
typedef struct AihcRootFrame {
  struct AihcRootFrame *next;
  AihcSlot *roots;
  uint64_t count;
  AihcHostBuffer *buffers;
} AihcRootFrame;
void aihc_roots_enter(AihcCapability *capability, AihcRootFrame *frame,
                      uint64_t count, AihcSlot *roots);
void aihc_roots_leave(AihcCapability *capability, AihcRootFrame *frame);
void aihc_visit_host_roots(AihcCapability *capability, AihcRootVisitor visitor,
                           void *context);
void *aihc_host_byte_array(AihcCapability *capability, AihcRootFrame *frame,
                           uint64_t bytes);
extern const AihcInfo aihc_io_handle_info;
AihcIoHandle *aihc_io_handle_new(AihcCapability *capability);
/* Five slots hold each handle. Open requests reserve these slots in advance. */
_Static_assert(sizeof(AihcIoHandle) <= 5 * sizeof(AihcSlot),
               "IO handle exceeds the GRIN reservation");
void *aihc_rts_root(uint64_t index);
void aihc_rts_set_root(uint64_t index, void *value);
void *aihc_wasi_allocate(uint64_t bytes);
void *aihc_wasi_reallocate(void *ptr, size_t old_size, size_t align,
                           size_t new_size);
void aihc_memory_copy(void *destination, const void *source, uint64_t length);
void aihc_memory_move(void *destination, const void *source, uint64_t length);
int64_t aihc_memory_compare(const void *left, const void *right,
                            uint64_t length);
void aihc_memory_set(void *destination, uint64_t byte, uint64_t length);
/* These accessors reach the stable-name fields of the shared machine. */
AihcStableName **aihc_stable_names(AihcCapability *capability);
uint64_t aihc_stable_name_take_hash(AihcCapability *capability);
/* The RTS options of the process, parsed by aihc_runtime_options.lir from
   the arguments the host passed. */
uint64_t aihc_rts_heap_max_bytes(void);
uint64_t aihc_rts_heap_limit_enabled(void);
/* The -Ms option. Without the option, the host gives the soft limit. */
uint64_t aihc_rts_soft_limit_bytes(void);
uint64_t aihc_rts_soft_limit_set(void);
/* The -A, -B, and -F options, or zero for the default. */
uint64_t aihc_rts_nursery_bytes(void);
uint64_t aihc_rts_nursery_block_bytes(void);
uint64_t aihc_rts_gen1_collections(void);
uint64_t aihc_rts_gen1_collections_set(void);
uint64_t aihc_rts_gen2_factor(void);
/* The -R option, or zero for the default. */
uint64_t aihc_rts_barrier_budget_bytes(void);
uint64_t aihc_rts_capabilities(void);
uint64_t aihc_rts_mark_factor(void);
/* The soft memory limit of the process: the -Ms option, or a part of the
   memory limit of the host, or zero for none. */
uint64_t aihc_gc_soft_limit(void);
/* Apply the parsed collector options to a capability whose nursery is empty. */
void aihc_gc_apply_options(AihcCapability *capability);
/* Not zero in the local old space mode, a prototype. Each capability then
   moves its nursery survivors into gen2 slots as private objects, and uses
   no gen1. A shared bit marks each gen2 object that other capabilities can
   reach. The environment variable AIHC_LOCAL_OLD turns the mode on. */
extern int aihc_local_old;
/* Cap the nursery at the -M limit once the limit applies, so a reservation
   above the limit reaches the runtime, which refuses it. */
void aihc_gc_apply_limit(AihcCapability *capability);
/* The zero-terminated path of the statistics file, or null when the
   environment names none. */
const char *aihc_rts_stats_path(void);
/* One when the -T option asks for the statistics that GHC.Stats gives.
   GHC.Stats.getRTSStatsEnabled calls it. */
uint64_t aihc_rts_statistics_enabled(void);
/* Stops the cost-centre profiler and writes its report. A program built
   with --profile sets it, and the statistics report calls it once. */
extern void (*aihc_cost_profile_finish)(void);
/* The rows of each ticky table, or UINT64_MAX before the first
   registration. A change of the capability count cannot go above it. */
uint64_t aihc_ticky_rows(void);
/* Writes the ticky counters of the registered tables, once, to the
   AIHC_TICKY file. It does nothing when no table registered. */
void aihc_ticky_report(void);
/* Writes the coverage counters to the .tix file. The first coverage
   registration sets it, and the statistics report calls it once. See
   aihc_hpc.c. */
extern void (*aihc_hpc_finish)(void);

/* The descriptor of one late cost centre. The lowering emits one for each
   function of a unit built with --profile, and the info table of each
   function object names it after the byte fields. See
   "Cost-centre profile" in docs/native-runtime-objects.md. */
#define AIHC_COST_CENTRE_MAGIC UINT64_C(0x6169686363637631)
typedef struct AihcCostCentre {
  uint64_t magic;
  const char *name;
  const char *module;
  const char *package;
} AihcCostCentre;
/* The table of info table sources of one unit built with --info-table-map.
   The lowering writes it, and the registry section holds its address. Each
   text of an entry is an offset in the strings of the table, and offset
   zero is the empty text. An empty label is the same as the name. A zero
   start line means that the compiler does not know the span. See "Info
   table provenance design" in the developer manual. */
#define AIHC_INFO_SOURCES_MAGIC UINT64_C(0x6169686369737631)
typedef struct AihcInfoSourceEntry {
  const AihcInfo *info;
  uint32_t name;
  uint32_t label;
  uint32_t module;
  uint32_t package;
  uint32_t file;
  uint32_t start_line;
  uint32_t end_line;
  uint16_t start_column;
  uint16_t end_column;
} AihcInfoSourceEntry;
typedef struct AihcInfoSources {
  uint64_t magic;
  uint64_t count;
  const char *strings;
  AihcInfoSourceEntry entries[];
} AihcInfoSources;
/* One entry of the info table map, with the strings of its table. */
typedef struct AihcInfoSource {
  const AihcInfoSourceEntry *entry;
  const char *strings;
} AihcInfoSource;
/* The fields of aihc_info_source_text. */
enum {
  AIHC_INFO_SOURCE_NAME = 0,
  AIHC_INFO_SOURCE_LABEL = 1,
  AIHC_INFO_SOURCE_MODULE = 2,
  AIHC_INFO_SOURCE_PACKAGE = 3,
  AIHC_INFO_SOURCE_FILE = 4,
};
/* The source of an info table, or NULL. */
const AihcInfoSource *aihc_info_source(const AihcInfo *info);
/* The number of entries of the info table map, and the entry at an index,
   in the order of the info table address. */
size_t aihc_info_source_count(void);
const AihcInfoSource *aihc_info_source_at(size_t index);
/* The source of the info table of an object, after its indirections. The
   primitive aihcInfoSource# of GHC.InfoProv.whereFrom calls it. */
const AihcInfoSource *aihc_info_source_of(const AihcValue *value);
/* One text of an entry. The result is never NULL. */
const char *aihc_info_source_text(const AihcInfoSource *source, int64_t field);
/* The GHC closure type number of the info table of an entry. */
int64_t aihc_info_source_closure_type(const AihcInfoSource *source);
/* Write the span of an entry to the buffer, as LINE:COLUMN-COLUMN or
   LINE:COLUMN-LINE:COLUMN, with a final zero. An unknown span is empty.
   The result is the length without the zero. */
int64_t aihc_info_source_span(const AihcInfoSource *source, char *buffer,
                              int64_t size);
/* Start the cost-centre profiler. The entry of a program built with
   --profile calls it before the capability starts. */
void aihc_cost_profile_start(AihcCapability *capability);
/* Give the cost-centre profiler the capability that the calling OS thread
   runs. */
void aihc_cost_profile_thread(AihcCapability *capability);
/* Takes an allocation sample of the capability when it allocated the
   sample interval since its last sample. The cost-centre profiler sets it,
   and a refill of the nursery calls it. Null on a host without the
   profiler. */
extern void (*aihc_cost_profile_allocation)(AihcCapability *capability);
/* Flatten one null-terminated list of NAME=VALUE strings for the parser. */
void aihc_environment_initialize(char *const envp[]);
uint64_t aihc_object_words(const AihcInfo *info);
/* The words of a heap object, with its era word in a profile build. */
uint64_t aihc_value_words(const AihcValue *value);
/* The words of a frame on the stack of a thread. A frame on a stack has no
   era word. */
uint64_t aihc_frame_words(const AihcValue *frame);
AihcSlot *aihc_array_elements(AihcValue *array);
uint64_t aihc_array_length(const AihcValue *array);
const AihcInfo *aihc_next_application_info(const AihcInfo *info,
                                           uint64_t stages,
                                           uint64_t supplied_count);
const AihcInfo *aihc_applied_constructor_info(const AihcInfo *info,
                                              uint64_t applied);
int64_t aihc_io_error(int error);
void aihc_resume_io_request(AihcCapability *capability, AihcIoRequest *request,
                            int64_t result);
const AihcResume *aihc_complete_io(AihcCapability *capability, int64_t result);
void aihc_visit_roots(AihcCapability *capability, uint64_t root_count,
                      AihcSlot *roots, AihcRootVisitor visitor, void *context);
/* The two parts of aihc_visit_roots: the roots of one capability, and the
   roots of the machine with the roots of the requester. */
/* The roots of a local collection that runs while the other capabilities
   run. See aihc_runtime.c. */
void aihc_visit_local_roots(AihcCapability *capability, uint64_t root_count,
                            AihcSlot *roots, AihcRootVisitor visitor,
                            void *context);
void aihc_visit_capability_roots(AihcCapability *capability,
                                 AihcRootVisitor visitor, void *context);
/* The roots of one thread record: its transaction, its blackhole queues,
   and its resumption. */
void aihc_visit_one_thread_roots(AihcMachine *machine, AihcThread *thread,
                                 AihcRootVisitor visitor, void *context);
void aihc_visit_machine_roots(AihcMachine *machine, uint64_t root_count,
                              AihcSlot *roots, AihcRootVisitor visitor,
                              void *context);
/* The header every runtime object outside the managed heap carries. */

void aihc_gc_init(AihcCapability *capability);
void aihc_gc_collect(AihcCapability *capability, uint64_t words,
                     uint64_t root_count, AihcSlot *roots, const AihcSrt *srt);
/* Refill the current block, or collect when the nursery budget is full. */
void aihc_gc_refill(AihcCapability *capability, uint64_t words,
                    uint64_t root_count, AihcSlot *roots, const AihcSrt *srt);
void aihc_gc_ensure(AihcCapability *capability, uint64_t words,
                    uint64_t root_count, AihcSlot *roots, const AihcSrt *srt);
/* Consume reserved memory without collection. The memory is not initialized
   unless DEBUG is defined. Initialize all fields before a call can collect. */
AihcValue *aihc_gc_allocate(AihcCapability *capability, uint64_t words);
/* Consume a prior reservation with an object in gen2. The object never moves
   and reads as zero. Its bytes charge the nursery budget, as a pinned block
   does. A thread record is the only such object. */
AihcValue *aihc_gc_allocate_global(AihcCapability *capability, uint64_t words);
/* An immovable copy of a young byte array that becomes a root of the
   machine. See aihc_runtime.c. */
void *aihc_rts_publish_array(void *array);
/* Write the header, the length, and the elements of a boxed array into
   memory that the caller allocated. aihc_array.lir defines it. */
AihcValue *aihc_array_initialize(void *array, int64_t count, AihcSlot initial);
/* Raise heap_peak_bytes to what the current space holds now. */
void aihc_gc_record_peak(AihcCapability *capability);
/* Fold the bytes the mutator has taken since the last account into
   heap_allocated_bytes and move the base up. Idempotent: a second call in a
   row adds nothing. */
void aihc_heap_account(AihcCapability *capability);

_Noreturn void aihc_host_fail(const char *message);
const AihcIoBackend *aihc_host_io_backend(void);
/* A monotonic clock in nanoseconds, or zero on a host without one. */
uint64_t aihc_host_monotonic_ns(void);
/* The number of processors that the host has online. The value is one or
   more. */
int64_t aihc_host_processor_count(void);
/* Workers. See "Workers" in docs/multi-threaded-rts-design.md. A host
   without threads has one capability and never starts workers. */
/* Start one worker on its own OS thread for each capability except the
   first, which the calling thread runs. */
void aihc_host_workers_start(AihcCapability *capability);
/* A lock that one worker at a time holds. */
void *aihc_host_lock_new(void);
void aihc_host_lock_acquire(void *lock);
void aihc_host_lock_release(void *lock);
/* A lock that its holder can take again. */
void *aihc_host_recursive_lock_new(void);
/* A condition variable: a wait releases the lock until a broadcast. */
void *aihc_host_condition_new(void);
void aihc_host_condition_wait(void *condition, void *lock);
void aihc_host_condition_broadcast(void *condition);
/* The idle wait around the blocking call of the host poll. The poll
   allocates its buffer first, because an allocation can collect, and a
   collection runs only on a capability that counts as running. The last
   capability that enters the wait tests for a deadlock. */
void aihc_idle_enter(AihcCapability *capability);
void aihc_idle_exit(AihcCapability *capability);
/* End the idle wait of a capability. */
void aihc_host_wake(AihcCapability *capability);
/* The entry of a worker: it runs the threads of its capability and does
   not return. */
_Noreturn void aihc_worker_run(AihcCapability *capability);
/* The entry of a worker that runs a capability while a safe call of
   another OS thread holds the thread of that call. It does not return. */
_Noreturn void aihc_handover_worker_run(AihcCapability *capability);
/* Start an OS thread that calls aihc_handover_worker_run. The result is
   zero when the host has no threads. */
int aihc_host_handover_worker_start(AihcCapability *capability);
/* Bound threads. See "Bound threads" in docs/multi-threaded-rts-design.md.
   The task of a bound thread is the record of its OS thread. */
typedef struct AihcBoundTask AihcBoundTask;
/* Start the OS thread of a bound thread. The OS thread calls
   aihc_bound_worker_wait and then aihc_bound_worker_run. The result is
   zero when the host has no threads. */
int aihc_host_bound_worker_start(AihcBoundTask *task);
/* Wait until the schedule gives a capability to the OS thread of a bound
   thread. The result is null when the thread ended before it ran. Then the
   OS thread must end. */
AihcCapability *aihc_bound_worker_wait(AihcBoundTask *task);
/* Run the threads of the capability that aihc_bound_worker_wait gave. It
   does not return. */
_Noreturn void aihc_bound_worker_run(AihcCapability *capability);
/* End the calling OS thread. Only an OS thread that holds no capability
   calls this. */
_Noreturn void aihc_host_thread_exit(void);
/* One when the host can run bound threads, and zero otherwise. Base
   calls it for rtsSupportsBoundThreads. */
int64_t aihc_rts_supports_bound_threads(void);
/* Make the wake-up descriptors of the capabilities, when they do not exist
   yet. The result is zero when the host has no threads. */
int aihc_host_wake_prepare(AihcMachine *machine);
/* The locks of a machine with workers. Without workers they do nothing.
   The heap lock guards the shared allocators and the gen2 marking, and its
   holder can take it again. The object lock guards the MVars, the
   transactions, the timers, and the claimed thunks with their queues. An
   object lock holder can take the heap lock and an inbox lock, but no
   holder of either lock collects. */
void aihc_heap_lock(AihcMachine *machine);
/* Make the locks of the region table and of the gen2 segment lists before
   the workers start. */
void aihc_gc_workers_init(void);
void aihc_heap_unlock(AihcMachine *machine);
void aihc_object_lock(AihcMachine *machine);
void aihc_object_unlock(AihcMachine *machine);
/* The object lock for the Lir units, which hold a capability. */
void aihc_capability_object_lock(AihcCapability *capability);
void aihc_capability_object_unlock(AihcCapability *capability);
/* A safepoint of a running capability: when another capability leads a
   stop, this one parks until the stop ends. The roots are the live values
   of the caller, which a collection of the leader can move. */
void aihc_safepoint(AihcCapability *capability, uint64_t root_count,
                    AihcSlot *roots);
/* The reason for a stop of the machine. */
typedef enum AihcStopCause {
  /* The gen2 steps after a local collection without a stop. */
  AIHC_STOP_CAUSE_GEN2_STEP,
  /* A collection of every generation. */
  AIHC_STOP_CAUSE_FULL,
  /* Each other collection that stops the machine. */
  AIHC_STOP_CAUSE_COLLECTION,
  /* A growth of the nursery arena. */
  AIHC_STOP_CAUSE_NURSERY,
  /* The sweep of all of gen2 after a full collection that the program
     asked for. */
  AIHC_STOP_CAUSE_SWEEP,
  AIHC_STOP_CAUSE_COUNT
} AihcStopCause;

/* A part of the work of the leader of a stop. */
typedef enum AihcStopPhase {
  /* The time from the request until every other capability parked. */
  AIHC_STOP_PHASE_WAIT,
  /* A collection, without its gen2 steps. */
  AIHC_STOP_PHASE_COPY,
  /* The start of a gen2 cycle. */
  AIHC_STOP_PHASE_CYCLE_START,
  /* The mark slices, without the end of the cycle. */
  AIHC_STOP_PHASE_MARK,
  /* The end of a gen2 cycle. */
  AIHC_STOP_PHASE_CYCLE_FINISH,
  /* The sweep of gen2 segments. */
  AIHC_STOP_PHASE_SWEEP,
  AIHC_STOP_PHASE_COUNT
} AihcStopPhase;

/* Lead a stop: every other capability is parked or idle when the call
   returns, until the matching end. A stop that the caller already leads
   only counts one more level. See "Stop-the-world synchronisation" in
   docs/multi-threaded-rts-design.md. */
/* The snapshot of a gen2 cycle. See "The snapshot of the local heaps" in
   aihc_gc.c. A capability calls the first function before it runs program
   code after a stop or after a time in which it did not run. The leader of
   a stop calls the second function when the stop starts. */
void aihc_gc_snapshot_resume(AihcCapability *capability, uint64_t root_count,
                             AihcSlot *roots);
void aihc_gc_stop_started(AihcCapability *capability, AihcStopCause cause);
/* The marker thread. See "The marker thread" in aihc_gc.c. The runtime
   calls the first function after it starts the workers. The leader of a
   stop calls the second function after the stop ends. The host starts one
   thread that calls the third function, which does not return. */
void aihc_gc_marker_start(AihcMachine *machine);
void aihc_gc_stop_ended(AihcCapability *capability);
void aihc_gc_marker_main(AihcMachine *machine);
void aihc_host_marker_start(AihcMachine *machine);
void aihc_stop_begin(AihcCapability *capability, AihcStopCause cause,
                     uint64_t root_count, AihcSlot *roots);
void aihc_stop_end(AihcCapability *capability);
/* Add a time to a phase of the stop that the capability leads. A
   capability that leads no stop adds nothing. */
void aihc_stop_phase_add(const AihcCapability *capability, AihcStopPhase phase,
                         uint64_t duration_ns);

/* A histogram of durations or sizes. Entry zero counts the value zero.
   Entry k counts each value from two to the power of k minus one up to,
   and not including, two to the power of k. The last entry also counts
   each larger value. */
#define AIHC_HISTOGRAM_BUCKETS 44
typedef struct AihcHistogram {
  uint64_t counts[AIHC_HISTOGRAM_BUCKETS];
  uint64_t sum;
  uint64_t maximum;
} AihcHistogram;

static inline void aihc_histogram_add(AihcHistogram *histogram,
                                      uint64_t value) {
  unsigned bucket = value == 0 ? 0 : 64U - (unsigned)__builtin_clzll(value);
  if (bucket >= AIHC_HISTOGRAM_BUCKETS) {
    bucket = AIHC_HISTOGRAM_BUCKETS - 1;
  }
  ++histogram->counts[bucket];
  histogram->sum += value;
  if (value > histogram->maximum) {
    histogram->maximum = value;
  }
}

/* The reason for a collection of every generation. */
typedef enum AihcFullCause {
  /* A request of the program, a heap profile, or a collection of the
     runtime. */
  AIHC_FULL_CAUSE_OTHER,
  /* The last cycle kept too much. See aihc_gen2_inflated. */
  AIHC_FULL_CAUSE_INFLATED,
  /* Gen2 doubled while a cycle marked. */
  AIHC_FULL_CAUSE_DEGRADED,
  /* The -M limit. */
  AIHC_FULL_CAUSE_LIMIT,
  AIHC_FULL_CAUSE_COUNT
} AihcFullCause;

/* The collector profile of one capability. Only the capability changes
   its profile, and it holds no lock for that. The statistics file gives
   the sum over the capabilities. See "Collector profile" in
   docs/native-runtime-objects.md. */
typedef struct AihcGcProfile {
  /* The time of each collection, by the oldest generation that it copied.
     gc_time_ns is the sum of these times. */
  AihcHistogram collection_ns[3];
  /* The time that the mutator of the capability lost for one collection:
     the waits for the stop and the locks, the collection, and the gen2
     steps that follow it. */
  AihcHistogram mutator_pause_ns;
  /* The bytes that each collection copied. */
  AihcHistogram survivor_bytes;
  /* The bytes that each promotion by a copy moved into gen2. */
  AihcHistogram promotion_bytes;
  /* The bytes that each collection moved into gen2 for its escape values,
     and for the threads of a push, before it visited its other roots. */
  AihcHistogram escape_collection_bytes;
  AihcHistogram push_collection_bytes;
  /* The bytes that each promotion of a pushed thread by a copy moved into
     gen2, and the pushed threads that needed a collection after such a
     promotion stopped. */
  AihcHistogram push_copy_bytes;
  uint64_t push_copy_blocked_count;
  /* The mark without a stop: the number of times a capability marked, the
     time, the bytes that the mark scanned, and the objects that it left
     for a stop. */
  uint64_t shared_mark_count;
  uint64_t shared_mark_ns;
  uint64_t shared_mark_bytes;
  uint64_t shared_mark_deferred_count;
  /* The snapshot of a gen2 cycle: the number of times a capability took
     the snapshot of its own local heap, the time, and the longest time.
     Then the number of times the leader of a stop took the snapshot of a
     different capability, and the time. */
  uint64_t snapshot_own_count;
  uint64_t snapshot_own_ns;
  uint64_t snapshot_own_max_ns;
  uint64_t snapshot_leader_count;
  uint64_t snapshot_leader_ns;
  /* The marker thread: the number of its mark pieces, their time, and the
     bytes that it scanned. */
  uint64_t marker_thread_count;
  uint64_t marker_thread_ns;
  uint64_t marker_thread_bytes;
  /* The local old space mode: the bytes of the old objects that each
     publish shared in place, the publishes of each object that a
     capability reaches, and the pushes without a collection. */
  AihcHistogram publish_bytes;
  uint64_t publish_all_count;
  uint64_t publish_push_count;
  /* The local collections of the private old space: the collections of the
     owner, the marks that the leader of a stop did for another capability,
     the time, the private bytes that stayed, and the bytes that became
     free. */
  uint64_t local_collection_count;
  uint64_t local_behalf_count;
  uint64_t local_time_ns;
  uint64_t local_max_ns;
  uint64_t local_behalf_ns;
  uint64_t local_live_bytes;
  uint64_t local_freed_bytes;
  /* The copied bytes whose original was in a nursery, or in gen1. */
  uint64_t nursery_survivor_bytes;
  uint64_t gen1_survivor_bytes;
  /* The bytes of gen1 before each collection that copied it. */
  uint64_t gen1_collected_bytes;
  /* The bytes of the promotions by a copy whose original was in the
     nursery of the capability, or in another part of its local heap. */
  uint64_t promotion_nursery_bytes;
  uint64_t promotion_gen1_bytes;
  /* The promotions by a copy that needed a collection. */
  uint64_t promotion_blocked_count;
  /* The cold paths of the write barrier: the update of a thunk and each
     other pointer store, for an object in gen1 and for an older object. */
  uint64_t update_gen1_count;
  uint64_t update_old_count;
  uint64_t store_gen1_count;
  uint64_t store_old_count;
  /* The cause that aihc_choose_generation found for a collection of every
     generation, and the count of these collections for each cause. */
  AihcFullCause full_cause;
  uint64_t full_cause_counts[AIHC_FULL_CAUSE_COUNT];
  /* The gen2 cycles that ended without a collection of every generation,
     and three sums over them: the bytes of gen2 at the snapshot, the bytes
     that went into gen2 while the cycle marked, and the bytes that the
     cycle kept. */
  uint64_t cycle_count;
  uint64_t cycle_start_bytes;
  uint64_t cycle_promoted_bytes;
  uint64_t cycle_kept_bytes;
  /* The collections of every generation that came after such a cycle, and
     two sums over them: the bytes that the cycle before kept, and the
     bytes that the collection found live. */
  uint64_t exact_count;
  uint64_t exact_before_bytes;
  uint64_t exact_live_bytes;
} AihcGcProfile;

/* The sum of the collector profiles of all capabilities. */
void aihc_gc_profile_sum(const AihcMachine *machine, AihcGcProfile *sum);

/* The stops of the machine: the time from the request of a stop to its
   end, the time from the request until every other capability parked, and
   the time that each other capability parked. The stop lock guards
   them. */
extern AihcHistogram aihc_stop_ns;
extern AihcHistogram aihc_stop_wait_ns;
/* The stops by their cause: the time of each stop, and the sum of the
   time of each phase. The time of a stop that no phase has is the time of
   the locks and of the other work of the leader. */
extern AihcHistogram aihc_stop_cause_ns[AIHC_STOP_CAUSE_COUNT];
extern uint64_t aihc_stop_phase_ns[AIHC_STOP_CAUSE_COUNT]
                                  [AIHC_STOP_PHASE_COUNT];
extern AihcHistogram aihc_park_ns;
void aihc_host_sleep_ns(uint64_t duration);
/* Start a host thread that calls aihc_machine_tick at each interval. A host
   without threads starts nothing. */
void aihc_host_ticker_start(AihcMachine *machine);
/* Ask each running capability for a context switch. */
void aihc_machine_tick(AihcMachine *machine);
/* The GHC-compatible eventlog. See aihc_eventlog.c.
   The flags are not zero while the eventlog records the scheduler, the
   collector, or the user events. Each hook tests its flag first. */
extern int aihc_eventlog_scheduler_enabled;
extern int aihc_eventlog_gc_enabled;
extern int aihc_eventlog_user_enabled;
/* The option parser calls these two for -l<classes> and -ol<file>. */
void aihc_eventlog_request(const char *classes);
void aihc_eventlog_set_path(const char *path);
/* Open the file and write the header and the process events. */
void aihc_eventlog_start(AihcMachine *machine);
/* Write all buffers and close the file. */
void aihc_eventlog_finish(void);
/* Write all buffers. */
void aihc_eventlog_flush(void);
void aihc_eventlog_create_thread(AihcCapability *capability,
                                 const AihcThread *thread);
void aihc_eventlog_run_thread(AihcCapability *capability,
                              const AihcThread *thread);
void aihc_eventlog_stop_thread(AihcCapability *capability,
                               const AihcThread *thread);
/* A thread gives its capability to another OS thread for a safe foreign
   call. GHC gives this stop the status of a foreign call. */
void aihc_eventlog_foreign_call(AihcCapability *capability,
                                const AihcThread *thread);
void aihc_eventlog_migrate_thread(AihcCapability *capability,
                                  const AihcThread *thread, uint64_t target);
/* A collection on a capability. A global collection stops all
   capabilities. */
void aihc_eventlog_gc_start(AihcCapability *capability, int global);
void aihc_eventlog_gc_end(AihcCapability *capability, unsigned generation,
                          uint64_t copied_bytes);
/* Debug.Trace calls these with UTF-8 text. */
void aihc_eventlog_user_message(const char *text, int64_t length);
void aihc_eventlog_user_marker(const char *text, int64_t length);
/* GHC.Exts.traceBinaryEvent# calls this with any bytes. */
void aihc_eventlog_user_binary(const void *bytes, int64_t length);
/* Not zero while the eventlog records the user events. */
int64_t aihc_eventlog_user_active(void);
/* The trace flags of GHC's RtsFlags, for package C code. The Rts.h header
   of aihc declares the same layout. Only the eventlog classes are in it.
   aihc_eventlog_start sets the fields. */
typedef struct AihcTraceFlags {
  bool scheduler;
  bool gc;
  bool user;
} AihcTraceFlags;
typedef struct AihcRtsFlags {
  AihcTraceFlags TraceFlags;
} AihcRtsFlags;
extern AihcRtsFlags RtsFlags;

/* The heap profile. See aihc_heap_profile.c and "Heap profile" in
   docs/native-runtime-objects.md. The mode is not zero when the RTS options
   ask for a profile. */
enum {
  AIHC_HEAP_PROFILE_NONE = 0,
  AIHC_HEAP_PROFILE_BY_TYPE = 1,
  AIHC_HEAP_PROFILE_BY_INFO = 2,
  AIHC_HEAP_PROFILE_BY_ERA = 3,
};
extern int aihc_heap_profile_mode;
/* The option parser calls these for -h<mode>, -i<seconds>, and
   -po<stem>. The profile starts at -h. */
void aihc_heap_profile_request(const char *mode);
void aihc_heap_profile_set_interval(const char *seconds);
void aihc_heap_profile_set_stem(const char *stem);
/* Not zero when the interval since the last census ended. The collector
   then makes the next collection a full collection. */
int aihc_heap_profile_due(void);
/* A census: the collector calls begin, then count for each live object,
   then end. See aihc_heap_census in aihc_gc.c. */
void aihc_heap_profile_begin(void);
void aihc_heap_profile_count(const AihcValue *object, uint64_t bytes);
void aihc_heap_profile_end(void);
/* Write the last sample and close the file. */
void aihc_heap_profile_finish(void);

/* Replace the file at path with the given bytes. The result is zero, or an
   errno value when the host cannot write the file. */
int aihc_host_write_file(const char *path, const void *bytes, size_t length);

#endif
