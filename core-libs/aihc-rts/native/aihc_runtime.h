#ifndef AIHC_RUNTIME_H
#define AIHC_RUNTIME_H

#include <stdint.h>

/* The heap is a range of regions. Every managed allocation lives in a
   region, and a table with one byte per region gives the kind of the memory
   at an address. A region is one WebAssembly page, so the wasm32 host grows
   its memory by whole regions. See docs/native-runtime-objects.md. */
#define AIHC_REGION_SHIFT 16
#define AIHC_REGION_BYTES ((size_t)1 << AIHC_REGION_SHIFT)
/* An object of this many bytes or more gets regions of its own and never
   moves. The bound counts the object with its pinned block header. */
#define AIHC_LARGE_OBJECT_BYTES (AIHC_REGION_BYTES / 2)

/* The defaults of the generational collector. The nursery is one run of
   regions that the mutator fills with a bump pointer. Gen1 holds the
   survivors of the last collections: the gen1 count is the number of
   collections after which the next collection copies all of gen1 into gen2.
   Gen2 holds the rest, and a full collection runs when gen2 has grown by the
   factor since the last one, or at least to the minimum. RTS options -A, -B,
   and -F replace the first three. */
#ifndef AIHC_NURSERY_BYTES
#define AIHC_NURSERY_BYTES (UINT64_C(4) << 20)
#endif
#define AIHC_NURSERY_BLOCK_BYTES (UINT64_C(32) << 10)
#define AIHC_GEN1_COLLECTIONS UINT64_C(1)
/* The upper limit of the gen1 of a capability in a program with several
   capabilities. The default is no limit, because a limit moves objects that
   die soon into gen2. A limit below the live local data also makes the state
   of the thread global. Then almost all later data becomes global. The
   collector fuzz driver sets a small limit. See aihc_choose_generation. */
#define AIHC_GEN1_MAXIMUM_BYTES UINT64_MAX
#ifndef AIHC_GEN2_MINIMUM_BYTES
#define AIHC_GEN2_MINIMUM_BYTES (UINT64_C(8) << 20)
#endif
#define AIHC_GEN2_FACTOR UINT64_C(2)
/* The pacing of the incremental gen2 marking: each mark slice does the
   factor times the bytes promoted into gen2 since the last slice, at least
   the floor and at most the cap. The cap is the default nursery size: a
   slice marks at most as many bytes as a minor collection can copy. */
#define AIHC_MARK_FACTOR UINT64_C(2)
#ifndef AIHC_MARK_SLICE_FLOOR
#define AIHC_MARK_SLICE_FLOOR (UINT64_C(256) << 10)
#endif
#ifndef AIHC_MARK_SLICE_CAP
#define AIHC_MARK_SLICE_CAP (UINT64_C(4) << 20)
#endif

enum {
  AIHC_OBJECT_NODE,
  AIHC_OBJECT_CLOSURE,
  AIHC_OBJECT_THUNK,
  AIHC_OBJECT_PARTIAL_CONSTRUCTOR,
  AIHC_OBJECT_INDIRECTION,
  AIHC_OBJECT_BLACKHOLE,
  AIHC_OBJECT_ARRAY,
  AIHC_OBJECT_THREAD,
  /* Reserved legacy object kind. */
  AIHC_OBJECT_RUNTIME,
  AIHC_OBJECT_TRANSACTION,
  AIHC_OBJECT_TRANSACTION_WRITE,
  AIHC_OBJECT_TRANSACTION_TIMER,
  AIHC_OBJECT_MVAR,
  AIHC_OBJECT_MVAR_WAITER,
  AIHC_OBJECT_BLACKHOLE_WAITER,
  AIHC_OBJECT_BLACKHOLE_QUEUE,
  AIHC_OBJECT_STABLE_NAME,
  AIHC_OBJECT_BYTE_ARRAY,
  AIHC_OBJECT_IO_REQUEST,
  AIHC_OBJECT_IO_HANDLE,
  AIHC_OBJECT_WEAK,
};
typedef uint8_t AihcObjectKind;

/* The values of the needs_eval byte of an info table. Compiled code goes to
   its ready branch when the byte is zero. It follows an indirection itself,
   and it gives a thunk or a blackhole to aihc_lir_eval. A blackhole keeps the
   table of its thunk, and its header has the tag bits of a claimed thunk. */
enum {
  AIHC_NEEDS_EVAL_NONE = 0,
  AIHC_NEEDS_EVAL_ENTER = 1,
  AIHC_NEEDS_EVAL_FOLLOW = 2,
  /* A thread record or a blackhole queue: field zero of a claimed thunk. */
  AIHC_NEEDS_EVAL_OWNER = 3,
};

typedef struct AihcValue AihcValue;
typedef struct AihcMachine AihcMachine;
typedef struct AihcCapability AihcCapability;
typedef struct AihcTransaction AihcTransaction;
typedef struct AihcTransactionTimer AihcTransactionTimer;
typedef struct AihcInfo AihcInfo;
typedef struct AihcSrt AihcSrt;
typedef struct AihcThread AihcThread;
typedef struct AihcBlackholeQueue AihcBlackholeQueue;
typedef struct AihcIoHandle AihcIoHandle;
typedef struct AihcIoRequest AihcIoRequest;
typedef struct AihcIoBackend AihcIoBackend;
typedef struct AihcMVar AihcMVar;
typedef struct AihcStableName AihcStableName;
typedef struct AihcWeak AihcWeak;
typedef uint64_t AihcSlot;
/* The portable entry of an info table. Reserved: Lir stores null until the
   runtime moves to Lir. The exit code of a capability has this type. */
typedef void (*AihcEntry)(void);
/* The backend entry is a Lir function with the signature
   (context, object, continuation, supplied values...). Common runtime code
   preserves it but never calls it. */
typedef void (*AihcBackendEntry)(void);

/* The most arguments of a function that can run again from its entry. The
   lowering has the same limit in replayArgumentLimit. */
#define AIHC_REPLAY_ARGUMENT_LIMIT 128

enum {
  AIHC_RESUME_NONE,
  AIHC_RESUME_APPLY,
  AIHC_RESUME_CONTINUE,
  AIHC_RESUME_RAISE,
  /* Evaluate the value in the function field, then continue. The waiters
     of a thunk that an asynchronous exception interrupted resume this way,
     and so does the top of a frozen evaluation. */
  AIHC_RESUME_EVAL,
  /* Do a cancelled wait again, then continue. The function field is the
     object of the wait, the value field is the value of a put or the
     exception of a throwTo, and the count field is an AihcWaitKind. An
     asynchronous exception cancels a wait, and the frozen evaluation of the
     wait resumes this way. Then a later evaluation waits again, as the
     block frames of GHC do. */
  AIHC_RESUME_WAIT,
};
typedef enum {
  AIHC_WAIT_MVAR_TAKE,
  AIHC_WAIT_MVAR_READ,
  AIHC_WAIT_MVAR_PUT,
  AIHC_WAIT_THROW_TO,
  AIHC_WAIT_IO,
} AihcWaitKind;
typedef uint64_t AihcResumeKind;

typedef struct {
  AihcResumeKind kind;
  AihcValue *function;
  AihcValue *continuation;
  AihcSlot value;
  uint64_t count;
} AihcResume;

enum {
  AIHC_FRAME_NONE = 0,
  AIHC_FRAME_NORMAL = 1,
  AIHC_FRAME_CATCH = 2,
  AIHC_FRAME_UPDATE = 3,
  AIHC_FRAME_RESTORE_MASK = 4,
  AIHC_FRAME_STOP = 5,
  /* The delimiter that prompt# pushes: [parent, tag]. Exception unwinding
     passes through it; control0# captures the frames above it. */
  AIHC_FRAME_PROMPT = 6,
  AIHC_FRAME_FORWARD = 7,
};
typedef uint8_t AihcFrameKind;

/* A static reference table names the static objects one function reaches
   without going through a heap object. Tables are chained: a table names the
   tables of the functions its code calls directly, so the collector walks the
   graph instead of the compiler flattening it.

   Backends emit one record per table: the walk link, the two 32-bit counts,
   then object_count static object addresses followed by child_count table
   addresses. The two counts use one word on a 64-bit target. The link is
   mutable, so tables belong in a writable section even though info tables
   themselves are read-only. */
struct AihcSrt {
  /* Null until a collection walks this table, then the next walked table.
     Recursive functions make the table graph cyclic, so the collector links
     every table it walks and clears the whole list when the collection
     ends. */
  AihcSrt *walked;
  uint32_t object_count;
  uint32_t child_count;
  uintptr_t entries[];
};

/* Four word-wide fields followed by the byte fields, so Lir addresses word
   field k at offset k words and byte field j at offset 4 words + j on every
   target. A table that names a next stage has one more word after the byte
   fields. See AihcInfoWithNext and the "Info tables" section of
   docs/lir.md. The alignment is eight bytes on every target, because bit two
   of a header tells an address from a tag word. */
struct AihcInfo {
  _Alignas(8) uintptr_t identity;
  /* One byte per slot of the saturated object. A partial constructor indexes
     the same array as the finished one: the slots it has filled are a prefix
     of the slots the saturated constructor holds. */
  const uint8_t *field_is_pointer;
  /* Backend-owned dynamic entry. Lir gives this word its own callable
     type. */
  AihcBackendEntry backend_entry;
  /* The static objects this object's code reaches, or null when it reaches
     none. The collector marks them whenever it traces the object. */
  const AihcSrt *srt;
  /* The slots an object of this info table holds. Both tables of a
     constructor give the full width of the saturated object. Every partial
     stage shares one info table, so a partial constructor keeps the count of
     the slots filled so far in field zero. See aihc_value_count. The lowering
     rejects an object with more than 65535 slots. */
  uint16_t field_count;
  /* The lowering rejects a function that takes more than 255 arguments. */
  uint8_t remaining_arity;
  /* Continuation closures have their parent in field zero. This kind is
     backend-independent so the runtime can unwind them uniformly. */
  AihcFrameKind frame_kind;
  /* Nonzero for an object that is not a value: AIHC_NEEDS_EVAL_FOLLOW for
     an indirection, AIHC_NEEDS_EVAL_ENTER for a thunk or a blackhole, and
     AIHC_NEEDS_EVAL_OWNER for a thread record or a blackhole queue.
     AIHC_NEEDS_EVAL_NONE for every other kind. The inline evaluation check
     of compiled code reads only this byte. A thunk under evaluation keeps
     its thunk table, and an update changes the header to the indirection
     table. Thus the table always gives the correct value. Compiled code
     reads this byte through the header word without a mask. Only a thunk
     header carries the two low bits, and then the load reads object_kind
     or a byte of constructor_index, which are not zero in such a table. */
  uint8_t needs_eval;
  AihcObjectKind object_kind;
  /* The index of a constructor in its data declaration.
     AIHC_INFO_NOT_VALUE_INDEX for a table whose needs_eval is not zero, and
     zero for every other kind. A case with many alternatives selects its
     alternative from this field. The field uses padding, so the table is 40
     bytes on a 64-bit target and 24 bytes on wasm32. */
  uint16_t constructor_index;
};

/* The info table of an object that has a next stage. A partial constructor
   names the table of the saturated constructor. A closure that takes two or
   more argument groups names the table of the closure after one more group.
   No other table has the next word, so read it only through
   aihc_info_next, and only for these two kinds. */
typedef struct AihcInfoWithNext {
  AihcInfo info;
  const AihcInfo *next;
} AihcInfoWithNext;

static inline const AihcInfo *aihc_info_next(const AihcInfo *info) {
  /* The table is the first member of AihcInfoWithNext. */
  return ((const AihcInfoWithNext *)info)->next;
}

struct AihcValue {
  /* Ordinarily an unmodified info-table pointer. During semispace collection,
     a forwarded from-space object temporarily holds its to-space address. */
  AihcSlot header;
  /* A partial constructor and a boxed array both spend field zero on a count
     and hold their payload from field one. Reach that payload through
     aihc_partial_fields and aihc_array_elements rather than by hand. */
  AihcSlot fields[];
};

/* A block of an old generation: a run of regions that copied objects fill
   with a bump pointer. The blocks of a generation form a list in
   allocation order. */
typedef struct AihcHeapBlock {
  uint8_t *start;
  uint8_t *next;
  uint8_t *limit;
  struct AihcHeapBlock *link;
} AihcHeapBlock;

/* An old generation. Gen1 is a list of blocks: bytes is their capacity, and
   the scan fields are the Cheney cursor of a collection that copies into
   the generation. Gen2 is a set of segments that the collector keeps, and
   only bytes is used: the bytes of its occupied slots. */
typedef struct {
  AihcHeapBlock *first;
  AihcHeapBlock *last;
  uint64_t bytes;
  AihcHeapBlock *scan_block;
  uint8_t *scan;
} AihcGeneration;

typedef struct AihcForeignFrame {
  struct AihcForeignFrame *previous;
  AihcSlot *roots;
  uint64_t count;
  const AihcSrt *srt;
  /* AIHC_FOREIGN_UNSAFE for an unsafe call, AIHC_FOREIGN_SAFE for a safe
     call that holds the capability, and AIHC_FOREIGN_RELEASED for a safe
     call that released it. Compiled code reserves five words for the frame,
     so this word keeps both facts. AIHC_FOREIGN_HANDOVER is a safe call
     that saved the context of its thread and gave the capability to a
     worker or left it free. */
  uint64_t allow_callbacks;
} AihcForeignFrame;

enum {
  AIHC_FOREIGN_UNSAFE = 0,
  AIHC_FOREIGN_SAFE = 1,
  AIHC_FOREIGN_RELEASED = 2,
  AIHC_FOREIGN_HANDOVER = 3
};

typedef struct AihcCallbackFrame AihcCallbackFrame;
typedef struct AihcCallbackSlot AihcCallbackSlot;

_Static_assert(sizeof(AihcForeignFrame) <= 40,
               "foreign frame exceeds its LIR stack space");

/* The number of places of the remembered_recent filter of a capability. */
#define AIHC_REMEMBERED_RECENT_COUNT 16

/* What happens to a spark, with the words of GHC. */
typedef enum {
  /* spark# put the thunk into the pool. */
  AIHC_SPARK_CREATED,
  /* The argument of spark# was a value, or a thread evaluated it. */
  AIHC_SPARK_DUD,
  /* The pool was full. */
  AIHC_SPARK_OVERFLOWED,
  /* A spark thread evaluated the thunk. */
  AIHC_SPARK_CONVERTED,
  /* A collection found no other reference to the thunk. */
  AIHC_SPARK_COLLECTED,
  /* Another thread evaluated the thunk first. */
  AIHC_SPARK_FIZZLED,
  /* The thunk went from a private pool to the shared pool. */
  AIHC_SPARK_SHARED,
  AIHC_SPARK_EVENT_COUNT
} AihcSparkEvent;

/* The state of the oldest spark of a private pool. See aihc_spark_take_old. */
typedef enum {
  AIHC_SPARK_KEPT_NO,
  /* The running handoff or the last handoff kept it back. */
  AIHC_SPARK_KEPT_NOW,
  /* A handoff before the running handoff kept it back. */
  AIHC_SPARK_KEPT_BEFORE
} AihcSparkKept;

/* The execution state of one capability. */
struct AihcCapability {
  AihcMachine *machine;
  AihcEntry exit_code;
  /* Compiled code keeps the heap pointer and the heap limit in registers.
     heap_next is a copy that compiled code stores before a call that can
     allocate, collect, or read it, and loads again after the call. Only
     runtime functions change heap_limit, so compiled code loads it again
     after such a call and never stores it. */
  uint8_t *heap_next;
  uint8_t *heap_limit;
  /* The first free byte of the stack of the running thread. Continuation
     frames live in stack chunks, not in the managed heap. Compiled code
     keeps the stack pointer in a register: it pushes a frame there, and the
     continue helpers set it to the address of the frame they enter. That
     pops the frame and every frame above it. This field is a copy that
     compiled code stores before a call that can read it. A runtime function
     that selects the stack of a thread writes this field, and compiled code
     loads it again. See aihc_stack_push. */
  uint8_t *stack_next;
  /* The nursery starts at heap_start. The heap limit bounds the current
     block, less the fixed allocation and stack charges. */
  uint8_t *heap_start;
  /* Compiled code reads this field at a fixed offset: six pointer words on
   * every target. */
  AihcThread *current_thread;
  /* Compiled barriers read this size at six pointer words plus eight bytes. */
  uint64_t nursery_bytes;
  /* The top frame of the running thread, which compiled code stores before
     a store that can be an escape, at six pointer words plus sixteen bytes.
     The promotion of the escape runs the pause walk from it first, so a
     thunk under evaluation is claimed and is not copied. NULL when the
     caller does not know the top frame: a promotion then takes the
     collection for a young thunk. See "Local heaps" in
     docs/multi-threaded-rts-design.md. */
  AihcValue *pause_top;
  /* The cost centre and the continuation of the function that started
     last. Only a program built with --profile stores them, at the entry of
     each function: the continuation first, then the descriptor of the cost
     centre. The cost-centre profiler reads them when it takes a sample. See
     aihc_cost_profile.c. */
  const void *profile_code;
  AihcValue *profile_frame;
  /* The end of the stack chunk that holds the last pushed byte of the
     running thread. Compiled code compares the stack pointer of a push with
     it, at nine pointer words plus sixteen bytes. The runtime sets it when
     the stack pointer goes into another chunk: a stack growth, the entry of
     a frame in another chunk, and the resumption of a thread. Compiled code
     never stores it. See aihc_stack_set_limit. */
  uint8_t *stack_limit;
  /* The position of the capability in the array of the machine. Compiled
     code of a build with --ticky reads it at ten pointer words plus sixteen
     bytes, to find the counter row of the capability. See aihc_ticky.c. */
  uint64_t index;
  /* The code of a function that can run again from its entry, and then its
     arguments, at ten pointer words plus 24 bytes. The replay helpers of
     compiled code write and read them. They are not roots: only the code
     between a helper and aihc_heap_collect_replay uses them, and that
     function relocates the pointers among them. */
  AihcSlot replay_slots[1 + AIHC_REPLAY_ARGUMENT_LIMIT];
  /* The block cursor counts reserved bytes, including fixed allocation and
     stack charges. A refill extends the limit without a gap in the heap. */
  uint64_t nursery_taken;
  uint64_t nursery_block_bytes;
  uint64_t heap_allocated_bytes;
  AihcThread *run_queue_head;
  AihcThread *run_queue_tail;
  AihcIoRequest *io_requests_head;
  AihcIoRequest *io_requests_tail;
  uint64_t io_request_count;
  uint64_t allocation_count;
  AihcResume selected_resume;
  /* Allocation statistics include movable objects and complete pinned blocks.
     heap_alloc_base marks the start of uncounted mutator allocation.
     Collection and statistics queries add the span below heap_next.
     The pinned allocator adds its charge directly.
     heap_peak_bytes records maximum occupied space, including pinned blocks.
     The collector also counts collections and their monotonic duration. */
  uint8_t *heap_alloc_base;
  /* The remembered set: old objects that may hold a pointer to a younger
     object. The barrier appends, and a collection empties the list. */
  AihcValue **remembered;
  struct AihcRootFrame *root_frames;
  AihcForeignFrame *foreign_frames;
  AihcCallbackFrame *callback_frames;
  /* Released chunks that the next stack growth can use again. */
  struct AihcStackChunk *spare_chunks;
  uint64_t spare_chunk_count;
  uint64_t remembered_count;
  uint64_t remembered_capacity;
  /* The entries that aihc_remember added since the last compaction. Only
     those can repeat an object: an update and the collector each add an
     object once. */
  uint64_t remembered_repeatable;
  /* A filter of the objects that aihc_remember added last. The address of
     an object selects its place. Each object here is in the remembered set.
     Thus a store into such an object does not add it again. The low bits
     of an entry are the AIHC_RECENT_ bits of aihc_gc.c. */
  uintptr_t remembered_recent[AIHC_REMEMBERED_RECENT_COUNT];
  /* The bytes of fixed allocations and of new young stack chunks since the
     last collection. */
  uint64_t fixed_since_gc;
  /* The gen1 blocks of this capability: the survivors of its last
     collections. gen1_age is the number of collections since the last one
     that copied gen1 of this capability. See "Gen1" in
     docs/multi-threaded-rts-design.md. */
  AihcGeneration gen1;
  uint64_t gen1_age;
  /* With several capabilities, gen1 is the oldest local generation, and a
     collection copies gen1 when it reaches this size. See
     aihc_choose_generation. */
  uint64_t gen1_limit_bytes;
  /* The stores that gave an object outside the local heap a value of the
     local heap. In the end state each one promotes the value. */
  uint64_t escape_count;
  /* The scan work that the write barrier added since the last collection,
     in bytes: the size of each object it put in the remembered set, and
     one run of elements for each card it made dirty. */
  uint64_t barrier_work;
  /* Not zero while the worker of the capability waits in its idle wait. */
  /* Another thread sets this flag when it queues an asynchronous
     exception for a thread of this capability. It then stores zero to
     heap_limit, so the next heap check of the running thread fails and
     reaches the runtime. See "Asynchronous exceptions" in
     docs/exceptions.md. */
  uint64_t interrupt;
  /* The ticker sets this flag every interval while the capability runs,
     and it stores zero to heap_limit. The next evaluation of a thunk then
     gives the capability to the next runnable thread. */
  uint64_t context_switch;
  /* The failed heap checks since the last interrupt or tick that could not
     take it, because the computation there cannot continue later. After
     AIHC_SAFEPOINT_MISSES of them, a context switch is dropped and an
     exception is delivered there. */
  uint64_t safepoint_misses;
  /* The threads of this capability that have queued asynchronous
     exceptions. The object lock guards the list. Each thread is on the
     list at most once: its async_listed field says so. */
  AihcThread *async_targets;
  uint64_t idle;
  /* The threads that this capability pushed to an idle capability. */
  uint64_t push_count;
  /* The work of the collections of this capability, for AIHC_RTS_STATS.
     Only the thread of the capability changes these counts, so they need
     no atomic operations. The report adds the counts of all capabilities.
     gc_copied_bytes[g] is the bytes that the collector copied into
     generation g, one or two. A promotion adds its copies to the gen2
     count. gc_kind_time_ns[g] is the time of the collections whose oldest
     copied generation is g. */
  uint64_t gc_copied_bytes[3];
  uint64_t gc_kind_time_ns[3];
  /* The time of the gen2 mark slices and of the gen2 sweep slices. The
     time of a slice is also in the kind time of its collection. */
  uint64_t gc_mark_time_ns;
  uint64_t gc_sweep_time_ns;
  /* The inbox: the threads that other capabilities push or wake into this
     capability. inbox_lock guards the inbox, and the worker moves it into
     the run queue at each schedule. Without workers, the lock is NULL and
     the inbox stays empty. See "Run queues" in
     docs/multi-threaded-rts-design.md. */
  AihcThread *inbox_head;
  AihcThread *inbox_tail;
  void *inbox_lock;
  /* The levels of the stop that this capability leads. */
  uint64_t stop_depth;
  /* Not zero while this capability collects. The cost-centre profiler then
     gives the sample a collection cost centre and does not read heap
     objects. */
  uint64_t profile_collecting;
  /* The young pinned blocks and large objects that this capability
     allocated. A collection of this capability sweeps this list alone and
     moves each block that is now in gen2 to the list of the machine. See
     aihc_sweep_pinned. */
  struct AihcPinnedBlock *young_pinned;
  /* The earliest time of the next busy check. See aihc_busy_check in
     aihc_runtime.c. */
  uint64_t busy_check_ns;
  /* The handover of the capability between OS threads during safe foreign
     calls. See "Safe calls" in docs/multi-threaded-rts-design.md. The
     first handover makes the lock and the condition. The lock guards the
     fields below. */
  void *handover_lock;
  void *handover_condition;
  /* Not zero when no OS thread runs the capability: a safe call released
     it, and no worker took it. */
  uint64_t handover_free;
  /* The safe calls whose thread names the capability and whose context the
     release saved. The thread of each call is a root. */
  struct AihcSafeCall *safe_calls;
  /* The safe calls that returned and wait for the capability, oldest
     first. returner_count is their number, which the holder reads without
     the lock. */
  struct AihcSafeCall *returners_head;
  struct AihcSafeCall *returners_tail;
  uint64_t returner_count;
  /* The workers of the capability that wait for it, the grants that wait
     for a worker, and the workers that start. */
  uint64_t spares_waiting;
  uint64_t spare_grants;
  uint64_t spares_starting;
  /* The signal dispatch action of base, on the capability that registered
     it. The action is a root of this capability only, thus a local
     collection of this capability moves it. Null on the other
     capabilities. See aihc_signal_set_dispatch. */
  AihcValue *signal_dispatch;
  /* The BlockedIndefinitelyOnMVar exception of base, on the capability
     that registered it. The value is a root of this capability only, thus
     a local collection of this capability can move it. Null on the other
     capabilities. See aihc_set_deadlock_exception. */
  AihcValue *deadlock_exception;
  /* The bytes that the capability had allocated at its last allocation
     sample of the cost-centre profiler. See aihc_cost_profile.c. */
  uint64_t profile_allocated;
  /* A lower bound of the deadlines of the timer requests of the
     capability. A poll that cannot block does not examine the requests
     while this time is in the future, each request is a timer, and no
     other capability ended a wait. Zero makes the next poll examine each
     request. See aihc_posix_poll. */
  uint64_t io_timer_earliest;
  /* Not zero when a request of the capability is not a timer. */
  uint64_t io_has_descriptors;
  /* Not zero when another capability ended the wait of a timer request
     of this capability. See aihc_stm_wake_waiters. */
  uint64_t io_timer_woken;
  /* The number of the thread whose top transaction began last on this
     capability, and the earliest deadline of the pending timers that the
     transaction read. A retry of that thread waits until this deadline or
     a commit. See aihc_stm_wait_request. */
  uint64_t stm_deadline_thread;
  uint64_t stm_deadline;
  /* The addresses of the variables that the aborted transactions of that
     thread read since its top transaction began, for the wait of a retry.
     Not zero in stm_reads_unknown when one of them was young. See
     aihc_stm_record_reads. */
  uint64_t stm_read_count;
  uint64_t stm_read_capacity;
  uint64_t stm_reads_unknown;
  AihcValue **stm_reads;
  /* The live weak objects of the local heap. A weak object is on the first
     list when the object, its key, or a field is in the nursery, and on the
     second list when all of them are in gen1 or older. The lists are not
     roots. See "Weak pointers" in aihc_gc.c. */
  AihcWeak *weak_young[2];
  /* Not zero when a weak object of the second list got a finalizer in the
     nursery. The next collection of the nursery then reads that list. */
  uint64_t weak_gen1_changed;
  /* The private spark pool: a ring of thunks, or null before the first
     spark. Only this capability uses it, so a new spark needs no atomic
     operation. The ring is outside the heap, and its elements are weak
     references. See "Sparks" in docs/multi-threaded-rts-design.md. The
     pointer is beside another pointer, so a 32-bit host needs no padding. */
  AihcValue **sparks;
  /* The dead weak objects whose finalizers did not run yet. The array is
     outside the heap, and its elements are roots. Only this capability and
     a collection with a stop use it. */
  AihcWeak **weak_queue;
  uint64_t weak_queue_count;
  uint64_t weak_queue_capacity;
  /* The number of the finalizer thread, or zero. The thread takes the
     objects of the queue of this capability, so it stays here. */
  uint64_t weak_thread;
  /* The index of the oldest spark of the private pool, and the number of
     sparks. Another capability reads the number only as a hint. */
  uint64_t spark_first;
  uint64_t spark_count;
  /* Not zero while this capability runs a spark thread. Another capability
     that wakes a thread of this one then asks for a switch. */
  uint64_t spark_running;
  /* Not zero while this capability counts in spark_hungry_count. */
  uint64_t spark_hungry;
  /* Not zero from a wake-up for a shared spark to the end of the idle
     wait. */
  uint64_t spark_wake;
  /* Whether a handoff kept the oldest spark of the private pool back. See
     AihcSparkKept. */
  uint64_t spark_kept;
  /* Not zero when the next handoff of a spark must wait until
     spark_collect_ns, because it needs a collection. */
  uint64_t spark_deferred;
  uint64_t spark_collect_ns;
  /* The start of the shared spark that a spark thread evaluates, or zero, and
     the number of the updates of global thunks at that time. See
     aihc_spark_shared_end. */
  uint64_t spark_shared_ns;
  uint64_t spark_shared_updates;
  /* The time of the first check that found a spark thread in the run queue, or
     zero after a spark thread ran. */
  uint64_t spark_wait_ns;
  /* Not zero when the spark threads of the run queue do not move. */
  uint64_t spark_threads_stay;
  /* The counts of the sparks. See AihcSparkEvent. */
  uint64_t spark_events[AIHC_SPARK_EVENT_COUNT];
  /* The bytes of the gen2 slots that the promotions of this capability took
     and that the count of the machine does not include. See
     aihc_gen2_account_local. */
  uint64_t gen2_pending_bytes;
};

/* The reason that starts a collection. The statistics report a count for
   each reason. */
typedef enum {
  /* A reservation found no room in the nursery. */
  AIHC_GC_REASON_NURSERY,
  /* The write barrier work reached the -R budget. */
  AIHC_GC_REASON_BARRIER,
  /* The fixed allocations since the last collection reached the nursery
     size. */
  AIHC_GC_REASON_LARGE,
  /* A promotion reached an object that a copy cannot promote. */
  AIHC_GC_REASON_ESCAPE,
  /* A push of threads to an idle capability. */
  AIHC_GC_REASON_PUSH,
  /* The -M limit needs a full collection. */
  AIHC_GC_REASON_HEAP_LIMIT,
  /* A request of the program, of the runtime start, or of the snapshot of a
     gen2 cycle. */
  AIHC_GC_REASON_REQUEST,
  AIHC_GC_REASON_COUNT
} AihcGcReason;

/* The statistics that aihc_rts_statistic gives. GHC.Stats uses the same
   numbers, so do not change them. */
typedef enum AihcStatistic {
  AIHC_STATISTIC_GC_COUNT = 0,
  AIHC_STATISTIC_MAJOR_GC_COUNT = 1,
  AIHC_STATISTIC_ALLOCATED_BYTES = 2,
  AIHC_STATISTIC_MAX_LIVE_BYTES = 3,
  AIHC_STATISTIC_PEAK_HEAP_BYTES = 4,
  AIHC_STATISTIC_GC_TIME_NS = 5,
  AIHC_STATISTIC_LIVE_BYTES = 6,
  AIHC_STATISTIC_LAST_GENERATION = 7,
} AihcStatistic;

/* The process state shared by all capabilities. */
struct AihcMachine {
  /* The capability records, which never move: compiled code finds its
     record through the header of its stack chunk. */
  AihcCapability **capabilities;
  uint64_t capability_count;
  /* Not zero when the machine allocated the capabilities array. */
  uint8_t capabilities_owned;
  /* The machine owns the nursery arena. Capability i has the aligned window
     of nursery_stride_bytes bytes at i times the stride. */
  uint8_t *nursery_arena;
  uint64_t nursery_stride_bytes;
  AihcSlot *globals;
  uint64_t global_count;
  /* The info table of the frame at the bottom of each forked thread. Each
     thread gets its own copy of the frame on its own stack. */
  const AihcInfo *thread_done_info;
  uint64_t heap_max_bytes;
  uint8_t heap_limit_enabled;
  uint8_t program_started;
  AihcStableName *stable_names;
  uint64_t next_stable_name;
  /* The weak objects that are in gen2 or static, with a key and fields that
     are in gen2 or static. Only the gen2 cycle and a full collection read
     the list. The object lock guards it. The list is not a root. The other
     weak objects are on the lists of a capability. See "Weak pointers" in
     aihc_gc.c. */
  AihcWeak *weak_old;
  /* The action of a finalizer thread, or null before the first
     aihc_weak_set_dispatch. It is a root. The pointers are in pairs, so a
     32-bit target adds no padding. */
  AihcValue *weak_dispatch;
  /* The number of the next new thread. The counter starts at one, it gives the
     main thread the number one, and it does not give a number again. */
  uint64_t next_thread_id;
  int64_t exit_status;
  uint64_t heap_peak_bytes;
  uint64_t gc_count;
  uint64_t gc_time_ns;
  /* The pending timers of registerDelay, a binary heap in which the
     earliest deadline is first. The object lock guards the heap. The
     array is outside the heap, and the roots of the machine are its
     elements. See aihc_stm_expire_timers. */
  uint64_t transaction_timer_count;
  uint64_t transaction_timer_capacity;
  AihcTransactionTimer **transaction_timers;
  /* The transactions that wait in retry for a commit, and the count of
     those among them without a timer. stm_wait_lock guards both and takes
     no other lock. Each commit and each timer expiry increment
     stm_commit_count. */
  struct AihcStmWaiter *stm_waiters;
  uint64_t stm_forever_count;
  uint64_t stm_commit_count;
  /* The waits that began and the waits that a commit or a wake of every
     waiter ended. stm_wait_lock guards both. The statistics report them. */
  uint64_t stm_wait_count;
  uint64_t stm_wake_count;
  void *stm_wait_lock;
  /* The capability that keeps the deadlock exception, or null before the
     first aihc_set_deadlock_exception. */
  AihcCapability *deadlock_capability;
  /* One when a deadlock test found threads that wait for an MVar, until
     the deadlock capability raises the exception in each of them. */
  uint8_t deadlock_pending;
  /* The pinned blocks and large objects of gen2. A block that a promotion
     moved into gen2 can stay on the young list of its capability until the
     next collection of that capability. */
  struct AihcPinnedBlock *pinned_blocks;
  /* The bytes of the pinned lists: pinned blocks and large objects. */
  uint64_t fixed_bytes;
  AihcValue *global_array;
  /* The stack of each thread that has not finished. The collector releases
     the stack of a thread that it did not retain. */
  struct AihcStack *stacks;
  const AihcIoBackend *io_backend;
  /* The longest collection so far, in monotonic nanoseconds, and the bytes
     the last collection kept: the copied objects and the pinned blocks. */
  uint64_t gc_max_pause_ns;
  uint64_t heap_live_bytes;
  /* The most bytes that a collection kept, for GHC.Stats. */
  uint64_t heap_max_live_bytes;
  /* Gen2, which every capability shares. Only bytes is used: the bytes of
     its occupied slots. */
  AihcGeneration gen2;
  /* The -B count: a survivor stays in gen1 for this many collections of its
     capability. Zero copies the survivors of the nursery into gen2
     directly. */
  uint64_t gen1_collections;
  /* The upper limit of the gen1 of each capability, when the machine has
     several capabilities. At the limit, a collection moves the old objects
     into gen2. See aihc_collect. */
  uint64_t gen1_maximum_bytes;
  /* The -R budget of barrier work between two collections of a capability,
     in bytes. */
  uint64_t barrier_budget;
  uint64_t gen2_limit_bytes;
  /* The segment bytes below which gen2 is not sparse. See
     aihc_gen2_reuse. */
  uint64_t gen2_sparse_bytes;
  /* The bytes of the occupied gen2 slots at the end of the last cycle, and
     at the end of the last cycle that a full collection ran. See
     aihc_gen2_inflated. */
  uint64_t gen2_kept_bytes;
  uint64_t gen2_exact_bytes;
  uint64_t gen2_factor;
  uint64_t gc_minor_count;
  uint64_t gc_gen1_count;
  uint64_t gc_full_count;
  /* The incremental gen2 cycle: the number of the cycle, whether one is
     active, the bytes it has marked, and the mark work the promotions
     since the last slice ask for. See docs/gc-design.md. */
  uint64_t gen2_epoch;
  uint64_t gen2_cycle_active;
  /* Whether a full collection started the last cycle. */
  uint64_t gen2_cycle_full;
  uint64_t mark_factor;
  uint64_t mark_slice_floor;
  uint64_t mark_slice_cap;
  /* The mark work that local collections without a stop owe the active
     gen2 cycle. A later stop does it in one slice. */
  uint64_t deferred_mark_bytes;
  /* The bytes of gen2 when the active cycle took its snapshot. The cycle
     is finished in one pause when gen2 doubles while it runs. */
  uint64_t gen2_cycle_start_bytes;
  /* The oldest generation the last collection copied. */
  uint64_t gc_last_generation;
  /* The charges of the fixed blocks of each generation, zero to two. Their
     sum is fixed_bytes. The gen1 and gen2 tests add the count of their
     generation, so dead old fixed blocks start a collection. */
  uint64_t fixed_generation_bytes[3];
  /* Not zero when each capability has a worker on its own OS thread. See
     "Workers" in docs/multi-threaded-rts-design.md. */
  uint64_t workers_active;
  /* Whether the ticker runs. The first fork# starts it. */
  uint64_t ticker_started;
  /* The number of capabilities in the idle wait. */
  uint64_t idle_count;
  /* The locks of the workers: see aihc_heap_lock and aihc_object_lock. */
  void *heap_lock;
  void *object_lock;
  /* The stop protocol: stop_lock guards the three counts below, and
     stop_condition signals a change. running_count is the number of
     capabilities outside the idle wait, and parked_count is the number of
     those that wait for the end of a stop. */
  void *stop_lock;
  void *stop_condition;
  uint64_t stop_requested;
  uint64_t running_count;
  uint64_t parked_count;
  /* The number of capabilities in a safe foreign call. Such a capability
     does not count as running, so a stop does not wait for it. It can give
     work when the call returns, so the deadlock test must not ignore it. */
  uint64_t foreign_count;
  /* The number of collections for each reason. See AihcGcReason. */
  uint64_t gc_reason_counts[AIHC_GC_REASON_COUNT];
  /* The collections that copy gen1 only because gen2 is above its limit. */
  uint64_t gc_gen2_limit_count;
  /* The soft memory limit in bytes, or zero for none, and the collections
     that started early because of it. See "Soft memory limit" in
     docs/gc-design.md. */
  uint64_t soft_limit_bytes;
  uint64_t gc_soft_limit_count;
  /* The gen2 bytes that each finished cycle marked, and the gen2 slot
     bytes that the sweep freed, as sums over the program. The end of a
     cycle and the gen2 lock guard them. */
  uint64_t gc_marked_bytes;
  uint64_t gc_swept_free_bytes;
  /* The bound threads. See "Bound threads" in
     docs/multi-threaded-rts-design.md. The first forkOS makes the lock and
     the condition. The lock guards the list and the fields of its records.
     bound_count is the length of the list, which the schedule reads without
     the lock. */
  void *bound_lock;
  void *bound_condition;
  struct AihcBoundTask *bound_tasks;
  uint64_t bound_count;
  /* The collection that a program asked for with
     aihc_rts_request_collection: zero for none, or one more than the oldest
     generation that a request named. The schedule takes the request and
     collects. */
  uint64_t gc_request_generation;
  /* The number of requests, and the largest request number that a finished
     collection served. */
  uint64_t gc_request_count;
  uint64_t gc_request_served;
  /* The shared spark pool: a ring of global thunks for the capabilities
     without work. The lock guards it. The count is also read without the
     lock. The ring is outside the heap, and its elements are weak
     references. See "Sparks" in docs/multi-threaded-rts-design.md. */
  AihcValue **shared_sparks;
  void *spark_lock;
  uint64_t shared_spark_capacity;
  uint64_t shared_spark_first;
  uint64_t shared_spark_count;
  /* The number of capabilities that run a shared spark and have no private
     spark. Each of them soon needs the next shared spark. */
  uint64_t spark_hungry_count;
  /* No capability gives a spark away before this time. */
  uint64_t spark_share_ns;
  /* Not zero after the start of the first spark thread. */
  uint64_t spark_threads_used;
  /* The bytes that the gen2 cycle marked, and the mark work that the
     promotions since the last slice ask for. The marker changes the count for
     each object while the other capabilities read the fields above. Thus
     these two fields share no cache line with another field or with the
     object behind the machine record. */
  uint8_t mark_line_start[56];
  uint64_t gen2_marked_bytes;
  uint64_t mark_debt;
  uint8_t mark_line_end[56];
};

/* Compiled code calls the write barrier before a pointer store outside the
   local nursery. The C runtime calls it before each pointer store into an
   existing object. An array store gives the element index. An array copy
   gives the element range. A large array has one card for each 128 elements.
   A collection scans only the cards that stores touched. The barrier without
   an index marks every card of a large array. */
void aihc_write_barrier(AihcCapability *capability, AihcValue *object);
/* The barriers of a compiled store site. They also take the value that the
   site stores, and they count an escape: a store of a value of the local
   heap of the capability into an object outside it. See "Local heaps" in
   docs/multi-threaded-rts-design.md. */
/* The barrier of a pointer store into an object. The result is the value to
   store: the value, or its global copy when the store is an escape. A
   result of AIHC_ESCAPE_COLLECT asks the caller to run
   aihc_escape_collect with its roots and to try the store again. The
   barrier records nothing then. */
#define AIHC_ESCAPE_COLLECT ((AihcSlot)1)
AihcSlot aihc_write_barrier_store(AihcCapability *capability, AihcValue *object,
                                  AihcSlot value);
AihcSlot aihc_write_barrier_store_at(AihcCapability *capability,
                                     AihcValue *object, uint64_t index,
                                     AihcSlot value);
/* Count an escape when the value is in the local heap of the capability and
   the object is not. */
void aihc_count_escape(AihcCapability *capability, const AihcValue *object,
                       AihcSlot value);
void aihc_write_barrier_at(AihcCapability *capability, AihcValue *object,
                           uint64_t index);
void aihc_write_barrier_range(AihcCapability *capability, AihcValue *object,
                              uint64_t offset, uint64_t count);
/* spark#: put a thunk into the private spark pool of the capability. The call
   allocates nothing and evaluates nothing. The result is zero. */
uint64_t aihc_spark_new(AihcCapability *capability, AihcValue *value);
/* A continue helper enters a frame in another stack chunk than the one the
   stack pointer was in. New frames go above that frame, so the chunk is
   young again. */
void aihc_stack_enter_chunk(AihcCapability *capability, const AihcValue *frame);

_Static_assert(sizeof(AihcValue) == sizeof(AihcSlot),
               "AIHC objects must have a one-word base header");

/* Foreign frames protect suspended Haskell values across C callbacks. */
void aihc_foreign_enter(AihcCapability *capability, AihcForeignFrame *frame,
                        AihcSlot *roots, uint64_t count, const AihcSrt *srt,
                        uint64_t allow_callbacks);
void aihc_foreign_leave(AihcCapability *capability, AihcForeignFrame *frame);
AihcBackendEntry aihc_callback_create(AihcCapability *capability,
                                      AihcValue *closure,
                                      AihcCallbackSlot *slots, uint64_t count);
void aihc_free_haskell_fun_ptr(AihcBackendEntry entry);
/* Free a function pointer of a foreign import "wrapper", as GHC's HsFFI.h
   and Rts.h declare it. These are the same as aihc_free_haskell_fun_ptr. */
void hs_free_fun_ptr(AihcBackendEntry entry);
void freeHaskellFunctionPtr(void *entry);
void aihc_callback_enter(AihcCallbackFrame *frame, AihcBackendEntry entry,
                         const AihcInfo *stop_info);
/* Enter the C function of a foreign export. The closure is the static
   closure of the export. The capability is the one that made the foreign
   call on this thread. */
void aihc_callback_export_enter(AihcCallbackFrame *frame, AihcValue *closure,
                                const AihcInfo *stop_info);
AihcCapability *aihc_callback_machine(AihcCallbackFrame *frame);
AihcValue *aihc_callback_closure(AihcCallbackFrame *frame);
AihcValue *aihc_callback_continuation(AihcCallbackFrame *frame);
void aihc_callback_return(AihcCapability *capability, uint64_t result);
uint64_t aihc_callback_leave(AihcCallbackFrame *frame);

/* Transfer a scheduler record to fixed-width Lir slots. */
void aihc_lir_take_resume(AihcCapability *capability, AihcResume *resume,
                          uint64_t *slots);

/* Info tables have at least four-byte alignment on every target.
   These bits belong to the thunk header, not to references to the thunk.
   Bit zero alone marks a claimed or evaluated thunk: field zero names its
   owner or its value. Both bits mark a claim or an update between its two
   stores. */
#define AIHC_HEADER_EVALUATING UINT64_C(1)
#define AIHC_HEADER_CLAIMING UINT64_C(2)
#define AIHC_HEADER_TAG_MASK UINT64_C(3)

/* The compiler defines AIHC_FRAME_CODE when the first word of a stack frame
   is the address of its code. The four bytes before the code are then the
   offset of the info table from the code. Without the macro, the word is the
   address of the info table. See lowerFrameWord in the Lir lowering and
   "Stack frames" in docs/lir.md.

   One bit of the word marks a frame that a pause processed. The code of a
   frame has an alignment of eight and starts with a nop. A return to a marked
   frame thus jumps after the nop, and it needs no test. The nop has two bytes
   on AMD64. On ARM64 it is one instruction of four bytes, and an address of
   code there cannot have a lower bit. */
#if defined(AIHC_FRAME_CODE) && defined(__aarch64__)
#define AIHC_FRAME_PROCESSED UINT64_C(4)
#else
#define AIHC_FRAME_PROCESSED UINT64_C(2)
#endif
/* The constructor_index of a table whose needs_eval is not zero. See
   AihcInfo.needs_eval. */
#define AIHC_INFO_NOT_VALUE_INDEX UINT16_C(0xffff)
/* The constructor_index of a runtime record with the kind of a node. The
   record is not a constructor, so a pointer to it has no tag. */
#define AIHC_INFO_NO_CONSTRUCTOR_INDEX UINT16_C(0xffff)

/* A program with an enumeration of its thunks and closures puts a tag word
   into the header of each object that its code makes, and not the address of
   an info table. The word holds the facts that the collector and compiled
   code read most, so they read no info table. Bit two is one in a tag word
   and zero in an address. From the low bits to the high bits:

   - bits 0 and 1: the state of a thunk, as in each other header
   - bit 2: one
   - bit 3: the info table has a static reference table
   - bits 4 and 5: the object kind, which is one of the first four kinds
   - bits 6 to 14: the shape, or zero for an object that does not have one
   - the bits from bit 15: the number of the info table in
     aihc_program_infos

   The shape has one bit for each field, which is one for a pointer, and one
   more bit after them. The position of the highest bit is thus the field
   count. A partial constructor and an object with more than eight fields
   have no shape. The low three bits of the number of a saturated constructor
   are the tag of its pointers. A program with fewer than 65536 numbers has
   tag words of 31 bits, which compiled code stores as an immediate operand.
   See headerTagWord in the Lir lowering.

   Each other object keeps the address of its info table: a runtime record,
   and each object of a program without an enumeration. A stack frame has a
   word of its own. See aihc_frame_info_table. */
#define AIHC_HEADER_TAG_WORD UINT64_C(4)
#define AIHC_HEADER_HAS_SRT UINT64_C(8)
#define AIHC_HEADER_KIND_SHIFT 4
#define AIHC_HEADER_KIND_MASK UINT64_C(3)
#define AIHC_HEADER_SHAPE_SHIFT 6
#define AIHC_HEADER_SHAPE_MASK UINT64_C(0x1ff)
#define AIHC_HEADER_NUMBER_SHIFT 15

/* The info tables of the tag words. The first word is the largest number, and
   the table of number n is at index n. A number without a table has a null
   pointer. The program defines this array. */
extern const AihcInfo *const aihc_program_infos[];

static inline int aihc_header_is_tag_word(AihcSlot header) {
  return (header & AIHC_HEADER_TAG_WORD) != 0;
}

static inline AihcObjectKind aihc_header_kind(AihcSlot header) {
  return (AihcObjectKind)((header >> AIHC_HEADER_KIND_SHIFT) &
                          AIHC_HEADER_KIND_MASK);
}

/* The shape of a tag word. The result is zero for an address too. */
static inline unsigned aihc_header_shape(AihcSlot header) {
  return aihc_header_is_tag_word(header)
             ? (unsigned)(header >> AIHC_HEADER_SHAPE_SHIFT) &
                   (unsigned)AIHC_HEADER_SHAPE_MASK
             : 0;
}

/* The field count of a shape that is not zero. */
static inline unsigned aihc_shape_count(unsigned shape) {
  return 31 - (unsigned)__builtin_clz(shape);
}

/* The pointer fields of a shape that is not zero, one bit for each. */
static inline unsigned aihc_shape_pointers(unsigned shape) {
  return shape ^ (1U << aihc_shape_count(shape));
}

/* The info table of a header that is not a forwarding header. */
static inline const AihcInfo *aihc_header_info_table(AihcSlot header) {
  if (aihc_header_is_tag_word(header)) {
    return aihc_program_infos[header >> AIHC_HEADER_NUMBER_SHIFT];
  }
  return (const AihcInfo *)(uintptr_t)(header & ~AIHC_HEADER_TAG_MASK);
}

/* The info table of a stack frame. Do not use aihc_value_info_table or
   aihc_value_kind for a frame. A heap copy of a frame is an ordinary object:
   see aihc_frame_copy_to_heap. */
static inline const AihcInfo *aihc_frame_info_table(const AihcValue *frame) {
  uintptr_t address = (uintptr_t)(frame->header & ~AIHC_FRAME_PROCESSED);
#if defined(AIHC_FRAME_CODE)
  return (const AihcInfo *)(address + (intptr_t)((const int32_t *)address)[-1]);
#else
  return (const AihcInfo *)address;
#endif
}

/* The first word of a new frame with an info table. */
static inline AihcSlot aihc_frame_word(const AihcInfo *info) {
#if defined(AIHC_FRAME_CODE)
  return (AihcSlot)(uintptr_t)info->backend_entry;
#else
  return (AihcSlot)(uintptr_t)info;
#endif
}

/* The header of a new object with an info table. A table with a number has
   its tag word in place of its entry. The entry of each other
   table is an address, so the array decides whether the word is a tag word. */
static inline AihcSlot aihc_info_header(const AihcInfo *info) {
  AihcSlot word = (AihcSlot)(uintptr_t)info->backend_entry;
  AihcSlot number = word >> AIHC_HEADER_NUMBER_SHIFT;
  if (!aihc_header_is_tag_word(word) || number == 0 ||
      number > (uintptr_t)aihc_program_infos[0] ||
      aihc_program_infos[number] != info) {
    return (AihcSlot)(uintptr_t)info;
  }
  return word;
}

static inline const AihcInfo *aihc_value_info_table(const AihcValue *value) {
  return aihc_header_info_table(value->header);
}

/* A replay closure holds the state of a function that a heap check
   interrupted: field zero is the index of the argument that is the
   continuation, field one the code, field two the static reference table,
   and the arguments start at AIHC_REPLAY_FIRST_ARGUMENT. One info table
   serves every function of an argument shape, so its srt field is the
   marker aihc_replay_srt. */
enum {
  AIHC_REPLAY_SRT_FIELD = 2,
  AIHC_REPLAY_FIRST_ARGUMENT = 3,
};
extern AihcSrt aihc_replay_srt;

/* The static objects that the code of an object reaches. A replay closure
   holds its table in a field. Use this function and not info->srt for a
   heap object. A frame never has the marker. */
static inline const AihcSrt *aihc_object_srt(const AihcInfo *info,
                                             const AihcValue *object) {
  const AihcSrt *srt = info->srt;
  if (__builtin_expect(srt == &aihc_replay_srt, 0)) {
    srt = (const AihcSrt *)(uintptr_t)object->fields[AIHC_REPLAY_SRT_FIELD];
  }
  return srt;
}

/* A pointer to a value in weak head normal form can carry a tag in its
   low three bits: one to six is the constructor index plus one or the
   arity of a function, and seven says that the reader must read the
   header. Every object is word aligned, so the bits are free. On a target
   with pointer tags, the producer of an object sets the tag. The collector
   keeps the tag of every pointer it moves, and the runtime masks the tag
   before it reads an object that compiled code hands it. A frame, an info
   table, and a runtime record are never tagged. */
#define AIHC_POINTER_TAG_MASK UINT64_C(7)

/* The tag of a slot that holds a pointer. */
static inline unsigned aihc_tag_of(AihcSlot slot) {
  return (unsigned)(slot & AIHC_POINTER_TAG_MASK);
}

/* The object a slot names, without its tag. */
static inline AihcValue *aihc_untag(AihcSlot slot) {
  return (AihcValue *)(uintptr_t)(slot & ~AIHC_POINTER_TAG_MASK);
}

/* The object a pointer names, without its tag. */
static inline AihcValue *aihc_untag_pointer(const AihcValue *value) {
  return aihc_untag((AihcSlot)(uintptr_t)value);
}

/* The slot that names an object with a tag. */
static inline AihcSlot aihc_tag_pointer(const AihcValue *value, unsigned tag) {
  return (AihcSlot)(uintptr_t)value | tag;
}

/* The tag of each pointer to an object with the info table. Compiled code has
   the same tags: see constructorPointerTag and closurePointerTag in the Lir
   lowering. */
static inline unsigned aihc_info_tag(const AihcInfo *info) {
#if defined(AIHC_POINTER_TAGS)
  uint64_t tag = 0;
  switch (info->object_kind) {
  case AIHC_OBJECT_NODE:
    tag = info->constructor_index == AIHC_INFO_NO_CONSTRUCTOR_INDEX
              ? 0
              : (uint64_t)info->constructor_index + 1;
    break;
  case AIHC_OBJECT_CLOSURE:
    tag = info->frame_kind == AIHC_FRAME_NONE ? info->remaining_arity : 0;
    break;
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
    tag = 7;
    break;
  default:
    break;
  }
  return tag < 7 ? (unsigned)tag : 7;
#else
  (void)info;
  return 0;
#endif
}

static inline AihcObjectKind aihc_value_kind(const AihcValue *value) {
  AihcSlot header = value->header;
  return (header & AIHC_HEADER_EVALUATING) != 0 ? AIHC_OBJECT_BLACKHOLE
         : aihc_header_is_tag_word(header)
             ? aihc_header_kind(header)
             : aihc_header_info_table(header)->object_kind;
}

static inline uintptr_t aihc_value_info(const AihcValue *value) {
  return aihc_value_info_table(value)->identity;
}

static inline uint64_t aihc_value_arity(const AihcValue *value) {
  return aihc_value_info_table(value)->remaining_arity;
}

/* The slots a partial constructor has filled. It lives in the object because
   every stage of one constructor shares a single info table. */
static inline uint64_t aihc_partial_applied(const AihcValue *value) {
  return value->fields[0];
}

/* The slots a partial constructor still needs. The saturated info table names
   the full width. */
static inline uint64_t aihc_partial_total(const AihcValue *value) {
  return aihc_info_next(aihc_value_info_table(value))->field_count;
}

static inline AihcSlot *aihc_partial_fields(AihcValue *value) {
  return value->fields + 1;
}

static inline const AihcSlot *
aihc_partial_fields_const(const AihcValue *value) {
  return value->fields + 1;
}

static inline uint64_t aihc_value_count(const AihcValue *value) {
  unsigned shape = aihc_header_shape(value->header);
  if (shape != 0) {
    return aihc_shape_count(shape);
  }
  if (aihc_value_kind(value) == AIHC_OBJECT_PARTIAL_CONSTRUCTOR) {
    return aihc_partial_applied(value);
  }
  return aihc_value_info_table(value)->field_count;
}

static inline AihcSlot *aihc_value_fields(AihcValue *value) {
  return value->fields;
}

static inline const AihcSlot *aihc_value_fields_const(const AihcValue *value) {
  return value->fields;
}

/* Reserve nursery space for a batch of objects, regardless of its total size.
   Compiled code then advances the heap pointer for each object. */
/* Refill or collect after the heap check fails. Compiled code uses this
   entry point. Dynamic allocation uses aihc_heap_allocate instead. It can
   return nursery memory or separately allocated memory.

   The table is the static reference table of the code that requests the
   collection, and the collector marks everything it names. A running function
   has no heap object to carry its table, so the safepoint of a compiled
   function passes the function's own table. Every other request passes NULL:
   a runtime helper is reached by a tail call, or by a call whose only
   continuation is a transfer to heap objects, so the static references of the
   function that called it are dead by the time it collects. Suspended code
   needs no entry either: its continuation closure carries the table in its
   info table.

   The result is null when the computation continues. It is a resumption
   when an asynchronous exception interrupts the running thread. The caller
   then gives up its computation and transfers to the resumption. */
const AihcResume *aihc_heap_collect(AihcCapability *capability, uint64_t words,
                                    uint64_t root_count, AihcSlot *roots,
                                    const AihcSrt *srt);
/* The failed heap check or stack check of a function that can run again from
   its entry. The replay slots of the capability hold the code of the function
   and its arguments. The table is the info table of the replay closure of the
   function.
   The low 48 bits of the words are the words of the reservation. The high
   bits are the words of the frames that the function pushes. The result is
   null when the function runs again from its entry. The function then makes
   its checks again. The result is a resumption when the thread stops. */
const AihcResume *aihc_heap_collect_replay(AihcCapability *capability,
                                           uint64_t packed_words,
                                           const AihcSrt *srt,
                                           const AihcInfo *info);
/* Put the code and the arguments of a replay closure into the replay slots of
   the capability. The continuation takes the place of the argument that was
   the continuation of the function. */
void aihc_replay_restore(AihcCapability *capability, const AihcValue *closure,
                         AihcValue *continuation);
/* The failed heap check at the entry of an evaluation. The roots are the
   value and the continuation. The result is as for aihc_heap_collect. */
const AihcResume *aihc_eval_collect(AihcCapability *capability, uint64_t words,
                                    AihcSlot *roots);
void aihc_ensure_heap(AihcCapability *capability, uint64_t words,
                      uint64_t root_count, AihcSlot *roots, const AihcSrt *srt);
/* Allocate one object and return its address. A nursery allocation advances
   the heap pointer. The caller must initialize the object before collection. */
AihcValue *aihc_heap_allocate(AihcCapability *capability, uint64_t words,
                              uint64_t pinned, uint64_t root_count,
                              AihcSlot *roots, const AihcSrt *srt);

/* Initialize the process and return its initial capability. */
AihcCapability *aihc_machine_initialize(void);
AihcCapability *aihc_machine_new(uint64_t global_count);
uint64_t aihc_allocation_count(const AihcCapability *capability);
void aihc_reset_allocation_count(AihcCapability *capability);
/* The bytes compiled code has taken from the managed heap. Compiled code
   bumps the heap pointer itself, so both of these account for the span since
   the last account before they read or clear the total. */
uint64_t aihc_heap_allocated_bytes(AihcCapability *capability);
void aihc_reset_heap_allocated_bytes(AihcCapability *capability);
void aihc_no_match(void);
/* The runtime removes RTS options before the Haskell program starts. argv[0]
   stays because getProgName and withProgName use the same mutable vector.
   aihc_program_arguments_initialize flattens argv into one buffer of
   zero-terminated strings; the parser and the argument store behind the other
   four functions live in core-libs/aihc-rts/native/aihc_runtime_options.lir. */
void aihc_program_arguments_initialize(int argc, char *const argv[]);
/* The default RTS options of the executable: one string for each option,
   each ended by a zero byte. The entry unit calls this before it initializes
   the arguments, and the buffer must stay valid. The parser applies these
   options before the options of the arguments. */
void aihc_runtime_default_options(const void *buffer, int64_t length);
int64_t aihc_runtime_arguments_initialize(const void *buffer, int64_t length);
/* The runtime settings that come from the environment. The host reads the
   process environment and flattens it like argv; the parser in
   aihc_runtime_options.lir keeps the AIHC_RTS_STATS value, and keeps the
   flattened buffer itself for lookupEnv and getEnvironment. The WASI P3 host
   reads the environment of wasi:cli/environment: see aihc_wasip3.c. */
void aihc_program_environment_initialize(void);
int64_t aihc_runtime_environment_initialize(const void *buffer, int64_t length);
/* Write the runtime statistics to the AIHC_RTS_STATS file, once, when the
   environment names one. The generated main calls this when the capability
   halts, and aihc_exit_process calls it before the process exits. */
void aihc_runtime_statistics_report(void);
/* The allocation counters of one unit built with --profile-allocations:
   a name for each info table, a pair of counters for each (the objects and
   the words), and the number of info tables. The unit writes the table, and
   the runtime writes the link and the registered flag. */
typedef struct AihcAllocationTable {
  /* The two words come first, so the layout has no padding on a host of
     32-bit or 64-bit pointers. */
  uint64_t size;
  uint64_t registered;
  const char *const *names;
  uint64_t *counts;
  struct AihcAllocationTable *next;
} AihcAllocationTable;
/* Add the table of a unit to the allocation profile. The code of the unit
   calls it when a counter of the unit counts its first object, so the
   tables of the units that allocate nothing stay out. A second call for the
   same table does nothing. The statistics report writes the tables. */
void aihc_allocation_profile_register(AihcAllocationTable *table);
/* The counters of one unit built with --ticky. The unit gives the number
   of its functions, the name of each, and the bytes of one counter row. The
   runtime writes the other fields at the registration: one row of counters
   for each capability, so that two capabilities do not write the same
   counter. The counters of a row are the entries of each function, in the
   order of the names. See "Ticky counters" in
   docs/native-runtime-objects.md. */
typedef struct AihcTickyTable {
  /* The words come first, so the layout has no padding on a host of 32-bit
     or 64-bit pointers. */
  uint64_t size;
  uint64_t row_bytes;
  uint64_t rows;
  uint64_t registered;
  uint64_t *counts;
  const char *const *names;
  struct AihcTickyTable *next;
} AihcTickyTable;
/* The coverage table of one module of a program built with --coverage. The
   fields before registered have the layout of HpcModuleInfo of the GHC
   runtime, so the hpc package can read the table. The compiler gives the
   name, the number of tick boxes, the hash and the counters. registered is
   zero until the first tick of the module calls aihc_hpc_register. See
   aihc_hpc.c. */
typedef struct AihcHpcModule {
  char *modName;
  uint32_t tickCount;
  uint32_t hashNo;
  uint64_t *tixArr;
  uint8_t from_file;
  struct AihcHpcModule *next;
  uint64_t registered;
} AihcHpcModule;
/* Add the table of a module to the coverage report. A second call for the
   same table does nothing. */
void aihc_hpc_register(AihcHpcModule *module);
/* The first registered coverage table, for Trace.Hpc.Reflect. */
AihcHpcModule *hs_hpc_rootModule(void);
/* The edge counters of a program that `aihc fuzz` built, one byte each, and
   the half of the number of the last counted place. The compiler makes
   numbers of 20 bits. See aihc_fuzz.c. */
#define AIHC_FUZZ_MAP_BYTES (1 << 20)
extern uint8_t aihc_fuzz_map[AIHC_FUZZ_MAP_BYTES];
extern uint64_t aihc_fuzz_previous;
/* A function that aihc_machine_new calls at the end of the start, before it
   makes the first worker thread. It is null in most programs. The fork
   server of aihc_fuzz.c sets it. */
extern void (*aihc_program_start_hook)(void);
/* The first word that the fork server writes. */
#define AIHC_FUZZ_HELLO 0x66757a7a
/* Give the table of a unit its counter rows, and add it to the ticky report.
   The code of the unit calls it when it finds no rows in the table. The
   result is the rows. A second call for the same table only returns them.
   See aihc_ticky.c. */
uint64_t *aihc_ticky_register(AihcCapability *capability,
                              AihcTickyTable *table);
int64_t aihc_program_environment_size(void);
int64_t aihc_program_environment_copy(void *buffer, int64_t capacity);
/* Install an immutable managed byte array without allocation. */
int64_t aihc_program_environment_replace(const void *array, int64_t length);
/* The first program argument that the host gave, or NULL when it gave no
   arguments. withArgs and withProgName do not change it. */
const char *aihc_program_initial_name(void);
int64_t aihc_program_arguments_size(void);
int64_t aihc_program_arguments_copy(void *buffer, int64_t capacity);
/* Install an immutable managed byte array without allocation. */
int64_t aihc_program_arguments_replace(const void *array, int64_t length);
void aihc_set_field(AihcCapability *capability, AihcValue *value,
                    uint64_t index, AihcSlot field);
/* Boxed arrays are contiguous managed objects. GrinAllocate returns their
   storage before initialization. The unchecked wrappers below require a
   reservation and advance the heap pointer themselves.

   The boxed arrays, the mutable references, the stable names, and the byte
   arrays below are defined by the Lir runtime units in
   core-libs/aihc-rts/native. See the "Runtime units" section of docs/lir.md. */
AihcValue *aihc_array_new(AihcCapability *capability, int64_t count,
                          AihcSlot initial);
/* The caller reserves heap for delay creation, transaction creation, and
   transaction writes. These operations and their callees must not collect.
   Aihc.Grin.Primitive defines the maximum slot counts. */
AihcValue *aihc_tvar_delay(AihcCapability *capability, int64_t delay,
                           AihcSlot initial, AihcSlot final);
AihcSlot aihc_tvar_read(AihcCapability *capability, AihcValue *variable);
/* The read of readTVarIO#, outside a transaction. It allocates nothing. */
AihcSlot aihc_tvar_read_io(AihcCapability *capability, AihcValue *variable);
void *aihc_stm_wait_request(AihcCapability *capability);
int64_t aihc_stm_wait_result(AihcCapability *capability, void *request);
uint64_t aihc_stm_begin(AihcCapability *capability);
uint64_t aihc_stm_commit(AihcCapability *capability);
uint64_t aihc_stm_abort(AihcCapability *capability);
uint64_t aihc_stm_active(AihcCapability *capability);
uint64_t aihc_tvar_write(AihcCapability *capability, AihcValue *variable,
                         AihcSlot value);

AihcSlot aihc_array_copy(AihcCapability *capability, AihcValue *source,
                         int64_t source_offset, AihcValue *target,
                         int64_t target_offset, int64_t count);
AihcValue *aihc_mutvar_new(AihcCapability *capability, AihcSlot initial);
/* Stable names are managed records with weak referents and lookup links.
   Consume at most four reserved slots without collection. */
void *aihc_stable_name_make(AihcCapability *capability, AihcValue *value);
/* The runtime calls of weak pointers. See "Weak pointers" in aihc_gc.c.
   aihc_weak_new gives null when the machine has several capabilities, the
   key is not a young mutable object, and an argument is young: the caller
   collects and calls again. Consume at most AIHC_WEAK_WORDS reserved slots
   without collection. */
void *aihc_weak_new(AihcCapability *capability, void *key, void *value,
                    void *finalizer, void *foreign_finalizers,
                    uint64_t has_finalizer);
int64_t aihc_weak_state(void *weak);
void *aihc_weak_read(AihcCapability *capability, void *weak, int64_t field);
/* The previous state, or three when the foreign finalizers are not
   `foreign_finalizers`: the caller then reads them again. */
int64_t aihc_weak_kill(AihcCapability *capability, void *weak,
                       void *foreign_finalizers);
/* One on success, zero when the weak object is not live, two when the
   caller must collect and call again, and three when the foreign
   finalizers are not `expected`: the caller then reads them again. */
int64_t aihc_weak_set_foreign_finalizers(AihcCapability *capability, void *weak,
                                         void *expected, void *finalizers);
int64_t aihc_weak_set_dispatch(AihcCapability *capability, void *action);
int64_t aihc_weak_pending(AihcCapability *capability);
void *aihc_weak_take(AihcCapability *capability);
/* State and allocation helpers used by native code. None of these functions
   transfers control to a generated user function. */
/* Apply `stages` argument groups with `count` slots in total. The function
   must take more groups than the application supplies, or be a partial
   constructor. The result is one partial application. */
AihcValue *aihc_apply_slow(AihcCapability *capability, AihcValue *function,
                           uint64_t stages, uint64_t count,
                           const AihcSlot *arguments, AihcValue **continuation);
/* Consume at most fourteen reserved heap slots without collection. */
/* Consume at most four reserved heap slots without collection. */
const AihcResume *aihc_block_on_blackhole(AihcCapability *capability,
                                          AihcValue *value,
                                          AihcValue *continuation);
/* The updates give the stored value, or NULL when the update is an escape
   whose promotion needs a collection. The caller then runs
   aihc_escape_collect with its roots and updates again. */
AihcValue *aihc_update(AihcCapability *capability, AihcValue *object,
                       AihcValue *value);
AihcValue *aihc_update_blackhole(AihcCapability *capability, AihcValue *object,
                                 AihcValue *value);
/* The collection between the two tries of the update of an update frame. The
   roots are the parent continuation, the thunk, and the result. The result
   is zero when the thunk needs no second try. */
uint64_t aihc_update_collect(AihcCapability *capability, AihcSlot *roots);
/* Delimited continuations. See "Delimited continuations" in
   docs/exceptions.md. A prompt tag is a heap node without fields, compared
   by address. control0# walks the continuation to the nearest prompt frame
   with its tag, records the frames above that prompt in a heap node, and
   resumes by applying the function to that node in the prompt's context.
   Applying the captured continuation copies the recorded frames onto the
   caller's continuation, so a capture can be resumed any number of times. */
/* aihc_prompt_tag.lir defines this operation. The caller reserves one heap
   slot. This operation must not collect. */
AihcValue *aihc_prompt_tag_new(AihcCapability *capability);
const AihcResume *aihc_control0(AihcCapability *capability, AihcValue *tag,
                                AihcValue *function, AihcValue *continuation);
const AihcResume *aihc_continuation_resume(AihcCapability *capability,
                                           AihcValue *captured,
                                           AihcValue *action,
                                           AihcValue *continuation);
const AihcResume *aihc_raise(AihcCapability *capability, AihcValue *exception,
                             AihcValue *continuation);
/* Do a wait again that an asynchronous exception cancelled. The scheduler
   calls it for the resumption AIHC_RESUME_WAIT. */
const AihcResume *aihc_wait_again(AihcCapability *capability, AihcValue *object,
                                  AihcValue *continuation, AihcSlot value,
                                  uint64_t wait);
/* Asynchronous exceptions. See "Asynchronous exceptions" in
   docs/exceptions.md. The mask operations push a restore-mask frame and
   apply the action. These operations do not collect. */
const AihcResume *aihc_mask_async_exceptions(AihcCapability *capability,
                                             AihcValue *action,
                                             AihcValue *continuation);
const AihcResume *aihc_mask_uninterruptible(AihcCapability *capability,
                                            AihcValue *action,
                                            AihcValue *continuation);
const AihcResume *aihc_unmask_async_exceptions(AihcCapability *capability,
                                               AihcValue *action,
                                               AihcValue *continuation);
int64_t aihc_get_masking_state(AihcCapability *capability);
/* The entry of a restore-mask frame, which takes the value of the action. */
const AihcResume *aihc_restore_mask(AihcCapability *capability,
                                    AihcValue *frame, AihcSlot value);
/* killThread#: the caller reserves the words of an MVar waiter. The
   promotion of the exception can collect. */
const AihcResume *aihc_throw_to(AihcCapability *capability, AihcThread *target,
                                AihcValue *exception, AihcValue *continuation);
/* The entry of an AP_STACK thunk, with the continuation of its
   evaluation. */
const AihcResume *aihc_ap_stack_enter(AihcCapability *capability, AihcValue *ap,
                                      AihcValue *continuation);
/* The caller reserves nine heap slots. This operation must not collect. */
AihcSlot aihc_fork(AihcCapability *capability, AihcValue *action);
AihcThread *aihc_my_thread_id(AihcCapability *capability);
uint64_t rts_getThreadId(void *thread);
/* The state of a thread, with the AIHC_BLOCKED_ values: zero for a thread
   that runs or can run. GHC.Conc.Sync.threadStatus decodes the value. */
int64_t aihc_thread_status(AihcCapability *capability, AihcThread *thread);
/* Bind a thread to a new OS thread, as forkOS does. The thread then runs
   only on that OS thread. The result is zero when the host has no
   threads. This operation allocates no heap object. */
int64_t aihc_bind_thread(AihcCapability *capability, AihcThread *thread);
/* One when a thread is bound to an OS thread, and zero otherwise. */
int64_t aihc_thread_bound(AihcCapability *capability, AihcThread *thread);
/* Keep the BlockedIndefinitelyOnMVar exception of base. When no thread can
   run, no IO request is open, and threads wait for MVars, the runtime
   raises this exception in each of these threads, as GHC does. The
   runtime keeps the value of the first call only. The result is one when
   the call keeps the value, and zero when it ignores it. */
int64_t aihc_set_deadlock_exception(AihcCapability *capability,
                                    AihcValue *exception);
void *aihc_mvar_new(AihcCapability *capability);
const AihcResume *aihc_mvar_read(AihcCapability *capability, void *mvar,
                                 AihcValue *continuation);
const AihcResume *aihc_mvar_take(AihcCapability *capability, void *mvar,
                                 AihcValue *continuation);
AihcSlot aihc_mvar_try_take(AihcCapability *capability, void *mvar);
AihcSlot aihc_mvar_try_read(AihcCapability *capability, void *mvar);
uint64_t aihc_mvar_try_put(AihcCapability *capability, void *mvar,
                           AihcSlot value);
const AihcResume *aihc_mvar_put(AihcCapability *capability, void *mvar,
                                AihcSlot value, AihcValue *continuation);
/* noDuplicate#: claim the thunks of the thread, and give up a duplicate
   evaluation. */
const AihcResume *aihc_no_duplicate(AihcCapability *capability,
                                    AihcValue *continuation);
const AihcResume *aihc_yield(AihcCapability *capability,
                             AihcValue *continuation);
const AihcResume *aihc_await_io(AihcCapability *capability, void *request,
                                AihcValue *continuation);
const AihcResume *aihc_thread_done(AihcCapability *capability);
void *aihc_io_stdin(void);
void *aihc_io_stdout(void);
void *aihc_io_stderr(void);
/* The access mode of a descriptor the program already has, numbered as an
   open request numbers its mode, or a negative aihc_io_error. */
int64_t aihc_io_descriptor_mode(int64_t descriptor);
/* An IO handle over a descriptor the program already has, or an open error.
   The host that has no descriptors to adopt reports one. */
void *aihc_io_adopt(AihcCapability *capability, int64_t descriptor,
                    int64_t mode);
int64_t aihc_io_handle_descriptor(void *handle);
/* The position of a handle that the runtime itself keeps, or -1 for a handle
   whose position the operating system keeps in its descriptor. */
int64_t aihc_io_handle_position(void *handle);
/* Move the position that the runtime keeps. This gives 0, or -1 for a handle
   that has no such position. */
int64_t aihc_io_handle_set_position(void *handle, int64_t position);
/* The size of the file of a handle that has a position the runtime keeps.
   This gives -1 for a handle whose size the operating system descriptor
   gives, and a smaller aihc_io_error when the host cannot get the size. */
int64_t aihc_io_handle_size(void *handle);
/* A monotonic clock in nanoseconds, for GHC.Clock. The start point is not
   specified. */
uint64_t aihc_clock_monotonic_ns(void);
/* The era of the heap census -he, with the names of the GHC runtime that
   GHC.Profiling.Eras imports. See docs/aihc-manual/src/developers/
   heap-eras.md. */
void setUserEra(uint64_t era);
uint64_t getUserEra(void);
uint64_t incrementUserEra(uint64_t increment);
/* Free a stable pointer from C, as GHC's HsFFI.h declares it. The stable
   pointer table is a Haskell value, so this only records the pointer. The
   next GHC.Stable.newStablePtr frees each recorded pointer. */
void hs_free_stable_ptr(void *stable_ptr);
/* Give one stable pointer that hs_free_stable_ptr recorded and remove it
   from the record. This gives 0 when the record is empty. */
int64_t aihc_take_freed_stable_ptr(void);
/* Copy a stable pointer from C, as getStablePtr (deRefStablePtr (p)) does
   with GHC's Rts.h. C code cannot read a Haskell value here, so
   deRefStablePtr gives the stable pointer itself, and only getStablePtr
   reads it. getStablePtr gives the same stable pointer and counts one more
   copy of it. A free of a stable pointer with a copy removes one copy. */
void *deRefStablePtr(void *stable_ptr);
void *getStablePtr(void *value);
/* Remove one copy of the stable pointer that getStablePtr made. This gives
   1 when it removed a copy. Then the caller must keep the entry of the
   stable pointer. This gives 0 when the stable pointer has no copy. */
int64_t aihc_stable_ptr_remove_copy(int64_t stable_ptr);
/* Keep the value of each CAF that a later evaluation updates. An engine
   guest calls it, because the engine loads code that can refer to an old
   CAF. */
void aihc_keep_cafs(void);
/* The number of capabilities of the machine, for getNumCapabilities. */
int64_t aihc_capability_count(void);
/* The number of processors of the machine, for getNumProcessors. */
int64_t aihc_processor_count(void);
/* One statistic of the machine for GHC.Stats.getRTSStats. The index is one
   of AihcStatistic. */
uint64_t aihc_rts_statistic(int64_t index);
/* Ask for a collection of the generations up to the given one: zero for
   the nursery, two for a full collection. The schedule collects, so the
   caller then calls yield#. The result is the number of the request. The
   collection is complete when aihc_rts_collection_served gives this number
   or a larger one. System.Mem.performMajorGC uses these functions. */
uint64_t aihc_rts_request_collection(int64_t generation);
/* The largest request number that a finished collection served. */
uint64_t aihc_rts_collection_served(void);
int64_t aihc_io_open_result_error(void *result);
int64_t aihc_io_close(void *handle);
int64_t aihc_errno_get(void);
int64_t aihc_errno_set(int64_t value);
int64_t aihc_memory_write_byte(void *buffer, int64_t offset, int64_t value);
int64_t aihc_memory_read_byte(const void *buffer, int64_t offset);
_Noreturn int64_t aihc_io_raise_error(int64_t error);
uint64_t aihc_byte_array_copy_to_addr(void *opaque_array, int64_t offset,
                                      void *destination, int64_t length);
uint64_t aihc_byte_array_compare(void *opaque_left, int64_t left_offset,
                                 void *opaque_right, int64_t right_offset,
                                 int64_t length);
/* Byte arrays consume prior reservations and cannot collect.
   Size helpers include descriptor, payload, padding, and pinned metadata.
   Freeze and thaw preserve the representation. */
/* The slots of a boxed array of count elements: the header, the length, and
   the elements. A negative count or one whose slots cannot fit the address
   space stops the program. The caller reserves these slots before the
   allocation. */
uint64_t aihc_array_words(int64_t count);
uint64_t aihc_byte_array_words(int64_t size, uint64_t pinned,
                               int64_t alignment);
uint64_t aihc_byte_array_resize_words(void *array, int64_t size);
/* The payload alignment that a resize of an array keeps. */
uint64_t aihc_byte_array_alignment(void *array);
/* Zero for a movable array, and the payload alignment of a pinned array:
   the pinned operand of aihc_heap_allocate for a copy of the array. */
uint64_t aihc_byte_array_pin(void *array);
void *aihc_byte_array_new(AihcCapability *capability, int64_t size);
void *aihc_byte_array_new_pinned(AihcCapability *capability, int64_t size);
void *aihc_byte_array_new_aligned_pinned(AihcCapability *capability,
                                         int64_t size, int64_t alignment);
uint64_t aihc_byte_array_is_pinned(void *array);
void *aihc_byte_array_contents(void *array);
uint64_t aihc_byte_array_shrink(void *array, int64_t size);
void *aihc_byte_array_resize(AihcCapability *capability, void *array,
                             int64_t size);
uint64_t aihc_byte_array_get_size(void *array);
uint64_t aihc_byte_array_copy_from_addr(void *source, void *array,
                                        int64_t offset, int64_t length);
uint64_t aihc_byte_array_fetch_add_word(void *array, int64_t index,
                                        uint64_t value);
uint64_t aihc_byte_array_fetch_sub_word(void *array, int64_t index,
                                        uint64_t value);
uint64_t aihc_byte_array_fetch_and_word(void *array, int64_t index,
                                        uint64_t value);
uint64_t aihc_byte_array_fetch_nand_word(void *array, int64_t index,
                                         uint64_t value);
uint64_t aihc_byte_array_fetch_or_word(void *array, int64_t index,
                                       uint64_t value);
uint64_t aihc_byte_array_fetch_xor_word(void *array, int64_t index,
                                        uint64_t value);
uint64_t aihc_byte_array_compare_and_swap_word(void *array, int64_t index,
                                               uint64_t expected,
                                               uint64_t replacement);
uint64_t aihc_byte_array_copy(void *source, int64_t source_offset,
                              void *destination, int64_t destination_offset,
                              int64_t length);
uint64_t aihc_byte_array_set(void *array, int64_t offset, int64_t length,
                             uint64_t value);
void *aihc_io_submit_read(AihcCapability *capability, void *handle,
                          void *buffer, int64_t offset, int64_t length);
void *aihc_io_submit_write(AihcCapability *capability, void *handle,
                           void *buffer, int64_t offset, int64_t length);
void *aihc_io_submit_open(AihcCapability *capability, void *path,
                          int64_t length, int64_t mode);
void *aihc_io_submit_wait(AihcCapability *capability, void *handle,
                          int64_t output, int64_t milliseconds);
int64_t aihc_io_take_result(void *request);
void *aihc_io_take_open_result(void *request);
void aihc_set_thread_done_continuation(AihcCapability *capability,
                                       AihcValue *thread_done_continuation);
void aihc_set_exit_status(AihcCapability *capability, int64_t status);
int64_t aihc_get_exit_status(const AihcCapability *capability);
_Noreturn void aihc_exit_process(int64_t status);
AihcEntry aihc_halt(AihcCapability *capability);
/* Signals. The C signal handler of the host records each delivery, and
   the scheduler of the dispatch capability starts one thread for each
   delivery. The thread runs the dispatch action of base, which takes one
   delivery with aihc_signal_take. */
/* Record a delivery of a signal, with a copy of its siginfo_t (or null).
   The host signal handler calls this function, thus it uses only atomic
   operations and a write to a wake-up descriptor. */
void aihc_signal_record(int signal_number, const void *info, uint64_t size);
/* Keep the dispatch action and wake its capability at each later
   delivery. Only the first call has an effect. The result is one when the
   runtime keeps the action, and zero otherwise. A host without signals
   gives zero. */
int64_t aihc_signal_set_dispatch(AihcCapability *capability, AihcValue *action);
/* Take one recorded delivery. The result is the signal number, or -1 when
   no delivery waits. *info gets a malloc buffer of AIHC_SIGNAL_INFO_BYTES
   bytes with the siginfo_t of the delivery. The caller frees it. */
int64_t aihc_signal_take(void **info);
#define AIHC_SIGNAL_INFO_BYTES 128
/* End the process with the default action of a signal, as GHC's
   shutdownHaskellAndSignal does. A host without signals returns. */
void aihc_exit_by_signal(int64_t signal_number);
/* The entry points of GHC's RTS API that package C code calls, declared for
   it by the Rts.h that Aihc.Hackage.Headers writes. Their names are GHC's,
   because the callers are not aihc's to rename. */
void startTimer(void);
void stopTimer(void);
void blockUserSignals(void);
void unblockUserSignals(void);
int rtsSupportsBoundThreads(void);
/* The unix package imports these three functions. getProgArgv gives the
   program arguments, with the program name first, as a C vector.
   forkProcess fails with ENOSYS. The POSIX host defines rtsTimerSignal: it
   gives SIGVTALRM, as GHC does. WASI has no signals, and unix does not build
   for WASI, so the WASI host does not define it. */
void getProgArgv(int *argc, char **argv[]);
int forkProcess(void *entry);
int rtsTimerSignal(void);
/* System.Posix.Signals sets the default or ignore action of a signal through
   stg_sig_install and reads or writes nocldstop. Each host defines
   stg_sig_install, and aihc_runtime.c defines nocldstop. */
int stg_sig_install(int signal_number, int action, void *mask);
extern int64_t nocldstop;
#endif
