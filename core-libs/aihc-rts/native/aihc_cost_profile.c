/* The cost-centre profiler of a program built with --profile. See
   "Cost-centre profile" in docs/native-runtime-objects.md.

   Each function of each unit has a late cost centre: a descriptor that the
   lowering emits after the optimization of the unit. At its entry, a
   function stores its continuation and then its descriptor in the
   capability. The info table of each function object names the descriptor
   of its function after the byte fields, so a continuation frame names the
   cost centre of the function that it returns to.

   Two kinds of sample read the stack of the running thread:

   - A time sample. A SIGPROF timer interrupts each
     thread of the program at an interval of its CPU time.
   - An allocation sample. A refill of the nursery takes one when the
     capability allocated the sample interval since its last sample. The
     sample gives all of those bytes to the stack of the refill.

   A sample walks the continuation frames from the continuation of the
   running function to the bottom of the stack. The cost centres of the
   frames, from the bottom to the running function, are the cost-centre
   stack of the sample. As in GHC, a cost centre that is already in the
   stack does not go on it again: the stack goes back to that cost centre.
   Thus a recursion does not make a deeper stack.

   Each OS thread adds its samples to its own tree of cost-centre stacks,
   so the samples of two capabilities never write the same memory. At exit,
   the profiler adds the trees of all threads into one, and writes the
   report in the format of a GHC .prof file and the time samples as folded
   stacks. */

/* sigaction and setitimer need a POSIX feature level under -std=c11 on
   glibc, and SA_RESTART needs the native set as well. See
   aihc_host_posix.c. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _POSIX_C_SOURCE 200809L
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DEFAULT_SOURCE
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DARWIN_C_SOURCE

#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/time.h>
#include <time.h>

#ifdef __APPLE__
#include <libproc.h>
#include <mach/mach.h>
#include <unistd.h>
#endif

/* The update frame that aihc_lir_eval pushes. It is the only frame that the
   runtime units push, so it is not in the info tables of the program. */
extern const AihcInfo aihc_lir_cps_update_info;

/* The frames that a sample reads. A deeper stack loses its bottom frames,
   and the stack of the sample then starts with a truncation cost centre.
   A deep recursion of one function gives a deep stack, so the limit is
   large, and each tree has its own path buffer for the walk. */
#define AIHC_COST_MAX_FRAMES ((size_t)1 << 16)
/* The default nodes of the tree of one thread: 40 MiB of address space.
   The host gives pages only when a sample writes them. AIHC_PROFILE_STACKS
   sets a different number, from 1 to AIHC_COST_LIMIT_NODES. */
#define AIHC_COST_DEFAULT_NODES ((uint32_t)1 << 20)
#define AIHC_COST_LIMIT_NODES ((uint32_t)1 << 28)
/* The slots of the position table of one tree: a power of two that is more
   than twice the cost centres of the longest path. */
#define AIHC_COST_POSITION_SLOTS ((uint32_t)1 << 18)
/* The slots of the cache of info tables of one tree: a power of two. */
#define AIHC_COST_INFO_SLOTS ((uint32_t)1 << 12)
/* The slots of the flat table of one tree: a power of two. The table holds
   at most half as many cost centres. */
#define AIHC_COST_FLAT_SLOTS ((uint32_t)1 << 18)
#define AIHC_COST_DEFAULT_ALLOCATION_BYTES ((uint64_t)256 << 10)
#define AIHC_COST_DEFAULT_INTERVAL_US 1000
/* The readable segments of the image that the profiler examines. */
#define AIHC_COST_MAX_RANGES 32

/* The cost centres that do not belong to a function. */
static const AihcCostCentre aihc_cost_main = {AIHC_COST_CENTRE_MAGIC, "MAIN",
                                              "MAIN", "<built-in>"};
static const AihcCostCentre aihc_cost_collection = {
    AIHC_COST_CENTRE_MAGIC, "[collection]", "<runtime>", "<built-in>"};
static const AihcCostCentre aihc_cost_runtime = {
    AIHC_COST_CENTRE_MAGIC, "[runtime]", "<runtime>", "<built-in>"};
static const AihcCostCentre aihc_cost_truncated = {
    AIHC_COST_CENTRE_MAGIC, "[truncated]", "<runtime>", "<built-in>"};

/* One cost-centre stack: a cost centre and the stack below it. Node zero
   is MAIN, the bottom of every stack. A parent always has a smaller index
   than its children. */
typedef struct {
  const AihcCostCentre *centre;
  uint32_t parent;
  uint64_t ticks;
  uint64_t bytes;
  uint64_t instructions;
} AihcCostNode;

/* The position of a cost centre in the stack of the sample that adds its
   costs. A slot with a different generation is empty. */
typedef struct {
  const AihcCostCentre *centre;
  uint32_t generation;
  uint32_t position;
} AihcCostPosition;

/* What the profiler knows about an info table. The image does not change,
   so the result for an address stays correct. A slot with address zero is
   empty. */
typedef struct {
  uintptr_t info;
  const AihcCostCentre *centre;
  int frame;
} AihcCostInfoSlot;

/* The costs of the samples of one running cost centre. A slot with no
   cost centre is empty. */
typedef struct {
  const AihcCostCentre *centre;
  uint64_t ticks;
  uint64_t bytes;
  uint64_t instructions;
} AihcCostFlat;

typedef struct AihcCostTree {
  AihcCostNode *nodes;
  /* Open addressing by parent and cost centre: the index of a node plus
     one, or zero for an empty slot. */
  uint32_t *table;
  uint32_t table_slots;
  /* The cost centres of the sample that the thread takes. */
  const AihcCostCentre **path;
  /* The nodes of the stack of the sample, from MAIN at position zero. */
  uint32_t *stack;
  /* The positions of the cost centres of the stack. They replace a search
     of the ancestors of a node for each cost centre of a path. */
  AihcCostPosition *positions;
  uint32_t generation;
  AihcCostInfoSlot *infos;
  uint32_t node_count;
  /* Nonzero while the thread adds a sample. A signal that interrupts a
     sample keeps its ticks in pending_ticks, and the sample takes them. */
  volatile sig_atomic_t busy;
  /* The intervals of CPU time that the thread used and that no sample has
     taken yet. The timer adds to it, and a sample takes all of it. */
  uint64_t pending_ticks;
  uint64_t pending_instructions;
  /* The samples that went to a shorter stack because the tree was full,
     and their costs. */
  uint64_t incomplete_samples;
  uint64_t incomplete_ticks;
  uint64_t incomplete_bytes;
  /* The costs of each running cost centre. They stay correct when the
     tree is full. flat_full is nonzero when a cost centre did not go into
     the table. */
  AihcCostFlat *flat;
  uint32_t flat_count;
  int flat_full;
#ifndef __APPLE__
  /* The CPU time of the thread at the last signal, and the CPU time that
     is less than one interval, in nanoseconds. */
  uint64_t cpu_seen_ns;
  uint64_t cpu_credit_ns;
#endif
  struct AihcCostTree *next;
} AihcCostTree;

static uintptr_t aihc_cost_range_starts[AIHC_COST_MAX_RANGES];
static uintptr_t aihc_cost_range_ends[AIHC_COST_MAX_RANGES];
static size_t aihc_cost_range_count;

static pthread_mutex_t aihc_cost_trees_lock = PTHREAD_MUTEX_INITIALIZER;
static AihcCostTree *aihc_cost_trees;
static _Thread_local AihcCostTree *aihc_cost_tree;
static _Thread_local AihcCapability *aihc_cost_capability;

/* Nonzero from the start of the profiler to the start of its report. */
static int aihc_cost_running;
static long aihc_cost_interval_us;
static uint32_t aihc_cost_max_nodes = AIHC_COST_DEFAULT_NODES;
static uint64_t aihc_cost_allocation_bytes;
static AihcMachine *aihc_cost_machine;
static uint64_t aihc_cost_unbound;
#if defined(__APPLE__) && defined(__aarch64__)
#define AIHC_COST_HAS_INSTRUCTION_COUNTER 1
#else
#define AIHC_COST_HAS_INSTRUCTION_COUNTER 0
#endif
/* The timer owns these values until it stops. */
static int aihc_cost_instruction_available = AIHC_COST_HAS_INSTRUCTION_COUNTER;
static uint64_t aihc_cost_instruction_total;

/* Whether the image holds the complete range. Only an address in the image
   is safe to read when the profiler does not know what it is. */
static int aihc_cost_in_image(uintptr_t address, size_t size) {
  for (size_t index = 0; index < aihc_cost_range_count; ++index) {
    uintptr_t start = aihc_cost_range_starts[index];
    uintptr_t end = aihc_cost_range_ends[index];
    if (address >= start && address < end && size <= end - address) {
      return 1;
    }
  }
  return 0;
}

/* The descriptor at an address, or NULL when the address does not hold
   one. */
static const AihcCostCentre *aihc_cost_descriptor(uintptr_t address) {
  if ((address & (sizeof(uint64_t) - 1)) != 0 ||
      !aihc_cost_in_image(address, sizeof(AihcCostCentre))) {
    return NULL;
  }
  const AihcCostCentre *centre = (const AihcCostCentre *)address;
  return centre->magic == AIHC_COST_CENTRE_MAGIC ? centre : NULL;
}

/* The cost centre that an info table names, or NULL. Only the table of a
   function object of a unit built with --profile names one, after the
   byte fields. A table with a next stage has that word there instead. */
static const AihcCostCentre *aihc_cost_info_centre(uintptr_t info) {
  if ((info & (sizeof(uintptr_t) - 1)) != 0 ||
      !aihc_cost_in_image(info, sizeof(AihcInfo) + sizeof(uintptr_t))) {
    return NULL;
  }
  const AihcInfo *table = (const AihcInfo *)info;
  if (table->object_kind == AIHC_OBJECT_PARTIAL_CONSTRUCTOR ||
      (table->object_kind == AIHC_OBJECT_CLOSURE &&
       table->remaining_arity >= 2)) {
    return NULL;
  }
  return aihc_cost_descriptor(*(const uintptr_t *)(info + sizeof(AihcInfo)));
}

/* The info table at an address, from the cache of the tree. The result is
   nonzero when the address holds the info table of a frame. The centre is
   the cost centre that the table names, or NULL. */
static int aihc_cost_info(AihcCostTree *tree, uintptr_t info,
                          const AihcCostCentre **centre) {
  if (info == 0) {
    *centre = NULL;
    return 0;
  }
  uintptr_t hash = (info >> 3) ^ (info >> 15);
  AihcCostInfoSlot *slot = &tree->infos[hash & (AIHC_COST_INFO_SLOTS - 1)];
  if (slot->info != info) {
    int frame = aihc_cost_in_image(info, sizeof(AihcInfo)) &&
                ((const AihcInfo *)info)->frame_kind != AIHC_FRAME_NONE;
    *slot = (AihcCostInfoSlot){
        .info = info, .centre = aihc_cost_info_centre(info), .frame = frame};
  }
  *centre = slot->centre;
  return slot->frame;
}

/* The cost centre of the thunk of an update frame, or NULL. A collection
   can move the thunk, so the caller does not read it in a collection. */
static const AihcCostCentre *aihc_cost_thunk_centre(AihcCostTree *tree,
                                                    uintptr_t thunk) {
  if ((thunk & (sizeof(AihcSlot) - 1)) != 0) {
    return NULL;
  }
  AihcRegionKind kind = aihc_region_kind((const void *)thunk);
  if (kind == AIHC_REGION_OUTSIDE || kind == AIHC_REGION_STACK) {
    if (!aihc_cost_in_image(thunk, sizeof(AihcValue))) {
      return NULL;
    }
  }
  AihcSlot header = ((const AihcValue *)thunk)->header;
  if (aihc_header_is_tag_word(header) &&
      header >> AIHC_HEADER_NUMBER_SHIFT > (uintptr_t)aihc_program_infos[0]) {
    return NULL;
  }
  uintptr_t info = (uintptr_t)aihc_header_info_table(header);
  const AihcCostCentre *centre = NULL;
  (void)aihc_cost_info(tree, info, &centre);
  return centre;
}

/* Write the cost centres of the stack of the capability, from the running
   function to the bottom frame, and give their number. The walk stops at a
   frame that it cannot read. */
static size_t aihc_cost_walk(AihcCostTree *tree,
                             const AihcCapability *capability) {
  const AihcCostCentre **path = tree->path;
  size_t length = 0;
  int collecting = capability->profile_collecting != 0;
  if (collecting) {
    path[length++] = &aihc_cost_collection;
  }
  const AihcCostCentre *running =
      aihc_cost_descriptor((uintptr_t)capability->profile_code);
  path[length++] = running != NULL ? running : &aihc_cost_runtime;
  const AihcValue *frame = capability->profile_frame;
  size_t frames = 0;
  while (frame != NULL) {
    if (((uintptr_t)frame & (sizeof(AihcSlot) - 1)) != 0 ||
        aihc_region_kind(frame) != AIHC_REGION_STACK) {
      break;
    }
    if (frames == AIHC_COST_MAX_FRAMES) {
      path[length++] = &aihc_cost_truncated;
      break;
    }
    ++frames;
#if defined(AIHC_FRAME_CODE)
    if (!aihc_cost_in_image((uintptr_t)(frame->header & ~AIHC_FRAME_PROCESSED) -
                                sizeof(int32_t),
                            sizeof(int32_t))) {
      break;
    }
#endif
    uintptr_t info = (uintptr_t)aihc_frame_info_table(frame);
    const AihcCostCentre *centre = NULL;
    if (!aihc_cost_info(tree, info, &centre)) {
      break;
    }
    if (info == (uintptr_t)&aihc_lir_cps_update_info) {
      centre = collecting
                   ? NULL
                   : aihc_cost_thunk_centre(tree, (uintptr_t)frame->fields[1]);
    }
    /* The frames of one function often follow each other. */
    if (centre != NULL && centre != path[length - 1]) {
      path[length++] = centre;
    }
    frame = (const AihcValue *)(uintptr_t)frame->fields[0];
  }
  return length;
}

/* The full hash. Each table masks it to its own size. */
static uint32_t aihc_cost_hash(uint32_t parent, const AihcCostCentre *centre) {
  uint64_t key = ((uint64_t)(uintptr_t)centre >> 3) ^
                 ((uint64_t)parent * UINT64_C(0x9e3779b97f4a7c15));
  key ^= key >> 29;
  key *= UINT64_C(0xbf58476d1ce4e5b9);
  key ^= key >> 32;
  return (uint32_t)key;
}

/* The child of a node for a cost centre, made when it is new. The result
   is AIHC_COST_LIMIT_NODES when the tree is full. */
static uint32_t aihc_cost_child(AihcCostTree *tree, uint32_t parent,
                                const AihcCostCentre *centre) {
  uint32_t mask = tree->table_slots - 1;
  uint32_t slot = aihc_cost_hash(parent, centre) & mask;
  for (;;) {
    uint32_t entry = tree->table[slot];
    if (entry == 0) {
      break;
    }
    const AihcCostNode *node = &tree->nodes[entry - 1];
    if (node->parent == parent && node->centre == centre) {
      return entry - 1;
    }
    slot = (slot + 1) & mask;
  }
  if (tree->node_count == aihc_cost_max_nodes) {
    return AIHC_COST_LIMIT_NODES;
  }
  uint32_t index = tree->node_count++;
  tree->nodes[index] = (AihcCostNode){
      .centre = centre, .parent = parent, .ticks = 0, .bytes = 0};
  tree->table[slot] = index + 1;
  return index;
}

/* The slot of a cost centre in the position table of the current
   generation. The slot is empty when the cost centre is not in it. */
static AihcCostPosition *aihc_cost_position(AihcCostTree *tree,
                                            const AihcCostCentre *centre) {
  uint32_t mask = AIHC_COST_POSITION_SLOTS - 1;
  uint32_t slot = aihc_cost_hash(0, centre) & mask;
  for (;;) {
    AihcCostPosition *entry = &tree->positions[slot];
    if (entry->generation != tree->generation || entry->centre == centre) {
      return entry;
    }
    slot = (slot + 1) & mask;
  }
}

/* Add the costs of a sample to its running cost centre in the flat table.
   The running cost centre is the top of the stack of the sample, also when
   the stack is incomplete. */
static void aihc_cost_add_flat(AihcCostTree *tree, const AihcCostCentre *centre,
                               uint64_t ticks, uint64_t bytes,
                               uint64_t instructions) {
  uint32_t mask = AIHC_COST_FLAT_SLOTS - 1;
  uint32_t slot = aihc_cost_hash(0, centre) & mask;
  for (;;) {
    AihcCostFlat *entry = &tree->flat[slot];
    if (entry->centre == centre) {
      entry->ticks += ticks;
      entry->bytes += bytes;
      entry->instructions += instructions;
      return;
    }
    if (entry->centre == NULL) {
      if (tree->flat_count == AIHC_COST_FLAT_SLOTS / 2) {
        tree->flat_full = 1;
        return;
      }
      ++tree->flat_count;
      *entry = (AihcCostFlat){.centre = centre,
                              .ticks = ticks,
                              .bytes = bytes,
                              .instructions = instructions};
      return;
    }
    slot = (slot + 1) & mask;
  }
}

/* Add the costs to the stack of a path. The path goes from the running
   function to the bottom frame.

   A cost centre already in the stack takes the stack back to it. The
   position table gives the position of each cost centre in the stack of
   the sample. A position above the top of the stack, or a position that
   now holds a different cost centre, is from a part of the stack that a
   cost centre took away. That cost centre is then not in the stack. Each
   cost centre is in the stack once at most, so its last position is the
   only one that can be correct.

   When the tree is full, the costs go to the deepest stack of the path that
   is in the tree. The report gives these costs as incomplete. */
static void aihc_cost_add(AihcCostTree *tree, size_t length, uint64_t ticks,
                          uint64_t bytes, uint64_t instructions) {
  if (++tree->generation == 0) {
    memset(tree->positions, 0,
           AIHC_COST_POSITION_SLOTS * sizeof(AihcCostPosition));
    tree->generation = 1;
  }
  uint32_t top = 0;
  tree->stack[0] = 0;
  for (size_t index = length; index > 0; --index) {
    const AihcCostCentre *centre = tree->path[index - 1];
    AihcCostPosition *entry = aihc_cost_position(tree, centre);
    if (entry->generation == tree->generation && entry->position <= top &&
        tree->nodes[tree->stack[entry->position]].centre == centre) {
      top = entry->position;
      continue;
    }
    uint32_t child = aihc_cost_child(tree, tree->stack[top], centre);
    if (child == AIHC_COST_LIMIT_NODES) {
      ++tree->incomplete_samples;
      tree->incomplete_ticks += ticks;
      tree->incomplete_bytes += bytes;
      break;
    }
    tree->stack[++top] = child;
    *entry = (AihcCostPosition){
        .centre = centre, .generation = tree->generation, .position = top};
  }
  uint32_t node = tree->stack[top];
  tree->nodes[node].ticks += ticks;
  tree->nodes[node].bytes += bytes;
  tree->nodes[node].instructions += instructions;
  if (length > 0) {
    aihc_cost_add_flat(tree, tree->path[0], ticks, bytes, instructions);
  }
}

/* Walk the stack of the capability and add the costs to the tree of the
   calling thread. The sample also takes the pending ticks of the thread.
   A signal that comes while busy is set does not sample. It only adds to
   the pending ticks, and this sample or the next one takes them. These
   ticks are in the runtime code of the stack that this sample walks. */
static void aihc_cost_sample(AihcCostTree *tree,
                             const AihcCapability *capability, uint64_t bytes) {
  tree->busy = 1;
  __atomic_signal_fence(__ATOMIC_SEQ_CST);
  size_t length = aihc_cost_walk(tree, capability);
  uint64_t ticks =
      __atomic_exchange_n(&tree->pending_ticks, 0, __ATOMIC_RELAXED);
  uint64_t instructions = AIHC_COST_HAS_INSTRUCTION_COUNTER
                              ? __atomic_exchange_n(&tree->pending_instructions,
                                                    0, __ATOMIC_RELAXED)
                              : 0;
  if (ticks != 0 || bytes != 0 || instructions != 0) {
    aihc_cost_add(tree, length, ticks, bytes, instructions);
  }
  __atomic_signal_fence(__ATOMIC_SEQ_CST);
  tree->busy = 0;
}

#ifndef __APPLE__
/* The CPU time of the calling thread in nanoseconds. clock_gettime is safe
   in a signal handler. */
static uint64_t aihc_cost_thread_cpu_ns(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_THREAD_CPUTIME_ID, &now) != 0) {
    return 0;
  }
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}
#endif

/* Add the ticks of one SIGPROF signal to the pending ticks of the thread.
   On macOS the sampler thread adds the ticks before it sends the signal,
   because one signal can stand for more than one interval.

   Elsewhere, the kernel examines the timer only at a clock tick of the
   kernel. A kernel with 250 ticks each second thus sends at most one signal
   each 4 ms, and a signal stands for four intervals of 1 ms. Thus the
   signal adds the full intervals of CPU time that the thread used since its
   last signal, and keeps the remainder for the next signal. The handler
   blocks SIGPROF, so only one signal of a thread changes these values. */
static void aihc_cost_signal_ticks(AihcCostTree *tree) {
#ifdef __APPLE__
  (void)tree;
#else
  uint64_t now = aihc_cost_thread_cpu_ns();
  if (now > tree->cpu_seen_ns) {
    tree->cpu_credit_ns += now - tree->cpu_seen_ns;
    tree->cpu_seen_ns = now;
  }
  uint64_t interval_ns = (uint64_t)aihc_cost_interval_us * UINT64_C(1000);
  uint64_t ticks = tree->cpu_credit_ns / interval_ns;
  tree->cpu_credit_ns %= interval_ns;
  if (ticks != 0) {
    __atomic_add_fetch(&tree->pending_ticks, ticks, __ATOMIC_RELAXED);
  }
#endif
}

static void aihc_cost_signal(int signal_number, siginfo_t *signal_info,
                             void *context) {
  (void)signal_number;
  (void)signal_info;
  (void)context;
  int saved_errno = errno;
  AihcCostTree *tree = aihc_cost_tree;
  AihcCapability *capability = aihc_cost_capability;
  if (tree == NULL) {
    __atomic_add_fetch(&aihc_cost_unbound, 1, __ATOMIC_RELAXED);
  } else if (capability == NULL ||
             !__atomic_load_n(&aihc_cost_running, __ATOMIC_ACQUIRE)) {
    aihc_cost_signal_ticks(tree);
    __atomic_add_fetch(
        &aihc_cost_unbound,
        __atomic_exchange_n(&tree->pending_ticks, 0, __ATOMIC_RELAXED),
        __ATOMIC_RELAXED);
  } else {
    aihc_cost_signal_ticks(tree);
    if (!tree->busy) {
      aihc_cost_sample(tree, capability, 0);
    }
  }
  errno = saved_errno;
}

/* The bytes that the capability has allocated. */
static uint64_t aihc_cost_allocated(const AihcCapability *capability) {
  return capability->heap_allocated_bytes +
         (uint64_t)(capability->heap_next - capability->heap_alloc_base);
}

static void aihc_cost_allocation(AihcCapability *capability) {
  AihcCostTree *tree = aihc_cost_tree;
  if (tree == NULL || !__atomic_load_n(&aihc_cost_running, __ATOMIC_ACQUIRE)) {
    return;
  }
  uint64_t allocated = aihc_cost_allocated(capability);
  if (allocated < capability->profile_allocated) {
    capability->profile_allocated = allocated;
    return;
  }
  uint64_t bytes = allocated - capability->profile_allocated;
  if (bytes < aihc_cost_allocation_bytes) {
    return;
  }
  capability->profile_allocated = allocated;
  aihc_cost_sample(tree, capability, bytes);
}

/* The timer that sends SIGPROF to each thread of the program that used an
   interval of CPU time. */

#ifdef __APPLE__
/* macOS examines the ITIMER_PROF timer of a thread only when the thread
   goes into the kernel. Compiled code that only calculates seldom goes into
   the kernel, but a collection does at each page fault. Thus the kernel
   kept an expired timer until the next collection. The samples in
   collections were more than twenty times the collection time.

   Thus a sampler thread sends the signals. At each interval of wall-clock
   time, it reads the CPU time of each thread of the program. It sends
   SIGPROF to each thread that used an interval of CPU time since its last
   signal. The kernel interrupts a running thread at once for a signal from
   another thread.

   A wake of the sampler often comes much later than the interval, and a
   signal that is pending already does not go to the thread again. Thus one
   signal can stand for more than one interval. The sampler adds the number
   of full intervals to the pending ticks of the thread before it sends the
   signal, and the sample takes all of the pending ticks. Thus the ticks
   are equal to the CPU time of the threads, also when the sampler is late. */

typedef struct {
  pthread_t thread;
  thread_act_t port;
  AihcCostTree *tree;
  /* The CPU time of the thread at the last wake, in microseconds. */
  uint64_t used_us;
  /* The CPU time since the last signal, in microseconds. */
  uint64_t credit_us;
  uint64_t thread_id;
  uint64_t instructions;
} AihcCostThread;

static pthread_mutex_t aihc_cost_timer_threads_lock = PTHREAD_MUTEX_INITIALIZER;
static AihcCostThread *aihc_cost_timer_threads;
static size_t aihc_cost_timer_thread_count;
static size_t aihc_cost_timer_thread_capacity;
static int aihc_cost_timer_active;
static int aihc_cost_timer_stopping;
static uint64_t aihc_cost_timer_interval_us;
static pthread_t aihc_cost_timer_sampler;

/* The user and system CPU time of a thread, in microseconds. */
static int aihc_cost_timer_thread_time(thread_act_t port, uint64_t *used_us) {
  thread_basic_info_data_t info;
  mach_msg_type_number_t count = THREAD_BASIC_INFO_COUNT;
  if (thread_info(port, THREAD_BASIC_INFO, (thread_info_t)&info, &count) !=
      KERN_SUCCESS) {
    return 0;
  }
  *used_us =
      ((uint64_t)info.user_time.seconds + (uint64_t)info.system_time.seconds) *
          UINT64_C(1000000) +
      (uint64_t)info.user_time.microseconds +
      (uint64_t)info.system_time.microseconds;
  return 1;
}

/* XNU defines PROC_PIDTHREADCOUNTS in bsd/sys/proc_info_private.h.
   The public SDK declares proc_pidinfo but omits this request and its result.
   Each CPU level gives instructions, cycles, user time, system time and energy.
 */
static int aihc_cost_thread_instructions(uint64_t thread_id, uint64_t *value) {
  enum { thread_counts_request = 34, max_levels = 8 };
  struct {
    uint16_t levels;
    uint16_t reserved16;
    uint32_t reserved32;
    uint64_t counts[max_levels][5];
  } result = {0};
  int size = proc_pidinfo(getpid(), thread_counts_request, thread_id, &result,
                          sizeof(result));
  if (result.levels == 0 || result.levels > max_levels ||
      size !=
          (int)(sizeof(uint64_t) + result.levels * sizeof(result.counts[0]))) {
    return 0;
  }
  *value = 0;
  for (size_t i = 0; i < result.levels; ++i) {
    *value += result.counts[i][0];
  }
  return *value != 0;
}

/* At shutdown, keep the final interval in the total without a stack estimate.
 */
static void aihc_cost_read_interval(AihcCostThread *thread, int sample) {
  if (!aihc_cost_instruction_available) {
    return;
  }
  uint64_t value = 0;
  if (!aihc_cost_thread_instructions(thread->thread_id, &value)) {
    aihc_cost_instruction_available = 0;
    return;
  }
  /* A remote read can precede the last read on the thread itself. */
  if (value >= thread->instructions) {
    uint64_t delta = value - thread->instructions;
    thread->instructions = value;
    aihc_cost_instruction_total += delta;
    if (sample) {
      __atomic_add_fetch(&thread->tree->pending_instructions, delta,
                         __ATOMIC_RELAXED);
    }
  }
}

/* Add the calling thread to the threads that the sampler interrupts. */
static void aihc_cost_timer_add_thread(void) {
  if (!aihc_cost_timer_active) {
    return;
  }
  thread_act_t port = pthread_mach_thread_np(pthread_self());
  uint64_t used_us = 0;
  (void)aihc_cost_timer_thread_time(port, &used_us);
  pthread_mutex_lock(&aihc_cost_timer_threads_lock);
  if (__atomic_load_n(&aihc_cost_timer_stopping, __ATOMIC_ACQUIRE)) {
    pthread_mutex_unlock(&aihc_cost_timer_threads_lock);
    return;
  }
  if (aihc_cost_timer_thread_count == aihc_cost_timer_thread_capacity) {
    size_t capacity = aihc_cost_timer_thread_capacity == 0
                          ? 8
                          : 2 * aihc_cost_timer_thread_capacity;
    AihcCostThread *threads =
        realloc(aihc_cost_timer_threads, capacity * sizeof(AihcCostThread));
    if (threads == NULL) {
      aihc_fail("out of memory");
    }
    aihc_cost_timer_threads = threads;
    aihc_cost_timer_thread_capacity = capacity;
  }
  AihcCostThread *entry =
      &aihc_cost_timer_threads[aihc_cost_timer_thread_count++];
  *entry = (AihcCostThread){.thread = pthread_self(),
                            .port = port,
                            .tree = aihc_cost_tree,
                            .used_us = used_us};
  if (aihc_cost_instruction_available &&
      (pthread_threadid_np(NULL, &entry->thread_id) != 0 ||
       !aihc_cost_thread_instructions(entry->thread_id,
                                      &entry->instructions))) {
    aihc_cost_instruction_available = 0;
  }
  pthread_mutex_unlock(&aihc_cost_timer_threads_lock);
}

static void *aihc_cost_timer_sampler_main(void *argument) {
  (void)argument;
  uint64_t interval = aihc_cost_timer_interval_us;
  struct timespec pause = {.tv_sec = (time_t)(interval / 1000000),
                           .tv_nsec = (long)(interval % 1000000) * 1000};
  while (!__atomic_load_n(&aihc_cost_timer_stopping, __ATOMIC_ACQUIRE)) {
    nanosleep(&pause, NULL);
    pthread_mutex_lock(&aihc_cost_timer_threads_lock);
    for (size_t index = 0; index < aihc_cost_timer_thread_count; ++index) {
      AihcCostThread *each = &aihc_cost_timer_threads[index];
      uint64_t used_us;
      if (!aihc_cost_timer_thread_time(each->port, &used_us)) {
        continue;
      }
      each->credit_us += used_us - each->used_us;
      each->used_us = used_us;
      if (each->credit_us >= interval) {
        aihc_cost_read_interval(each, 1);
        __atomic_add_fetch(&each->tree->pending_ticks,
                           each->credit_us / interval, __ATOMIC_RELAXED);
        each->credit_us %= interval;
        pthread_kill(each->thread, SIGPROF);
      }
    }
    pthread_mutex_unlock(&aihc_cost_timer_threads_lock);
  }
  return NULL;
}

static void aihc_cost_timer_start(long interval) {
  aihc_cost_timer_interval_us = (uint64_t)interval;
  aihc_cost_timer_active = 1;
  aihc_cost_timer_add_thread();
  if (pthread_create(&aihc_cost_timer_sampler, NULL,
                     aihc_cost_timer_sampler_main, NULL) != 0) {
    aihc_fail("cannot start the cost-centre profile timer");
  }
}

static void aihc_cost_timer_stop(void) {
  __atomic_store_n(&aihc_cost_timer_stopping, 1, __ATOMIC_RELEASE);
  pthread_join(aihc_cost_timer_sampler, NULL);
  pthread_mutex_lock(&aihc_cost_timer_threads_lock);
  for (size_t i = 0; i < aihc_cost_timer_thread_count; ++i) {
    aihc_cost_read_interval(&aihc_cost_timer_threads[i], 0);
  }
  pthread_mutex_unlock(&aihc_cost_timer_threads_lock);
}
#else
/* Elsewhere, the kernel examines the ITIMER_PROF timer at each clock tick,
   and sends SIGPROF to a thread that runs. */

static void aihc_cost_timer_add_thread(void) {}

static void aihc_cost_timer_start(long interval) {
  struct timeval period = {.tv_sec = (time_t)(interval / 1000000),
                           .tv_usec = (suseconds_t)(interval % 1000000)};
  struct itimerval timer = {.it_interval = period, .it_value = period};
  if (setitimer(ITIMER_PROF, &timer, NULL) != 0) {
    aihc_fail("cannot start the cost-centre profile timer");
  }
}

static void aihc_cost_timer_stop(void) {
  struct itimerval stop = {{0, 0}, {0, 0}};
  setitimer(ITIMER_PROF, &stop, NULL);
}
#endif

/* The sample interval of AIHC_PROFILE_INTERVAL_US, or the default. */
static long aihc_cost_interval(void) {
  long interval = AIHC_COST_DEFAULT_INTERVAL_US;
  const char *requested = getenv("AIHC_PROFILE_INTERVAL_US");
  if (requested != NULL && *requested != 0) {
    char *end = NULL;
    interval = strtol(requested, &end, 10);
    if (*end != 0 || interval <= 0) {
      aihc_fail("AIHC_PROFILE_INTERVAL_US is not a positive number");
    }
  }
  return interval;
}

static void *aihc_cost_map(size_t bytes) {
  void *memory =
      mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
  if (memory == MAP_FAILED) {
    aihc_fail("cannot map the cost-centre profile");
  }
  return memory;
}

void aihc_cost_profile_thread(AihcCapability *capability) {
  if (!__atomic_load_n(&aihc_cost_running, __ATOMIC_ACQUIRE)) {
    return;
  }
  aihc_cost_capability = capability;
  if (aihc_cost_tree != NULL) {
    return;
  }
  AihcCostTree *tree = calloc(1, sizeof(AihcCostTree));
  if (tree == NULL) {
    aihc_fail("out of memory");
  }
  /* The child table has more than twice the slots of the nodes. */
  uint32_t slots = 4;
  while (slots < 2 * (uint64_t)aihc_cost_max_nodes) {
    slots *= 2;
  }
  tree->table_slots = slots;
  tree->nodes =
      aihc_cost_map((size_t)aihc_cost_max_nodes * sizeof(AihcCostNode));
  tree->table = aihc_cost_map((size_t)slots * sizeof(uint32_t));
  tree->path =
      aihc_cost_map((AIHC_COST_MAX_FRAMES + 4) * sizeof(AihcCostCentre *));
  tree->stack = aihc_cost_map((AIHC_COST_MAX_FRAMES + 4) * sizeof(uint32_t));
  tree->positions =
      aihc_cost_map(AIHC_COST_POSITION_SLOTS * sizeof(AihcCostPosition));
  tree->infos = aihc_cost_map(AIHC_COST_INFO_SLOTS * sizeof(AihcCostInfoSlot));
  tree->flat = aihc_cost_map(AIHC_COST_FLAT_SLOTS * sizeof(AihcCostFlat));
#ifndef __APPLE__
  tree->cpu_seen_ns = aihc_cost_thread_cpu_ns();
#endif
  tree->nodes[0] = (AihcCostNode){
      .centre = &aihc_cost_main, .parent = 0, .ticks = 0, .bytes = 0};
  tree->node_count = 1;
  pthread_mutex_lock(&aihc_cost_trees_lock);
  tree->next = aihc_cost_trees;
  aihc_cost_trees = tree;
  pthread_mutex_unlock(&aihc_cost_trees_lock);
  /* The signal handler reads the tree only after this store. */
  __atomic_store_n(&aihc_cost_tree, tree, __ATOMIC_RELEASE);
  aihc_cost_timer_add_thread();
}

/* The report. */

/* The tree of all threads, with the costs of each stack and the costs of
   the stacks above it. */
typedef struct {
  const AihcCostCentre *centre;
  uint32_t parent;
  uint64_t ticks;
  uint64_t bytes;
  uint64_t instructions;
  uint64_t inherited_ticks;
  uint64_t inherited_bytes;
  uint64_t inherited_instructions;
  uint32_t first_child;
  uint32_t child_count;
  uint32_t depth;
} AihcCostReportNode;

typedef struct {
  AihcCostReportNode *nodes;
  uint32_t count;
  uint32_t capacity;
  uint32_t *table;
  uint32_t table_slots;
  uint32_t *children;
  /* The indent of the deepest line, at most AIHC_COST_MAX_INDENT. */
  int indent;
} AihcCostReport;

/* The deepest indent of a line of the report. A deeper stack writes its
   lines at this indent. */
#define AIHC_COST_MAX_INDENT 100

/* Each caller asks for one element or more. */
static void *aihc_cost_allocate(size_t count, size_t size) {
  if (count == 0 || size == 0) {
    aihc_fail("an empty allocation in the cost-centre profile");
  }
  void *memory = calloc(count, size);
  if (memory == NULL) {
    aihc_fail("out of memory");
  }
  return memory;
}

static void aihc_cost_report_grow(AihcCostReport *report) {
  uint32_t slots = report->table_slots * 2;
  if (slots <= report->table_slots) {
    aihc_fail("the cost-centre profile is too large");
  }
  uint32_t *table = aihc_cost_allocate(slots, sizeof(uint32_t));
  for (uint32_t index = 1; index < report->count; ++index) {
    const AihcCostReportNode *node = &report->nodes[index];
    uint32_t slot = aihc_cost_hash(node->parent, node->centre) & (slots - 1);
    while (table[slot] != 0) {
      slot = (slot + 1) & (slots - 1);
    }
    table[slot] = index + 1;
  }
  free(report->table);
  report->table = table;
  report->table_slots = slots;
}

/* The node of the report for a child of a node, made when it is new. Two
   cost centres with the same descriptor are the same: each unit has its
   own descriptors. */
static uint32_t aihc_cost_report_child(AihcCostReport *report, uint32_t parent,
                                       const AihcCostCentre *centre) {
  if (2 * (uint64_t)report->count >= report->table_slots) {
    aihc_cost_report_grow(report);
  }
  uint32_t slot = aihc_cost_hash(parent, centre) & (report->table_slots - 1);
  for (;;) {
    uint32_t entry = report->table[slot];
    if (entry == 0) {
      break;
    }
    const AihcCostReportNode *node = &report->nodes[entry - 1];
    if (node->parent == parent && node->centre == centre) {
      return entry - 1;
    }
    slot = (slot + 1) & (report->table_slots - 1);
  }
  if (report->count == report->capacity) {
    report->capacity *= 2;
    AihcCostReportNode *nodes =
        realloc(report->nodes, report->capacity * sizeof(AihcCostReportNode));
    if (nodes == NULL) {
      aihc_fail("out of memory");
    }
    report->nodes = nodes;
  }
  uint32_t index = report->count++;
  report->nodes[index] =
      (AihcCostReportNode){.centre = centre, .parent = parent};
  report->table[slot] = index + 1;
  return index;
}

/* The order of the children of a node in the report: the most inherited
   time first, then the most inherited allocation. */
static const AihcCostReport *aihc_cost_sorted_report;

static int aihc_cost_compare_children(const void *left, const void *right) {
  const AihcCostReportNode *a =
      &aihc_cost_sorted_report->nodes[*(const uint32_t *)left];
  const AihcCostReportNode *b =
      &aihc_cost_sorted_report->nodes[*(const uint32_t *)right];
  if (a->inherited_ticks != b->inherited_ticks) {
    return a->inherited_ticks > b->inherited_ticks ? -1 : 1;
  }
  if (a->inherited_bytes != b->inherited_bytes) {
    return a->inherited_bytes > b->inherited_bytes ? -1 : 1;
  }
  return strcmp(a->centre->name, b->centre->name);
}

/* The costs that are not in their correct stack. */
typedef struct {
  /* The ticks of threads without a tree or a capability. */
  uint64_t unassigned_ticks;
  /* The samples that went to a shorter stack, and their costs. */
  uint64_t incomplete_samples;
  uint64_t incomplete_ticks;
  uint64_t incomplete_bytes;
} AihcCostLoss;

/* Add the trees of all threads into one report. */
static void aihc_cost_report_build(AihcCostReport *report, AihcCostLoss *loss) {
  report->capacity = 1024;
  report->nodes =
      aihc_cost_allocate(report->capacity, sizeof(AihcCostReportNode));
  report->table_slots = 2048;
  report->table = aihc_cost_allocate(report->table_slots, sizeof(uint32_t));
  report->nodes[0] = (AihcCostReportNode){.centre = &aihc_cost_main};
  report->count = 1;
  loss->unassigned_ticks = aihc_cost_unbound;
  uint32_t *map = aihc_cost_allocate(aihc_cost_max_nodes, sizeof(uint32_t));
  for (AihcCostTree *tree = aihc_cost_trees; tree != NULL; tree = tree->next) {
    loss->incomplete_samples += tree->incomplete_samples;
    loss->incomplete_ticks += tree->incomplete_ticks;
    loss->incomplete_bytes += tree->incomplete_bytes;
    map[0] = 0;
    report->nodes[0].ticks += tree->nodes[0].ticks;
    report->nodes[0].bytes += tree->nodes[0].bytes;
    report->nodes[0].instructions += tree->nodes[0].instructions;
    for (uint32_t index = 1; index < tree->node_count; ++index) {
      const AihcCostNode *node = &tree->nodes[index];
      uint32_t merged =
          aihc_cost_report_child(report, map[node->parent], node->centre);
      map[index] = merged;
      report->nodes[merged].ticks += node->ticks;
      report->nodes[merged].bytes += node->bytes;
      report->nodes[merged].instructions += node->instructions;
    }
  }
  free(map);
  /* A parent has a smaller index than its children, so one pass from the
     end gives each node the costs of the stacks above it. */
  for (uint32_t index = report->count; index > 0; --index) {
    AihcCostReportNode *node = &report->nodes[index - 1];
    node->inherited_ticks += node->ticks;
    node->inherited_bytes += node->bytes;
    node->inherited_instructions += node->instructions;
    if (index > 1) {
      AihcCostReportNode *parent = &report->nodes[node->parent];
      parent->inherited_ticks += node->inherited_ticks;
      parent->inherited_bytes += node->inherited_bytes;
      parent->inherited_instructions += node->inherited_instructions;
      ++parent->child_count;
    }
  }
  for (uint32_t index = 1; index < report->count; ++index) {
    AihcCostReportNode *node = &report->nodes[index];
    node->depth = report->nodes[node->parent].depth + 1;
    if ((int)node->depth > report->indent) {
      report->indent = node->depth > AIHC_COST_MAX_INDENT ? AIHC_COST_MAX_INDENT
                                                          : (int)node->depth;
    }
  }
  report->children = aihc_cost_allocate(report->count, sizeof(uint32_t));
  uint32_t next = 0;
  for (uint32_t index = 0; index < report->count; ++index) {
    report->nodes[index].first_child = next;
    next += report->nodes[index].child_count;
    report->nodes[index].child_count = 0;
  }
  for (uint32_t index = 1; index < report->count; ++index) {
    AihcCostReportNode *parent = &report->nodes[report->nodes[index].parent];
    report->children[parent->first_child + parent->child_count++] = index;
  }
  aihc_cost_sorted_report = report;
  for (uint32_t index = 0; index < report->count; ++index) {
    const AihcCostReportNode *node = &report->nodes[index];
    qsort(report->children + node->first_child, node->child_count,
          sizeof(uint32_t), aihc_cost_compare_children);
  }
  aihc_cost_sorted_report = NULL;
}

/* The costs of one cost centre over all its stacks. */
typedef struct {
  const AihcCostCentre *centre;
  uint64_t ticks;
  uint64_t bytes;
  uint64_t instructions;
} AihcCostTotal;

static int aihc_cost_compare_totals(const void *left, const void *right) {
  const AihcCostTotal *a = left;
  const AihcCostTotal *b = right;
  if (a->ticks != b->ticks) {
    return a->ticks > b->ticks ? -1 : 1;
  }
  if (a->bytes != b->bytes) {
    return a->bytes > b->bytes ? -1 : 1;
  }
  return strcmp(a->centre->name, b->centre->name);
}

static int aihc_cost_compare_centres(const void *left, const void *right) {
  uintptr_t a = (uintptr_t)((const AihcCostTotal *)left)->centre;
  uintptr_t b = (uintptr_t)((const AihcCostTotal *)right)->centre;
  return a < b ? -1 : a > b ? 1 : 0;
}

static double aihc_cost_percent(uint64_t part, uint64_t whole) {
  return whole == 0 ? 0.0 : 100.0 * (double)part / (double)whole;
}

/* The widths of the name columns. A longer name pushes its line out. */
typedef struct {
  int name;
  int module;
  int package;
} AihcCostWidths;

/* A column of the report never holds an empty text, so each line splits
   into its fields at the spaces. */
static const char *aihc_cost_text(const char *text) {
  return *text == 0 ? "-" : text;
}

static int aihc_cost_width(const char *text, int width, int limit) {
  int length = (int)strlen(text);
  if (length > limit) {
    length = limit;
  }
  return length > width ? length : width;
}

/* Write the stacks of the report, one line for each, with one space of
   indent for each level. The walk keeps its own stack, because a stack of
   the report can be as deep as the frames of a sample. */
static void aihc_cost_write_tree(FILE *file, const AihcCostReport *report,
                                 AihcCostWidths widths, uint64_t ticks,
                                 uint64_t bytes) {
  uint32_t *pending = aihc_cost_allocate(report->count, sizeof(uint32_t));
  size_t count = 0;
  pending[count++] = 0;
  while (count > 0) {
    uint32_t index = pending[--count];
    const AihcCostReportNode *node = &report->nodes[index];
    int indent = node->depth > AIHC_COST_MAX_INDENT ? AIHC_COST_MAX_INDENT
                                                    : (int)node->depth;
    fprintf(file, "%*s%-*s %-*s %-*s %7u %10llu %15llu", indent, "",
            widths.name + report->indent - indent, node->centre->name,
            widths.module, aihc_cost_text(node->centre->module), widths.package,
            aihc_cost_text(node->centre->package), index,
            (unsigned long long)node->ticks, (unsigned long long)node->bytes);
    if (aihc_cost_instruction_available) {
      fprintf(file, " %15llu", (unsigned long long)node->instructions);
    }
    fprintf(file, " %6.1f %6.1f", aihc_cost_percent(node->ticks, ticks),
            aihc_cost_percent(node->bytes, bytes));
    if (aihc_cost_instruction_available) {
      fprintf(
          file, " %13.1f",
          aihc_cost_percent(node->instructions, aihc_cost_instruction_total));
    }
    fprintf(file, " %6.1f %6.1f",
            aihc_cost_percent(node->inherited_ticks, ticks),
            aihc_cost_percent(node->inherited_bytes, bytes));
    if (aihc_cost_instruction_available) {
      fprintf(file, " %13.1f",
              aihc_cost_percent(node->inherited_instructions,
                                aihc_cost_instruction_total));
    }
    fputc('\n', file);
    /* Each node goes on the stack once, so the stack never holds more
       than the nodes. */
    for (uint32_t child = node->child_count; child > 0 && count < report->count;
         --child) {
      pending[count++] = report->children[node->first_child + child - 1];
    }
  }
  free(pending);
}

static void aihc_cost_write_report(FILE *file, const AihcCostReport *report,
                                   const AihcCostLoss *loss) {
  const AihcCostReportNode *root = &report->nodes[0];
  uint64_t ticks = root->inherited_ticks;
  uint64_t bytes = root->inherited_bytes;
  const char *program = aihc_program_initial_name();
  fprintf(file, "\t%s: cost-centre profile of the aihc runtime\n\n",
          program == NULL ? "program" : program);
  fprintf(file,
          "\ttotal time  = %12.2f secs   (%llu ticks @ %ld us, %llu "
          "capabilities)\n",
          (double)ticks * (double)aihc_cost_interval_us / 1e6,
          (unsigned long long)ticks, aihc_cost_interval_us,
          (unsigned long long)(aihc_cost_machine == NULL
                                   ? 1
                                   : aihc_cost_machine->capability_count));
  fprintf(file, "\ttotal alloc = %15llu bytes  (a sample at each %llu bytes)\n",
          (unsigned long long)bytes,
          (unsigned long long)aihc_cost_allocation_bytes);
  if (aihc_cost_instruction_available) {
    fprintf(file, "\tinstructions = %llu\n\tunassigned instructions = %llu\n",
            (unsigned long long)aihc_cost_instruction_total,
            (unsigned long long)(aihc_cost_instruction_total -
                                 root->inherited_instructions));
  } else if (AIHC_COST_HAS_INSTRUCTION_COUNTER) {
    fputs("\tinstruction counter unavailable\n", file);
  }
  if (loss->unassigned_ticks != 0) {
    fprintf(file, "\tunassigned  = %llu ticks (not in the total time)\n",
            (unsigned long long)loss->unassigned_ticks);
  }
  if (loss->incomplete_samples != 0) {
    fprintf(file,
            "\tincomplete  = %llu samples (%llu ticks, %llu bytes) in a "
            "shorter stack, because a tree had %lu stacks\n",
            (unsigned long long)loss->incomplete_samples,
            (unsigned long long)loss->incomplete_ticks,
            (unsigned long long)loss->incomplete_bytes,
            (unsigned long)aihc_cost_max_nodes);
  }
  fputc('\n', file);
  /* The costs of each cost centre over all its stacks. The flat tables
     give them, also for incomplete samples. When a flat table is full, the
     stacks of the tree give them. */
  int flat = 1;
  size_t count = 0;
  for (AihcCostTree *tree = aihc_cost_trees; tree != NULL; tree = tree->next) {
    flat = flat && !tree->flat_full;
    count += tree->flat_count;
  }
  if (!flat || count == 0) {
    flat = 0;
    count = report->count;
  }
  AihcCostTotal *totals = aihc_cost_allocate(count, sizeof(AihcCostTotal));
  if (flat) {
    size_t next = 0;
    for (AihcCostTree *tree = aihc_cost_trees; tree != NULL;
         tree = tree->next) {
      for (uint32_t slot = 0; slot < AIHC_COST_FLAT_SLOTS; ++slot) {
        const AihcCostFlat *entry = &tree->flat[slot];
        if (entry->centre != NULL) {
          totals[next++] = (AihcCostTotal){entry->centre, entry->ticks,
                                           entry->bytes, entry->instructions};
        }
      }
    }
  } else {
    for (uint32_t index = 0; index < report->count; ++index) {
      totals[index] = (AihcCostTotal){
          report->nodes[index].centre, report->nodes[index].ticks,
          report->nodes[index].bytes, report->nodes[index].instructions};
    }
  }
  qsort(totals, count, sizeof(AihcCostTotal), aihc_cost_compare_centres);
  uint32_t distinct = 0;
  for (size_t index = 0; index < count; ++index) {
    if (distinct > 0 && totals[distinct - 1].centre == totals[index].centre) {
      totals[distinct - 1].ticks += totals[index].ticks;
      totals[distinct - 1].bytes += totals[index].bytes;
      totals[distinct - 1].instructions += totals[index].instructions;
    } else {
      totals[distinct++] = totals[index];
    }
  }
  qsort(totals, distinct, sizeof(AihcCostTotal), aihc_cost_compare_totals);
  AihcCostWidths widths = {(int)strlen("COST CENTRE"), (int)strlen("MODULE"),
                           (int)strlen("PACKAGE")};
  for (uint32_t index = 0; index < distinct; ++index) {
    widths.name = aihc_cost_width(totals[index].centre->name, widths.name, 60);
    widths.module =
        aihc_cost_width(totals[index].centre->module, widths.module, 40);
    widths.package =
        aihc_cost_width(totals[index].centre->package, widths.package, 30);
  }
  fprintf(file, "%-*s %-*s %-*s %6s %6s%s\n\n", widths.name, "COST CENTRE",
          widths.module, "MODULE", widths.package, "PACKAGE", "%time", "%alloc",
          aihc_cost_instruction_available ? " %instructions" : "");
  for (uint32_t index = 0; index < distinct; ++index) {
    double time = aihc_cost_percent(totals[index].ticks, ticks);
    double alloc = aihc_cost_percent(totals[index].bytes, bytes);
    double inst = aihc_cost_percent(totals[index].instructions,
                                    aihc_cost_instruction_total);
    if (time < 1.0 && alloc < 1.0 &&
        (!aihc_cost_instruction_available || inst < 1.0)) {
      continue;
    }
    fprintf(file, "%-*s %-*s %-*s %6.1f %6.1f", widths.name,
            totals[index].centre->name, widths.module,
            aihc_cost_text(totals[index].centre->module), widths.package,
            aihc_cost_text(totals[index].centre->package), time, alloc);
    if (aihc_cost_instruction_available) {
      fprintf(file, " %13.1f", inst);
    }
    fputc('\n', file);
  }
  free(totals);
  const char *inst_column =
      aihc_cost_instruction_available ? " %instructions" : "";
  int group = aihc_cost_instruction_available ? 27 : 13;
  fprintf(file, "\n\n%*s %*s %*s %7s %10s %15s%s %*s %*s\n",
          widths.name + report->indent, "", widths.module, "", widths.package,
          "", "", "", "",
          aihc_cost_instruction_available ? "                " : "", group,
          "individual", group, "inherited");
  fprintf(file, "%-*s %-*s %-*s %7s %10s %15s%s %6s %6s%s %6s %6s%s\n\n",
          widths.name + report->indent, "COST CENTRE", widths.module, "MODULE",
          widths.package, "PACKAGE", "no.", "ticks", "bytes",
          aihc_cost_instruction_available ? "    instructions" : "", "%time",
          "%alloc", inst_column, "%time", "%alloc", inst_column);
  aihc_cost_write_tree(file, report, widths, ticks, bytes);
}

/* Write the name of a cost centre in a folded stack. */
static void aihc_cost_write_folded_name(FILE *file,
                                        const AihcCostCentre *centre) {
  if (*centre->package != 0 && *centre->package != '<') {
    fprintf(file, "%s:%s:", centre->package, centre->module);
  }
  fputs(centre->name, file);
}

/* Write each stack and its individual cost in ticks or instructions. */
static void aihc_cost_write_folded(FILE *file, const AihcCostReport *report,
                                   int instructions) {
  uint32_t *path = aihc_cost_allocate(report->count, sizeof(uint32_t));
  for (uint32_t index = 1; index < report->count; ++index) {
    const AihcCostReportNode *node = &report->nodes[index];
    uint64_t weight = instructions ? node->instructions : node->ticks;
    if (weight == 0) {
      continue;
    }
    size_t length = 0;
    for (uint32_t each = index; each != 0; each = report->nodes[each].parent) {
      path[length++] = each;
    }
    for (size_t position = length; position > 0; --position) {
      aihc_cost_write_folded_name(file,
                                  report->nodes[path[position - 1]].centre);
      fputc(position == 1 ? ' ' : ';', file);
    }
    fprintf(file, "%llu\n", (unsigned long long)weight);
  }
  free(path);
}

/* The path of the report: AIHC_PROFILE, or the name of the program with
   .prof. The folded stacks go to the same path with .folded in place of
   .prof, or after the path when it does not end with .prof. */
static void aihc_cost_path(char *report, size_t size) {
  const char *path = getenv("AIHC_PROFILE");
  if (path != NULL && *path != 0) {
    snprintf(report, size, "%s", path);
  } else {
    const char *program = aihc_program_initial_name();
    if (program == NULL) {
      program = "aihc";
    }
    const char *base = strrchr(program, '/');
    snprintf(report, size, "%s.prof", base == NULL ? program : base + 1);
  }
}

static void aihc_cost_folded_file(const char *path,
                                  const AihcCostReport *report,
                                  int instructions) {
  char folded[4096 + sizeof(".instructions.folded")];
  size_t length = strlen(path);
  if (length >= 5 && strcmp(path + length - 5, ".prof") == 0) {
    length -= 5;
  }
  snprintf(folded, sizeof(folded), "%.*s%s", (int)length, path,
           instructions ? ".instructions.folded" : ".folded");
  FILE *file = fopen(folded, "w");
  if (file == NULL) {
    fprintf(stderr, "aihc runtime: cannot write the folded stacks %s: %s\n",
            folded, strerror(errno));
  } else {
    aihc_cost_write_folded(file, report, instructions);
    fclose(file);
  }
}

static void aihc_cost_finish(void) {
  aihc_cost_timer_stop();
  __atomic_store_n(&aihc_cost_running, 0, __ATOMIC_RELEASE);
  signal(SIGPROF, SIG_IGN);
  /* A sample that started before the stores ends soon. */
  for (AihcCostTree *tree = aihc_cost_trees; tree != NULL; tree = tree->next) {
    while (tree->busy) {
    }
  }
  AihcCostReport report = {0};
  AihcCostLoss loss = {0};
  aihc_cost_report_build(&report, &loss);
  char path[4096];
  aihc_cost_path(path, sizeof(path));
  FILE *file = fopen(path, "w");
  if (file == NULL) {
    fprintf(stderr,
            "aihc runtime: cannot write the cost-centre profile %s: %s\n", path,
            strerror(errno));
  } else {
    aihc_cost_write_report(file, &report, &loss);
    fclose(file);
  }
  aihc_cost_folded_file(path, &report, 0);
  if (aihc_cost_instruction_available) {
    aihc_cost_folded_file(path, &report, 1);
  }
  free(report.nodes);
  free(report.table);
  free(report.children);
}

void aihc_cost_profile_start(AihcCapability *capability) {
  aihc_cost_range_count = aihc_host_image_ranges(
      aihc_cost_range_starts, aihc_cost_range_ends, AIHC_COST_MAX_RANGES);
  aihc_cost_machine = capability->machine;
  aihc_cost_interval_us = aihc_cost_interval();
  aihc_cost_allocation_bytes = AIHC_COST_DEFAULT_ALLOCATION_BYTES;
  const char *requested = getenv("AIHC_PROFILE_ALLOCATION_BYTES");
  if (requested != NULL && *requested != 0) {
    char *end = NULL;
    long long bytes = strtoll(requested, &end, 10);
    if (*end != 0 || bytes <= 0) {
      aihc_fail("AIHC_PROFILE_ALLOCATION_BYTES is not a positive number");
    }
    aihc_cost_allocation_bytes = (uint64_t)bytes;
  }
  const char *stacks = getenv("AIHC_PROFILE_STACKS");
  if (stacks != NULL && *stacks != 0) {
    char *end = NULL;
    long long count = strtoll(stacks, &end, 10);
    if (*end != 0 || count < 1 || count > (long long)AIHC_COST_LIMIT_NODES) {
      aihc_fail("AIHC_PROFILE_STACKS is not a number from 1 to 268435456");
    }
    aihc_cost_max_nodes = (uint32_t)count;
  }
  __atomic_store_n(&aihc_cost_running, 1, __ATOMIC_RELEASE);
  aihc_cost_profile_thread(capability);
  aihc_cost_profile_finish = aihc_cost_finish;
  aihc_cost_profile_allocation = aihc_cost_allocation;
  struct sigaction action;
  memset(&action, 0, sizeof(action));
  action.sa_sigaction = aihc_cost_signal;
  action.sa_flags = SA_SIGINFO | SA_RESTART;
  sigemptyset(&action.sa_mask);
  if (sigaction(SIGPROF, &action, NULL) != 0) {
    aihc_fail("cannot install the cost-centre profile signal handler");
  }
  aihc_cost_timer_start(aihc_cost_interval_us);
}
