#include "aihc_runtime_internal.h"

#include <stdlib.h>
#include <string.h>

/* The region table is a two-level map from an address to the state of its
   region. See aihc_runtime_internal.h for its layout. A process touches a
   few leaves, and the pages of a leaf cost memory only when they are
   written, so the table needs no reservation of address space.

   The runtime takes memory from the host one mapping at a time, each the
   size of the run plus any space necessary for alignment. Unused regions
   and regions of a released run wait in a free list for the next run that
   fits. When every region of a mapping is
   free and the free list is above its cache bound, the mapping goes back to
   the host.

   The cache bound follows the heap. A host mapping costs a system call, a
   page fault for each page, and a page that the kernel fills with zeros.
   A large heap releases and acquires many runs in each cycle: a gen2 sweep
   frees segments, and a large array that grows frees its old copy. Gen2
   grows by its factor between two full collections, so the free regions
   are soon necessary again. Thus the table keeps free regions up to the
   number of regions in use, and at least the minimum below. Above the
   minimum, a released run gives its pages back to the host and keeps its
   addresses. Then a free region costs no memory, and its next use costs
   only the page faults. */

/* The fewest free regions the table keeps for reuse before it unmaps a
   free mapping: 1024 regions are 64 MiB. */
#define AIHC_REGION_FREE_CACHE ((size_t)1024)

/* The fewest regions of a new mapping for a run without alignment: 64
   regions are 4 MiB. The rest of the mapping goes into the free list, so
   the next small runs take no host call. The collectors of all
   capabilities take gen1 blocks of a few regions under the region lock. */
#define AIHC_REGION_MAP_MINIMUM ((size_t)64)

typedef struct AihcRegionMapping {
  uint8_t *base;
  size_t count;
  size_t free_count;
} AihcRegionMapping;

/* A free run. The list is in address order, and two neighbours in the same
   mapping are always merged. */
typedef struct AihcRegionFreeRun {
  uint8_t *base;
  size_t count;
  struct AihcRegionFreeRun *next;
} AihcRegionFreeRun;

AihcRegionTop *aihc_region_top;
static AihcRegionFreeRun *aihc_region_free_runs;
static size_t aihc_region_free_count;
/* The regions of the runs that are acquired and not released. */
static size_t aihc_region_used_count;
/* The accounts of the statistics, in regions. The regions of the host
   mappings change only under the region lock. A kind can change without
   the lock (see aihc_regions_relabel), so the counts of the kinds and
   their maxima are atomic. A count changes once for each run that changes
   its kind, never for each object. */
static size_t aihc_region_mapped_count;
static size_t aihc_region_mapped_max;
static size_t aihc_region_account_counts[AIHC_ACCOUNT_COUNT];
static size_t aihc_region_account_max[AIHC_ACCOUNT_COUNT];
/* The lock of the region table on a machine with workers, or null. */
static void *aihc_region_lock;

void aihc_regions_set_lock(void *lock) { aihc_region_lock = lock; }

static void aihc_regions_lock(void) {
  if (aihc_region_lock != NULL) {
    aihc_host_lock_acquire(aihc_region_lock);
  }
}

static void aihc_regions_unlock(void) {
  if (aihc_region_lock != NULL) {
    aihc_host_lock_release(aihc_region_lock);
  }
}

/* The entry of the region that holds an address. With create, the top level
   grows and the leaf is made when they are missing. Without it, a missing
   leaf gives null. */
static AihcRegionEntry *aihc_region_entry(const void *address, int create) {
  size_t top = aihc_region_top_index(address);
  AihcRegionTop *table = __atomic_load_n(&aihc_region_top, __ATOMIC_ACQUIRE);
  size_t count = table == NULL ? 0 : table->count;
  if (top >= count) {
    if (!create) {
      return NULL;
    }
    size_t grown = count == 0 ? 1 : count;
    while (grown <= top) {
      if (grown >
          (SIZE_MAX - sizeof(AihcRegionTop)) / 2 / sizeof(AihcRegionLeaf *)) {
        aihc_fail("region table is too large");
      }
      grown *= 2;
    }
    AihcRegionTop *larger =
        calloc(1, sizeof(AihcRegionTop) + grown * sizeof(AihcRegionLeaf *));
    if (larger == NULL) {
      aihc_fail("out of memory for the region table");
    }
    larger->count = grown;
    if (count != 0) {
      memcpy(larger->leaves, table->leaves, count * sizeof(AihcRegionLeaf *));
    }
    __atomic_store_n(&aihc_region_top, larger, __ATOMIC_RELEASE);
    table = larger;
  }
  AihcRegionLeaf *leaf = __atomic_load_n(&table->leaves[top], __ATOMIC_ACQUIRE);
  if (leaf == NULL) {
    if (!create) {
      return NULL;
    }
    leaf = calloc(1, sizeof(*leaf));
    if (leaf == NULL) {
      aihc_fail("out of memory for the region table");
    }
    __atomic_store_n(&table->leaves[top], leaf, __ATOMIC_RELEASE);
  }
  return &leaf->entries[aihc_region_leaf_index(address)];
}

size_t aihc_regions_for_bytes(size_t bytes) {
  if (bytes > SIZE_MAX - (AIHC_REGION_BYTES - 1)) {
    aihc_fail("heap allocation is too large");
  }
  return (bytes + AIHC_REGION_BYTES - 1) >> AIHC_REGION_SHIFT;
}

static uint8_t *aihc_region_at(uint8_t *base, size_t index) {
  return base + (index << AIHC_REGION_SHIFT);
}

static void aihc_region_raise(size_t *maximum, size_t value) {
  size_t seen = __atomic_load_n(maximum, __ATOMIC_RELAXED);
  while (value > seen &&
         !__atomic_compare_exchange_n(maximum, &seen, value, 1,
                                      __ATOMIC_RELAXED, __ATOMIC_RELAXED)) {
  }
}

/* The group of a kind, or AIHC_ACCOUNT_COUNT outside every mapping. */
static AihcRegionAccount aihc_region_account(AihcRegionKind kind) {
  switch (kind) {
  case AIHC_REGION_OUTSIDE:
    return AIHC_ACCOUNT_COUNT;
  case AIHC_REGION_FREE:
    return AIHC_ACCOUNT_FREE;
  case AIHC_REGION_NURSERY:
    return AIHC_ACCOUNT_NURSERY;
  case AIHC_REGION_GEN1:
  case AIHC_REGION_FROM1:
    return AIHC_ACCOUNT_GEN1;
  case AIHC_REGION_GEN2:
    return AIHC_ACCOUNT_GEN2;
  case AIHC_REGION_LARGE:
    return AIHC_ACCOUNT_LARGE;
  case AIHC_REGION_PINNED:
    return AIHC_ACCOUNT_PINNED;
  case AIHC_REGION_STACK:
    return AIHC_ACCOUNT_STACK;
  case AIHC_REGION_COMPACT:
  case AIHC_REGION_COMPACT_IMPORT:
    return AIHC_ACCOUNT_COMPACT;
  }
  return AIHC_ACCOUNT_COUNT;
}

/* Move count regions from one kind to another in the accounts. Every
   region of a run has the same kind, so the first region gives the kind
   of the run. */
static void aihc_regions_count(AihcRegionKind from_kind, AihcRegionKind to_kind,
                               size_t count) {
  AihcRegionAccount from = aihc_region_account(from_kind);
  AihcRegionAccount to = aihc_region_account(to_kind);
  if (from == to) {
    return;
  }
  if (from != AIHC_ACCOUNT_COUNT) {
    __atomic_fetch_sub(&aihc_region_account_counts[from], count,
                       __ATOMIC_RELAXED);
  }
  if (to != AIHC_ACCOUNT_COUNT) {
    aihc_region_raise(&aihc_region_account_max[to],
                      __atomic_add_fetch(&aihc_region_account_counts[to], count,
                                         __ATOMIC_RELAXED));
  }
}

/* The kind of an address before a mark. A missing leaf is outside every
   mapping. */
static AihcRegionKind aihc_regions_old_kind(const void *address) {
  const AihcRegionEntry *entry = aihc_region_lookup(address);
  return entry == NULL
             ? AIHC_REGION_OUTSIDE
             : (AihcRegionKind)__atomic_load_n(&entry->kind, __ATOMIC_RELAXED);
}

/* Set the kind of each region of a run, and the run length at its start. */
static void aihc_regions_mark(uint8_t *base, size_t count,
                              AihcRegionMapping *mapping, AihcRegionKind kind,
                              uint32_t run) {
  aihc_regions_count(aihc_regions_old_kind(base), kind, count);
  for (size_t index = 0; index < count; ++index) {
    AihcRegionEntry *entry = aihc_region_entry(aihc_region_at(base, index), 1);
    entry->mapping = mapping;
    entry->kind = (uint8_t)kind;
    entry->run = index == 0 ? run : 0;
    entry->offset = (uint32_t)index;
  }
}

/* Take the first count regions of a free run out of the free list. */
static void aihc_free_run_take(AihcRegionFreeRun **link, size_t count) {
  AihcRegionFreeRun *run = *link;
  run->base = aihc_region_at(run->base, count);
  run->count -= count;
  if (run->count == 0) {
    *link = run->next;
    free(run);
  }
  aihc_region_free_count -= count;
}

/* Put a run in the free list. A neighbour in the same mapping that touches
   the run is merged with it. */
static void aihc_free_run_insert(uint8_t *base, size_t count,
                                 AihcRegionMapping *mapping) {
  AihcRegionFreeRun *previous = NULL;
  AihcRegionFreeRun *next = aihc_region_free_runs;
  while (next != NULL && next->base < base) {
    previous = next;
    next = next->next;
  }
  AihcRegionFreeRun **link =
      previous == NULL ? &aihc_region_free_runs : &previous->next;
  aihc_region_free_count += count;
  if (previous != NULL &&
      aihc_region_at(previous->base, previous->count) == base &&
      aihc_region_entry(previous->base, 0)->mapping == mapping) {
    previous->count += count;
    if (next != NULL &&
        aihc_region_at(previous->base, previous->count) == next->base &&
        aihc_region_entry(next->base, 0)->mapping == mapping) {
      previous->count += next->count;
      previous->next = next->next;
      free(next);
    }
    return;
  }
  if (next != NULL && aihc_region_at(base, count) == next->base &&
      aihc_region_entry(next->base, 0)->mapping == mapping) {
    next->base = base;
    next->count += count;
    return;
  }
  AihcRegionFreeRun *run = malloc(sizeof(*run));
  if (run == NULL) {
    aihc_fail("out of memory for the region table");
  }
  run->base = base;
  run->count = count;
  run->next = next;
  *link = run;
}

/* The prefix before the next aligned region. Unsigned subtraction keeps
   this calculation valid at every address. */
static size_t aihc_region_alignment_offset(const void *base, size_t alignment) {
  size_t index = (uintptr_t)base >> AIHC_REGION_SHIFT;
  return (0 - index) & (alignment - 1);
}

static void *aihc_regions_take(size_t count, size_t alignment,
                               AihcRegionKind kind) {
  for (AihcRegionFreeRun **link = &aihc_region_free_runs; *link != NULL;
       link = &(*link)->next) {
    uint8_t *prefix = (*link)->base;
    size_t offset = aihc_region_alignment_offset(prefix, alignment);
    if (offset > (*link)->count || count > (*link)->count - offset) {
      continue;
    }
    AihcRegionMapping *mapping = aihc_region_entry(prefix, 0)->mapping;
    aihc_free_run_take(link, offset + count);
    if (offset != 0) {
      aihc_free_run_insert(prefix, offset, mapping);
    }
    mapping->free_count -= count;
    uint8_t *base = aihc_region_at(prefix, offset);
    aihc_regions_mark(base, count, mapping, kind, (uint32_t)count);
    return base;
  }
  return NULL;
}

void *aihc_regions_acquire(size_t count, AihcRegionKind kind) {
  return aihc_regions_acquire_aligned(count, 1, kind);
}

static void *aihc_regions_acquire_locked(size_t count, size_t alignment,
                                         AihcRegionKind kind);

void *aihc_regions_acquire_aligned(size_t count, size_t alignment,
                                   AihcRegionKind kind) {
  aihc_regions_lock();
  void *base = aihc_regions_acquire_locked(count, alignment, kind);
  aihc_region_used_count += count;
  aihc_regions_unlock();
  return base;
}

static void *aihc_regions_acquire_locked(size_t count, size_t alignment,
                                         AihcRegionKind kind) {
  if (count == 0 || count > UINT32_MAX || alignment == 0 ||
      alignment > UINT32_MAX || (alignment & (alignment - 1)) != 0 ||
      kind == AIHC_REGION_OUTSIDE || kind == AIHC_REGION_FREE) {
    aihc_fail("invalid region request");
  }
  void *available = aihc_regions_take(count, alignment, kind);
  if (available != NULL) {
    return available;
  }
  if (count > UINT32_MAX - (alignment - 1)) {
    aihc_fail("heap allocation is too large");
  }
  size_t mapped = count + alignment - 1;
  if (alignment == 1 && mapped < AIHC_REGION_MAP_MINIMUM) {
    mapped = AIHC_REGION_MAP_MINIMUM;
  }
  uint8_t *base = aihc_host_map_regions(mapped);
  if (base == NULL) {
    aihc_fail("out of memory");
  }
  aihc_region_raise(
      &aihc_region_mapped_max,
      __atomic_add_fetch(&aihc_region_mapped_count, mapped, __ATOMIC_RELAXED));
  AihcRegionMapping *mapping = malloc(sizeof(*mapping));
  if (mapping == NULL) {
    aihc_fail("out of memory for the region table");
  }
  mapping->base = base;
  mapping->count = mapped;
  mapping->free_count = 0;
  if (alignment == 1) {
    aihc_regions_mark(base, count, mapping, kind, (uint32_t)count);
    if (mapped > count) {
      uint8_t *rest = aihc_region_at(base, count);
      mapping->free_count = mapped - count;
      aihc_regions_mark(rest, mapped - count, mapping, AIHC_REGION_FREE, 0);
      aihc_free_run_insert(rest, mapped - count, mapping);
    }
    return base;
  }
  /* Keep both alignment fragments in the free list, also on WASM. */
  mapping->free_count = mapped;
  aihc_regions_mark(base, mapped, mapping, AIHC_REGION_FREE, 0);
  aihc_free_run_insert(base, mapped, mapping);
  return aihc_regions_take(count, alignment, kind);
}

/* The most free regions that the table keeps before it unmaps a free
   mapping. */
static size_t aihc_region_free_bound(void) {
  return aihc_region_used_count > AIHC_REGION_FREE_CACHE
             ? aihc_region_used_count
             : AIHC_REGION_FREE_CACHE;
}

/* Give a mapping whose regions are all free back to the host. The free list
   holds the mapping as one run, because the regions of one mapping merge. */
static void aihc_mapping_unmap(AihcRegionMapping *mapping) {
  if (aihc_host_unmap_regions(mapping->base, mapping->count) != 0) {
    return;
  }
  AihcRegionFreeRun **link = &aihc_region_free_runs;
  while (*link != NULL && (*link)->base != mapping->base) {
    link = &(*link)->next;
  }
  if (*link == NULL || (*link)->count != mapping->count) {
    aihc_fail("region table lost a free mapping");
  }
  aihc_free_run_take(link, mapping->count);
  aihc_regions_mark(mapping->base, mapping->count, NULL, AIHC_REGION_OUTSIDE,
                    0);
  __atomic_fetch_sub(&aihc_region_mapped_count, mapping->count,
                     __ATOMIC_RELAXED);
  free(mapping);
}

/* The free list keeps free regions for reuse, and a free region keeps its
   pages. An explicit full collection calls this function, so the process
   then holds only the memory of its live data. The regions of one mapping
   merge, so a mapping whose regions are all free is one run. A host that
   keeps the mapping, as linear memory does, discards the pages of the run
   instead. A later use of a discarded run costs only its page faults. */
void aihc_regions_trim(void) {
  aihc_regions_lock();
  AihcRegionFreeRun **link = &aihc_region_free_runs;
  while (*link != NULL) {
    AihcRegionFreeRun *run = *link;
    AihcRegionMapping *mapping = aihc_region_entry(run->base, 0)->mapping;
    if (run->base == mapping->base && run->count == mapping->count &&
        aihc_host_unmap_regions(mapping->base, mapping->count) == 0) {
      aihc_free_run_take(link, mapping->count);
      aihc_regions_mark(mapping->base, mapping->count, NULL,
                        AIHC_REGION_OUTSIDE, 0);
      __atomic_fetch_sub(&aihc_region_mapped_count, mapping->count,
                         __ATOMIC_RELAXED);
      free(mapping);
      continue;
    }
    aihc_host_discard_regions(run->base, run->count);
    link = &run->next;
  }
  aihc_regions_unlock();
}

static void aihc_regions_release_locked(void *base);

void aihc_regions_release(void *base) {
  aihc_regions_lock();
  aihc_regions_release_locked(base);
  aihc_regions_unlock();
}

static void aihc_regions_release_locked(void *base) {
  AihcRegionEntry *entry = aihc_region_entry(base, 0);
  if (entry == NULL || entry->mapping == NULL || entry->run == 0 ||
      entry->kind == AIHC_REGION_FREE ||
      ((uintptr_t)base & (AIHC_REGION_BYTES - 1)) != 0) {
    aihc_fail("released memory is not an acquired run");
  }
  size_t count = entry->run;
  AihcRegionMapping *mapping = entry->mapping;
  aihc_regions_mark(base, count, mapping, AIHC_REGION_FREE, 0);
  mapping->free_count += count;
  aihc_region_used_count -= count;
  aihc_free_run_insert(base, count, mapping);
  if (mapping->free_count == mapping->count &&
      aihc_region_free_count > aihc_region_free_bound()) {
    aihc_mapping_unmap(mapping);
  } else if (aihc_region_free_count > AIHC_REGION_FREE_CACHE) {
    aihc_host_discard_regions(base, count);
  }
}

void aihc_regions_relabel(void *base, AihcRegionKind kind) {
  AihcRegionEntry *entry = aihc_region_entry(base, 0);
  if (entry == NULL || entry->mapping == NULL || entry->run == 0 ||
      kind == AIHC_REGION_OUTSIDE || kind == AIHC_REGION_FREE) {
    aihc_fail("relabeled memory is not an acquired run");
  }
  uint32_t run = entry->run;
  aihc_regions_count(
      (AihcRegionKind)__atomic_load_n(&entry->kind, __ATOMIC_RELAXED), kind,
      run);
  for (size_t index = 0; index < run; ++index) {
    __atomic_store_n(&aihc_region_entry(aihc_region_at(base, index), 0)->kind,
                     (uint8_t)kind, __ATOMIC_RELAXED);
  }
}

void aihc_regions_set_kind(void *base, AihcRegionKind kind) {
  aihc_regions_lock();
  AihcRegionEntry *entry = aihc_region_entry(base, 0);
  if (entry == NULL || entry->mapping == NULL || entry->run == 0 ||
      kind == AIHC_REGION_OUTSIDE || kind == AIHC_REGION_FREE) {
    aihc_fail("relabeled memory is not an acquired run");
  }
  aihc_regions_mark(base, entry->run, entry->mapping, kind, entry->run);
  aihc_regions_unlock();
}

void aihc_regions_accounts(AihcRegionAccounts *accounts) {
  accounts->mapped_bytes =
      (uint64_t)__atomic_load_n(&aihc_region_mapped_count, __ATOMIC_RELAXED)
      << AIHC_REGION_SHIFT;
  accounts->mapped_max_bytes =
      (uint64_t)__atomic_load_n(&aihc_region_mapped_max, __ATOMIC_RELAXED)
      << AIHC_REGION_SHIFT;
  for (size_t account = 0; account < AIHC_ACCOUNT_COUNT; ++account) {
    accounts->bytes[account] =
        (uint64_t)__atomic_load_n(&aihc_region_account_counts[account],
                                  __ATOMIC_RELAXED)
        << AIHC_REGION_SHIFT;
    accounts->max_bytes[account] =
        (uint64_t)__atomic_load_n(&aihc_region_account_max[account],
                                  __ATOMIC_RELAXED)
        << AIHC_REGION_SHIFT;
  }
}

uint64_t aihc_regions_account_bytes(AihcRegionAccount account) {
  return (uint64_t)__atomic_load_n(&aihc_region_account_counts[account],
                                   __ATOMIC_RELAXED)
         << AIHC_REGION_SHIFT;
}
