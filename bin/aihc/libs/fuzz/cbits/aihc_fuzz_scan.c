/* The search for used counters in the map of a run. See foldCounters in
   Aihc.Fuzz.Coverage.

   The fuzzer looks at the full map after each run, and most of the map is
   zero. In Haskell, this loop took more time than the run of a small
   program. */

#include <stdint.h>

uint64_t aihc_fuzz_next_word(const uint64_t *words, uint64_t index,
                             uint64_t size);

/* The position of the first word that is not zero, from the index to the
   end. The result is the size when there is no such word. The size must be a
   multiple of eight. */
uint64_t aihc_fuzz_next_word(const uint64_t *words, uint64_t index,
                             uint64_t size) {
  for (; index < size && index % 8 != 0; index++) {
    if (words[index] != 0) {
      return index;
    }
  }
  for (; index < size; index += 8) {
    const uint64_t *block = words + index;
    if ((block[0] | block[1] | block[2] | block[3] | block[4] | block[5] |
         block[6] | block[7]) != 0) {
      break;
    }
  }
  while (index < size && words[index] == 0) {
    index++;
  }
  return index;
}
