/* The parallel bit operations for a target without an instruction for them.
   The linux-amd64-portable target calls these functions, because pdep and
   pext need BMI2. See Aihc.Amd64.Portable. */

#include <stdint.h>

uint64_t aihc_bit_deposit(uint64_t source, uint64_t mask);
uint64_t aihc_bit_extract(uint64_t source, uint64_t mask);

/* Move the low bits of the source to the set bits of the mask, in order. */
uint64_t aihc_bit_deposit(uint64_t source, uint64_t mask) {
  uint64_t result = 0;
  while (mask != 0) {
    uint64_t lowest = mask & (0 - mask);
    result |= lowest & (0 - (source & 1));
    source >>= 1;
    mask ^= lowest;
  }
  return result;
}

/* Move the source bits at the set bits of the mask to the low bits, in
   order. */
uint64_t aihc_bit_extract(uint64_t source, uint64_t mask) {
  uint64_t result = 0;
  uint64_t bit = 1;
  while (mask != 0) {
    uint64_t lowest = mask & (0 - mask);
    result |= bit & (0 - (uint64_t)((source & lowest) != 0));
    bit <<= 1;
    mask ^= lowest;
  }
  return result;
}
