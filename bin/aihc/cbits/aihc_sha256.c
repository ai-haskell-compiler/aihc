/*
 * SHA-256 (FIPS 180-4) for the digests of a build.
 *
 * A build hashes each source file and each file that it writes. A processor
 * with SHA-256 instructions does this about eight times faster than
 * portable C code. The functions select the instructions when the program
 * runs, thus one executable is correct on each processor.
 */

#include <stdint.h>
#include <string.h>

#if defined(__x86_64__)
#include <cpuid.h>
#include <immintrin.h>
#define AIHC_SHA256_X86 1
#elif defined(__aarch64__) && defined(__ARM_FEATURE_SHA2)
#include <arm_neon.h>
#define AIHC_SHA256_ARM 1
#endif

typedef struct {
  uint32_t state[8];
  uint64_t length;
  uint8_t block[64];
} AihcSha256;

static const uint32_t round_constants[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1,
    0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3,
    0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786,
    0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147,
    0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
    0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b,
    0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a,
    0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208,
    0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

static uint32_t rotate(uint32_t word, unsigned count) {
  return (word >> count) | (word << (32 - count));
}

static void blocks_portable(uint32_t state[8], const uint8_t *data,
                            uint64_t count) {
  for (; count != 0; --count, data += 64) {
    uint32_t w[64];
    for (unsigned i = 0; i < 16; ++i) {
      w[i] = (uint32_t)data[4 * i] << 24 | (uint32_t)data[4 * i + 1] << 16 |
             (uint32_t)data[4 * i + 2] << 8 | (uint32_t)data[4 * i + 3];
    }
    for (unsigned i = 16; i < 64; ++i) {
      uint32_t low = w[i - 15];
      uint32_t high = w[i - 2];
      w[i] = w[i - 16] + (rotate(low, 7) ^ rotate(low, 18) ^ (low >> 3)) +
             w[i - 7] + (rotate(high, 17) ^ rotate(high, 19) ^ (high >> 10));
    }
    uint32_t v[8];
    memcpy(v, state, sizeof(v));
    for (unsigned i = 0; i < 64; ++i) {
      uint32_t first =
          v[7] + (rotate(v[4], 6) ^ rotate(v[4], 11) ^ rotate(v[4], 25)) +
          ((v[4] & v[5]) ^ (~v[4] & v[6])) + round_constants[i] + w[i];
      uint32_t second =
          (rotate(v[0], 2) ^ rotate(v[0], 13) ^ rotate(v[0], 22)) +
          ((v[0] & v[1]) ^ (v[0] & v[2]) ^ (v[1] & v[2]));
      memmove(v + 1, v, 7 * sizeof(v[0]));
      v[4] += first;
      v[0] = first + second;
    }
    for (unsigned i = 0; i < 8; ++i) {
      state[i] += v[i];
    }
  }
}

#if defined(AIHC_SHA256_X86)

/* The SHA instructions, and SSSE3 and SSE4.1 for the shuffles. */
static int has_instructions(void) {
  unsigned a = 0;
  unsigned b = 0;
  unsigned c = 0;
  unsigned d = 0;
  if (!__get_cpuid(1, &a, &b, &c, &d) || (c & bit_SSSE3) == 0 ||
      (c & bit_SSE4_1) == 0) {
    return 0;
  }
  return __get_cpuid_count(7, 0, &a, &b, &c, &d) && (b & bit_SHA) != 0;
}

/* The instructions keep the words A, B, E, F in one register and the words
   C, D, G, H in a second one. */
__attribute__((target("sha,ssse3,sse4.1"))) static void
blocks_instructions(uint32_t state[8], const uint8_t *data, uint64_t count) {
  const __m128i swap =
      _mm_set_epi64x(0x0c0d0e0f08090a0bLL, 0x0405060700010203LL);
  __m128i low = _mm_loadu_si128((const __m128i *)(const void *)state);
  __m128i high = _mm_loadu_si128((const __m128i *)(const void *)(state + 4));
  low = _mm_shuffle_epi32(low, 0xb1);
  high = _mm_shuffle_epi32(high, 0x1b);
  __m128i abef = _mm_alignr_epi8(low, high, 8);
  __m128i cdgh = _mm_blend_epi16(high, low, 0xf0);
  for (; count != 0; --count, data += 64) {
    const __m128i abef_start = abef;
    const __m128i cdgh_start = cdgh;
    __m128i w[4];
    for (unsigned i = 0; i < 16; ++i) {
      if (i < 4) {
        w[i] = _mm_shuffle_epi8(
            _mm_loadu_si128((const __m128i *)(const void *)(data + 16 * i)),
            swap);
      } else {
        __m128i last = w[(i + 3) & 3];
        __m128i sum =
            _mm_add_epi32(_mm_sha256msg1_epu32(w[i & 3], w[(i + 1) & 3]),
                          _mm_alignr_epi8(last, w[(i + 2) & 3], 4));
        w[i & 3] = _mm_sha256msg2_epu32(sum, last);
      }
      __m128i words = _mm_add_epi32(
          w[i & 3],
          _mm_loadu_si128((const __m128i *)(const void *)(round_constants +
                                                          4 * (size_t)i)));
      cdgh = _mm_sha256rnds2_epu32(cdgh, abef, words);
      abef = _mm_sha256rnds2_epu32(abef, cdgh, _mm_shuffle_epi32(words, 0x0e));
    }
    abef = _mm_add_epi32(abef, abef_start);
    cdgh = _mm_add_epi32(cdgh, cdgh_start);
  }
  low = _mm_shuffle_epi32(abef, 0x1b);
  high = _mm_shuffle_epi32(cdgh, 0xb1);
  _mm_storeu_si128((__m128i *)(void *)state, _mm_blend_epi16(low, high, 0xf0));
  _mm_storeu_si128((__m128i *)(void *)(state + 4),
                   _mm_alignr_epi8(high, low, 8));
}

#elif defined(AIHC_SHA256_ARM)

/* The compiler makes code for processors that all have the instructions, as
   on a Mac. */
static int has_instructions(void) { return 1; }

static void blocks_instructions(uint32_t state[8], const uint8_t *data,
                                uint64_t count) {
  uint32x4_t abcd = vld1q_u32(state);
  uint32x4_t efgh = vld1q_u32(state + 4);
  for (; count != 0; --count, data += 64) {
    const uint32x4_t abcd_start = abcd;
    const uint32x4_t efgh_start = efgh;
    uint32x4_t w[4];
    for (unsigned i = 0; i < 16; ++i) {
      if (i < 4) {
        w[i] = vreinterpretq_u32_u8(vrev32q_u8(vld1q_u8(data + 16 * i)));
      } else {
        w[i & 3] = vsha256su1q_u32(vsha256su0q_u32(w[i & 3], w[(i + 1) & 3]),
                                   w[(i + 2) & 3], w[(i + 3) & 3]);
      }
      uint32x4_t words =
          vaddq_u32(w[i & 3], vld1q_u32(round_constants + 4 * (size_t)i));
      const uint32x4_t before = abcd;
      abcd = vsha256hq_u32(abcd, efgh, words);
      efgh = vsha256h2q_u32(efgh, before, words);
    }
    abcd = vaddq_u32(abcd, abcd_start);
    efgh = vaddq_u32(efgh, efgh_start);
  }
  vst1q_u32(state, abcd);
  vst1q_u32(state + 4, efgh);
}

#else

static int has_instructions(void) { return 0; }

static void blocks_instructions(uint32_t state[8], const uint8_t *data,
                                uint64_t count) {
  blocks_portable(state, data, count);
}

#endif

/* Two threads can make the choice at the same time. Both make the same one.
   The program keeps the choice, because the question to the processor is
   slow in a virtual machine: it stops the machine each time. */
static void blocks(uint32_t state[8], const uint8_t *data, uint64_t count) {
  static int choice = 0;
  int chosen = __atomic_load_n(&choice, __ATOMIC_RELAXED);
  if (chosen == 0) {
    chosen = has_instructions() ? 1 : 2;
    __atomic_store_n(&choice, chosen, __ATOMIC_RELAXED);
  }
  if (chosen == 1) {
    blocks_instructions(state, data, count);
  } else {
    blocks_portable(state, data, count);
  }
}

uint64_t aihc_sha256_state_bytes(void) { return sizeof(AihcSha256); }

void aihc_sha256_init(AihcSha256 *context) {
  static const uint32_t start[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372,
                                    0xa54ff53a, 0x510e527f, 0x9b05688c,
                                    0x1f83d9ab, 0x5be0cd19};
  memcpy(context->state, start, sizeof(start));
  context->length = 0;
}

void aihc_sha256_update(AihcSha256 *context, const uint8_t *data,
                        uint64_t size) {
  uint64_t held = context->length % 64;
  context->length += size;
  if (held != 0) {
    uint64_t taken = size < 64 - held ? size : 64 - held;
    memcpy(context->block + held, data, taken);
    if (held + taken < 64) {
      return;
    }
    blocks(context->state, context->block, 1);
    data += taken;
    size -= taken;
  }
  if (size >= 64) {
    blocks(context->state, data, size / 64);
    data += size - size % 64;
    size %= 64;
  }
  if (size != 0) {
    memcpy(context->block, data, size);
  }
}

void aihc_sha256_finish(AihcSha256 *context, uint8_t digest[32]) {
  uint64_t bits = context->length * 8;
  uint64_t held = context->length % 64;
  uint8_t padding[72] = {0x80};
  uint64_t zeros = held < 56 ? 56 - held : 120 - held;
  for (unsigned i = 0; i < 8; ++i) {
    padding[zeros + i] = (uint8_t)(bits >> (56 - 8 * i));
  }
  aihc_sha256_update(context, padding, zeros + 8);
  for (unsigned i = 0; i < 32; ++i) {
    digest[i] = (uint8_t)(context->state[i / 4] >> (24 - 8 * (i % 4)));
  }
}
