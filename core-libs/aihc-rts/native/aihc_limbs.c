/* The limb kernels of Integer arithmetic.

   Each kernel reads n limbs at up, multiplies them by the limb v, and
   writes n limbs at rp. A limb is a 64-bit word, and the least significant
   limb is first. The kernels have the semantics of the GMP functions
   mpn_mul_1, mpn_addmul_1 and mpn_submul_1:

   - aihc_limbs_mul_1 sets rp to up * v.
   - aihc_limbs_addmul_1 adds up * v to rp.
   - aihc_limbs_submul_1 subtracts up * v from rp.

   Each kernel returns the limb that does not fit in n limbs: the carry,
   or for the subtraction the amount to subtract from the next limb. The
   count n can be zero. The ranges of mul_1 must not overlap. For the
   other two kernels, rp and up must be equal or must not overlap.

   The x86-64 and AArch64 kernels are hand-scheduled assembly. They do four
   limbs in each iteration and keep the carry in the flags in a group of
   four limbs. The x86-64 kernels use mulx (BMI2). The llvm target of aihc
   also makes programs for processors without BMI2. Thus, on x86-64, each
   kernel examines the processor and uses the portable C kernel when there
   is no mulx. All other targets use the portable C kernels. */

#include <stdint.h>

uint64_t aihc_limbs_mul_1(uint64_t *rp, const uint64_t *up, int64_t n,
                          uint64_t v);
uint64_t aihc_limbs_addmul_1(uint64_t *rp, const uint64_t *up, int64_t n,
                             uint64_t v);
uint64_t aihc_limbs_submul_1(uint64_t *rp, const uint64_t *up, int64_t n,
                             uint64_t v);
void aihc_limbs_square(uint64_t *rp, const uint64_t *up, int64_t n);
void aihc_limbs_divide(uint64_t *qp, uint64_t *np, int64_t top,
                       const uint64_t *dp, int64_t dn, uint64_t inverse,
                       int64_t want_quotient);

/* The product of two limbs as a high and a low limb. */
static inline void aihc_limbs_product(uint64_t left, uint64_t right,
                                      uint64_t *high, uint64_t *low) {
#if defined(__SIZEOF_INT128__)
  __extension__ typedef unsigned __int128 aihc_limbs_wide;
  aihc_limbs_wide product = (aihc_limbs_wide)left * right;
  *high = (uint64_t)(product >> 64);
  *low = (uint64_t)product;
#else
  uint64_t leftLow = left & 0xffffffffu;
  uint64_t leftHigh = left >> 32;
  uint64_t rightLow = right & 0xffffffffu;
  uint64_t rightHigh = right >> 32;
  uint64_t lowLow = leftLow * rightLow;
  uint64_t highLow = leftHigh * rightLow;
  uint64_t lowHigh = leftLow * rightHigh;
  uint64_t highHigh = leftHigh * rightHigh;
  uint64_t middle = (lowLow >> 32) + (highLow & 0xffffffffu) + lowHigh;
  *high = highHigh + (highLow >> 32) + (middle >> 32);
  *low = (middle << 32) | (lowLow & 0xffffffffu);
#endif
}

#if defined(__APPLE__)
#define AIHC_LIMBS_SYMBOL(name) "_" #name
#else
#define AIHC_LIMBS_SYMBOL(name) #name
#endif

#define AIHC_LIMBS_ENTRY(name)                                                 \
  ".globl " AIHC_LIMBS_SYMBOL(name) "\n"                                       \
                                    ".p2align 4\n" AIHC_LIMBS_SYMBOL(          \
                                        name) ":\n"

#if defined(__x86_64__)

/* System V and Darwin: rdi = rp, rsi = up, rdx = n, rcx = v. mulx takes
   its multiplier in rdx. rax holds the carry limb of the products. The
   remainder loop does n mod 4 limbs first. The main loop has two carry
   chains. The first chain adds each high half to the next low half. The
   second chain adds the four sums to rp, or subtracts them from it. r8
   keeps the carry flag of the second chain between iterations as 0 or -1,
   and "add r8, r8" puts it back in the flag. Thus the second chain of an
   iteration does not wait for the first chain of the next iteration, and
   the processor can do the two chains at the same time. r12 holds the
   iteration count. mulx, lea, mov and dec do not change the carry flag. */
__asm__(".text\n" AIHC_LIMBS_ENTRY(
    aihc_limbs_addmul_1_mulx) "  pushq %rbx\n"
                              "  pushq %rbp\n"
                              "  pushq %r12\n"
                              "  movq %rdx, %r8\n"
                              "  movq %rcx, %rdx\n"
                              "  xorl %eax, %eax\n"
                              "  movq %r8, %rcx\n"
                              "  shrq $2, %r8\n"
                              "  andq $3, %rcx\n"
                              "  jz 2f\n"
                              "1:\n"
                              "  mulxq (%rsi), %r9, %r10\n"
                              "  addq %rax, %r9\n"
                              "  adcq $0, %r10\n"
                              "  addq %r9, (%rdi)\n"
                              "  adcq $0, %r10\n"
                              "  movq %r10, %rax\n"
                              "  leaq 8(%rsi), %rsi\n"
                              "  leaq 8(%rdi), %rdi\n"
                              "  decq %rcx\n"
                              "  jnz 1b\n"
                              "2:\n"
                              "  movq %r8, %r10\n"
                              "  xorl %r8d, %r8d\n"
                              "  testq %r10, %r10\n"
                              "  jz 4f\n"
                              "  movq %r10, %r12\n"
                              ".p2align 5\n"
                              "3:\n"
                              "  mulxq (%rsi), %r9, %r10\n"
                              "  addq %rax, %r9\n"
                              "  mulxq 8(%rsi), %r11, %rbx\n"
                              "  adcq %r10, %r11\n"
                              "  mulxq 16(%rsi), %rcx, %r10\n"
                              "  adcq %rbx, %rcx\n"
                              "  mulxq 24(%rsi), %rbp, %rax\n"
                              "  adcq %r10, %rbp\n"
                              "  adcq $0, %rax\n"
                              "  addq %r8, %r8\n"
                              "  adcq (%rdi), %r9\n"
                              "  adcq 8(%rdi), %r11\n"
                              "  adcq 16(%rdi), %rcx\n"
                              "  adcq 24(%rdi), %rbp\n"
                              "  sbbq %r8, %r8\n"
                              "  movq %r9, (%rdi)\n"
                              "  movq %r11, 8(%rdi)\n"
                              "  movq %rcx, 16(%rdi)\n"
                              "  movq %rbp, 24(%rdi)\n"
                              "  leaq 32(%rsi), %rsi\n"
                              "  leaq 32(%rdi), %rdi\n"
                              "  decq %r12\n"
                              "  jnz 3b\n"
                              "4:\n"
                              "  subq %r8, %rax\n"
                              "  popq %r12\n"
                              "  popq %rbp\n"
                              "  popq %rbx\n"
                              "  retq\n");

__asm__(".text\n" AIHC_LIMBS_ENTRY(
    aihc_limbs_submul_1_mulx) "  pushq %rbx\n"
                              "  pushq %rbp\n"
                              "  pushq %r12\n"
                              "  pushq %r13\n"
                              "  pushq %r14\n"
                              "  movq %rdx, %r8\n"
                              "  movq %rcx, %rdx\n"
                              "  xorl %eax, %eax\n"
                              "  movq %r8, %rcx\n"
                              "  shrq $2, %r8\n"
                              "  andq $3, %rcx\n"
                              "  jz 2f\n"
                              "1:\n"
                              "  mulxq (%rsi), %r9, %r10\n"
                              "  addq %rax, %r9\n"
                              "  adcq $0, %r10\n"
                              "  subq %r9, (%rdi)\n"
                              "  adcq $0, %r10\n"
                              "  movq %r10, %rax\n"
                              "  leaq 8(%rsi), %rsi\n"
                              "  leaq 8(%rdi), %rdi\n"
                              "  decq %rcx\n"
                              "  jnz 1b\n"
                              "2:\n"
                              "  movq %r8, %r10\n"
                              "  xorl %r8d, %r8d\n"
                              "  testq %r10, %r10\n"
                              "  jz 4f\n"
                              "  movq %r10, %r12\n"
                              ".p2align 5\n"
                              "3:\n"
                              "  mulxq (%rsi), %r9, %r10\n"
                              "  addq %rax, %r9\n"
                              "  mulxq 8(%rsi), %r11, %rbx\n"
                              "  adcq %r10, %r11\n"
                              "  mulxq 16(%rsi), %rcx, %r10\n"
                              "  adcq %rbx, %rcx\n"
                              "  mulxq 24(%rsi), %rbp, %rax\n"
                              "  adcq %r10, %rbp\n"
                              "  adcq $0, %rax\n"
                              "  movq (%rdi), %r10\n"
                              "  movq 8(%rdi), %rbx\n"
                              "  movq 16(%rdi), %r13\n"
                              "  movq 24(%rdi), %r14\n"
                              "  addq %r8, %r8\n"
                              "  sbbq %r9, %r10\n"
                              "  sbbq %r11, %rbx\n"
                              "  sbbq %rcx, %r13\n"
                              "  sbbq %rbp, %r14\n"
                              "  sbbq %r8, %r8\n"
                              "  movq %r10, (%rdi)\n"
                              "  movq %rbx, 8(%rdi)\n"
                              "  movq %r13, 16(%rdi)\n"
                              "  movq %r14, 24(%rdi)\n"
                              "  leaq 32(%rsi), %rsi\n"
                              "  leaq 32(%rdi), %rdi\n"
                              "  decq %r12\n"
                              "  jnz 3b\n"
                              "4:\n"
                              "  subq %r8, %rax\n"
                              "  popq %r14\n"
                              "  popq %r13\n"
                              "  popq %r12\n"
                              "  popq %rbp\n"
                              "  popq %rbx\n"
                              "  retq\n");

__asm__(".text\n" AIHC_LIMBS_ENTRY(
    aihc_limbs_mul_1_mulx) "  pushq %rbx\n"
                           "  pushq %rbp\n"
                           "  pushq %r12\n"
                           "  movq %rdx, %r8\n"
                           "  movq %rcx, %rdx\n"
                           "  xorl %eax, %eax\n"
                           "  movq %r8, %rcx\n"
                           "  shrq $2, %r8\n"
                           "  andq $3, %rcx\n"
                           "  jz 2f\n"
                           "1:\n"
                           "  mulxq (%rsi), %r9, %r10\n"
                           "  addq %rax, %r9\n"
                           "  adcq $0, %r10\n"
                           "  movq %r9, (%rdi)\n"
                           "  movq %r10, %rax\n"
                           "  leaq 8(%rsi), %rsi\n"
                           "  leaq 8(%rdi), %rdi\n"
                           "  decq %rcx\n"
                           "  jnz 1b\n"
                           "2:\n"
                           "  movq %r8, %r10\n"
                           "  xorl %r8d, %r8d\n"
                           "  testq %r10, %r10\n"
                           "  jz 4f\n"
                           "  movq %r10, %r12\n"
                           ".p2align 5\n"
                           "3:\n"
                           "  mulxq (%rsi), %r9, %r10\n"
                           "  addq %rax, %r9\n"
                           "  mulxq 8(%rsi), %r11, %rbx\n"
                           "  adcq %r10, %r11\n"
                           "  mulxq 16(%rsi), %rcx, %r10\n"
                           "  adcq %rbx, %rcx\n"
                           "  mulxq 24(%rsi), %rbp, %rax\n"
                           "  adcq %r10, %rbp\n"
                           "  adcq $0, %rax\n"
                           "  movq %r9, (%rdi)\n"
                           "  movq %r11, 8(%rdi)\n"
                           "  movq %rcx, 16(%rdi)\n"
                           "  movq %rbp, 24(%rdi)\n"
                           "  leaq 32(%rsi), %rsi\n"
                           "  leaq 32(%rdi), %rdi\n"
                           "  decq %r12\n"
                           "  jnz 3b\n"
                           "4:\n"
                           "  popq %r12\n"
                           "  popq %rbp\n"
                           "  popq %rbx\n"
                           "  retq\n");

#elif defined(__aarch64__)

/* AAPCS64 and Darwin: x0 = rp, x1 = up, x2 = n, x3 = v. x4 holds the
   carry limb. The kernels use only the registers x0 to x17, which a call
   does not keep, thus they save no register. In AArch64, the carry flag
   is set when a subtraction does not borrow, thus the subtraction kernel
   adds one to the carry limb when the flag is clear. */
__asm__(
    ".text\n" AIHC_LIMBS_ENTRY(aihc_limbs_addmul_1) "  mov x4, #0\n"
                                                    "  and x5, x2, #3\n"
                                                    "  cbz x5, 2f\n"
                                                    "1:\n"
                                                    "  ldr x6, [x1], #8\n"
                                                    "  mul x7, x6, x3\n"
                                                    "  umulh x8, x6, x3\n"
                                                    "  adds x7, x7, x4\n"
                                                    "  adc x8, x8, xzr\n"
                                                    "  ldr x9, [x0]\n"
                                                    "  adds x9, x9, x7\n"
                                                    "  adc x4, x8, xzr\n"
                                                    "  str x9, [x0], #8\n"
                                                    "  sub x5, x5, #1\n"
                                                    "  cbnz x5, 1b\n"
                                                    "2:\n"
                                                    "  lsr x2, x2, #2\n"
                                                    "  cbz x2, 4f\n"
                                                    "3:\n"
                                                    "  ldp x6, x7, [x1], #16\n"
                                                    "  ldp x8, x9, [x1], #16\n"
                                                    "  mul x10, x6, x3\n"
                                                    "  umulh x11, x6, x3\n"
                                                    "  mul x12, x7, x3\n"
                                                    "  umulh x13, x7, x3\n"
                                                    "  mul x14, x8, x3\n"
                                                    "  umulh x15, x8, x3\n"
                                                    "  mul x16, x9, x3\n"
                                                    "  umulh x17, x9, x3\n"
                                                    "  adds x10, x10, x4\n"
                                                    "  adcs x12, x12, x11\n"
                                                    "  adcs x14, x14, x13\n"
                                                    "  adcs x16, x16, x15\n"
                                                    "  adc x4, x17, xzr\n"
                                                    "  ldp x6, x7, [x0]\n"
                                                    "  ldp x8, x9, [x0, #16]\n"
                                                    "  adds x6, x6, x10\n"
                                                    "  adcs x7, x7, x12\n"
                                                    "  adcs x8, x8, x14\n"
                                                    "  adcs x9, x9, x16\n"
                                                    "  adc x4, x4, xzr\n"
                                                    "  stp x8, x9, [x0, #16]\n"
                                                    "  stp x6, x7, [x0], #32\n"
                                                    "  sub x2, x2, #1\n"
                                                    "  cbnz x2, 3b\n"
                                                    "4:\n"
                                                    "  mov x0, x4\n"
                                                    "  ret\n");

__asm__(
    ".text\n" AIHC_LIMBS_ENTRY(aihc_limbs_submul_1) "  mov x4, #0\n"
                                                    "  and x5, x2, #3\n"
                                                    "  cbz x5, 2f\n"
                                                    "1:\n"
                                                    "  ldr x6, [x1], #8\n"
                                                    "  mul x7, x6, x3\n"
                                                    "  umulh x8, x6, x3\n"
                                                    "  adds x7, x7, x4\n"
                                                    "  adc x8, x8, xzr\n"
                                                    "  ldr x9, [x0]\n"
                                                    "  subs x9, x9, x7\n"
                                                    "  cinc x4, x8, cc\n"
                                                    "  str x9, [x0], #8\n"
                                                    "  sub x5, x5, #1\n"
                                                    "  cbnz x5, 1b\n"
                                                    "2:\n"
                                                    "  lsr x2, x2, #2\n"
                                                    "  cbz x2, 4f\n"
                                                    "3:\n"
                                                    "  ldp x6, x7, [x1], #16\n"
                                                    "  ldp x8, x9, [x1], #16\n"
                                                    "  mul x10, x6, x3\n"
                                                    "  umulh x11, x6, x3\n"
                                                    "  mul x12, x7, x3\n"
                                                    "  umulh x13, x7, x3\n"
                                                    "  mul x14, x8, x3\n"
                                                    "  umulh x15, x8, x3\n"
                                                    "  mul x16, x9, x3\n"
                                                    "  umulh x17, x9, x3\n"
                                                    "  adds x10, x10, x4\n"
                                                    "  adcs x12, x12, x11\n"
                                                    "  adcs x14, x14, x13\n"
                                                    "  adcs x16, x16, x15\n"
                                                    "  adc x4, x17, xzr\n"
                                                    "  ldp x6, x7, [x0]\n"
                                                    "  ldp x8, x9, [x0, #16]\n"
                                                    "  subs x6, x6, x10\n"
                                                    "  sbcs x7, x7, x12\n"
                                                    "  sbcs x8, x8, x14\n"
                                                    "  sbcs x9, x9, x16\n"
                                                    "  cinc x4, x4, cc\n"
                                                    "  stp x8, x9, [x0, #16]\n"
                                                    "  stp x6, x7, [x0], #32\n"
                                                    "  sub x2, x2, #1\n"
                                                    "  cbnz x2, 3b\n"
                                                    "4:\n"
                                                    "  mov x0, x4\n"
                                                    "  ret\n");

__asm__(
    ".text\n" AIHC_LIMBS_ENTRY(aihc_limbs_mul_1) "  mov x4, #0\n"
                                                 "  and x5, x2, #3\n"
                                                 "  cbz x5, 2f\n"
                                                 "1:\n"
                                                 "  ldr x6, [x1], #8\n"
                                                 "  mul x7, x6, x3\n"
                                                 "  umulh x8, x6, x3\n"
                                                 "  adds x7, x7, x4\n"
                                                 "  adc x4, x8, xzr\n"
                                                 "  str x7, [x0], #8\n"
                                                 "  sub x5, x5, #1\n"
                                                 "  cbnz x5, 1b\n"
                                                 "2:\n"
                                                 "  lsr x2, x2, #2\n"
                                                 "  cbz x2, 4f\n"
                                                 "3:\n"
                                                 "  ldp x6, x7, [x1], #16\n"
                                                 "  ldp x8, x9, [x1], #16\n"
                                                 "  mul x10, x6, x3\n"
                                                 "  umulh x11, x6, x3\n"
                                                 "  mul x12, x7, x3\n"
                                                 "  umulh x13, x7, x3\n"
                                                 "  mul x14, x8, x3\n"
                                                 "  umulh x15, x8, x3\n"
                                                 "  mul x16, x9, x3\n"
                                                 "  umulh x17, x9, x3\n"
                                                 "  adds x10, x10, x4\n"
                                                 "  adcs x12, x12, x11\n"
                                                 "  adcs x14, x14, x13\n"
                                                 "  adcs x16, x16, x15\n"
                                                 "  adc x4, x17, xzr\n"
                                                 "  stp x14, x16, [x0, #16]\n"
                                                 "  stp x10, x12, [x0], #32\n"
                                                 "  sub x2, x2, #1\n"
                                                 "  cbnz x2, 3b\n"
                                                 "4:\n"
                                                 "  mov x0, x4\n"
                                                 "  ret\n");

#endif

#if !defined(__aarch64__)

static uint64_t aihc_limbs_mul_1_portable(uint64_t *rp, const uint64_t *up,
                                          int64_t n, uint64_t v) {
  uint64_t carry = 0;
  for (int64_t index = 0; index < n; index++) {
    uint64_t high;
    uint64_t low;
    aihc_limbs_product(up[index], v, &high, &low);
    low += carry;
    rp[index] = low;
    carry = high + (low < carry);
  }
  return carry;
}

static uint64_t aihc_limbs_addmul_1_portable(uint64_t *rp, const uint64_t *up,
                                             int64_t n, uint64_t v) {
  uint64_t carry = 0;
  for (int64_t index = 0; index < n; index++) {
    uint64_t high;
    uint64_t low;
    aihc_limbs_product(up[index], v, &high, &low);
    low += carry;
    high += low < carry;
    uint64_t result = rp[index] + low;
    rp[index] = result;
    carry = high + (result < low);
  }
  return carry;
}

static uint64_t aihc_limbs_submul_1_portable(uint64_t *rp, const uint64_t *up,
                                             int64_t n, uint64_t v) {
  uint64_t carry = 0;
  for (int64_t index = 0; index < n; index++) {
    uint64_t high;
    uint64_t low;
    aihc_limbs_product(up[index], v, &high, &low);
    low += carry;
    high += low < carry;
    uint64_t word = rp[index];
    rp[index] = word - low;
    carry = high + (word < low);
  }
  return carry;
}

#if defined(__x86_64__)

uint64_t aihc_limbs_mul_1_mulx(uint64_t *rp, const uint64_t *up, int64_t n,
                               uint64_t v);
uint64_t aihc_limbs_addmul_1_mulx(uint64_t *rp, const uint64_t *up, int64_t n,
                                  uint64_t v);
uint64_t aihc_limbs_submul_1_mulx(uint64_t *rp, const uint64_t *up, int64_t n,
                                  uint64_t v);

/* The test is one load and one branch. The compiler runtime library reads
   the properties of the processor before main starts. */
#define AIHC_LIMBS_KERNEL(name)                                                \
  (__builtin_cpu_supports("bmi2") ? name##_mulx : name##_portable)

#else

#define AIHC_LIMBS_KERNEL(name) name##_portable

#endif

uint64_t aihc_limbs_mul_1(uint64_t *rp, const uint64_t *up, int64_t n,
                          uint64_t v) {
  return AIHC_LIMBS_KERNEL(aihc_limbs_mul_1)(rp, up, n, v);
}

uint64_t aihc_limbs_addmul_1(uint64_t *rp, const uint64_t *up, int64_t n,
                             uint64_t v) {
  return AIHC_LIMBS_KERNEL(aihc_limbs_addmul_1)(rp, up, n, v);
}

uint64_t aihc_limbs_submul_1(uint64_t *rp, const uint64_t *up, int64_t n,
                             uint64_t v) {
  return AIHC_LIMBS_KERNEL(aihc_limbs_submul_1)(rp, up, n, v);
}

#endif

/* Set the 2n limbs at rp to the square of the n limbs at up. The count n
   is one or more, and the ranges must not overlap. A square computes each
   product of two different limbs one time. Thus it does about half of the
   limb products of a general product.

   The rows add the products of two different limbs: row i adds the limbs
   above i times limb i at the position 2i + 1. The first row writes its
   limbs, thus the result needs no zero limbs before it. Then one pass
   doubles that sum and adds the square of each limb. The sum of the cross
   products is less than half of the square. Thus the shift and the final
   carry do not go out of the result. */
void aihc_limbs_square(uint64_t *rp, const uint64_t *up, int64_t n) {
  rp[n] = aihc_limbs_mul_1(rp + 1, up + 1, n - 1, up[0]);
  for (int64_t index = 1; index < n - 1; index++) {
    rp[n + index] = aihc_limbs_addmul_1(rp + 2 * index + 1, up + index + 1,
                                        n - 1 - index, up[index]);
  }
  /* The rows wrote the limbs 1 to 2n - 2. The limbs 0 and 2n - 1 of the
     sum are zero. */
  uint64_t shifted = 0;
  uint64_t carry = 0;
  for (int64_t index = 0; index < n; index++) {
    uint64_t low = index == 0 ? 0 : rp[2 * index];
    uint64_t high = index == n - 1 ? 0 : rp[2 * index + 1];
    uint64_t doubled_low = (low << 1) | shifted;
    uint64_t doubled_high = (high << 1) | (low >> 63);
    shifted = high >> 63;
    uint64_t square_high;
    uint64_t square_low;
    aihc_limbs_product(up[index], up[index], &square_high, &square_low);
    uint64_t partial_low = doubled_low + square_low;
    uint64_t carry_low = partial_low < doubled_low;
    uint64_t result_low = partial_low + carry;
    carry_low += result_low < partial_low;
    uint64_t partial_high = doubled_high + square_high;
    uint64_t carry_high = partial_high < doubled_high;
    uint64_t result_high = partial_high + carry_low;
    carry_high += result_high < partial_high;
    rp[2 * index] = result_low;
    rp[2 * index + 1] = result_high;
    carry = carry_high;
  }
}

/* Divide the three limbs (high, low, next) by the two limbs (top, second)
   with the reciprocal of the divisor (Moller and Granlund, "Improved
   division by invariant integers", 2011). The caller makes sure that
   (high, low) is less than (top, second). */
static inline uint64_t aihc_limbs_divide_three_by_two(
    uint64_t high, uint64_t low, uint64_t next, uint64_t top, uint64_t second,
    uint64_t inverse, uint64_t *remainder_high, uint64_t *remainder_low) {
  uint64_t product_high;
  uint64_t product_low;
  aihc_limbs_product(inverse, high, &product_high, &product_low);
  uint64_t fraction = product_low + low;
  uint64_t estimate = product_high + high + (fraction < product_low);
  uint64_t partial_high = low - estimate * top;
  uint64_t partial_low = next - second;
  uint64_t borrow = next < second;
  uint64_t term_high;
  uint64_t term_low;
  aihc_limbs_product(second, estimate, &term_high, &term_low);
  uint64_t result_low = partial_low - term_low;
  uint64_t borrow1 = partial_low < term_low;
  uint64_t result_high = partial_high - top - borrow - (term_high + borrow1);
  /* The estimate is one too small or correct, with about equal chances. A
     branch here is one that the processor cannot predict, thus a mask
     selects the result. The mask has each bit set when the estimate stays
     and the remainder gets the divisor back. */
  uint64_t mask = (uint64_t)0 - (uint64_t)(result_high >= fraction);
  estimate += (uint64_t)1 + mask;
  uint64_t restored_low = result_low + (mask & second);
  result_high = result_high + (mask & top) + (restored_low < result_low);
  result_low = restored_low;
  if (__builtin_expect(result_high > top ||
                           (result_high == top && result_low >= second),
                       0)) {
    uint64_t borrow2 = result_low < second;
    estimate++;
    result_high = result_high - top - borrow2;
    result_low = result_low - second;
  }
  *remainder_high = result_high;
  *remainder_low = result_low;
  return estimate;
}

/* The schoolbook division of a normalized dividend by a normalized divisor
   of dn >= 2 limbs. np has top + dn + 1 limbs, and the highest dn limbs of
   it are less than the divisor. inverse is the reciprocal of the two top
   divisor limbs. At the end, the low dn limbs of np are the remainder and
   the limbs above it are zero. If want_quotient is not zero, the kernel
   writes the top + 1 quotient limbs at qp. */
void aihc_limbs_divide(uint64_t *qp, uint64_t *np, int64_t top,
                       const uint64_t *dp, int64_t dn, uint64_t inverse,
                       int64_t want_quotient) {
  uint64_t divisor_top = dp[dn - 1];
  uint64_t divisor_second = dp[dn - 2];
  if (top < 0) {
    return;
  }
  /* The two top limbs of the window. A step computes the limbs for the
     next step, thus the next step does not load them from the limbs that
     this step stored a moment before. */
  uint64_t high = np[top + dn];
  uint64_t low = np[top + dn - 1];
  for (int64_t offset = top; offset >= 0; offset--) {
    uint64_t *window = np + offset;
    uint64_t quotient;
    uint64_t borrow;
    uint64_t next_high;
    uint64_t next_low;
    if (__builtin_expect(high == divisor_top && low == divisor_second, 0)) {
      /* The quotient limb is the maximum limb. */
      quotient = ~(uint64_t)0;
      uint64_t carry = aihc_limbs_submul_1(window, dp, dn, quotient);
      window[dn] = high - carry;
      borrow = high < carry;
      next_high = window[dn - 1];
      next_low = window[dn - 2];
    } else {
      uint64_t remainder_high;
      uint64_t remainder_low;
      quotient = aihc_limbs_divide_three_by_two(
          high, low, window[dn - 2], divisor_top, divisor_second, inverse,
          &remainder_high, &remainder_low);
      uint64_t carry = aihc_limbs_submul_1(window, dp, dn - 2, quotient);
      uint64_t borrow_low = remainder_low < carry;
      next_low = remainder_low - carry;
      borrow = remainder_high < borrow_low;
      next_high = remainder_high - borrow_low;
      window[dn - 2] = next_low;
      window[dn - 1] = next_high;
      window[dn] = (uint64_t)0 - borrow;
    }
    if (__builtin_expect(borrow != 0, 0)) {
      /* The estimate was one too large: add one divisor back. */
      uint64_t carry = 0;
      for (int64_t index = 0; index < dn; index++) {
        uint64_t sum = window[index] + dp[index];
        uint64_t result = sum + carry;
        carry = (uint64_t)(sum < dp[index]) + (uint64_t)(result < sum);
        window[index] = result;
      }
      window[dn] += carry;
      quotient--;
      next_high = window[dn - 1];
      next_low = window[dn - 2];
    }
    high = next_high;
    low = next_low;
    if (want_quotient != 0) {
      qp[offset] = quotient;
    }
  }
}
