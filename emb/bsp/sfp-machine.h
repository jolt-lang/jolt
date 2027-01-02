/* sfp-machine.h — Xtensa (ESP32) machine definitions for the GCC soft-float
   (soft-fp) framework, compiled for the call0 ABI.

   The ESP32 (Xtensa LX6) has no hardware FPU, and the stock xtensa-esp-elf
   libgcc soft-float routines are built windowed (entry/retw), which faults
   under the call0 ABI this firmware uses. Rather than hand-write IEEE math, we
   compile GCC's own soft-fp C routines (libgcc/soft-fp/*.c) for call0; this
   file supplies the machine-dependent half of that framework.

   Word type is 32-bit, little-endian. Rounding is the soft-fp default
   (round-to-nearest-even); FP exceptions are ignored (there is no FP status
   register to report them to). */

#define _FP_W_TYPE_SIZE		32
#define _FP_W_TYPE		unsigned int
#define _FP_WS_TYPE		signed int
#define _FP_I_TYPE		int

/* longlong.h-style word types referenced by the soft-fp meat macros. */
#define UWtype		_FP_W_TYPE
#define UDWtype		unsigned long long
#define W_TYPE_SIZE	_FP_W_TYPE_SIZE

/* Result type of a floating-point comparison; must match the target's
   __libgcc_cmp_return__ mode. */
typedef int __gcc_CMPtype __attribute__ ((mode (__libgcc_cmp_return__)));
#define CMPtype __gcc_CMPtype

/* 32x32 -> 64 product: high word into wh, low word into wl. */
#define umul_ppmm(wh, wl, u, v)				\
  do {							\
    UDWtype _je_p = (UDWtype)(u) * (UDWtype)(v);		\
    (wl) = (UWtype)_je_p;				\
    (wh) = (UWtype)(_je_p >> W_TYPE_SIZE);		\
  } while (0)

/* 64-bit / 32-bit -> 32-bit quotient and remainder: (n1:n0) / d, assuming
   n1 < d so the quotient fits in one word. */
#define udiv_qrnnd(q, r, n1, n0, d)			\
  do {							\
    UDWtype _je_n = (((UDWtype)(n1)) << W_TYPE_SIZE) | (UDWtype)(n0); \
    UDWtype _je_q = _je_n / (UDWtype)(d);		\
    (q) = (UWtype)_je_q;				\
    (r) = (UWtype)(_je_n - _je_q * (UDWtype)(d));	\
  } while (0)

/* Two-word add / subtract; the carry/borrow out of the high word is lost. */
#define add_ssaaaa(sh, sl, ah, al, bh, bl)		\
  do {							\
    UDWtype _je_l = (UDWtype)(al) + (UDWtype)(bl);	\
    (sl) = (UWtype)_je_l;				\
    (sh) = (UWtype)((UDWtype)(ah) + (UDWtype)(bh)	\
		    + (_je_l >> W_TYPE_SIZE));		\
  } while (0)

#define sub_ddmmss(sh, sl, ah, al, bh, bl)		\
  do {							\
    (sl) = (UWtype)((UDWtype)(al) - (UDWtype)(bl));	\
    (sh) = (UWtype)((UDWtype)(ah) - (UDWtype)(bh)	\
		    - ((UDWtype)(al) < (UDWtype)(bl)));	\
  } while (0)

/* Multiply / divide meat per format. */
#define _FP_MUL_MEAT_S(R,X,Y)				\
  _FP_MUL_MEAT_1_wide(_FP_WFRACBITS_S,R,X,Y,umul_ppmm)
#define _FP_MUL_MEAT_D(R,X,Y)				\
  _FP_MUL_MEAT_2_wide(_FP_WFRACBITS_D,R,X,Y,umul_ppmm)
#define _FP_MUL_MEAT_Q(R,X,Y)				\
  _FP_MUL_MEAT_4_wide(_FP_WFRACBITS_Q,R,X,Y,umul_ppmm)

#define _FP_DIV_MEAT_S(R,X,Y)	_FP_DIV_MEAT_1_loop(S,R,X,Y)
#define _FP_DIV_MEAT_D(R,X,Y)	_FP_DIV_MEAT_2_udiv(D,R,X,Y)
#define _FP_DIV_MEAT_Q(R,X,Y)	_FP_DIV_MEAT_4_udiv(Q,R,X,Y)

/* NaN payload / sign conventions. */
#define _FP_NANFRAC_S		((_FP_QNANBIT_S << 1) - 1)
#define _FP_NANFRAC_D		((_FP_QNANBIT_D << 1) - 1), -1
#define _FP_NANFRAC_Q		((_FP_QNANBIT_Q << 1) - 1), -1, -1, -1
#define _FP_NANSIGN_S		0
#define _FP_NANSIGN_D		0
#define _FP_NANSIGN_Q		0

#define _FP_KEEPNANFRACP 1
#define _FP_QNANNEGATEDP 0

#define _FP_CHOOSENAN(fs, wc, R, X, Y, OP)			\
  do {								\
    if ((_FP_FRAC_HIGH_RAW_##fs(X) & _FP_QNANBIT_##fs)		\
	&& !(_FP_FRAC_HIGH_RAW_##fs(Y) & _FP_QNANBIT_##fs))		\
      {								\
	R##_s = Y##_s;						\
	_FP_FRAC_COPY_##wc(R,Y);				\
      }								\
    else							\
      {								\
	R##_s = X##_s;						\
	_FP_FRAC_COPY_##wc(R,X);				\
      }								\
    R##_c = FP_CLS_NAN;						\
  } while (0)

#define _FP_TININESS_AFTER_ROUNDING 0

/* Little-endian. */
#define	__LITTLE_ENDIAN	1234
#define	__BIG_ENDIAN	4321
#define __BYTE_ORDER __LITTLE_ENDIAN

/* Strong alias, used by the soft-fp comparison routines. */
#define strong_alias(name, aliasname) _strong_alias(name, aliasname)
#define _strong_alias(name, aliasname) \
  extern __typeof (name) aliasname __attribute__ ((alias (#name)));
