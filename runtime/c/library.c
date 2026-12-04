/* Copyright 2026 Blake McBride.  See ../../LICENSE.
 *
 * The C primitives the library (the files of runtime/dylan) is written on
 * (CompilerPlan.md, Phase 8).  Their names begin with %; they are the
 * DYLAN module's own, not exported.  Each does one small thing for the
 * built-in representations -- arithmetic, characters, strings, vectors,
 * symbols, hashing, output -- and checks its arguments only as far as it
 * must to stay safe.
 */

#include "primitive.h"
#include <math.h>
#include <time.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>

/* ------------------------------------------------------------- Numbers */

PRIMITIVE(number_add) { need(self, argc, 2, 2); return dy_add(a0, a1); }
PRIMITIVE(number_sub) { need(self, argc, 2, 2); return dy_sub(a0, a1); }
PRIMITIVE(number_mul) { need(self, argc, 2, 2); return dy_mul(a0, a1); }
PRIMITIVE(number_div) { need(self, argc, 2, 2); return dy_div(a0, a1); }
PRIMITIVE(number_negate) { need(self, argc, 1, 1); return dy_negate(a0); }
PRIMITIVE(number_equal) { need(self, argc, 2, 2); return DY_BOOL(dy_number_equal(a0, a1)); }
PRIMITIVE(number_less) { need(self, argc, 2, 2); return DY_BOOL(dy_number_less(a0, a1)); }
PRIMITIVE(number_p) { need(self, argc, 1, 1); return DY_BOOL(dy_number_p(a0)); }

static intptr_t int_arg(D x) {
    if (!DY_IS_INT(x)) dy_error("not an integer", x);
    return DY_INT_VALUE(x);
}

static bool float_p(D x) {
    return dy_kind_p(x, DY_KIND_SINGLE_FLOAT) || dy_kind_p(x, DY_KIND_DOUBLE_FLOAT)
        || dy_kind_p(x, DY_KIND_EXTENDED_FLOAT);
}

/* A float of the format of X (or a double-float if X is rational). */
/* A single-float's value is checked once made one: a double can be
 * finite and too large for it. */
static D single_float(double value) {
    return dy_make_single_float((float)dy_finite((float)value));
}

static D float_like(D x, double value) {
    if (dy_kind_p(x, DY_KIND_SINGLE_FLOAT)) return single_float(value);
    if (dy_kind_p(x, DY_KIND_EXTENDED_FLOAT)) return dy_make_extended_float(value);
    return dy_make_double_float(value);
}

static D float_like2(D x, D y, double value) {
    if (dy_kind_p(x, DY_KIND_EXTENDED_FLOAT) || dy_kind_p(y, DY_KIND_EXTENDED_FLOAT))
        return dy_make_extended_float(value);
    if (dy_kind_p(x, DY_KIND_DOUBLE_FLOAT) || dy_kind_p(y, DY_KIND_DOUBLE_FLOAT))
        return dy_make_double_float(value);
    if (dy_kind_p(x, DY_KIND_SINGLE_FLOAT) || dy_kind_p(y, DY_KIND_SINGLE_FLOAT))
        return single_float(value);
    return dy_make_double_float(value);
}

/* Is the float of an operation on X and Y a <single-float>?  Then atan2
 * makes an argument that is not one a single first, as the other mixed
 * operations do (Bugs01 C10): rounded once to a single, not taken as a
 * double and the result rounded (Bugs11 C8). */
static bool single_result(D x, D y) {
    return !dy_kind_p(x, DY_KIND_EXTENDED_FLOAT) && !dy_kind_p(y, DY_KIND_EXTENDED_FLOAT)
        && !dy_kind_p(x, DY_KIND_DOUBLE_FLOAT) && !dy_kind_p(y, DY_KIND_DOUBLE_FLOAT)
        && (dy_kind_p(x, DY_KIND_SINGLE_FLOAT) || dy_kind_p(y, DY_KIND_SINGLE_FLOAT));
}

static D two_values(D first, D second) {
    DyThread *t = dy_thread;
    t->mv[0] = first;
    t->mv[1] = second;
    t->mv_count = 2;
    return first;
}

static D integer_of_double(double q) {
    if (!(q >= -0x1p62 && q < 0x1p62)) dy_integer_overflow();
    return DY_INT((intptr_t)q);
}

enum { FLOOR, CEILING, ROUND, TRUNCATE, MODULO, REMAINDER };

/* (%divide kind a b): chapter 14's floor/, ceiling/, round/ and truncate/:
 * an integer quotient and the remainder a - q * b; or, for modulo and
 * remainder, that of floor/ or truncate/ alone. */
PRIMITIVE(divide) {
    need(self, argc, 3, 3);
    int kind = (int)int_arg(a0);
    bool only_remainder = kind == MODULO || kind == REMAINDER;
    if (only_remainder) kind = kind == MODULO ? FLOOR : TRUNCATE;
    D a = a1, b = a2, r;
    if (DY_IS_INT(a) && DY_IS_INT(b)) {
        /* The one quotient past 63 bits is that of the least integer by
         * -1; its remainder, 0, fits (Bugs03 C8). */
        if (only_remainder && b == DY_INT(-1)) return DY_INT(0);
        D q;
        switch (kind) {
        case FLOOR: q = dy_int_floor(a, b, &r); break;
        case CEILING: q = dy_int_ceiling(a, b, &r); break;
        case ROUND: q = dy_int_round(a, b, &r); break;
        default: q = dy_int_truncate(a, b, &r); break;
        }
        return only_remainder ? r : two_values(q, r);
    }
    if (!dy_number_p(a)) dy_error("not a real number", a);
    if (!dy_number_p(b)) dy_error("not a real number", b);
    if (dy_number_equal(b, DY_INT(0))) dy_division_by_zero();
    if (!float_p(a) && !float_p(b)) {
        /* Rationals, exactly: only a result that does not fit is an
         * error (the user manual, chapter 8). */
        if (only_remainder) return dy_rational_divide(kind, a, b, &r, false);
        D q = dy_rational_divide(kind, a, b, &r, true);
        return two_values(q, r);
    }
    /* As the interactive implementation does it, by Common Lisp: the
     * quotient a / b in the arguments' float format, made an integer;
     * then a - b * that, by the usual contagion.  Only the quotient
     * answered must fit in 63 bits. */
    double q = dy_float_value(dy_div(a, b));
    switch (kind) {
    case FLOOR: q = floor(q); break;
    case CEILING: q = ceil(q); break;
    case ROUND: q = nearbyint(q); break;      /* ties to even */
    default: q = trunc(q); break;
    }
    if (only_remainder) return dy_float_remainder(a, b, q);
    D quotient = integer_of_double(q);
    return two_values(quotient, dy_float_remainder(a, b, q));
}

/* Unsigned integers of up to 256 bits, in 32-bit words, the least
 * significant first: enough for the exact count of a range of rationals,
 * whose every part fits in 63 bits. */
typedef struct { uint32_t w[8]; } Wide;

static Wide wide_of(unsigned __int128 x) {
    Wide r = {{0}};
    for (int i = 0; i < 4; i++) { r.w[i] = (uint32_t)x; x >>= 32; }
    return r;
}

static Wide wide_mul(Wide a, Wide b) {           /* the low 256 bits */
    Wide r = {{0}};
    for (int i = 0; i < 8; i++) {
        uint64_t carry = 0;
        for (int j = 0; i + j < 8; j++) {
            uint64_t t = (uint64_t)a.w[i] * b.w[j] + r.w[i + j] + carry;
            r.w[i + j] = (uint32_t)t;
            carry = t >> 32;
        }
    }
    return r;
}

static int wide_cmp(Wide a, Wide b) {
    for (int i = 7; i >= 0; i--)
        if (a.w[i] != b.w[i]) return a.w[i] < b.w[i] ? -1 : 1;
    return 0;
}

/* floor(P / Q), Q not 0, with P - Q * floor(P / Q) stored */
static Wide wide_divide(Wide p, Wide q, Wide *remainder) {
    Wide quotient = {{0}}, r = {{0}};
    for (int i = 255; i >= 0; i--) {
        for (int k = 7; k > 0; k--) r.w[k] = (r.w[k] << 1) | (r.w[k - 1] >> 31);
        r.w[0] = (r.w[0] << 1) | ((p.w[i / 32] >> (i % 32)) & 1);
        if (wide_cmp(r, q) >= 0) {
            uint64_t borrow = 0;
            for (int k = 0; k < 8; k++) {
                uint64_t t = (uint64_t)r.w[k] - q.w[k] - borrow;
                r.w[k] = (uint32_t)t;
                borrow = (t >> 32) & 1;
            }
            quotient.w[i / 32] |= (uint32_t)1 << (i % 32);
        }
    }
    *remainder = r;
    return quotient;
}

/* The low 256 bits of A * 2^S, 0 <= S < 256 */
static Wide wide_shl(Wide a, int s) {
    Wide r = {{0}};
    int words = s / 32, bits = s % 32;
    for (int i = 7; i >= words; i--) {
        uint64_t v = (uint64_t)a.w[i - words] << bits;
        if (bits && i - words > 0) v |= a.w[i - words - 1] >> (32 - bits);
        r.w[i] = (uint32_t)v;
    }
    return r;
}

/* The number of bits of A, 0 if A is 0 */
static int wide_bits(Wide a) {
    for (int i = 7; i >= 0; i--)
        if (a.w[i]) return 32 * i + 32 - __builtin_clz(a.w[i]);
    return 0;
}

static bool wide_zero_p(Wide a) { return wide_bits(a) == 0; }

/* N / D, both positive and below 2^128, rounded once -- to nearest, ties
 * to even -- to BITS bits of precision, as number.c's wide_ratio_rounded
 * does for a D within 63 bits.  The magnitude is between 2^-128 and 2^128,
 * so a single-float's exponent is never out of range. */
static double wide_rounded(Wide n, Wide d, int bits) {
    /* Q = floor(N * 2^S / D), with BITS + 1 bits: one to round by */
    int s = bits - (wide_bits(n) - wide_bits(d));
    Wide q, r;
    for (;;) {
        q = wide_divide(s >= 0 ? wide_shl(n, s) : n, s >= 0 ? d : wide_shl(d, -s), &r);
        if (wide_bits(q) > bits) break;
        s++;
    }
    uint64_t whole = ((uint64_t)q.w[1] << 32) | q.w[0], mantissa = whole >> 1;
    if ((whole & 1) && (!wide_zero_p(r) || (mantissa & 1))) mantissa++;
    return ldexp((double)mantissa, 1 - s);
}

static void rational_arg(D x, int64_t *n, int64_t *d) {
    if (DY_IS_INT(x)) { *n = DY_INT_VALUE(x); *d = 1; return; }
    if (!dy_kind_p(x, DY_KIND_RATIO)) dy_error("not a rational", x);
    DyRatio *r = DY_PTR(x);
    *n = DY_INT_VALUE(r->numerator);
    *d = DY_INT_VALUE(r->denominator);
}

/* The number of elements of a range of rationals from B by C, C not 0,
 * below the bound A (KIND 1, up-to:) or not past it (KIND 2, through:):
 * max(0, ceiling((A - B) / C)) or max(0, floor((A - B) / C) + 1), done
 * exactly, though A - B and its quotient by C may be far beyond 63 bits
 * where the count is not (Bugs10 C4).  #f if the count is beyond 63 bits. */
static D rational_count(int kind, D a, D b, D c) {
    int64_t an, ad, bn, bd, cn, cd;
    rational_arg(a, &an, &ad);
    rational_arg(b, &bn, &bd);
    rational_arg(c, &cn, &cd);
    if (cn == 0) dy_division_by_zero();
    /* (A - B) / C = (AN BD - BN AD) CD / (AD BD CN) */
    __int128 diff = (__int128)an * bd - (__int128)bn * ad;
    if (diff == 0) return DY_INT(kind == 1 ? 0 : 1);
    if ((diff < 0) != (cn < 0)) return DY_INT(0);
    unsigned __int128 n = diff < 0 ? -(unsigned __int128)diff : (unsigned __int128)diff;
    unsigned __int128 c_abs = cn < 0 ? -(unsigned __int128)cn : (unsigned __int128)cn;
    Wide r, q = wide_divide(wide_mul(wide_of(n), wide_of((unsigned __int128)cd)),
                            wide_mul(wide_of((unsigned __int128)ad * (unsigned __int128)bd),
                                     wide_of(c_abs)),
                            &r);
    if (wide_bits(q) > 63) return DY_FALSE;
    uint64_t count = ((uint64_t)q.w[1] << 32) | q.w[0];
    if (count > DY_INT_MAX) return DY_FALSE;
    if (kind == 2 || !wide_zero_p(r)) count++;
    return count > DY_INT_MAX ? DY_FALSE : DY_INT((intptr_t)count);
}

/* A - B, of the rationals A and B, rounded once to the format of the float
 * F, as Common Lisp converts the exact difference: it may be far beyond
 * 63 bits (Bugs10 C4). */
static D rational_difference(D a, D b, D f) {
    int64_t an, ad, bn, bd;
    rational_arg(a, &an, &ad);
    rational_arg(b, &bn, &bd);
    __int128 diff = (__int128)an * bd - (__int128)bn * ad;
    if (diff == 0) return float_like(f, 0.0);
    unsigned __int128 n = diff < 0 ? -(unsigned __int128)diff : (unsigned __int128)diff;
    double v = wide_rounded(wide_of(n), wide_of((unsigned __int128)ad * (unsigned __int128)bd),
                            dy_kind_p(f, DY_KIND_SINGLE_FLOAT) ? 24 : 53);
    return float_like(f, diff < 0 ? -v : v);
}

/* -------------------------------------- Exact range arithmetic (Bugs10 C5) */

/* A + B and A - B (A >= B) of unsigned 256-bit integers, modulo 2^256 */
static Wide wide_add(Wide a, Wide b) {
    Wide r;
    uint64_t carry = 0;
    for (int i = 0; i < 8; i++) {
        uint64_t t = (uint64_t)a.w[i] + b.w[i] + carry;
        r.w[i] = (uint32_t)t;
        carry = t >> 32;
    }
    return r;
}

static Wide wide_sub(Wide a, Wide b) {
    Wide r;
    uint64_t borrow = 0;
    for (int i = 0; i < 8; i++) {
        uint64_t t = (uint64_t)a.w[i] - b.w[i] - borrow;
        r.w[i] = (uint32_t)t;
        borrow = (t >> 32) & 1;
    }
    return r;
}

static uint64_t wide_low(Wide a) { return ((uint64_t)a.w[1] << 32) | a.w[0]; }

static Wide wide_gcd(Wide a, Wide b) {
    while (!wide_zero_p(b)) {
        Wide r;
        wide_divide(a, b, &r);
        a = b;
        b = r;
    }
    return a;
}

/* A signed integer of up to 256 bits */
typedef struct { bool neg; Wide mag; } SWide;

static SWide swide_of(__int128 x) {
    SWide r = { x < 0, wide_of(x < 0 ? -(unsigned __int128)x : (unsigned __int128)x) };
    return r;
}

static SWide swide_add(SWide a, SWide b) {
    SWide r;
    if (a.neg == b.neg) { r.neg = a.neg; r.mag = wide_add(a.mag, b.mag); }
    else if (wide_cmp(a.mag, b.mag) >= 0) { r.neg = a.neg; r.mag = wide_sub(a.mag, b.mag); }
    else { r.neg = b.neg; r.mag = wide_sub(b.mag, a.mag); }
    if (wide_zero_p(r.mag)) r.neg = false;
    return r;
}

static SWide swide_mul(SWide a, SWide b) {
    SWide r = { a.neg != b.neg, wide_mul(a.mag, b.mag) };
    if (wide_zero_p(r.mag)) r.neg = false;
    return r;
}

/* The rational N / D, D positive, or DY_UNBOUND if its numerator or
 * denominator is beyond 63 bits */
static D exact_rational(SWide n, Wide d) {
    Wide g = wide_gcd(n.mag, d), r;
    if (wide_bits(g) > 1) {
        n.mag = wide_divide(n.mag, g, &r);
        d = wide_divide(d, g, &r);
    }
    uint64_t limit = n.neg ? (uint64_t)DY_INT_MAX + 1 : (uint64_t)DY_INT_MAX;
    if (wide_bits(n.mag) > 64 || wide_low(n.mag) > limit
        || wide_bits(d) > 64 || wide_low(d) > (uint64_t)DY_INT_MAX)
        return DY_UNBOUND;
    intptr_t numerator = n.neg ? (intptr_t)(0 - wide_low(n.mag)) : (intptr_t)wide_low(n.mag);
    return dy_make_ratio(DY_INT(numerator), DY_INT((intptr_t)wide_low(d)));
}

/* A + B C exactly, of the rationals A and C and the integer B: the
 * element at the index B of a range of rationals from A by C, which may
 * fit in 63 bits where B C does not.  DY_UNBOUND if it does not fit. */
static D rational_step(D a, D b, D c) {
    int64_t an, ad, cn, cd, bv = int_arg(b);
    rational_arg(a, &an, &ad);
    rational_arg(c, &cn, &cd);
    /* (AN CD + B CN AD) / (AD CD) */
    SWide n = swide_add(swide_of((__int128)an * cd),
                        swide_mul(swide_of((__int128)bv * cn), swide_of(ad)));
    return exact_rational(n, wide_of((unsigned __int128)ad * (unsigned __int128)cd));
}

/* A + B C, of the float A, the integer B and the rational C, as Common
 * Lisp adds them: B C exactly, which may be far beyond 63 bits, rounded
 * once to A's format, then added */
static D float_step(D a, D b, D c) {
    int64_t cn, cd, bv = int_arg(b);
    rational_arg(c, &cn, &cd);
    __int128 p = (__int128)bv * cn;
    double r = 0.0;
    if (p != 0) {
        unsigned __int128 m = p < 0 ? -(unsigned __int128)p : (unsigned __int128)p;
        r = wide_rounded(wide_of(m), wide_of((unsigned __int128)cd),
                         dy_kind_p(a, DY_KIND_SINGLE_FLOAT) ? 24 : 53);
        if (p < 0) r = -r;
    }
    return float_like(a, dy_float_value(a) + r);
}

/* (A - B) / C, of rationals, C not 0: the index at which A would be in a
 * range from B by C, if an integer and not negative; #f if not; #t if it
 * is one beyond 63 bits.  A - B and its quotient may be far beyond 63
 * bits. */
static D rational_index(D a, D b, D c) {
    int64_t an, ad, bn, bd, cn, cd;
    rational_arg(a, &an, &ad);
    rational_arg(b, &bn, &bd);
    rational_arg(c, &cn, &cd);
    if (cn == 0) dy_division_by_zero();
    /* (A - B) / C = (AN BD - BN AD) CD / (AD BD CN) */
    __int128 diff = (__int128)an * bd - (__int128)bn * ad;
    if (diff == 0) return DY_INT(0);
    if ((diff < 0) != (cn < 0)) return DY_FALSE;
    unsigned __int128 n = diff < 0 ? -(unsigned __int128)diff : (unsigned __int128)diff;
    unsigned __int128 c_abs = cn < 0 ? -(unsigned __int128)cn : (unsigned __int128)cn;
    Wide r, q = wide_divide(wide_mul(wide_of(n), wide_of((unsigned __int128)cd)),
                            wide_mul(wide_of((unsigned __int128)ad * (unsigned __int128)bd),
                                     wide_of(c_abs)),
                            &r);
    if (!wide_zero_p(r)) return DY_FALSE;
    if (wide_bits(q) > 63 || wide_low(q) > (uint64_t)DY_INT_MAX) return DY_TRUE;
    return DY_INT((intptr_t)wide_low(q));
}

/* The count of rational_count of a float bound A, taken as the rational
 * M 2^E it holds (Bugs10 B20).  With B = BN/BD, C = CN/CD and S the sign
 * of CN, (A - B) / C = (X - BN CD S) / (BD |CN|), X = A BD CD S; of X =
 * floor(X) + F, 0 <= F < 1, the floor of that quotient is the floor of
 * (floor(X) - BN CD S) / (BD |CN|), and its ceiling one more than that
 * floor if F is not 0 or that division leaves a remainder. */
static D float_count(int kind, D a, D b, D c) {
    int64_t bn, bd, cn, cd;
    rational_arg(b, &bn, &bd);
    rational_arg(c, &cn, &cd);
    if (cn == 0) dy_division_by_zero();
    double v = dy_float_value(a);
    if (v == 0.0) return rational_count(kind, DY_INT(0), b, c);
    if (isinf(v)) return (v > 0) == (cn > 0) ? DY_FALSE : DY_INT(0);
    int e;
    int64_t m = (int64_t)ldexp(frexp(v, &e), 53);   /* v = M 2^(E - 53) */
    e -= 53;
    int64_t scd = cn < 0 ? -cd : cd;
    SWide x = swide_mul(swide_of((__int128)m * bd), swide_of(scd));
    bool fraction = false;
    if (e >= 0) {
        if (wide_bits(x.mag) + e > 250) return x.neg ? DY_INT(0) : DY_FALSE;
        x.mag = wide_shl(x.mag, e);
    } else {
        Wide r = x.mag;
        x.mag = -e < 256 ? wide_divide(x.mag, wide_shl(wide_of(1), -e), &r) : wide_of(0);
        fraction = !wide_zero_p(r);
        if (fraction && x.neg) x.mag = wide_add(x.mag, wide_of(1));
        if (wide_zero_p(x.mag)) x.neg = false;
    }
    SWide n = swide_add(x, swide_of(-((__int128)bn * scd)));
    unsigned __int128 c_abs = cn < 0 ? -(unsigned __int128)cn : (unsigned __int128)cn;
    Wide den = wide_of((unsigned __int128)bd * c_abs), r;
    Wide q = wide_divide(n.mag, den, &r);
    bool rem = !wide_zero_p(r);
    /* floor(N / DEN), then the count: floor + 1, or the ceiling */
    SWide t = { n.neg, q };
    if (n.neg && rem) t.mag = wide_add(t.mag, wide_of(1));
    if (wide_zero_p(t.mag)) t.neg = false;
    if (kind == 2 || fraction || rem) t = swide_add(t, swide_of(1));
    if (t.neg || wide_zero_p(t.mag)) return DY_INT(0);
    if (wide_bits(t.mag) > 63 || wide_low(t.mag) > (uint64_t)DY_INT_MAX) return DY_FALSE;
    return DY_INT((intptr_t)wide_low(t.mag));
}

/* (%range-steps kind a b c), for KIND 0 and 3, C not 0, the arithmetic
 * of a range of integers from B by C (chapter 12), done exactly, whatever
 * the size of A - B, which fits in 64 bits:
 *   0  the index at which A would be, (A - B) / C, if an integer and not
 *      negative; #f if not; #t if it is one beyond 63 bits -- of
 *      rationals too, exactly (rational_index)
 *   3  (A - B) modulo C
 * Of rationals, C not 0, the number of elements of a range from B by C
 * (rational_count), #f if it is beyond 63 bits:
 *   1  below the bound A (up-to:), max(0, ceiling((A - B) / C))
 *   2  not past the bound A (through:), max(0, floor((A - B) / C) + 1)
 *      A may be a float, taken as the rational it holds (float_count).
 * Of rationals A and C and an integer B (rational_step):
 *   4  A + B * C, the element at the index B of a range from A by C: an
 *      integer overflow only if it is beyond 63 bits, not B * C
 *   5  the same, #f if it is beyond 63 bits
 * Of rationals A and B and a float C:
 *   6  A - B, rounded once to C's format (rational_difference)
 * Of a float A, an integer B and a rational C:
 *   7  A + B * C, B * C exact and rounded once to A's format (float_step) */
PRIMITIVE(range_steps) {
    need(self, argc, 4, 4);
    intptr_t kind = int_arg(a0);
    if (kind == 6) return rational_difference(a1, a2, a3);
    if (kind == 7) return float_step(a1, a2, a3);
    if ((kind == 1 || kind == 2) && float_p(a1)) return float_count((int)kind, a1, a2, a3);
    if (!(DY_IS_INT(a1) && DY_IS_INT(a2) && DY_IS_INT(a3))) {
        if (kind == 1 || kind == 2) return rational_count((int)kind, a1, a2, a3);
        if (kind == 0) return rational_index(a1, a2, a3);
        if (kind == 4 || kind == 5) {
            D e = rational_step(a1, a2, a3);
            if (e != DY_UNBOUND) return e;
            if (kind == 5) return DY_FALSE;
            dy_integer_overflow();
        }
    }
    int64_t a = int_arg(a1), b = int_arg(a2), c = int_arg(a3);
    if (kind >= 4) {
        __int128 e = (__int128)a + (__int128)b * c;
        if (e >= DY_INT_MIN && e <= DY_INT_MAX) return DY_INT((intptr_t)e);
        if (kind == 5) return DY_FALSE;
        dy_integer_overflow();
    }
    if (c == 0) dy_division_by_zero();
    int64_t d = a - b, q = d / c, r = d % c;
    switch (kind) {
    case 0:
        if (r != 0 || q < 0) return DY_FALSE;
        return q > DY_INT_MAX ? DY_TRUE : DY_INT(q);
    case 1:
        if (r != 0 && (r > 0) == (c > 0)) q++;
        if (q <= 0) return DY_INT(0);
        return q > DY_INT_MAX ? DY_FALSE : DY_INT(q);
    case 2:
        if (r != 0 && (r > 0) != (c > 0)) q--;
        if (q < 0) return DY_INT(0);
        return q >= DY_INT_MAX ? DY_FALSE : DY_INT(q + 1);
    default:
        if (r != 0 && (r > 0) != (c > 0)) r += c;
        return DY_INT(r);
    }
}

/* X mod M, M positive, the remainder of the floor quotient */
static Wide swide_floor_mod(SWide x, Wide m) {
    Wide r;
    wide_divide(x.mag, m, &r);
    return x.neg && !wide_zero_p(r) ? wide_sub(m, r) : r;
}

static SWide swide_neg(SWide a) {
    if (!wide_zero_p(a.mag)) a.neg = !a.neg;
    return a;
}

static SWide swide_of_wide(Wide a) { SWide r = { false, a }; return r; }

static int swide_cmp(SWide a, SWide b) {
    if (a.neg != b.neg) return a.neg ? -1 : 1;
    int c = wide_cmp(a.mag, b.mag);
    return a.neg ? -c : c;
}

/* The rational X times D, an integer: D is a multiple of X's denominator */
static SWide swide_scaled(D x, int64_t d) {
    int64_t n, den;
    rational_arg(x, &n, &den);
    return swide_of((__int128)n * (d / den));
}

/* (%grid-point kind from1 by1 size1 from2 by2 size2 d), of two ranges of
 * rationals, steps not 0, sizes or #f, D a positive multiple of every
 * denominator: chapter 12's intersection of the two, the grid of the
 * points common to both, run the way the first runs.  Each grid is scaled
 * by D to integers, and its common points found by the Chinese remainder
 * theorem, in 256 bits, so that no part of the work need fit in 63 bits,
 * only the answer (Bugs10 C5):
 *   0  the least common point at or after both ranges' lower ends; #f if
 *      neither has one
 *   1  the greatest at or before both upper ends; #f if neither has one
 *   2  the step of the common grid, positive; #f if beyond 63 bits
 *   3  whether there is no common point, within both ranges
 * A point beyond 63 bits is #t. */
PRIMITIVE(grid_point) {
    need(self, argc, 8, 8);
    D from1 = a1, by1 = a2, size1 = a3, from2 = *dy_argument_slot(4),
      by2 = *dy_argument_slot(5), size2 = *dy_argument_slot(6), d_arg = *dy_argument_slot(7);
    intptr_t kind = int_arg(a0);
    int64_t d = int_arg(d_arg);
    if (d <= 0) dy_error("%grid-point: the scale is not positive", d_arg);
    SWide a = swide_scaled(from1, d), s1 = swide_scaled(by1, d),
          b = swide_scaled(from2, d), s2 = swide_scaled(by2, d);
    Wide m1 = s1.mag, m2 = s2.mag, r;
    if (wide_zero_p(m1) || wide_zero_p(m2)) dy_error("%grid-point: a step is 0", by1);
    /* The common grid's step, M1 M2 / g */
    Wide g = wide_gcd(m1, m2), n = wide_divide(m2, g, &r), period = wide_mul(m1, n);
    if (kind == 2) {
        D p = exact_rational(swide_of_wide(period), wide_of((unsigned __int128)d));
        return p == DY_UNBOUND ? DY_FALSE : p;
    }
    /* A point common to both: A + M1 t, t = (diff / g) (M1 / g)^-1
     * modulo M2 / g */
    SWide diff = swide_add(b, swide_neg(a));
    Wide quotient = wide_divide(diff.mag, g, &r);
    bool meet = wide_zero_p(r);
    SWide common = a;
    if (meet) {
        SWide q = { diff.neg, quotient };
        Wide inverse = wide_of(0);
        if (wide_bits(n) > 1) {
            Wide r0 = n, r1 = swide_floor_mod(swide_of_wide(wide_divide(m1, g, &r)), n);
            SWide t0 = swide_of(0), t1 = swide_of(1);
            while (!wide_zero_p(r1)) {
                Wide rem, k = wide_divide(r0, r1, &rem);
                r0 = r1;
                r1 = rem;
                SWide t = swide_add(t0, swide_neg(swide_mul(swide_of_wide(k), t1)));
                t0 = t1;
                t1 = t;
            }
            inverse = swide_floor_mod(t0, n);
        }
        Wide t = swide_floor_mod(swide_of_wide(wide_mul(swide_floor_mod(q, n), inverse)), n);
        common = swide_add(a, swide_of_wide(wide_mul(m1, t)));
    }
    /* Each range's interval, scaled */
    SWide lo = a, hi = a;
    bool has_lo = false, has_hi = false;
    D ranges[2][3] = { { from1, by1, size1 }, { from2, by2, size2 } };
    SWide starts[2] = { a, b }, steps[2] = { s1, s2 };
    for (int i = 0; i < 2; i++) {
        SWide start = starts[i], end = start;
        bool bounded = ranges[i][2] != DY_FALSE;
        if (bounded) {
            intptr_t size = int_arg(ranges[i][2]);
            if (size == 0) return kind == 3 ? DY_TRUE : DY_FALSE;
            end = swide_add(start, swide_mul(swide_of(size - 1), steps[i]));
        }
        bool up = !steps[i].neg;
        SWide low = up ? start : end, high = up ? end : start;
        if (up || bounded) {
            if (!has_lo || swide_cmp(low, lo) > 0) lo = low;
            has_lo = true;
        }
        if (!up || bounded) {
            if (!has_hi || swide_cmp(high, hi) < 0) hi = high;
            has_hi = true;
        }
    }
    SWide first = has_lo ? swide_add(lo, swide_of_wide(swide_floor_mod(swide_add(common, swide_neg(lo)), period))) : lo;
    SWide last = has_hi ? swide_add(hi, swide_neg(swide_of_wide(swide_floor_mod(swide_add(hi, swide_neg(common)), period)))) : hi;
    if (kind == 3)
        return DY_BOOL(!meet || (has_lo && has_hi && swide_cmp(first, last) > 0));
    if (!meet || !(kind == 0 ? has_lo : has_hi)) return DY_FALSE;
    D point = exact_rational(kind == 0 ? first : last, wide_of((unsigned __int128)d));
    return point == DY_UNBOUND ? DY_TRUE : point;
}

/* (%math op x [y]): the irrational functions, on floats.  A rational
 * argument gives a <double-float> (the manual's examples). */
PRIMITIVE(math) {
    need(self, argc, 2, 3);
    if (!dy_number_p(a1)) dy_error("not a number", a1);
    double x = dy_float_value(a1), r;
    switch (int_arg(a0)) {
    case 0: r = sin(x); break;
    case 1: r = cos(x); break;
    case 2: r = tan(x); break;
    case 3: if (x < -1 || x > 1) dy_error("asin: the result would be complex", a1);
            r = asin(x); break;
    case 4: if (x < -1 || x > 1) dy_error("acos: the result would be complex", a1);
            r = acos(x); break;
    case 5: r = atan(x); break;
    case 6: r = sinh(x); break;
    case 7: r = cosh(x); break;
    case 8: r = tanh(x); break;
    case 9: r = asinh(x); break;
    case 10: if (x < 1) dy_error("acosh: the result would be complex", a1);
             r = acosh(x); break;
    case 11: if (x <= -1 || x >= 1) dy_error("atanh: the argument is out of range", a1);
             r = atanh(x); break;
    case 12: r = exp(x); break;
    case 13: if (x <= 0) dy_error("log: the argument must be positive", a1);
             r = log(x); break;
    case 14: if (x < 0) dy_error("sqrt: the result would be complex", a1);
             r = sqrt(x); break;
    case 15: {
        if (argc != 3 || !dy_number_p(a2)) dy_error("atan2: not a number", a2);
        double y = dy_float_value(a2);
        if (single_result(a1, a2)) {
            x = (float)x;
            y = (float)y;
        }
        return float_like2(a1, a2, atan2(x, y));
    }
    case 16: {                                 /* expt with a float */
        if (argc != 3 || !dy_number_p(a2)) dy_error("expt: not a number", a2);
        double y = dy_float_value(a2);
        /* (not rounded to singles first: the interactive implementation
         * raises in doubles what it is given) */
        if (x < 0 && y != floor(y)) dy_error("expt: the result would be complex", a1);
        if (x == 0 && y < 0) dy_division_by_zero();
        return float_like2(a1, a2, dy_finite(pow(x, y)));
    }
    default: dy_error("%math: unknown operation", a0);
    }
    return float_like(a1, dy_finite(r));
}

PRIMITIVE(float_p) { need(self, argc, 1, 1); return DY_BOOL(float_p(a0)); }

/* (%float x format): X as a single (FORMAT 0), double (1) or extended (2)
 * float. */
PRIMITIVE(to_float) {
    need(self, argc, 2, 2);
    if (!dy_number_p(a0)) dy_error("not a number", a0);
    switch (int_arg(a1)) {
    case 0: return single_float(dy_single_value(a0));
    case 2: return dy_make_extended_float(dy_float_value(a0));
    default: return dy_make_double_float(dy_float_value(a0));
    }
}

PRIMITIVE(numerator) {
    need(self, argc, 1, 1);
    if (DY_IS_INT(a0)) return a0;
    if (dy_kind_p(a0, DY_KIND_RATIO)) return ((DyRatio *)DY_PTR(a0))->numerator;
    dy_error("not a rational", a0);
}

PRIMITIVE(denominator) {
    need(self, argc, 1, 1);
    if (DY_IS_INT(a0)) return DY_INT(1);
    if (dy_kind_p(a0, DY_KIND_RATIO)) return ((DyRatio *)DY_PTR(a0))->denominator;
    dy_error("not a rational", a0);
}

/* (%float-decode x): the finite float X as M * 2^E exactly, M an integer,
 * odd unless X is zero, when both are 0: two values. */
PRIMITIVE(float_decode) {
    need(self, argc, 1, 1);
    if (!float_p(a0)) dy_error("not a float", a0);
    double x = dy_float_value(a0);
    if (!isfinite(x)) dy_error("not a finite number", a0);
    if (x == 0) return two_values(DY_INT(0), DY_INT(0));
    int ex;
    int64_t m = (int64_t)ldexp(frexp(x, &ex), 53);   /* |M| < 2^53, exact */
    intptr_t e = ex - 53;
    while (m % 2 == 0) { m /= 2; e++; }
    return two_values(DY_INT(m), DY_INT(e));
}

/* (%rationalize x): the simplest rational within X's precision, if X
 * is a float (dy_rationalize); otherwise X */
PRIMITIVE(rationalize) {
    need(self, argc, 1, 1);
    return float_p(a0) ? dy_rationalize(a0) : a0;
}

/* Integers as bits (two's complement, as Common Lisp) */
PRIMITIVE(logand) { need(self, argc, 2, 2); return DY_INT(int_arg(a0) & int_arg(a1)); }
PRIMITIVE(logior) { need(self, argc, 2, 2); return DY_INT(int_arg(a0) | int_arg(a1)); }
PRIMITIVE(logxor) { need(self, argc, 2, 2); return DY_INT(int_arg(a0) ^ int_arg(a1)); }
PRIMITIVE(lognot) { need(self, argc, 1, 1); return DY_INT(~int_arg(a0)); }

PRIMITIVE(logbit_p) {
    need(self, argc, 2, 2);
    intptr_t index = int_arg(a0), n = int_arg(a1);
    if (index < 0) dy_error("logbit?: negative index", a0);
    return DY_BOOL(index >= 63 ? n < 0 : (n >> index) & 1);
}

PRIMITIVE(ash) {
    need(self, argc, 2, 2);
    intptr_t n = int_arg(a0), count = int_arg(a1);
    if (count <= 0) return DY_INT(count <= -63 ? (n < 0 ? -1 : 0) : n >> -count);
    if (n == 0) return DY_INT(0);
    if (count >= 63) dy_integer_overflow();
    intptr_t r = (intptr_t)((uintptr_t)n << count);
    if ((r >> count) != n) dy_integer_overflow();
    return dy_make_int(r);
}

PRIMITIVE(gcd) {
    need(self, argc, 2, 2);
    intptr_t x = int_arg(a0), y = int_arg(a1);
    if (x < 0) x = -x;
    if (y < 0) y = -y;
    while (y) { intptr_t t = x % y; x = y; y = t; }
    return dy_make_int(x);
}

/* ---------------------------------------------------------- Characters */

PRIMITIVE(character_to_integer) {
    need(self, argc, 1, 1);
    if (!DY_IS_CHAR(a0)) dy_error("not a character", a0);
    return DY_INT(DY_CHAR_CODE(a0));
}

PRIMITIVE(integer_to_character) {
    need(self, argc, 1, 1);
    intptr_t c = int_arg(a0);
    if (c < 0 || c > 0x10FFFF) dy_error("not a character code", a0);
    return DY_CHAR(c);
}

PRIMITIVE(character_p) { need(self, argc, 1, 1); return DY_BOOL(DY_IS_CHAR(a0)); }

PRIMITIVE(char_upcase) {
    need(self, argc, 1, 1);
    if (!DY_IS_CHAR(a0)) dy_error("not a character", a0);
    return DY_CHAR(dy_char_upcase(DY_CHAR_CODE(a0)));
}

PRIMITIVE(char_downcase) {
    need(self, argc, 1, 1);
    if (!DY_IS_CHAR(a0)) dy_error("not a character", a0);
    return DY_CHAR(dy_char_downcase(DY_CHAR_CODE(a0)));
}

/* ------------------------------------------------- Vectors and strings
 *
 * One set for the three built-in vectors: <simple-object-vector>,
 * <byte-string> and <unicode-string>. */

static intptr_t index_arg(D v, D i, intptr_t size) {
    if (!DY_IS_INT(i)) dy_error("element: the index is not an integer", i);
    intptr_t k = DY_INT_VALUE(i);
    if (k < 0 || k >= size) dy_error("element: the index is out of range", i);
    (void)v;
    return k;
}

static intptr_t vector_size(D v) {
    if (dy_kind_p(v, DY_KIND_SIMPLE_OBJECT_VECTOR)) return DY_INT_VALUE(((DyVector *)DY_PTR(v))->size);
    if (dy_kind_p(v, DY_KIND_BYTE_STRING)) return DY_INT_VALUE(((DyByteString *)DY_PTR(v))->size);
    if (dy_kind_p(v, DY_KIND_UNICODE_STRING)) return DY_INT_VALUE(((DyUnicodeString *)DY_PTR(v))->size);
    dy_error("not a vector", v);
}

PRIMITIVE(vector_size) { need(self, argc, 1, 1); return DY_INT(vector_size(a0)); }

PRIMITIVE(vector_element) {
    need(self, argc, 2, 2);
    intptr_t k = index_arg(a0, a1, vector_size(a0));
    if (dy_kind_p(a0, DY_KIND_SIMPLE_OBJECT_VECTOR)) return ((DyVector *)DY_PTR(a0))->data[k];
    if (dy_kind_p(a0, DY_KIND_BYTE_STRING))
        return DY_CHAR((unsigned char)((DyByteString *)DY_PTR(a0))->data[k]);
    return DY_CHAR(((DyUnicodeString *)DY_PTR(a0))->data[k]);
}

PRIMITIVE(vector_element_setter) {
    need(self, argc, 3, 3);
    intptr_t k = index_arg(a0, a1, vector_size(a0));
    if (dy_kind_p(a0, DY_KIND_SIMPLE_OBJECT_VECTOR)) {
        ((DyVector *)DY_PTR(a0))->data[k] = a2;
    } else if (dy_kind_p(a0, DY_KIND_BYTE_STRING)) {
        if (!DY_IS_CHAR(a2) || DY_CHAR_CODE(a2) > 255)
            dy_error("a <byte-string> holds only 8-bit characters", a2);
        ((DyByteString *)DY_PTR(a0))->data[k] = (char)DY_CHAR_CODE(a2);
    } else {
        if (!DY_IS_CHAR(a2)) dy_error("a string holds only characters", a2);
        ((DyUnicodeString *)DY_PTR(a0))->data[k] = DY_CHAR_CODE(a2);
    }
    return a2;
}

PRIMITIVE(make_vector) {
    need(self, argc, 2, 2);
    if (!DY_IS_INT(a0) || DY_INT_VALUE(a0) < 0)
        dy_error("make: size: must be a non-negative integer", a0);
    intptr_t n = DY_INT_VALUE(a0);
    return dy_make_vector(n, a1);
}

PRIMITIVE(make_byte_string) {
    need(self, argc, 2, 2);
    if (!DY_IS_INT(a0) || DY_INT_VALUE(a0) < 0)
        dy_error("make: size: must be a non-negative integer", a0);
    intptr_t n = DY_INT_VALUE(a0);
    if (!DY_IS_CHAR(a1) || DY_CHAR_CODE(a1) > 255)
        dy_error("make: a <byte-string> holds only 8-bit characters", a1);
    char *bytes = dy_alloc_bytes(n + 1);
    memset(bytes, (int)DY_CHAR_CODE(a1), n);
    return dy_make_byte_string(bytes, n);
}

PRIMITIVE(make_unicode_string) {
    need(self, argc, 2, 2);
    if (!DY_IS_INT(a0) || DY_INT_VALUE(a0) < 0)
        dy_error("make: size: must be a non-negative integer", a0);
    intptr_t n = DY_INT_VALUE(a0);
    if (!DY_IS_CHAR(a1)) dy_error("make: fill: must be a character", a1);
    /* (N + 1) * 4 must not wrap around */
    if ((size_t)n > (size_t)DY_INT_MAX / 4) dy_error("out of memory", 0);
    uint32_t *chars = (uint32_t *)dy_alloc_bytes(((size_t)n + 1) * 4);
    for (intptr_t i = 0; i < n; i++) chars[i] = DY_CHAR_CODE(a1);
    return dy_make_unicode_string(chars, n);
}

/* (%replace-vector! target target-start source source-start count) */
PRIMITIVE(replace_vector) {
    need(self, argc, 5, 5);
    intptr_t ts = int_arg(a1), ss = int_arg(a3), n = int_arg(ARG(4));
    if (n < 0 || ts < 0 || ss < 0 || ts + n > vector_size(a0) || ss + n > vector_size(a2))
        dy_error("replace: out of range", 0);
    if (dy_kind_p(a0, DY_KIND_SIMPLE_OBJECT_VECTOR) && dy_kind_p(a2, DY_KIND_SIMPLE_OBJECT_VECTOR)) {
        memmove(&((DyVector *)DY_PTR(a0))->data[ts], &((DyVector *)DY_PTR(a2))->data[ss],
                n * sizeof(D));
        return a0;
    }
    if (dy_kind_p(a0, DY_KIND_BYTE_STRING) && dy_kind_p(a2, DY_KIND_BYTE_STRING)) {
        memmove(&((DyByteString *)DY_PTR(a0))->data[ts], &((DyByteString *)DY_PTR(a2))->data[ss], n);
        return a0;
    }
    /* Mixed: element by element */
    D in_registers[4] = { a0, a1, a2, a3 };
    (void)in_registers;
    if (ts <= ss) {
        for (intptr_t i = 0; i < n; i++) {
            D x = dy_prim_vector_element_entry(self, a2, DY_INT(ss + i), 0, 0, 2);
            dy_prim_vector_element_setter_entry(self, a0, DY_INT(ts + i), x, 0, 3);
        }
    } else {
        for (intptr_t i = n - 1; i >= 0; i--) {
            D x = dy_prim_vector_element_entry(self, a2, DY_INT(ss + i), 0, 0, 2);
            dy_prim_vector_element_setter_entry(self, a0, DY_INT(ts + i), x, 0, 3);
        }
    }
    return a0;
}

/* (%concatenate-byte-strings string strings): a new byte string of STRING
 * and then the elements of the list STRINGS, or #f if one is not a byte
 * string. */
PRIMITIVE(concatenate_byte_strings) {
    need(self, argc, 2, 2);
    if (!dy_kind_p(a0, DY_KIND_BYTE_STRING)) return DY_FALSE;
    size_t n = DY_STRING_SIZE(a0);
    for (D l = a1; l != DY_EMPTY; l = dy_tail(l)) {
        if (!dy_kind_p(l, DY_KIND_PAIR) || !dy_kind_p(dy_head(l), DY_KIND_BYTE_STRING))
            return DY_FALSE;
        n += DY_STRING_SIZE(dy_head(l));
    }
    if (n > (size_t)DY_INT_MAX) dy_error("out of memory", 0);
    DyByteString *s = dy_alloc_atomic_sized(&dy_wrapper_byte_string,
                                            sizeof(DyByteString) + n + 1, DY_INT(n));
    size_t at = DY_STRING_SIZE(a0);
    memcpy(s->data, DY_STRING_DATA(a0), at);
    for (D l = a1; l != DY_EMPTY; l = dy_tail(l)) {
        size_t k = DY_STRING_SIZE(dy_head(l));
        memcpy(s->data + at, DY_STRING_DATA(dy_head(l)), k);
        at += k;
    }
    s->data[n] = '\0';
    return DY_OBJ(s);
}

/* --------------------------------------------------------------- Pairs */

PRIMITIVE(set_car) {
    need(self, argc, 2, 2);
    if (!dy_kind_p(a0, DY_KIND_PAIR)) dy_error("not a pair", a0);
    return ((DyPair *)DY_PTR(a0))->head = a1;
}

PRIMITIVE(set_cdr) {
    need(self, argc, 2, 2);
    if (!dy_kind_p(a0, DY_KIND_PAIR)) dy_error("not a pair", a0);
    return ((DyPair *)DY_PTR(a0))->tail = a1;
}

PRIMITIVE(pair_p) { need(self, argc, 1, 1); return DY_BOOL(dy_kind_p(a0, DY_KIND_PAIR)); }

/* ------------------------------------------------- Symbols and keywords */

static D as_name(D s) {
    if (!dy_kind_p(s, DY_KIND_BYTE_STRING) && !dy_kind_p(s, DY_KIND_UNICODE_STRING))
        dy_error("not a <byte-string> or <unicode-string>", s);
    return s;
}

PRIMITIVE(intern_symbol) {
    need(self, argc, 1, 1);
    return dy_intern_symbol_string(as_name(a0), true);
}

PRIMITIVE(intern_keyword) {
    need(self, argc, 1, 1);
    return dy_intern_keyword_string(as_name(a0), true);
}

/* (%symbol-name symbol-or-keyword): a new string of its name */
PRIMITIVE(symbol_name) {
    need(self, argc, 1, 1);
    if (!dy_kind_p(a0, DY_KIND_SYMBOL) && !dy_kind_p(a0, DY_KIND_KEYWORD))
        dy_error("not a symbol or keyword", a0);
    return dy_symbol_name(a0);
}

/* ------------------------------------------------------------- Hashing */

/* (%object-hash x): an identity hash.  Boehm's collector does not move
 * objects, so an address will do; the MPS's does (gc-mps.c). */
PRIMITIVE(object_hash) {
    need(self, argc, 1, 1);
#ifdef DY_MPS
    return dy_object_hash(a0);
#else
    uint64_t h = (uint64_t)a0 * 0x9E3779B97F4A7C15u;
    return DY_INT((intptr_t)(h >> 4) & DY_INT_MAX);
#endif
}

/* X's bits mixed, each bit of the result depending on all of X's (the
 * MurmurHash3 finalizer) */
static uint64_t mix64(uint64_t x) {
    x ^= x >> 33;
    x *= 0xFF51AFD7ED558CCDu;
    x ^= x >> 33;
    x *= 0xC4CEB9FE1A85EC53u;
    x ^= x >> 33;
    return x;
}

/* (%number-hash x): equal (=) numbers hash alike.  An integral float or
 * ratio hashes as the integer; others by their double's bits, mixed: a
 * short binary fraction's low bits are all 0, and a table uses the low
 * bits of a hash. */
PRIMITIVE(number_hash) {
    need(self, argc, 1, 1);
    if (DY_IS_INT(a0)) return DY_INT(DY_INT_VALUE(a0) & DY_INT_MAX);
    double x = dy_float_value(a0);
    if (x == floor(x) && x >= -0x1p62 && x < 0x1p62) return DY_INT((intptr_t)x & DY_INT_MAX);
    uint64_t bits;
    memcpy(&bits, &x, sizeof bits);
    return DY_INT((intptr_t)(mix64(bits) & DY_INT_MAX));
}

/* A collection's =hash (04-collections.dyl) is a sum, below 2^56, of one
 * of these for each key and element: of their =hashes, mixed. */
#define ENTRY_HASH_MASK (((uint64_t)1 << 56) - 1)

static uint64_t entry_hash(uint64_t key_hash, uint64_t element_hash) {
    return mix64(key_hash * 0x9E3779B97F4A7C15u ^ element_hash) & ENTRY_HASH_MASK;
}

/* (%entry-hash key-hash element-hash) */
PRIMITIVE(entry_hash) {
    need(self, argc, 2, 2);
    return DY_INT((intptr_t)entry_hash((uint64_t)int_arg(a0), (uint64_t)int_arg(a1)));
}

/* (%string-hash s): what =hash of a collection answers for S, quickly: the
 * sum of the entries of each index (its =hash is itself) and character
 * (its =hash, its code). */
PRIMITIVE(string_hash) {
    need(self, argc, 1, 1);
    intptr_t n = vector_size(a0);
    uint64_t h = 0;
    for (intptr_t i = 0; i < n; i++) {
        D c = dy_prim_vector_element_entry(self, a0, DY_INT(i), 0, 0, 2);
        h = (h + entry_hash((uint64_t)i, DY_CHAR_CODE(c))) & ENTRY_HASH_MASK;
    }
    return DY_INT((intptr_t)h);
}

/* -------------------------------------------------------------- Output */

static void write_bytes(D s) {
    if (!dy_put_string(stdout, s)) dy_error("not a string", s);
}

/* (%write-string s) */
PRIMITIVE(write_string) { need(self, argc, 1, 1); write_bytes(a0); return a0; }

/* (%write-char c), UTF-8 encoded */
PRIMITIVE(write_char) {
    need(self, argc, 1, 1);
    if (!DY_IS_CHAR(a0)) dy_error("not a character", a0);
    dy_put_char(stdout, DY_CHAR_CODE(a0));
    return a0;
}

/* (%number->string x): an integer or ratio in decimal; a float as the
 * shortest decimal that reads back as the same float, with a decimal
 * point -- and, for a single- or extended-float, the s0 or l0 of its
 * format (a double-float is the default format, as when reading). */
PRIMITIVE(number_to_string) {
    need(self, argc, 1, 1);
    return dy_number_string(a0);
}

/* The fewest significant digits that read back as X, a positive float
 * (as a single-float if SINGLE): DIGITS gets them, N their count, and the
 * answer is K, where X is 0.DIGITS times 10^K. */
static bool reads_back(const char *text, double x, bool single) {
    return single ? strtof(text, NULL) == (float)x : strtod(text, NULL) == x;
}

static int shortest_digits(double x, bool single, char *digits, int *n) {
    /* X's decimal digits, ALL, X being ALL[0].ALL[1...] times 10^E */
    char exact[160];
    snprintf(exact, sizeof exact, "%.130e", x);
    char *exact_e = strchr(exact, 'e');
    int e = atoi(exact_e + 1);
    char all[140];
    int m = 0;
    for (char *c = exact; c < exact_e; c++)
        if (*c >= '0' && *c <= '9') all[m++] = *c;
    /* The fewest digits P for which one of the two numbers of P digits
     * nearest X, below and above, reads back as X: the nearer if both do,
     * and the one above if X is halfway, as the interactive implementation
     * (SBCL's flonum-to-digits) chooses. */
    for (int p = 1;; p++) {
        char below[24], above[24];
        int above_e = e;
        memcpy(below, all, (size_t)p);
        memcpy(above, all, (size_t)p);
        int i = p - 1;
        while (i >= 0 && above[i] == '9') above[i--] = '0';
        if (i >= 0) above[i]++;
        else { memmove(above + 1, above, (size_t)p - 1); above[0] = '1'; above_e++; }
        /* How the rest of X's digits compare with one half */
        int half = 0;
        if (all[p] != '5') half = all[p] > '5' ? 1 : -1;
        for (int j = p + 1; half == 0 && j < m; j++) if (all[j] != '0') half = 1;
        bool exact_below = all[p] == '0';
        for (int j = p + 1; exact_below && j < m; j++) exact_below = all[j] == '0';
        const char *order[2] = { below, above };
        int exponents[2] = { e, above_e };
        if (!exact_below && half >= 0) {
            order[0] = above; order[1] = below;
            exponents[0] = above_e; exponents[1] = e;
        }
        for (int k = 0; k < (exact_below ? 1 : 2); k++) {
            char candidate[48];
            snprintf(candidate, sizeof candidate, "%c.%.*se%d", order[k][0], p - 1,
                     order[k] + 1, exponents[k]);
            if (p >= 17 || reads_back(candidate, x, single)) {
                int count = p;
                memcpy(digits, order[k], (size_t)p);
                while (count > 1 && digits[count - 1] == '0') count--;
                digits[count] = '\0';
                *n = count;
                return exponents[k] + 1;
            }
        }
    }
}

D dy_number_string(D a0) {
    char buffer[80];
    if (DY_IS_INT(a0)) {
        snprintf(buffer, sizeof buffer, "%" PRIdPTR, DY_INT_VALUE(a0));
    } else if (dy_kind_p(a0, DY_KIND_RATIO)) {
        DyRatio *r = DY_PTR(a0);
        snprintf(buffer, sizeof buffer, "%" PRIdPTR "/%" PRIdPTR, DY_INT_VALUE(r->numerator),
                 DY_INT_VALUE(r->denominator));
    } else if (float_p(a0)) {
        bool single = dy_kind_p(a0, DY_KIND_SINGLE_FLOAT);
        double x = dy_float_value(a0);
        if (isnan(x)) strcpy(buffer, "+nan");
        else if (isinf(x)) strcpy(buffer, x > 0 ? "+infinity" : "-infinity");
        else {
            /* As the interactive implementation prints it
             * (dylan-float-string in src/compat.lisp): the fewest digits
             * that read back as X, laid out in fixed notation when the
             * magnitude is at least 1e-5 and below 1e16 (or X is zero),
             * else with an exponent. */
            char digits[24];
            int k = 0;                  /* X is 0.DIGITS times 10^K */
            int n = 1;
            if (x == 0) strcpy(digits, "0");
            else k = shortest_digits(fabs(x), single, digits, &n);
            bool fixed = x == 0 || (fabs(x) >= 1e-5 && fabs(x) < 1e16);
            char *b = buffer;
            if (signbit(x)) *b++ = '-';
            int exponent = 0;
            if (x == 0) {
                b += sprintf(b, "0.0");
            } else if (!fixed) {
                exponent = k - 1;
                b += sprintf(b, "%c.%s", digits[0], n > 1 ? digits + 1 : "0");
            } else if (k <= 0) {          /* 0.000ddd */
                b += sprintf(b, "0.");
                for (int i = 0; i < -k; i++) *b++ = '0';
                b += sprintf(b, "%s", digits);
            } else if (k >= n) {          /* ddd000.0 */
                b += sprintf(b, "%s", digits);
                for (int i = 0; i < k - n; i++) *b++ = '0';
                b += sprintf(b, ".0");
            } else {
                b += sprintf(b, "%.*s.%s", k, digits, digits + k);
            }
            if (single) sprintf(b, "s%d", exponent);
            else if (dy_kind_p(a0, DY_KIND_EXTENDED_FLOAT)) sprintf(b, "l%d", exponent);
            else if (!fixed) sprintf(b, "e%d", exponent);
        }
    } else {
        dy_error("not a number", a0);
    }
    return dy_make_c_string(buffer);
}

/* -------------------------------------------------------------- Classes */

PRIMITIVE(class_name) {
    need(self, argc, 1, 1);
    if (!dy_kind_p(a0, DY_KIND_CLASS)) dy_error("not a class", a0);
    return ((DyClass *)DY_PTR(a0))->name;
}

PRIMITIVE(generic_name) {
    need(self, argc, 1, 1);
    if (!dy_kind_p(a0, DY_KIND_GENERIC)) dy_error("not a generic function", a0);
    return ((DyGeneric *)DY_PTR(a0))->name;
}

/* (%method-owner m): the generic function the method M is a method of,
 * or #f.  (%method-name m): the name of a predefined method, or #f. */
PRIMITIVE(method_owner) {
    need(self, argc, 1, 1);
    if (!dy_kind_p(a0, DY_KIND_FUNCTION)) dy_error("not a method", a0);
    D owner = ((DyFunction *)DY_PTR(a0))->owner;
    return owner == 0 ? DY_FALSE : owner;
}

PRIMITIVE(method_name) {
    need(self, argc, 1, 1);
    if (!dy_kind_p(a0, DY_KIND_FUNCTION)) dy_error("not a method", a0);
    const char *name = ((DyFunction *)DY_PTR(a0))->name;
    return name ? dy_intern_symbol_string(dy_make_string_from_utf8(name, strlen(name)), false)
                : DY_FALSE;
}

PRIMITIVE(singleton_object) {
    need(self, argc, 1, 1);
    if (!dy_kind_p(a0, DY_KIND_SINGLETON)) dy_error("not a singleton", a0);
    return ((DySingleton *)DY_PTR(a0))->object;
}

PRIMITIVE(function_p) { need(self, argc, 1, 1); return DY_BOOL(dy_function_p(a0)); }

/* (%shallow-copy x): a new object with the same contents -- for pairs,
 * the runtime's vectors and strings, and instances of classes; anything
 * else (a number, a symbol, a function, ...) cannot be copied. */
_Noreturn static void cannot_copy(D x) { dy_error("shallow-copy: cannot copy", x); }
PRIMITIVE(shallow_copy) {
    need(self, argc, 1, 1);
    if (!DY_IS_POINTER(a0) || a0 == DY_TRUE || a0 == DY_FALSE || a0 == DY_EMPTY) cannot_copy(a0);
    DyWrapper *w = dy_wrapper_of(a0);
    switch (w->kind) {
    case DY_KIND_PAIR: return dy_pair(dy_head(a0), dy_tail(a0));
    case DY_KIND_SIMPLE_OBJECT_VECTOR:
    case DY_KIND_BYTE_STRING:
    case DY_KIND_UNICODE_STRING: {
        intptr_t n = vector_size(a0);
        D copy = w->kind == DY_KIND_SIMPLE_OBJECT_VECTOR ? dy_make_vector(n, DY_FALSE)
               : w->kind == DY_KIND_BYTE_STRING ? dy_make_byte_string("", 0)
               : dy_make_unicode_string(NULL, 0);
        if (w->kind == DY_KIND_BYTE_STRING)
            return dy_make_byte_string(((DyByteString *)DY_PTR(a0))->data, n);
        if (w->kind == DY_KIND_UNICODE_STRING)
            return dy_make_unicode_string(((DyUnicodeString *)DY_PTR(a0))->data, n);
        memcpy(((DyVector *)DY_PTR(copy))->data, ((DyVector *)DY_PTR(a0))->data, n * sizeof(D));
        return copy;
    }
    case DY_KIND_INSTANCE: return dy_copy_instance(a0);
    default: cannot_copy(a0);
    }
}

/* ------------------------------------------- function-arguments (ch. 10) */

/* (function-arguments f): the number of required arguments, whether it
 * takes #rest, and its keywords (#f if it has no #key) -- for a function
 * the compiler knows the parameters of; a function written in C answers
 * 0, #t and #f, since it may take anything. */
/* The arguments of the predefined functions a program can name that are
 * written in C, which their objects do not record: as the manual gives
 * them, which is how need() checks them but for id? (at least one
 * object, where the manual's takes two) and apply (a function and the
 * sequence, where the manual's #rest args takes the sequence among
 * them).  The rest -- list, vector, values -- take any number. */
extern DyFunction dy_prim_id, dy_prim_not, dy_prim_identity, dy_prim_cons, dy_prim_car,
    dy_prim_cdr, dy_prim_apply, dy_prim_singleton, dy_prim_seal, dy_prim_make_read_only,
    dy_prim_do_handlers,
    dy_prim_current_thread, dy_prim_thread_yield, dy_prim_acquire_lock,
    dy_prim_release_lock, dy_prim_wait_condition_variable,
    dy_prim_notify_condition_variable, dy_prim_notify_all_condition_variable,
    dy_prim_atomic_value, dy_prim_atomic_add, dy_prim_atomic_compare_and_swap,
    dy_prim_current_milliseconds;

static const struct { DyFunction *f; int required; bool rest; } primitive_arguments[] = {
    { &dy_prim_id, 2, true }, { &dy_prim_not, 1, false }, { &dy_prim_identity, 1, false },
    { &dy_prim_cons, 2, false }, { &dy_prim_car, 1, false }, { &dy_prim_cdr, 1, false },
    { &dy_prim_apply, 1, true }, { &dy_prim_singleton, 1, false },
    { &dy_prim_seal, 1, false }, { &dy_prim_make_read_only, 1, false },
    { &dy_prim_do_handlers, 1, false },
    { &dy_prim_current_thread, 0, false }, { &dy_prim_thread_yield, 0, false },
    { &dy_prim_acquire_lock, 1, false }, { &dy_prim_release_lock, 1, false },
    { &dy_prim_wait_condition_variable, 2, false },
    { &dy_prim_notify_condition_variable, 1, false },
    { &dy_prim_notify_all_condition_variable, 1, false },
    { &dy_prim_atomic_value, 1, false }, { &dy_prim_atomic_add, 2, false },
    { &dy_prim_atomic_compare_and_swap, 3, false },
    { &dy_prim_current_milliseconds, 0, false },
    /* Methods, not primitives, but static: initialize's on <object>
     * (instance #key ...) and do-handlers' default test (condition) */
    { &dy_default_initialize, 1, true }, { &dy_always_true, 1, false },
};

/* The library's methods written with no specializer whose first argument
 * the manual gives a class, which the interactive implementation answers
 * (Bugs11 C7) */
static const struct { const char *name; const DyWrapper *wrapper; } first_arguments[] = {
    { "-", &dy_wrapper_number }, { "/", &dy_wrapper_number },
    { "max", &dy_wrapper_real }, { "min", &dy_wrapper_real },
    { "curry", &dy_wrapper_function }, { "rcurry", &dy_wrapper_function },
    { "compose", &dy_wrapper_function }, { "complement", &dy_wrapper_function },
    { "conjoin", &dy_wrapper_function }, { "disjoin", &dy_wrapper_function },
    { "caar", &dy_wrapper_list }, { "cadr", &dy_wrapper_list }, { "cddr", &dy_wrapper_list },
};

/* For the method F: how many arguments it requires, and the specializer
 * of the first -- <object>, where F records none, but for car and cdr
 * (<list>), apply (<function>) and the methods of FIRST_ARGUMENTS, as
 * the manual gives them. */
intptr_t dy_method_required(D f, D *first) {
    DyFunction *m = DY_PTR(f);
    *first = dy_wrapper_object.class;
    if (m->name)
        for (size_t i = 0; i < sizeof first_arguments / sizeof first_arguments[0]; i++)
            if (!strcmp(m->name, first_arguments[i].name))
                *first = first_arguments[i].wrapper->class;
    if (m->info != 0 && m->info != DY_FALSE)
        return DY_INT_VALUE(((DyVector *)DY_PTR(m->info))->data[0]);
    if (m == &dy_prim_car || m == &dy_prim_cdr) *first = dy_wrapper_list.class;
    else if (m == &dy_prim_apply) *first = dy_wrapper_function.class;
    for (size_t i = 0; i < sizeof primitive_arguments / sizeof primitive_arguments[0]; i++)
        if (m == primitive_arguments[i].f) return primitive_arguments[i].required;
    return 0;
}

/* May the method F be given more arguments than it requires: has it
 * #rest or #key?  (A method that records nothing is taken to.) */
bool dy_method_takes_more(D f) {
    DyFunction *m = DY_PTR(f);
    if (m->info != 0 && m->info != DY_FALSE) {
        D *info = ((DyVector *)DY_PTR(m->info))->data;
        return info[1] != DY_FALSE || info[2] != DY_FALSE;
    }
    for (size_t i = 0; i < sizeof primitive_arguments / sizeof primitive_arguments[0]; i++)
        if (m == primitive_arguments[i].f) return primitive_arguments[i].rest;
    return true;
}

PRIMITIVE(function_arguments) {
    need(self, argc, 1, 1);
    D info = DY_FALSE;
    if (dy_kind_p(a0, DY_KIND_FUNCTION)) info = ((DyFunction *)DY_PTR(a0))->info;
    else if (dy_kind_p(a0, DY_KIND_GENERIC)) info = ((DyGeneric *)DY_PTR(a0))->info;
    else dy_error("function-arguments: not a function", a0);
    DyThread *t = dy_thread;
    if (info == 0 || info == DY_FALSE) {
        t->mv[0] = DY_INT(0); t->mv[1] = DY_TRUE; t->mv[2] = DY_FALSE;
        for (size_t i = 0; i < sizeof primitive_arguments / sizeof primitive_arguments[0]; i++)
            if (DY_PTR(a0) == (void *)primitive_arguments[i].f) {
                t->mv[0] = DY_INT(primitive_arguments[i].required);
                t->mv[1] = DY_BOOL(primitive_arguments[i].rest);
            }
    } else {
        DyVector *v = DY_PTR(info);
        t->mv[0] = v->data[0]; t->mv[1] = v->data[1]; t->mv[2] = v->data[2];
    }
    t->mv_count = 3;
    return t->mv[0];
}

/* (%redeclare-generic value name shape keys): a define-generic-function
   of NAME, a variable the module imports from dylan, which holds VALUE
   (chapter 6).  SHAPE is twice the number of required parameters, plus 1
   for #rest; KEYS is #f, () for #key alone, or the keywords.  It answers
   NAME. */
PRIMITIVE(redeclare_generic) {
    need(self, argc, 4, 4);
    intptr_t shape = DY_INT_VALUE(a2);
    dy_redeclare_generic(a0, dy_symbol_utf8(a1), shape / 2, shape % 2 != 0, a3);
    return a1;
}

/* ------------------------------------------- Slot descriptors (ch. 11) */

static DySlotDescriptor *as_descriptor(D x) {
    if (!dy_kind_p(x, DY_KIND_SLOT_DESCRIPTOR)) dy_error("not a slot descriptor", x);
    return DY_PTR(x);
}

/* Chapter 11: #f for a slot of a sealed class */
static bool of_sealed_class(const DySlotDescriptor *d) {
    return !d->one_object && dy_kind_p(d->owner, DY_KIND_CLASS)
        && ((DyClass *)DY_PTR(d->owner))->sealed;
}

PRIMITIVE(slot_getter) {
    need(self, argc, 1, 1);
    DySlotDescriptor *d = as_descriptor(a0);
    return of_sealed_class(d) ? DY_FALSE : d->getter;
}

/* (%slot-raw-getter sd): the getter even of a sealed class's slot, which
   print-object names the slot by */
PRIMITIVE(slot_raw_getter) { need(self, argc, 1, 1); return as_descriptor(a0)->getter; }

PRIMITIVE(slot_setter) {
    need(self, argc, 1, 1);
    DySlotDescriptor *d = as_descriptor(a0);
    return of_sealed_class(d) ? DY_FALSE : d->setter;
}
PRIMITIVE(slot_allocation) { need(self, argc, 1, 1); return as_descriptor(a0)->allocation; }
PRIMITIVE(init_keyword) { need(self, argc, 1, 1); return as_descriptor(a0)->init_keyword; }

PRIMITIVE(slot_type) {
    need(self, argc, 1, 1);
    D type = as_descriptor(a0)->type;
    return type == DY_UNBOUND ? dy_wrapper_object.class : type;
}

PRIMITIVE(init_function) {
    need(self, argc, 1, 1);
    D f = as_descriptor(a0)->init_function;
    return f == DY_UNBOUND ? DY_FALSE : f;
}

/* (init-value sd): the init-value and #t, or #f and #f */
PRIMITIVE(init_value) {
    need(self, argc, 1, 1);
    D v = as_descriptor(a0)->init_value;
    return two_values(v == DY_UNBOUND ? DY_FALSE : v, DY_BOOL(v != DY_UNBOUND));
}

/* The storage of the slot SD describes in INSTANCE */
static D *slot_place(D instance, DySlotDescriptor *sd) {
    if (sd->one_object) {
        if (!dy_identical(instance, sd->owner))
            dy_error("slot-value: the object does not have the slot", instance);
        if (sd->kind == 4) dy_error("slot-value: a virtual slot has no storage", DY_OBJ(sd));
        return sd->cell;
    }
    DyClass *owner = DY_PTR(sd->owner);
    if (!dy_instance_p(instance, owner->instance_wrapper))
        dy_error("slot-value: the object does not have the slot", instance);
    DyWrapper *w = dy_wrapper_of(instance);
    switch (sd->kind) {
    case 0: {
        int32_t i = w->slot_offsets ? w->slot_offsets[sd->number] : -1;
        if (i < 0) dy_error("slot-value: the object does not have the slot", instance);
        return &((DyInstance *)DY_PTR(instance))->slots[i];
    }
    case 1: case 3: return sd->cell;
    case 2: return &sd->cell[w->id];
    default: dy_error("slot-value: a virtual slot has no storage", DY_OBJ(sd));
    }
}

/* Is the slot SD of INSTANCE one define-slot gave a built-in class that
 * INSTANCE, having no storage of its own, keeps in SD's table? */
static bool native_slot_p(D instance, DySlotDescriptor *sd) {
    if (sd->one_object || sd->kind != 0 || !sd->cell) return false;
    DyClass *owner = DY_PTR(sd->owner);
    if (!dy_instance_p(instance, owner->instance_wrapper))
        dy_error("slot-value: the object does not have the slot", instance);
    return !dy_instance_slot(instance, (int32_t)sd->number);
}

D (*dy_own_slot_descriptor)(D instance, D getter);

/* SD as the class of INSTANCE has it.  A subclass may define the slot
 * again, with its own type and allocation (chapter 6): its definition says
 * where INSTANCE keeps the slot and what the slot may hold, as in L. */
static DySlotDescriptor *own_descriptor(D instance, D d) {
    DySlotDescriptor *sd = as_descriptor(d);
    if (sd->one_object || !dy_own_slot_descriptor) return sd;
    DyClass *owner = DY_PTR(sd->owner);
    if (!dy_instance_p(instance, owner->instance_wrapper))
        dy_error("slot-value: the object does not have the slot", instance);
    D own = dy_own_slot_descriptor(instance, sd->getter);
    return own == DY_FALSE ? sd : DY_PTR(own);
}

PRIMITIVE(slot_value) {
    DY_CHECK_STACK();
    need(self, argc, 2, 2);
    DySlotDescriptor *sd = own_descriptor(a0, a1);
    if (native_slot_p(a0, sd)) {
        D value = dy_native_slot(sd->cell, a0, DY_OBJ(sd));
        if (value == DY_UNBOUND) dy_error("slot-value: the slot is not initialized", a0);
        return value;
    }
    D *place = slot_place(a0, sd);
    /* An instance made before define-slot added the slot takes its initial
     * value now, as its getter gives it (chapter 6). */
    if (*place == DY_UNBOUND && sd->kind == 0
        && (sd->init_value != DY_UNBOUND || sd->init_function != DY_UNBOUND)) {
        D value = sd->init_value != DY_UNBOUND ? sd->init_value
                                               : DY_CALL(sd->init_function, 0, 0, 0, 0, 0);
        dy_thread->mv_count = 1;       /* its first value alone (Bugs08 C16) */
        if (sd->type != DY_UNBOUND) dy_check_type(value, sd->type);
        *place = value;
    }
    if (*place == DY_UNBOUND) dy_error("slot-value: the slot is not initialized", a0);
    return *place;
}

PRIMITIVE(slot_value_setter) {
    need(self, argc, 3, 3);
    DySlotDescriptor *sd = own_descriptor(a0, a1);
    if (sd->kind == 3) dy_error("slot-value: a constant slot cannot be set", a0);
    if (native_slot_p(a0, sd)) {
        if (sd->type != DY_UNBOUND) dy_check_type(a2, sd->type);
        dy_set_native_slot(sd->cell, a0, a2);
        return a2;
    }
    D *place = slot_place(a0, sd);
    if (sd->type != DY_UNBOUND) dy_check_type(a2, sd->type);
    return *place = a2;
}

/* ------------------------------------------------------------- Streams */

/* (%write-fd fd string-or-character): write to standard output (1) or
 * standard error (2). */
PRIMITIVE(write_fd) {
    need(self, argc, 2, 2);
    FILE *out = int_arg(a0) == 2 ? stderr : stdout;
    if (out == stderr) fflush(stdout);
    errno = 0;
    if (DY_IS_CHAR(a1)) dy_put_char(out, DY_CHAR_CODE(a1));
    else if (!dy_put_string(out, a1)) dy_error("not a string or character", a1);
    /* The write that filled the buffer wrote it, and failed */
    if (out == stdout && ferror(stdout)) dy_standard_output_failed(errno);
    return a1;
}

/* (current-milliseconds): a monotonic clock, in milliseconds (an
 * extension, for timing). */
PRIMITIVE(current_milliseconds) {
    need(self, argc, 0, 0);
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return DY_INT((intptr_t)t.tv_sec * 1000 + t.tv_nsec / 1000000);
}
