/* Copyright 2026 Blake McBride.  See ../../LICENSE.
 *
 * The Dylan runtime: how values are represented (CompilerPlan.md, Phase 3).
 *
 * Every Dylan value is one machine word, a D.
 *
 *   ...xxx1   an <integer>: the value shifted left one bit, 63 bits signed
 *   ...x010   a <character>: the Unicode code point shifted left three bits
 *   ...x000   a pointer to a heap or static object, 8-byte aligned
 *
 * (Tags 100 and 110 are unused.)  Every object a pointer points to begins
 * with a header word: a pointer to its class's WRAPPER, which holds what
 * the runtime needs to know of the class -- the class object itself, the
 * class's id, the instance size and representation, and the ancestor set
 * that instance? tests.  #t, #f and () are static objects, compared by
 * address.
 *
 * The compiler emits every class's wrapper and class object as static data
 * (compiler/backend/cdata.lisp), along with the program's symbols.  The
 * runtime refers to the built-in classes it needs by the names declared
 * below.
 *
 * Memory is the Memory Pool System (gc-mps.c) when DY_MPS is defined, as
 * it is by default: a generational collector that moves objects, scanning
 * the stacks conservatively and the heap exactly.  Otherwise (dylanc --gc
 * boehm) it is the Boehm-Demers-Weiser collector, built for threads;
 * objects that hold no pointers (strings, floats, ratios) are allocated
 * atomic so the collector does not scan them, and this file must be
 * included before <pthread.h> so that threads are created through the
 * collector.  Everything allocates through the functions of "Allocation"
 * below, which hide which.
 *
 * C11 and POSIX (threads, open_memstream).  The extensions of GCC and
 * Clang it uses are behind the macros of "Compilers" below, which fall
 * back on standard C where they can; musttail, which C has no substitute
 * for, is needed unless DY_TRAMPOLINE is defined.  Beyond C11, static data
 * is initialized with pointers converted to D, which C allows compilers to
 * accept and the usual ones do.
 * Define DY_DEBUG to check the representation of each value the
 * compiler's inline code takes apart (CompilerPlan.md, Phase 10).
 */

#ifndef DYLAN_H
#define DYLAN_H

/* POSIX, which -std=c11 hides */
#ifndef _XOPEN_SOURCE
#define _XOPEN_SOURCE 700
#endif
/* On macOS _XOPEN_SOURCE hides what is not POSIX, which the runtime uses
 * too: sysconf's _SC_PHYS_PAGES, pthread_get_stackaddr_np. */
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE 1
#endif

#ifdef DY_MPS
#include "mps.h"
#include <stdatomic.h>
#include <string.h>
#else
#define GC_THREADS 1
#include <gc.h>
#endif

/* With DY_GC_STRESS, a collection every DYLAN_GC_STRESS (an environment
 * variable, default 100) allocations, to find what the collector does not
 * see (CompilerPlan.md, Phase 11). */
#if defined(DY_GC_STRESS) && !defined(DY_MPS)
void dy_gc_stress(void);
#undef GC_MALLOC
#undef GC_MALLOC_ATOMIC
#undef GC_MALLOC_UNCOLLECTABLE
#define GC_MALLOC(n) (dy_gc_stress(), GC_malloc(n))
#define GC_MALLOC_ATOMIC(n) (dy_gc_stress(), GC_malloc_atomic(n))
#define GC_MALLOC_UNCOLLECTABLE(n) (dy_gc_stress(), GC_malloc_uncollectable(n))
#endif
#include <pthread.h>
#include <setjmp.h>
#include <stddef.h>
#include <stdio.h>
#include <stdint.h>
#include <inttypes.h>
#include <stdatomic.h>
#include <stdbool.h>

#if UINTPTR_MAX != 0xFFFFFFFFFFFFFFFFu
#error "The Dylan runtime needs 64-bit pointers."
#endif

typedef uintptr_t D;

_Static_assert(sizeof(D) == 8 && sizeof(void *) == 8, "a D is a 64-bit word");
_Static_assert(sizeof(double) == 8, "<double-float> is a 64-bit double");
_Static_assert((intptr_t)-1 >> 1 == -1, "right shifts of integers are arithmetic");

/* The version of what the compiler's C and the runtime agree on; the
 * compiler's C checks it. */
#define DY_ABI_VERSION 25

/* ------------------------------------------------------------ Compilers */

#ifndef __has_attribute
#define __has_attribute(x) 0
#endif
#ifndef __has_builtin
#define __has_builtin(x) 0
#endif

#if defined(__GNUC__) || defined(__clang__)
#define DY_LIKELY(c)   __builtin_expect(!!(c), 1)
#define DY_UNLIKELY(c) __builtin_expect(!!(c), 0)
#else
#define DY_LIKELY(c)   (c)
#define DY_UNLIKELY(c) (c)
#endif

/* Set *R to A op B, answering whether that overflowed. */
#if __has_builtin(__builtin_add_overflow) || (defined(__GNUC__) && __GNUC__ >= 5)
#define DY_ADD_OVERFLOW(a, b, r) __builtin_add_overflow((a), (b), (r))
#define DY_SUB_OVERFLOW(a, b, r) __builtin_sub_overflow((a), (b), (r))
#define DY_MUL_OVERFLOW(a, b, r) __builtin_mul_overflow((a), (b), (r))
#else
static inline bool dy_add_overflow(intptr_t a, intptr_t b, intptr_t *r) {
    if ((b > 0 && a > INTPTR_MAX - b) || (b < 0 && a < INTPTR_MIN - b)) return true;
    *r = a + b;
    return false;
}
static inline bool dy_sub_overflow(intptr_t a, intptr_t b, intptr_t *r) {
    if ((b < 0 && a > INTPTR_MAX + b) || (b > 0 && a < INTPTR_MIN + b)) return true;
    *r = a - b;
    return false;
}
static inline bool dy_mul_overflow(intptr_t a, intptr_t b, intptr_t *r) {
    if (a != 0 && b != 0) {
        if (a == -1 && b == INTPTR_MIN) return true;
        if (b == -1 && a == INTPTR_MIN) return true;
        if (a > 0 ? (b > 0 ? a > INTPTR_MAX / b : b < INTPTR_MIN / a)
                  : (b > 0 ? a < INTPTR_MIN / b : a < INTPTR_MAX / b))
            return true;
    }
    *r = a * b;
    return false;
}
#define DY_ADD_OVERFLOW(a, b, r) dy_add_overflow((a), (b), (r))
#define DY_SUB_OVERFLOW(a, b, r) dy_sub_overflow((a), (b), (r))
#define DY_MUL_OVERFLOW(a, b, r) dy_mul_overflow((a), (b), (r))
#endif

/* A tail call that must be a jump.  Without it, build with
 * -DDY_TRAMPOLINE. */
#ifndef DY_TRAMPOLINE
#if __has_attribute(musttail)
#define DY_MUSTTAIL __attribute__((musttail))
#else
#error "This C compiler cannot guarantee tail calls (musttail): define DY_TRAMPOLINE."
#endif
#endif

/* ---------------------------------------------------------------- Tags */

#define DY_TAG_MASK        ((D)7)
#define DY_TAG_POINTER     ((D)0)
#define DY_TAG_CHARACTER   ((D)2)

#define DY_IS_INT(x)       (((D)(x) & 1) != 0)
#define DY_IS_CHAR(x)      (((D)(x) & DY_TAG_MASK) == DY_TAG_CHARACTER)
#define DY_IS_POINTER(x)   (((D)(x) & DY_TAG_MASK) == DY_TAG_POINTER)

/* Integers: 63 bits, from DY_INT_MIN to DY_INT_MAX. */
#define DY_INT_MAX         ((intptr_t)(((uintptr_t)1 << 62) - 1))
#define DY_INT_MIN         (-DY_INT_MAX - 1)
#define DY_INT(n)          ((D)(((uintptr_t)(intptr_t)(n) << 1) | 1))
#define DY_INT_VALUE(x)    ((intptr_t)(x) >> 1)

/* Characters: Unicode code points. */
#define DY_CHAR(c)         ((D)(((uintptr_t)(c) << 3) | DY_TAG_CHARACTER))
#define DY_CHAR_CODE(x)    ((uint32_t)((D)(x) >> 3))

#define DY_PTR(x)          ((void *)(x))
#define DY_OBJ(p)          ((D)(p))

/* ------------------------------------------------------------- Classes */

/* How a class's instances are represented.  Kept in step with the kinds
 * of compiler/backend/classes.lisp. */
enum {
    DY_KIND_NONE = 0,              /* no direct instances (yet)        */
    DY_KIND_INSTANCE,              /* header and DY_WRAPPER.size slots  */
    DY_KIND_INTEGER,               /* immediate                         */
    DY_KIND_CHARACTER,             /* immediate                         */
    DY_KIND_BOOLEAN,
    DY_KIND_EMPTY_LIST,
    DY_KIND_PAIR,
    DY_KIND_RATIO,
    DY_KIND_SINGLE_FLOAT,
    DY_KIND_DOUBLE_FLOAT,
    DY_KIND_EXTENDED_FLOAT,
    DY_KIND_BYTE_STRING,
    DY_KIND_UNICODE_STRING,
    DY_KIND_SIMPLE_OBJECT_VECTOR,
    DY_KIND_SYMBOL,
    DY_KIND_KEYWORD,
    DY_KIND_CLASS,
    DY_KIND_FUNCTION,              /* DyFunction                        */
    DY_KIND_GENERIC,               /* DyGeneric                         */
    DY_KIND_SINGLETON,             /* DySingleton                       */
    DY_KIND_THREAD,                /* DyThreadObject                    */
    DY_KIND_LOCK,                  /* DyLock: <lock>, <recursive-lock>  */
    DY_KIND_CONDITION_VARIABLE,    /* DyConditionVariable               */
    DY_KIND_ATOMIC_INTEGER,        /* DyAtomicInteger                   */
    DY_KIND_SLOT_DESCRIPTOR        /* DySlotDescriptor                  */
};

/* Wrapper flags */
#define DY_WRAPPER_RANGE_OK   1u    /* instance? is a range check       */
#define DY_WRAPPER_ABSTRACT   2u
#define DY_WRAPPER_SEALED     4u

typedef struct DyWrapper {
    D class;                       /* the <class> object                 */
    uint32_t id;                   /* preorder number                    */
    uint32_t subtree_end;          /* last id of its first-superclass
                                      subtree                            */
    uint32_t size;                 /* DY_KIND_INSTANCE: number of slots  */
    uint16_t kind;
    uint16_t flags;
    const uint8_t *ancestors;      /* bit i set: class i is an ancestor
                                      (or the class itself)              */
    const int32_t *slot_offsets;   /* index of each of the program's
                                      instance slots in DyInstance.slots,
                                      or -1; NULL if it has none          */
} DyWrapper;

/* Every heap and static object begins with this.  An object is made
 * through its own type (DyInstance, DyFunction, DyPair, ...) and its
 * wrapper read through this one, so a read through this one may alias
 * any object: otherwise C's aliasing rules let the C compiler drop the
 * stores that make an object on the stack, as it can once link-time
 * optimization brings maker and reader together. */
typedef struct __attribute__((may_alias)) DyHeader {
    DyWrapper *wrapper;
} DyHeader;

typedef struct DyInstance {
    DyWrapper *wrapper;
    D slots[];
} DyInstance;

/* The bytes of an instance in the heap with N slots.  An instance with
 * none still takes two words: a moving collector writes a forwarding
 * record of at least two words over an object it moves. */
#define DY_INSTANCE_BYTES(n) (sizeof(DyInstance) + ((n) ? (size_t)(n) : 1) * sizeof(D))

typedef struct DyClass {
    DyWrapper *wrapper;            /* <class>'s                          */
    DyWrapper *instance_wrapper;   /* the wrapper of its instances       */
    D name;                        /* a <symbol>                         */
    D direct_superclasses;         /* <simple-object-vector>             */
    D precedence_list;             /* <simple-object-vector>, self first */
    D direct_subclasses;           /* <simple-object-vector>             */
    D (*maker)(D self, D a0, D a1, D a2, D a3, intptr_t argc);
                                   /* make for the class, or NULL        */
    int sealed;                    /* sealed: one of the manual's sealed
                                      classes, or one seal has sealed    */
    const int *ready;              /* nonzero once its define-class has
                                      run, or NULL for a built-in class  */
    int read_only;                 /* make-read-only or seal has made it
                                      read-only: no slot can be added    */
    const struct DyProgramClass *program;  /* its DyProgramClass, once an
                                      instance is made while a define-slot
                                      may still give it a slot; or NULL  */
} DyClass;

/* ------------------------------------------------------------- Objects */

typedef struct DyPair {
    DyWrapper *wrapper;
    D head;
    D tail;
} DyPair;

typedef struct DyRatio {           /* lowest terms, denominator > 1     */
    DyWrapper *wrapper;
    D numerator;                   /* <integer>s                         */
    D denominator;
} DyRatio;

typedef struct DySingleFloat {
    DyWrapper *wrapper;
    float value;
} DySingleFloat;

typedef struct DyDoubleFloat {     /* <double-float> and <extended-float> */
    DyWrapper *wrapper;
    double value;
} DyDoubleFloat;

typedef struct DyByteString {
    DyWrapper *wrapper;
    D size;                        /* an <integer>                       */
    char data[];                   /* SIZE bytes, then a NUL for C's sake */
} DyByteString;

typedef struct DyUnicodeString {
    DyWrapper *wrapper;
    D size;
    uint32_t data[];
} DyUnicodeString;

typedef struct DyVector {          /* <simple-object-vector>             */
    DyWrapper *wrapper;
    D size;
    D data[];
} DyVector;

typedef struct DySymbol {          /* <symbol> and <keyword>             */
    DyWrapper *wrapper;
    D name;                        /* as first spelled: a <byte-string>,
                                      or a <unicode-string> if it has a
                                      character beyond a byte            */
    uint64_t hash;                 /* of the case-folded name; 0 until
                                      interned                           */
    intptr_t form;                 /* the program's top-level form that
                                      first spells it, or 0: until that
                                      form begins, as may make it first,
                                      with as's spelling (chapter 15)    */
} DySymbol;

/* The static objects */
extern DyHeader dy_true_object, dy_false_object, dy_empty_list_object;
#define DY_TRUE   DY_OBJ(&dy_true_object)
#define DY_FALSE  DY_OBJ(&dy_false_object)
#define DY_EMPTY  DY_OBJ(&dy_empty_list_object)
#define DY_BOOL(c) ((c) ? DY_TRUE : DY_FALSE)

/* The built-in classes the runtime itself refers to.  Defined by the
 * compiler's output. */
extern DyWrapper dy_wrapper_object, dy_wrapper_boolean, dy_wrapper_integer,
    dy_wrapper_character, dy_wrapper_list, dy_wrapper_empty_list, dy_wrapper_pair,
    dy_wrapper_ratio, dy_wrapper_single_float, dy_wrapper_double_float,
    dy_wrapper_extended_float, dy_wrapper_byte_string,
    dy_wrapper_unicode_string, dy_wrapper_simple_object_vector,
    dy_wrapper_symbol, dy_wrapper_keyword, dy_wrapper_class,
    dy_wrapper_number, dy_wrapper_rational, dy_wrapper_float,
    dy_wrapper_real, dy_wrapper_method, dy_wrapper_generic_function,
    dy_wrapper_singleton, dy_wrapper_thread, dy_wrapper_lock,
    dy_wrapper_recursive_lock, dy_wrapper_condition_variable,
    dy_wrapper_atomic_integer, dy_wrapper_slot_descriptor, dy_wrapper_function;

/* The program's symbols and keywords, which the runtime interns when it
 * starts.  Defined by the compiler's output. */
extern DySymbol *const dy_static_symbols[];
extern const size_t dy_static_symbol_count;

/* Every class of the program, in id order.
 *
 * A class's C names are dy_wrapper_STEM, dy_class_STEM, dy_maker_STEM,
 * dy_fill_STEM and dy_slot_offsets_STEM, the stem made from its name
 * (<single-float>: single_float).  Any other name of the runtime's with
 * one of those beginnings must have its stem in the compiler's
 * *reserved-class-stems* (compiler/backend/classes.lisp): now
 * dy_class_count, dy_wrapper_of, dy_wrapper_subtype and dy_wrapper_cell. */
extern DyClass *const dy_all_classes[];
extern const size_t dy_class_count;

/* ------------------------------------------------- Startup and errors */

void dy_init(void);
/* The heap limit of either collector (object.c) */
size_t dy_memory_quarter(void);

/* Report a run-time error and stop.  (Phase 6 makes these signal Dylan
 * conditions.)  IRRITANT is shown after the message unless it is 0. */
_Noreturn void dy_error(const char *message, D irritant);
_Noreturn void dy_error_naming(const char *before, const char *name, const char *after,
                               D irritant);
/* dy_error with the format string FORMAT (format's directives) and the
 * list ARGUMENTS. */
_Noreturn void dy_error_format(const char *format, D arguments);
_Noreturn void dy_integer_overflow(void);
/* Warn, as define does when its variable already has a value (chapter 4). */
void dy_redefining_variable(const char *name);
_Noreturn void dy_division_by_zero(void);
/* A float operation's result neither finite nor exact -- an infinity or a
 * NaN -- is an error, as Common Lisp signals it (chapter 14): overflow,
 * or an invalid operation.  The program never makes one any other way. */
_Noreturn void dy_float_trap(double result);
static inline double dy_finite(double result) {
    if (__builtin_expect(!__builtin_isfinite(result), 0)) dy_float_trap(result);
    return result;
}

/* An integer's double, for the inline arithmetic: a function, so that a
 * literal 0.0 minus it is not folded when parsed.  GCC 16 folds
 * 0.0 - (double)i into -(double)i, which is -0.0 for i = 0, where
 * 0.0 - 0.0 is +0.0. */
static inline double dy_int_double(D x) { return (double)DY_INT_VALUE(x); }

/* ---------------------------------------------------------- Allocation */

/*
 * dy_alloc            an object that may hold pointers, cleared, of a kind
 *                     whose size its wrapper and fixed fields give
 * dy_alloc_sized      the same, with the size field (the second word, a
 *                     D) set: vectors
 * dy_alloc_atomic     an object holding no pointers to collected memory,
 *                     which the collector does not clear: every byte must
 *                     be set
 * dy_alloc_atomic_sized   the same, with the size field set: strings
 * dy_alloc_fixed      an object that may hold pointers and never moves
 * dy_alloc_fixed_atomic   one that holds none, never moves, and is never
 *                     protected, so that system calls may use its memory
 * dy_alloc_words, dy_alloc_bytes   scratch memory, cleared or not, alive
 *                     while the stack refers to it
 * dy_alloc_root, dy_free_root      memory outside the heap that the
 *                     collector scans, cleared
 * dy_alloc_exact_root  the same, holding only pointers to the start of
 *                     objects, or NULL, which the collector may change
 *                     when it moves them: freed by dy_free_root
 *
 * With the MPS an object must be complete when it is committed, so the
 * size of a variable-sized object is set here, not by the caller.
 */
#ifdef DY_MPS

enum { DY_POOL_EXACT, DY_POOL_LEAF, DY_POOL_FIXED, DY_POOL_FIXED_LEAF };

#define DY_ALIGN(n) (((n) + 7) & ~(size_t)7)

/* mps_commit, with what the MPS's macro leaves out: compiler fences, so
 * that the stores initializing the object come before it is declared
 * committed (the object's words are D's, the allocation point's are
 * pointers, and so the compiler may otherwise reorder them), and that
 * declaring comes before the test of the trap.  Without the first, a
 * barrier hit on one of those stores would have the MPS scan an object
 * whose header is not there yet. */
/* It may replace *AP, the thread's, with one of a pool that takes more
 * memory at a time (gc-mps.c). */
mps_res_t dy_mps_fill(mps_addr_t *p, mps_ap_t *ap, size_t bytes);
/* Called first (gc-mps.c); not inlined, since it clears the stack below. */
__attribute__((noinline)) void dy_mps_clear_stack(void);

/* mps_reserve, but in integers: the MPS's macro adds to ap->alloc, which
 * is null while the point is empty, and that is undefined in C. */
static inline bool dy_mps_reserve(mps_addr_t *p, mps_ap_t *ap, size_t bytes) {
    mps_ap_t a = *ap;
    uintptr_t alloc = (uintptr_t)a->alloc, next = alloc + bytes;
    if (next > alloc && next <= (uintptr_t)a->limit) {
        a->alloc = (mps_addr_t)next;
        *p = a->init;
        return true;
    }
    dy_mps_clear_stack();
    return dy_mps_fill(p, ap, bytes) == MPS_RES_OK;
}

static inline bool dy_mps_commit(mps_ap_t ap, mps_addr_t p, size_t bytes) {
    atomic_signal_fence(memory_order_seq_cst);
    ap->init = ap->alloc;
    atomic_signal_fence(memory_order_seq_cst);
    return ap->limit != 0 || mps_ap_trip(ap, p, bytes);
}

/* gc-mps.c */
extern _Thread_local mps_ap_t dy_mps_ap[2];   /* the thread's: EXACT, LEAF */
void *dy_mps_alloc_shared(int pool, DyWrapper *wrapper, size_t bytes);
_Noreturn void dy_mps_out_of_memory(void);
/* The memory system refused BYTES (gc-mps.c). */
_Noreturn void dy_mps_cannot_allocate(size_t bytes);
/* A request of a megabyte or more, which may be refused as an error a
 * handler can catch (gc-mps.c): before it is made, dy_mps_large_request
 * refuses one that would take the heap past its limit. */
#define DY_LARGE_REQUEST (1024 * 1024)
void dy_mps_large_request(size_t bytes);
void dy_mps_stress(void);
void *dy_alloc_root(size_t bytes);
void *dy_alloc_exact_root(size_t bytes);
void dy_free_root(void *p);

/* BYTES in the thread's POOL, DY_POOL_EXACT (cleared) or DY_POOL_LEAF,
 * with WRAPPER and VALUE at byte OFFSET, if that is not 0. */
static inline void *dy_mps_alloc(int pool, DyWrapper *wrapper, size_t bytes,
                                 size_t offset, D value) {
#ifdef DY_GC_STRESS
    dy_mps_stress();
#endif
    mps_ap_t ap = dy_mps_ap[pool];
    bytes = DY_ALIGN(bytes);
    if (DY_UNLIKELY(bytes >= DY_LARGE_REQUEST)) dy_mps_large_request(bytes);
    mps_addr_t p;
    do {
        if (!dy_mps_reserve(&p, &ap, bytes)) dy_mps_cannot_allocate(bytes);
        if (pool == DY_POOL_EXACT) memset(p, 0, bytes);
        ((DyHeader *)p)->wrapper = wrapper;
        if (offset) *(D *)((char *)p + offset) = value;
    } while (!dy_mps_commit(ap, p, bytes));
    return p;
}

static inline void *dy_alloc(DyWrapper *wrapper, size_t bytes) {
    return dy_mps_alloc(DY_POOL_EXACT, wrapper, bytes, 0, 0);
}

/* An object of BYTES in DY_POOL_EXACT whose words after the header are
 * FIELDS, then FILL: its references are in place before it is committed.
 * The MPS can scan an object the moment it is committed and trust what
 * it found while the thread is still allocating beside it, so writing
 * references into a new object afterwards can go unseen; whatever a
 * constructor knows, it stores here. */
static inline void *dy_alloc_init(DyWrapper *wrapper, size_t bytes, const D *fields,
                                  size_t nfields, D fill) {
#ifdef DY_GC_STRESS
    dy_mps_stress();
#endif
    mps_ap_t ap = dy_mps_ap[DY_POOL_EXACT];
    bytes = DY_ALIGN(bytes);
    if (DY_UNLIKELY(bytes >= DY_LARGE_REQUEST)) dy_mps_large_request(bytes);
    size_t words = bytes / sizeof(D);
    mps_addr_t p;
    do {
        if (!dy_mps_reserve(&p, &ap, bytes)) dy_mps_cannot_allocate(bytes);
        D *w = p;
        w[0] = (D)wrapper;
        size_t i = 1;
        for (; i <= nfields && i < words; i++) w[i] = fields[i - 1];
        for (; i < words; i++) w[i] = fill;
    } while (!dy_mps_commit(ap, p, bytes));
    return p;
}

static inline void *dy_alloc_atomic(DyWrapper *wrapper, size_t bytes) {
    return dy_mps_alloc(DY_POOL_LEAF, wrapper, bytes, 0, 0);
}

static inline void *dy_alloc_sized(DyWrapper *wrapper, size_t bytes, D size) {
    return dy_mps_alloc(DY_POOL_EXACT, wrapper, bytes, sizeof(D), size);
}

static inline void *dy_alloc_atomic_sized(DyWrapper *wrapper, size_t bytes, D size) {
    return dy_mps_alloc(DY_POOL_LEAF, wrapper, bytes, sizeof(D), size);
}

static inline void *dy_alloc_fixed(DyWrapper *wrapper, size_t bytes) {
    return dy_mps_alloc_shared(DY_POOL_FIXED, wrapper, bytes);
}

static inline void *dy_alloc_fixed_atomic(DyWrapper *wrapper, size_t bytes) {
    return dy_mps_alloc_shared(DY_POOL_FIXED_LEAF, wrapper, bytes);
}

/* In a vector or a byte string, which the stack's reference to their
 * data keeps alive and in place. */
static inline D *dy_alloc_words(size_t n) {
    extern DyWrapper dy_wrapper_simple_object_vector;
    D *v = dy_alloc_sized(&dy_wrapper_simple_object_vector, (2 + n) * sizeof(D), DY_INT(n));
    return v + 2;
}

static inline char *dy_alloc_bytes(size_t n) {
    extern DyWrapper dy_wrapper_byte_string;
    char *s = dy_alloc_atomic_sized(&dy_wrapper_byte_string, 2 * sizeof(D) + n + 1, DY_INT(n));
    return s + 2 * sizeof(D);
}

#else

/* The collector refused BYTES (object.c): as with the MPS, the error "out
 * of memory" for a large request, else the report and the end. */
_Noreturn void dy_boehm_cannot_allocate(size_t bytes);

static inline void *dy_alloc_init(DyWrapper *wrapper, size_t bytes, const D *fields,
                                  size_t nfields, D fill) {
    D *w = GC_MALLOC(bytes);
    if (!w) dy_boehm_cannot_allocate(bytes);
    size_t words = bytes / sizeof(D), i = 1;
    w[0] = (D)wrapper;
    for (; i <= nfields && i < words; i++) w[i] = fields[i - 1];
    for (; i < words; i++) w[i] = fill;
    return w;
}

static inline void *dy_alloc(DyWrapper *wrapper, size_t bytes) {
    DyHeader *object = GC_MALLOC(bytes);
    if (!object) dy_boehm_cannot_allocate(bytes);
    object->wrapper = wrapper;
    return object;
}

static inline void *dy_alloc_atomic(DyWrapper *wrapper, size_t bytes) {
    DyHeader *object = GC_MALLOC_ATOMIC(bytes);
    if (!object) dy_boehm_cannot_allocate(bytes);
    object->wrapper = wrapper;
    return object;
}

static inline void *dy_alloc_sized(DyWrapper *wrapper, size_t bytes, D size) {
    D *object = dy_alloc(wrapper, bytes);
    object[1] = size;
    return object;
}

static inline void *dy_alloc_atomic_sized(DyWrapper *wrapper, size_t bytes, D size) {
    D *object = dy_alloc_atomic(wrapper, bytes);
    object[1] = size;
    return object;
}

#define dy_alloc_fixed dy_alloc
#define dy_alloc_fixed_atomic dy_alloc_atomic

static inline D *dy_alloc_words(size_t n) {
    D *words = GC_MALLOC(n * sizeof(D));
    if (!words) dy_boehm_cannot_allocate(n * sizeof(D));
    return words;
}

static inline char *dy_alloc_bytes(size_t n) {
    char *bytes = GC_MALLOC_ATOMIC(n);
    if (!bytes) dy_boehm_cannot_allocate(n);
    return bytes;
}

static inline void *dy_alloc_root(size_t bytes) {
    void *p = GC_MALLOC_UNCOLLECTABLE(bytes);
    if (!p) dy_boehm_cannot_allocate(bytes);
    return p;
}

static inline void dy_free_root(void *p) { GC_FREE(p); }

/* Boehm's collector moves nothing */
static inline void *dy_alloc_exact_root(size_t bytes) { return dy_alloc_root(bytes); }

#endif

/* Weak lists (gc-mps.c; object.c with the Boehm collector): objects in
 * the heap, held without keeping them alive -- each is dropped when it
 * dies.  A weak list is DY_EMPTY or what dy_weak_add answers; whoever
 * uses one serializes the calls on it.
 *
 * dy_weak_add       LIST with X added: LIST, or a new list that replaces
 *                   it (X must be an object in the heap, not on a stack)
 * dy_weak_members   a <list> of LIST's objects alive now, newest first
 * dy_weak_drop      LIST is no longer used (before it is let go) */
D dy_weak_add(D list, D x);
D dy_weak_members(D list);
void dy_weak_drop(D list);

/* Weak key arrays (gc-mps.c; object.c with the Boehm collector): places
 * for objects in the heap, held without keeping them alive -- a place is
 * 0 again once its object has died.  Whoever uses one serializes the
 * calls on it.
 *
 * dy_in_heap          is X an object in the heap (which may die)?
 * dy_weak_keys        an array of N places, each 0
 * dy_weak_key         the object in place I of KEYS, or 0
 * dy_set_weak_key     X, an object in the heap, in place I of KEYS
 * dy_weak_keys_drop   KEYS is no longer used (before it is let go) */
bool dy_in_heap(D x);
D dy_weak_keys(intptr_t n);
D dy_weak_key(D keys, intptr_t i);
void dy_set_weak_key(D keys, intptr_t i, D x);
void dy_weak_keys_drop(D keys);

/* ------------------------------------------------- Classes of objects */

static inline DyWrapper *dy_wrapper_of(D x) {
    if (DY_IS_INT(x)) return &dy_wrapper_integer;
    if (DY_IS_CHAR(x)) return &dy_wrapper_character;
    return ((DyHeader *)DY_PTR(x))->wrapper;
}

static inline D dy_object_class(D x) { return dy_wrapper_of(x)->class; }

static inline bool dy_wrapper_subtype(const DyWrapper *w, const DyWrapper *c) {
    if (c->flags & DY_WRAPPER_RANGE_OK)
        return (uint32_t)(w->id - c->id) <= (uint32_t)(c->subtree_end - c->id);
    return (w->ancestors[c->id >> 3] >> (c->id & 7)) & 1;
}

/* Is X an instance of the class whose instances have wrapper C? */
static inline bool dy_instance_p(D x, const DyWrapper *c) {
    return dy_wrapper_subtype(dy_wrapper_of(x), c);
}

static inline bool dy_kind_p(D x, unsigned kind) {
    return DY_IS_POINTER(x) && ((DyHeader *)DY_PTR(x))->wrapper->kind == kind;
}

/* Accessors for the compiler's inline fast paths */
#define DY_IS_DOUBLE(x)    dy_kind_p((x), DY_KIND_DOUBLE_FLOAT)
#define DY_DOUBLE(x)       dy_double_value(x)
#define DY_VECTOR_SIZE(v)  dy_vector_size_of(v)
#define DY_VECTOR_DATA(v)  dy_vector_data_of(v)
#define DY_STRING_SIZE(s)  dy_string_size_of(s)
#define DY_STRING_DATA(s)  dy_string_data_of(s)
/* (Functions, not casts in place, so that C compilers do not warn of
 * type punning when the object is a static constant.) */
/* With DY_DEBUG, each checks that its argument is what it takes apart. */
_Noreturn void dy_representation_error(const char *expected, D x);
#ifdef DY_DEBUG
#define DY_REPRESENTATION(c, expected, x) \
    ((c) ? (void)0 : dy_representation_error((expected), (x)))
#else
#define DY_REPRESENTATION(c, expected, x) ((void)0)
#endif
static inline double dy_double_value(D x) {
    DY_REPRESENTATION(dy_kind_p(x, DY_KIND_DOUBLE_FLOAT), "a <double-float>", x);
    return ((DyDoubleFloat *)DY_PTR(x))->value;
}
static inline intptr_t dy_vector_size_of(D v) {
    DY_REPRESENTATION(dy_kind_p(v, DY_KIND_SIMPLE_OBJECT_VECTOR), "a <simple-object-vector>", v);
    return DY_INT_VALUE(((DyVector *)DY_PTR(v))->size);
}
static inline D *dy_vector_data_of(D v) {
    DY_REPRESENTATION(dy_kind_p(v, DY_KIND_SIMPLE_OBJECT_VECTOR), "a <simple-object-vector>", v);
    return ((DyVector *)DY_PTR(v))->data;
}
static inline intptr_t dy_string_size_of(D s) {
    DY_REPRESENTATION(dy_kind_p(s, DY_KIND_BYTE_STRING), "a <byte-string>", s);
    return DY_INT_VALUE(((DyByteString *)DY_PTR(s))->size);
}
static inline char *dy_string_data_of(D s) {
    DY_REPRESENTATION(dy_kind_p(s, DY_KIND_BYTE_STRING), "a <byte-string>", s);
    return ((DyByteString *)DY_PTR(s))->data;
}

/* The place of the program's instance slot number K in X, or NULL if X
 * has no such slot */
static inline D *dy_instance_slot(D x, int32_t k) {
    if (!DY_IS_POINTER(x)) return NULL;
    const int32_t *o = ((DyHeader *)DY_PTR(x))->wrapper->slot_offsets;
    if (!o || o[k] < 0) return NULL;
    return &((DyInstance *)DY_PTR(x))->slots[o[k]];
}

/* ------------------------------------------------------------ Integers
 *
 * On the tagged words directly: a = 2x+1 and b = 2y+1.  Any result that
 * does not fit in 63 bits is an error. */

static inline D dy_int_add(D a, D b) {
    intptr_t r;
    if (DY_UNLIKELY(DY_ADD_OVERFLOW((intptr_t)a, (intptr_t)b - 1, &r)))
        dy_integer_overflow();
    return (D)r;
}

static inline D dy_int_sub(D a, D b) {
    intptr_t r;
    if (DY_UNLIKELY(DY_SUB_OVERFLOW((intptr_t)a, (intptr_t)b - 1, &r)))
        dy_integer_overflow();
    return (D)r;
}

static inline D dy_int_mul(D a, D b) {
    intptr_t r;
    if (DY_UNLIKELY(DY_MUL_OVERFLOW(DY_INT_VALUE(a), (intptr_t)b - 1, &r)))
        dy_integer_overflow();
    return (D)r | 1;
}

static inline D dy_int_negate(D a) {
    intptr_t r;
    if (DY_UNLIKELY(DY_SUB_OVERFLOW((intptr_t)2, (intptr_t)a, &r)))
        dy_integer_overflow();
    return (D)r;
}

static inline bool dy_int_less(D a, D b) { return (intptr_t)a < (intptr_t)b; }

/* The remainder of floor division, of a divisor not 0: the sign of B. */
static inline intptr_t dy_int_modulo(intptr_t a, intptr_t b) {
    intptr_t r = a % b;
    return r != 0 && ((r < 0) != (b < 0)) ? r + b : r;
}

/* Make an <integer> of a C integer, checking its range. */
static inline D dy_make_int(intptr_t n) {
    if (n < DY_INT_MIN || n > DY_INT_MAX) dy_integer_overflow();
    return DY_INT(n);
}

/* Division of integers, as chapter 14's truncate/, floor/, ceiling/ and
 * round/: the quotient is answered and the remainder stored. */
D dy_int_truncate(D a, D b, D *remainder);
D dy_int_floor(D a, D b, D *remainder);
D dy_int_ceiling(D a, D b, D *remainder);
D dy_int_round(D a, D b, D *remainder);
/* The same of two rationals, exactly (number.c); without WANT_QUOTIENT
 * the remainder alone is answered, and the quotient may be any size. */
D dy_rational_divide(int kind, D a, D b, D *remainder, bool want_quotient);
D dy_rationalize(D x);                          /* a float's simplest rational */
/* A - B * Q by Common Lisp's contagion, A or B a float and Q an integer
 * held exactly in a double, of any size (number.c) */
D dy_float_remainder(D a, D b, double q);

/* ------------------------------------------------------------- Numbers
 *
 * Arithmetic on any two numbers, with Common Lisp's contagion (chapter
 * 14): float contagion, rational canonicalization, and exact (rational)
 * comparison of floats with rationals.  A single-float with a double-float
 * is a double-float; either with an extended-float is an extended-float. */

bool dy_number_p(D x);
D dy_make_ratio(D numerator, D denominator);    /* canonicalized */
D dy_make_single_float(float value);
D dy_make_double_float(double value);
D dy_make_extended_float(double value);
double dy_float_value(D x);                     /* any real, as a double */
float dy_single_value(D x);                     /* any real, as a single-float */

D dy_add(D a, D b);
D dy_sub(D a, D b);
D dy_mul(D a, D b);
D dy_div(D a, D b);                             /* exact for rationals */
D dy_negate(D a);
int dy_compare(D a, D b);                       /* -1, 0, 1; 2 if a NaN */
bool dy_number_equal(D a, D b);                 /* = */
bool dy_number_less(D a, D b);                  /* < */

/* ----------------------------------------------- Strings and symbols */

D dy_make_byte_string(const char *bytes, size_t size);
D dy_make_c_string(const char *s);
D dy_make_unicode_string(const uint32_t *chars, size_t size);
/* A string of the characters the UTF-8 BYTES encode: a <byte-string> if
 * each fits in a byte, else a <unicode-string>.  A byte that is not part
 * of a UTF-8 sequence stands for itself. */
D dy_make_string_from_utf8(const char *bytes, size_t size);
D dy_make_vector(size_t size, D fill);
D dy_pair(D head, D tail);

/* Symbols and keywords are not case sensitive; the case of the first
 * spelling is kept (chapter 15).  These answer the one symbol (keyword) of
 * that name, making it if need be.  Safe to call from any thread. */
D dy_intern_symbol(const char *name, size_t size);
D dy_find_symbol(const char *name, size_t size);
D dy_intern_keyword(const char *name, size_t size);
/* STRING is a <byte-string> or <unicode-string>; AS, for as (string.c) */
D dy_intern_symbol_string(D string, bool as);
D dy_intern_keyword_string(D string, bool as);
void dy_symbols_through(intptr_t form); /* the program's top-level FORM begins */
D dy_symbol_name(D symbol);              /* a new string of its name */
const char *dy_symbol_utf8(D symbol);    /* its name as UTF-8 */
/* Characters' case, as Common Lisp's char-downcase and char-upcase */
uint32_t dy_char_downcase(uint32_t c);
uint32_t dy_char_upcase(uint32_t c);

/* ---------------------------------------------------------- Functions
 *
 * Every function is called through its uniform entry (CompilerPlan.md,
 * Phase 4):
 *
 *     D entry(D self, D a0, D a1, D a2, D a3, intptr_t argc)
 *
 * SELF is the function object called.  The first four arguments are
 * A0..A3 (unused ones are 0); argument i >= 4 is in the thread's argument
 * area, dy_thread->args[i - 4], or past DY_AREA_ARGUMENTS in its overflow,
 * dy_thread->more_args (dy_argument_slot), which the callee reads before
 * it calls anything.  A caller of more than DY_AREA_ARGUMENTS arguments
 * makes room for them first (dy_reserve_arguments).  One prototype for every function is what lets a tail call
 * be compiled as a jump (musttail).
 *
 * A function returns its first value.  The number of values, and all of
 * them when there is not exactly one, are in dy_thread->mv_count and
 * dy_thread->mv, which holds DY_INLINE_VALUES values and grows when more
 * are given (dy_reserve_values).  A caller that wants every value sets mv_count to 1
 * before the call; a function returns a single value without touching
 * mv_count, except that one that has made a call (which may have left
 * another count there) sets it to 1 first.  values sets it. */

typedef D (*DyEntry)(D self, D a0, D a1, D a2, D a3, intptr_t argc);

typedef struct DyFunction {        /* <method>                          */
    DyWrapper *wrapper;
    DyEntry entry;
    D specializers;                /* <simple-object-vector>, or #f when
                                      every one is <object> or unknown   */
    D info;                        /* #(required rest? keys) for
                                      function-arguments, keys #f for no
                                      #key; 0 or #f if unknown           */
    D owner;                       /* the generic function it is a method
                                      of; 0 or #f if none                */
    const char *name;              /* a predefined method's Dylan name,
                                      or NULL; how it prints (chapter 8) */
#ifdef DY_MPS
    intptr_t env_count;            /* how many ENV holds, for the
                                      collector; 0 for a static method   */
#endif
    D env[];                       /* a closure's free variables         */
} DyFunction;

typedef struct DyGeneric {         /* <generic-function>                */
    DyWrapper *wrapper;
    DyEntry entry;                 /* its dispatch function              */
    D name;                        /* <symbol>                           */
    D methods;                     /* <simple-object-vector>             */
    intptr_t required;
    D info;                        /* as DyFunction's                    */
    int read_only;                 /* make-read-only has made it
                                      read-only: no method can be added
                                      (chapter 10)                       */
} DyGeneric;

/* A generic function's methods, which another thread may replace
 * meanwhile (dy_add_method, with the methods' lock held) */
static inline D dy_generic_methods(D generic) {
    return __atomic_load_n(&((DyGeneric *)DY_PTR(generic))->methods, __ATOMIC_ACQUIRE);
}

/* A slot descriptor (chapter 11), one for each slot definition, made by
 * the compiler.  Its type, init_value and init_function are stored when
 * its define-class runs. */
typedef struct DySlotDescriptor {
    DyWrapper *wrapper;
    D getter, setter;              /* generic functions; setter or #f     */
    D type;                        /* DY_UNBOUND for <object>             */
    D allocation;                  /* a symbol                            */
    D init_value;                  /* DY_UNBOUND if none                  */
    D init_function;               /* DY_UNBOUND if none                  */
    D init_keyword;                /* keyword or #f                       */
    D owner;                       /* the class (but see ONE_OBJECT)      */
    intptr_t kind;                 /* 0 instance, 1 class, 2 each-subclass,
                                      3 constant, 4 virtual               */
    intptr_t number;               /* instance: the program's slot number */
    D *cell;                       /* class, constant: the storage;
                                      each-subclass: one per class id     */
    bool one_object;               /* a slot of one object (define-slot on
                                      a singleton): OWNER is the object,
                                      and CELL its storage                */
    bool required;                 /* INIT_KEYWORD is required            */
    bool hidden;                   /* the library's own, which
                                      slot-descriptors leaves out         */
    bool allocation_given;         /* its definition gave allocation:,
                                      even instance (Bugs10 B13)          */
} DySlotDescriptor;

/* A class the program defines, whose slots define-slot may change when it
 * runs (chapter 6), as the interpreter changes them: SLOTS, its slot
 * descriptors in order, is made when its define-class runs (READY then
 * holds the order the program's classes were defined in), and a
 * define-slot puts its slot in the place of the one with the same getter,
 * or after the rest, in the class and in each subclass defined so far
 * that lacks one.  The instances made while one may still run (PENDING of
 * them) are kept in EARLY, a weak list (an instance no longer used has no
 * slot to give a value), to be given the slot's initial value then. */
typedef struct DyProgramClass {
    D class;
    int *ready;
    D *slots;                      /* a <simple-object-vector>           */
    D *early;                      /* a weak list                        */
    int *pending;
    const struct DyProgramClass *const *subclasses;  /* direct ones      */
    intptr_t subclass_count;
    const D *init_keys;            /* the keywords initialize's methods  */
    intptr_t init_key_count;       /*   take, unless ANY_KEYS            */
    bool any_keys;
    const D *storage;              /* for a virtual slot, the slot it    */
    intptr_t storage_count;        /*   keeps, by getter                 */
    const _Atomic unsigned char *const *init_key_flags;  /* for each init key,
                                      its method's flag, or NULL if it
                                      is always attached; NULL if all are */
    const _Atomic unsigned char *const *any_flags;  /* methods that take any key, */
    intptr_t any_flag_count;       /*   while their flag is set          */
} DyProgramClass;

/* The slot descriptors of a class whose define-class runs: those of each
 * of the N SUPERS (vectors) in turn, each getter's once, a more specific
 * one reached later taking its place, then its own M, OWN, each in the
 * place of the one with its getter or after the rest. */
D dy_combine_slots(const D *supers, intptr_t n, const D *own, intptr_t m);
/* SLOTS, as slot-descriptors answers them: without the hidden ones. */
D dy_reported_slots(D slots);
/* The descriptor in SLOTS with GETTER, or #f. */
D dy_find_slot_descriptor(D slots, D getter);
/* A define-slot on CLASS runs: an error if it is read-only or sealed. */
void dy_check_slot_owner(D class);
/* A define-slot of the slot DESCRIPTOR on the class OWNER runs. */
void dy_define_class_slot(const DyProgramClass *owner, D descriptor);
/* Held while a class's slot descriptors change, and while a define-class
 * combines its superclasses' until it is ready (threads). */
void dy_lock_slots(void);
void dy_unlock_slots(void);
/* A class's slot vector, which another thread may set meanwhile */
static inline D dy_class_slots(D *place) { return __atomic_load_n(place, __ATOMIC_ACQUIRE); }
static inline void dy_set_class_slots(D *place, D slots) {
    __atomic_store_n(place, slots, __ATOMIC_RELEASE);
}
/* The instance slot DESCRIPTOR of X, an object with no storage of its own
 * (a symbol, a character...), its getter's objects' values in *TABLE: its
 * value, which it takes now from the slot's initial value if it has none
 * yet (DY_UNBOUND if there is none). */
D dy_native_slot(D *table, D x, D descriptor);
/* (slot-descriptor instance getter), less the slots of single objects: the
 * descriptor of the class of INSTANCE for the slot of GETTER, or #f.  The
 * program sets it (compiler/backend/objects.lisp, emit-slot-descriptors);
 * slot-value maps a superclass's descriptor with it. */
extern D (*dy_own_slot_descriptor)(D instance, D getter);
/* X, such an object, takes VALUE as its value of the slot of *TABLE. */
void dy_set_native_slot(D *table, D x, D value);
/* For slot-initialized?: has X a value of that slot, or will it have? */
bool dy_native_slot_initialized(D *table, D x, D descriptor);
/* A define-slot that gives K's instances a slot can run no more: one
 * fewer is pending, and with none, the early instances are let go. */
void dy_define_slot_done(const DyProgramClass *k);
/* While a define-class computes its slots' options, the instances of its
 * class made meanwhile, in the weak list *EARLY: X is one; each takes the
 * initial value of the slot DESCRIPTOR once its options are stored; the
 * options are all stored, or the definition is cancelled. */
void dy_note_early(D *early, D x);
void dy_initialize_early(D *early, D descriptor);
void dy_end_early(D *early);
/* Initialize the slots of X, an instance of K, from the keyword arguments
 * A0... (from index 1) as make does; answer them, as a list. */
D dy_fill_slots(D x, const DyProgramClass *k, D self, intptr_t argc, D a0, D a1,
                D a2, D a3);
/* A shallow copy of the instance X, which is to gain the slots a
 * define-slot gives its class later, as X is. */
D dy_copy_instance(D x);

typedef struct DySingleton {       /* (singleton object)                */
    DyWrapper *wrapper;
    D object;
} DySingleton;

/* A call has any number of arguments, and values any number of values:
 * the first DY_AREA_ARGUMENTS arguments use the thread's own argument
 * area, the rest its overflow; the values are in mv, which starts as
 * mv_inline and grows. */
#define DY_AREA_ARGUMENTS 1024
#define DY_INLINE_VALUES  1024

typedef struct DyThread {
    intptr_t mv_count;
    D *mv;                         /* mv_inline, or a larger root area  */
    D args[DY_AREA_ARGUMENTS - 4]; /* arguments 4 and up                 */
    D *more_args;                  /* arguments DY_AREA_ARGUMENTS and up */
    intptr_t more_args_size;
    intptr_t mv_size;
    D mv_inline[DY_INLINE_VALUES];
    /* The next method of the method being entered: set by the caller,
       read by the method before it calls anything. */
    D next_method;
    /* For DISPATCH_FOR, a method a generic function made when the
       program runs is calling (dy_add_method_when_run), which enters it
       by its object: its next method.  DISPATCH_FOR is 0 otherwise. */
    D dispatch_for;
    D dispatch_next;
    /* A pending tail call, in trampoline mode; TAIL_ENTRY, if not NULL,
       is the entry to use instead of TAIL_FUNCTION's own. */
    DyEntry tail_entry;
    D tail_function;
    D tail_a[4];
    intptr_t tail_argc;
    /* The dynamic chain: exits, cleanups and handlers, innermost first */
    struct DyFrame *frames;
    uint64_t frame_serial;
    /* Its stack's limits (control.c), or 0 if they cannot be found.  A
       function that finds its frame below dy_stack_guard signals that
       the stack is exhausted (DY_CHECK_STACK).  The guard is STACK_SOFT,
       or STACK_FLOOR while that error is handled; below STACK_HARD,
       which is above STACK_FLOOR, errors are reported, not signalled. */
    char *stack_soft;
    char *stack_hard;
    char *stack_floor;
    /* Threads (Phase 7) */
    struct DyThreadObject *self;   /* this thread's <thread>             */
    struct DyFrame *top_frame;     /* where an unhandled condition ends
                                      a thread other than the main one   */
    D *thread_variables;           /* its values of the program's thread
                                      variables                          */
    struct DyFrame **frame_at;     /* the chain's frame at each depth,
                                      from the bottom (control.c)        */
    intptr_t frame_at_size;
#ifdef DY_MPS
    mps_thr_t mps_thread;
    mps_root_t stack_root;
#endif
    /* Its number, never another thread's: a lock's owner, which a
       pthread_t, reused once its thread ends, cannot be */
    uint64_t serial;
} DyThread;

/* ------------------------------------------------------------- Control
 * (CompilerPlan.md, Phase 6)
 *
 * The frames of the dynamic chain live on the C stack of the runtime
 * functions that establish them, so generated code never calls setjmp
 * and can always make tail calls.  bind-exit, when its exit leaves the
 * function, and unwind-protect are compiled as closures handed to these. */

enum { DY_FRAME_EXIT, DY_FRAME_CLEANUP, DY_FRAME_HANDLER };

typedef struct DyFrame {
    struct DyFrame *prev;
    int kind;
    uint64_t serial;               /* unique in the program               */
    intptr_t depth;                /* how many frames are below it        */
    jmp_buf jump;                  /* DY_FRAME_EXIT                       */
    D a, b, c, d;                  /* CLEANUP: a the cleanup; HANDLER:
                                      type, function, test, description  */
} DyFrame;

/* Put the frame F, of the kind KIND, on the thread's chain. */
void dy_push_frame(DyFrame *f, int kind);

/* Leave every frame above TARGET, running cleanups, and jump to it, with
 * the values the thread holds. */
_Noreturn void dy_unwind_to(DyFrame *target);

/* Call BODY, a function of one argument, with an exit procedure that
 * returns its arguments as the values of this call (bind-exit). */
D dy_call_with_exit(D body);
/* Call PROTECTED with no arguments, then CLEANUP, even if PROTECTED is
 * left by an exit; answer PROTECTED's values (unwind-protect). */
D dy_unwind_protect(D protected, D cleanup);
/* Call THUNK with a handler established (handler-bind). */
D dy_handler_bind(D type, D function, D test, D description, D thunk);

/* Each thread's state, allocated uncollectable so that the collector
 * scans it. */
extern _Thread_local DyThread *dy_thread;
void dy_init_thread(void);
/* Find the calling thread's stack limits (control.c). */
void dy_find_stack(void);

/* A recursion too deep is an error a handler can catch: each function
 * that makes calls other than tail calls checks, on entry, that its
 * frame is above its thread's guard.  The guard is a variable of its own,
 * at a fixed place from the thread pointer (a program is an executable,
 * not a shared library), so that the check is a compare and a branch. */
#if defined(__GNUC__) || defined(__clang__)
extern _Thread_local char *dy_stack_guard __attribute__((tls_model("local-exec")));
#else
extern _Thread_local char *dy_stack_guard;
#endif
_Noreturn void dy_stack_exhausted(void);
/* The stack pointer, read from its register where that can be done:
 * taking a frame's address would cost the function its frame pointer
 * register.  The C compiler's builtin first: around an asm statement GCC
 * writes the C file's name into the assembly unescaped, which a " in the
 * name, as a program's may have, makes the assembler misread. */
#ifdef __has_builtin
#if __has_builtin(__builtin_stack_address)
#define DY_HAVE_STACK_ADDRESS
#endif
#endif
#ifdef DY_HAVE_STACK_ADDRESS
#define DY_STACK_POINTER(sp) ((sp) = (char *)__builtin_stack_address())
#elif defined(__GNUC__) && defined(__x86_64__)
#define DY_STACK_POINTER(sp) __asm__("movq %%rsp, %0" : "=r"(sp))
#elif defined(__GNUC__) && defined(__aarch64__)
#define DY_STACK_POINTER(sp) __asm__("mov %0, sp" : "=r"(sp))
#else
#define DY_STACK_POINTER(sp) do { char dy_here_; (sp) = &dy_here_; } while (0)
#endif
#define DY_CHECK_STACK() \
    do { char *dy_sp_; DY_STACK_POINTER(dy_sp_); \
         if (DY_UNLIKELY(dy_sp_ < dy_stack_guard)) dy_stack_exhausted(); } while (0)
void dy_end_thread(void);

#ifdef DY_MPS
/* gc-mps.c */
void dy_gc_init(void);
void dy_gc_collect(void);
void dy_mps_thread_start(void);
void dy_mps_thread_end(void);
struct DyThreadSync *dy_mps_make_thread_sync(void);
D dy_object_hash(D x);
#endif

/* Markers no Dylan program can see */
extern DyHeader dy_unbound_object, dy_unsupplied_object, dy_tail_call_object;
#define DY_UNBOUND     DY_OBJ(&dy_unbound_object)
#define DY_UNSUPPLIED  DY_OBJ(&dy_unsupplied_object)
#define DY_TAIL_MARKER DY_OBJ(&dy_tail_call_object)

_Noreturn void dy_not_a_function(D f);
_Noreturn void dy_wrong_argument_count(D f, intptr_t argc);
_Noreturn void dy_unbound_variable(const char *name);
_Noreturn void dy_odd_keyword_arguments(D f);
_Noreturn void dy_unknown_keyword(D f, D keyword);

/* Room for N arguments, or N values, in the thread (the out-of-line parts
 * grow the areas). */
void dy_grow_arguments(intptr_t n);
void dy_grow_values(intptr_t n);
static inline void dy_reserve_arguments(intptr_t n) {
    if (DY_UNLIKELY(n > DY_AREA_ARGUMENTS + dy_thread->more_args_size)) dy_grow_arguments(n);
}
static inline void dy_reserve_values(intptr_t n) {
    if (DY_UNLIKELY(n > dy_thread->mv_size)) dy_grow_values(n);
}

/* Where argument I >= 4 is: the argument area or its overflow. */
static inline D *dy_argument_slot(intptr_t i) {
    return i < DY_AREA_ARGUMENTS ? &dy_thread->args[i - 4]
                                 : &dy_thread->more_args[i - DY_AREA_ARGUMENTS];
}

/* A module variable's value, which it must have. */
static inline D dy_check_bound(D value, const char *name) {
    if (DY_UNLIKELY(value == DY_UNBOUND)) dy_unbound_variable(name);
    return value;
}

/* A program's class or generic function variable has its value once its
 * definition has run (chapter 6): DEFINED is the flag that says so. */
static inline void dy_check_defined(int defined, const char *name) {
    if (DY_UNLIKELY(!defined)) dy_unbound_variable(name);
}

/* VALUES[START..END) as a list. */
D dy_list_of(const D *values, intptr_t start, intptr_t end);

static inline bool dy_function_p(D f) {
    if (!DY_IS_POINTER(f)) return false;
    unsigned k = ((DyHeader *)DY_PTR(f))->wrapper->kind;
    return k == DY_KIND_FUNCTION || k == DY_KIND_GENERIC;
}

/* Both DyFunction and DyGeneric have the entry second. */
static inline DyEntry dy_entry(D f) {
    if (!dy_function_p(f)) dy_not_a_function(f);
    DyFunction *fn = (DyFunction *)DY_PTR(f);
#if defined(__GNUC__) && !defined(__clang__)
    /* Where F is a constant, such as #f or '(), GCC sees the load past
     * the end of that object on the path dy_function_p has refused and
     * warns (-Wstringop-overflow); it cannot see through this */
    __asm__("" : "+r"(fn));
#endif
    /* A generic function made when the program runs changes its entry when
     * its first method is added, maybe in another thread
     * (dy_add_method_when_run) */
    return __atomic_load_n(&fn->entry, __ATOMIC_ACQUIRE);
}

D dy_make_closure(DyEntry entry, size_t env_size);

/* A closure of ENTRY whose function-arguments info is INFO and whose
 * environment is the ENV_SIZE values of ENV, complete when made. */
D dy_make_closure_env(DyEntry entry, D info, size_t env_size, const D *env);

/* Give the method F, the value of a predefined variable of the DYLAN
 * module, that variable's NAME, unless it has an owner or a name. */
void dy_name_method(D f, const char *name);

/* Closures and instances on the stack of the function that makes them,
 * which the compiler has found do not outlive it (CompilerPlan.md, Phase
 * 9).  BUFFER is suitably aligned and large enough; the collector scans
 * the stack, so what they hold stays alive. */
static inline D dy_init_closure(void *buffer, DyEntry entry) {
    DyFunction *f = buffer;
    f->wrapper = &dy_wrapper_method;
    f->entry = entry;
    f->specializers = DY_FALSE;
    f->info = DY_FALSE;
    f->owner = DY_FALSE;
    f->name = NULL;
    return DY_OBJ(f);
}

static inline D dy_init_instance(void *buffer, DyWrapper *wrapper) {
    DyInstance *x = buffer;
    x->wrapper = wrapper;
    for (uint32_t i = 0; i < wrapper->size; i++) x->slots[i] = DY_UNBOUND;
    return DY_OBJ(x);
}

/* A cell holds a variable that is both captured and assigned. */
#ifdef DY_MPS
typedef struct DyCell {
    DyWrapper *wrapper;
    D value;
} DyCell;
extern DyWrapper dy_wrapper_cell;
static inline D dy_make_cell(D value) {
    return DY_OBJ(dy_alloc_init(&dy_wrapper_cell, sizeof(DyCell), &value, 1, 0));
}
#define DY_CELL(c) (((DyCell *)(c))->value)
#else
static inline D dy_make_cell(D value) {
    D *cell = GC_MALLOC(sizeof(D));
    if (!cell) dy_boehm_cannot_allocate(sizeof(D));
    *cell = value;
    return (D)cell;
}
#define DY_CELL(c) (*(D *)(c))
#endif

/* The arguments from index START on, as a list. */
D dy_collect_arguments(intptr_t argc, intptr_t start, D a0, D a1, D a2, D a3);

/* The same in PAIRS, an array of at least ARGC - START pairs on the
 * caller's stack, for a list the compiler has found never escapes. */
#define DY_STACK_PAIRS 8
D dy_collect_arguments_into(DyPair *pairs, intptr_t argc, intptr_t start,
                            D a0, D a1, D a2, D a3);

/* Argument I of a function's arguments A0..A3 and the argument area */
static inline D dy_argument(intptr_t i, D a0, D a1, D a2, D a3) {
    switch (i) {
    case 0: return a0;
    case 1: return a1;
    case 2: return a2;
    case 3: return a3;
    default: return *dy_argument_slot(i);
    }
}

static inline D dy_head(D pair) {
    DY_REPRESENTATION(dy_kind_p(pair, DY_KIND_PAIR), "a <pair>", pair);
    return ((DyPair *)DY_PTR(pair))->head;
}
static inline D dy_tail(D pair) {
    DY_REPRESENTATION(dy_kind_p(pair, DY_KIND_PAIR), "a <pair>", pair);
    return ((DyPair *)DY_PTR(pair))->tail;
}
/* The stores of %set-car! and %set-cdr! done inline, where the pair is
 * known to be one: through a D, so that a C compiler, seeing some other
 * constant in a branch the test rules out, has no type-punned store of it
 * to warn of. */
static inline D dy_set_head(D pair, D value) {
    return ((DyPair *)DY_PTR(pair))->head = value;
}
static inline D dy_set_tail(D pair, D value) {
    return ((DyPair *)DY_PTR(pair))->tail = value;
}

/* Type checks of bound values (bind's typed variables). */
void dy_check_type(D value, D type);

/* Calls.  In the default mode a tail call is a C tail call the compiler
 * must make a jump (musttail).  Built with -DDY_TRAMPOLINE, a tail call
 * instead stores the call in the thread and returns DY_TAIL_MARKER, and
 * every other call makes the pending calls until a real value comes back:
 * slower, but it needs nothing beyond standard C. */

#ifdef DY_TRAMPOLINE
static inline D dy_bounce(D r) {
    while (r == DY_TAIL_MARKER) {
        DyThread *t = dy_thread;
        D f = t->tail_function;
        DyEntry entry = t->tail_entry ? t->tail_entry : dy_entry(f);
        t->tail_entry = NULL;
        r = entry(f, t->tail_a[0], t->tail_a[1], t->tail_a[2],
                  t->tail_a[3], t->tail_argc);
    }
    return r;
}
#define DY_CALL(f, a0, a1, a2, a3, n) \
    dy_bounce(dy_entry(f)((f), (a0), (a1), (a2), (a3), (n)))
#define DY_CALL_DIRECT(fn, f, a0, a1, a2, a3, n) \
    dy_bounce(fn((f), (a0), (a1), (a2), (a3), (n)))
#define DY_TAIL_CALL(f, a0, a1, a2, a3, n) do {                          \
        DyThread *t_ = dy_thread;                                       \
        t_->tail_function = (f);                                        \
        t_->tail_a[0] = (a0); t_->tail_a[1] = (a1);                     \
        t_->tail_a[2] = (a2); t_->tail_a[3] = (a3);                     \
        t_->tail_argc = (n);                                            \
        return DY_TAIL_MARKER;                                          \
    } while (0)
#define DY_TAIL_CALL_DIRECT(fn, f, a0, a1, a2, a3, n) do {               \
        DyThread *t_ = dy_thread;                                       \
        t_->tail_entry = (fn);                                          \
        t_->tail_function = (f);                                        \
        t_->tail_a[0] = (a0); t_->tail_a[1] = (a1);                     \
        t_->tail_a[2] = (a2); t_->tail_a[3] = (a3);                     \
        t_->tail_argc = (n);                                            \
        return DY_TAIL_MARKER;                                          \
    } while (0)
#else
#define DY_CALL(f, a0, a1, a2, a3, n) \
    dy_entry(f)((f), (a0), (a1), (a2), (a3), (n))
#define DY_CALL_DIRECT(fn, f, a0, a1, a2, a3, n) \
    fn((f), (a0), (a1), (a2), (a3), (n))
#define DY_TAIL_CALL(f, a0, a1, a2, a3, n) \
    DY_MUSTTAIL return dy_entry(f)((f), (a0), (a1), (a2), (a3), (n))
#define DY_TAIL_CALL_DIRECT(fn, f, a0, a1, a2, a3, n) \
    DY_MUSTTAIL return fn((f), (a0), (a1), (a2), (a3), (n))
#endif

/* -------------------------------------------------------- Object system
 * (CompilerPlan.md, Phase 5) */

/* id? : identity, except that numbers of one class and value are id?. */
bool dy_identical(D x, D y);

/* Does X match the specializer SPEC, a class or a singleton? */
bool dy_specializer_matches(D x, D spec);

/* Chapter 6: a method's specializers are evaluated when it is made, each
 * to a class or a singleton -- an error then, not when it is called. */
void dy_check_specializer(D spec);

/* For the method F: how many arguments it requires; *FIRST is set to the
 * first one's specializer, for a method that records none. */
intptr_t dy_method_required(D f, D *first);
bool dy_method_takes_more(D f);

_Noreturn void dy_no_applicable_method(D generic);

/* A program's define-method has run: METHOD is attached to GENERIC, the
 * N methods REPLACED (those with its specializers) detached; what the
 * reflective functions find (chapter 10).  The methods' lock is held
 * (dy_lock_methods), across the method flags' changes too, so that
 * definitions running at once in several threads attach each method
 * once. */
void dy_add_method(D generic, D method, const D *replaced, intptr_t n);
/* A method is to be attached to GENERIC: an error if it is read-only
 * (make-read-only, chapter 10).  Called before the methods' lock is
 * taken. */
void dy_check_addable(D generic);
/* A define-slot has run that gives its slot no setter method where the
 * slot it replaces had one: the N methods REMOVED, that setter, are
 * detached from GENERIC.  The methods' lock is held, as for
 * dy_add_method. */
void dy_remove_methods(D generic, const D *removed, intptr_t n);
void dy_lock_methods(void);
void dy_unlock_methods(void);
void dy_check_generic_variable(D value, D generic, const char *name);
/* A define-method of the variable NAME, which holds GENERIC, a generic
 * function the program made: METHOD is attached to it, and if KEEP is not
 * NULL, stored there, with the methods' lock held. */
void dy_add_method_when_run(D generic, D method, const char *name, _Atomic(D) *keep);
void dy_redeclare_generic(D value, const char *name, intptr_t required, bool rest, D keys);
_Noreturn void dy_unbound_slot(const char *getter);
_Noreturn void dy_not_a_slot(const char *getter, D instance);

/* Check the arguments from index START: keyword/value pairs whose
 * keywords are among the N in ACCEPTED (any, if ACCEPTED is NULL). */
void dy_check_keywords(D f, intptr_t argc, intptr_t start, D a0, D a1, D a2,
                       D a3, const D *accepted, size_t n);
/* The same for PAIRS, a list of keyword/value pairs collected from the
 * arguments: for a check made after calls that may have reused the
 * thread's argument area. */
void dy_check_keyword_list(D f, D pairs, const D *accepted, size_t n);
/* Chapter 6: TYPE, the type of a slot GETTER redefined in a subclass, is
 * within INHERITED, the type of the slot it overrides (not checked while
 * INHERITED is DY_UNBOUND, its definition not yet run). */
void dy_check_slot_type_within(D type, D inherited, const char *getter);
/* Chapter 6, as the interpreter checks it when a slot is defined: the
 * slot DESCRIPTOR, redefining those with its getter in the N slot vectors
 * SUPERS (the direct superclasses' slots as they are now; DY_UNBOUND for
 * none), respecifies every feature each of them specifies, with a type
 * within theirs.  A virtual slot respecifies nothing. */
void dy_check_slot_respecified(D descriptor, const D *supers, intptr_t n);
/* Chapter 6, as the interpreter checks it when a define-class runs: the
 * class NAME inherits each slot it does not define itself (the M slot
 * descriptors OWN) from its N direct superclasses' slot vectors SUPERS, as
 * they are now (DY_UNBOUND for none), in order.  Two definitions from
 * owners neither of which is within the other's must be the same, every
 * option id? (Bugs10 C7). */
void dy_check_inherited_slots(const char *name, const D *supers, intptr_t n,
                              const D *own, intptr_t m);
/* The same for a define-slot of DESCRIPTOR on the class OWNER, if the
 * slot it replaces there is an inherited one; and for the slots of their
 * own with its getter of the subclasses it will reach, which must
 * respecify what it specifies */
void dy_check_define_slot(const struct DyProgramClass *owner, D descriptor, const D *supers,
                          intptr_t n);

/* A next method is the one its call's dispatch found (chapter 10): later
 * changes to which methods are attached do not change it.  Each change
 * the program makes is noted in DY_METHODS_NOW, a list that a method
 * holds its place in when it is entered, so the next methods it was
 * given can run as they were then (dy_next_as_of).  A compiled next
 * method (DyNextStep) runs the first attached of its methods. */
typedef struct DyNextStep {
    DyEntry entry;                 /* the method's, or NULL for its
                                      object's own                       */
    D object;                      /* its <method> object, or 0         */
    _Atomic(D) *closure;           /* or the variable holding it         */
    _Atomic unsigned char *flag;   /* set while it is attached, or NULL
                                      if it always is                    */
    DyFunction *next;              /* the next method after it, or NULL  */
} DyNextStep;
typedef struct DyNextIndex {
    DyFunction *next;              /* NULL at the end                    */
    const DyNextStep *steps;
    intptr_t count;
    D generic;
} DyNextIndex;
/* Program methods' flags and closure variables, and the changes, are
 * atomic: another thread may change them while one dispatches. */
extern _Atomic(D) dy_methods_now;
/* The compiled next methods, which the program's main gives */
void dy_set_next_index(DyNextIndex *index);
/* Attach or detach a method by setting its FLAG, or set the VARIABLE
 * holding a method's closure, with the methods' lock held */
void dy_set_method_flag(_Atomic unsigned char *flag, int on);
void dy_set_method_closure(_Atomic(D) *variable, D closure);
/* NEXT as it was when the method's place in the changes was AT */
D dy_next_as_of(D next, D at);
#define DY_NEXT_AS_OF(next, at) \
    (DY_UNLIKELY(atomic_load_explicit(&dy_methods_now, memory_order_acquire) != (at)) \
     ? dy_next_as_of((next), (at)) : (next))
/* NEXT, kept with the method's place AT, to be called later */
D dy_keep_next(D next, D at);

/* A next-method object that, called with no arguments, calls NEXT with
 * the arguments the current method was given, as it was at AT. */
D dy_capture_next(D next, D at, intptr_t argc, D a0, D a1, D a2, D a3);

/* A new instance of the class whose instances have WRAPPER, every slot
 * uninitialized (DY_UNBOUND). */
D dy_make_instance(DyWrapper *wrapper);

/* The value after KEYWORD in the list of keyword/value pairs PAIRS (the
 * leftmost), or DY_UNSUPPLIED. */
D dy_find_keyword(D pairs, D keyword);

/* Call F with FIRST and the elements of LIST as its arguments. */
D dy_call_list(D f, D first, D list);

/* initialize's method on <object>: does nothing. */
extern DyFunction dy_default_initialize;

/* The test do-handlers gives a handler made without one: it answers #t. */
extern DyFunction dy_always_true;

/* ------------------------------------------------------------- Threads
 * (CompilerPlan.md, Phase 7: an extension; the manual has no threads) */

typedef struct DyThreadObject {    /* <thread>                          */
    DyWrapper *wrapper;
    pthread_t thread;
    D function;
    D results;                     /* the function's values, as a list    */
    D condition;                   /* the condition that ended it, or #f  */
    int started;                   /* its stack is a root: see make_thread */
    int done;
    int main;
#ifdef DY_MPS
    /* Kept apart, in memory the collector never protects, since the
       kernel cannot take a fault on a mutex in a system call. */
    struct DyThreadSync *sync;
#else
    pthread_mutex_t lock;          /* with ENDED, for join-thread: the    */
    pthread_cond_t ended;          /* thread is detached                  */
#endif
} DyThreadObject;

#ifdef DY_MPS
typedef struct DyThreadSync {
    DyWrapper *wrapper;
    pthread_mutex_t lock;
    pthread_cond_t ended;
} DyThreadSync;
#define DY_THREAD_LOCK(t)  (&(t)->sync->lock)
#define DY_THREAD_ENDED(t) (&(t)->sync->ended)
#else
#define DY_THREAD_LOCK(t)  (&(t)->lock)
#define DY_THREAD_ENDED(t) (&(t)->ended)
#endif

typedef struct DyLock {            /* <lock> and <recursive-lock>       */
    DyWrapper *wrapper;
    pthread_mutex_t mutex;
    uint64_t owner;                /* the serial of the thread holding
                                      it, while DEPTH                    */
    long depth;                    /* how many times it holds it         */
} DyLock;

typedef struct DyConditionVariable {
    DyWrapper *wrapper;
    pthread_cond_t condition;
} DyConditionVariable;

typedef struct DyAtomicInteger {
    DyWrapper *wrapper;
    _Atomic intptr_t value;        /* untagged                           */
} DyAtomicInteger;

/* The program's thread variables: their number and the values new threads
 * start with.  Defined by the compiler's output. */
extern const size_t dy_thread_variable_count;
extern D dy_thread_variable_defaults[];

/* Runtime support for backquote */
D dy_append2(D list, D tail);
D dy_list_to_vector(D list);

/* ------------------------------------------------------------- Debug */

/* Write X to stdout roughly as Dylan would, for tests and debugging (the
 * library's printer comes in Phase 8). */
void dy_debug_print(D x);
/* A number as the library prints it (runtime/c/library.c) */
D dy_number_string(D x);
void dy_debug_write(FILE *out, D x);
/* Text goes out as UTF-8: a <byte-string>'s characters are the first 256
 * code points, a <unicode-string>'s any. */
void dy_put_char(FILE *out, uint32_t c);
bool dy_put_string(FILE *out, D s);     /* false if S is not a string */
_Noreturn void dy_standard_output_failed(int error);

#endif
