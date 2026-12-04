/* Copyright 2026 Blake McBride.  See ../../LICENSE.
 *
 * Non-local exits, cleanups and conditions (chapters 8 and 13).
 *
 * Each thread has a dynamic chain of frames, innermost first: exit points
 * (bind-exit), cleanups (unwind-protect) and handlers (handler-bind).  The
 * frames live on the C stack of the functions here that establish them.
 * An exit procedure stores its arguments as the values to return, runs
 * the cleanups of the frames it leaves, innermost first, and longjmps to
 * its frame.
 *
 * signal looks through the chain for a handler whose type the condition
 * matches and whose test, if it has one, is true; calls it with the
 * condition and a next-handler that continues the search below it; and if
 * none applies calls default-handler.  The conditions themselves, and
 * error, signal and the rest, are written in Dylan in the library
 * (runtime/dylan/conditions.dyl), which gives the runtime, at startup, the
 * functions it uses to signal the errors it detects itself.
 */

#if !defined(__APPLE__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE                /* pthread_getattr_np */
#endif
#include "primitive.h"
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>

static D error_hook, type_error_hook, default_handler;

/* The thread keeps the chain's frame at each depth in FRAME_AT, which a
 * push sets and a pop leaves: the entries up to the top frame's depth are
 * the chain's.  An exit procedure or a next-handler checks that its frame
 * is still there in constant time, however long the chain. */
/* A frame's serial number is unique in the program, not only in its
 * thread: a thread made after another has ended usually gets its stack,
 * and so frames at the addresses and depths of the dead thread's.  A
 * thread takes the numbers a block at a time. */
#define SERIAL_BLOCK ((uint64_t)1 << 20)
static uint64_t frame_serials;

void dy_push_frame(DyFrame *f, int kind) {
    DyThread *t = dy_thread;
    f->kind = kind;
    f->prev = t->frames;
    if ((t->frame_serial & (SERIAL_BLOCK - 1)) == 0)
        t->frame_serial = __atomic_fetch_add(&frame_serials, SERIAL_BLOCK, __ATOMIC_RELAXED);
    f->serial = ++t->frame_serial;
    f->depth = f->prev ? f->prev->depth + 1 : 0;
    if (f->depth >= t->frame_at_size) {
        intptr_t n = t->frame_at_size ? 2 * t->frame_at_size : 256;
        DyFrame **at = realloc(t->frame_at, (size_t)n * sizeof *at);
        if (!at) dy_error("out of memory", 0);
        t->frame_at = at;
        t->frame_at_size = n;
    }
    t->frame_at[f->depth] = f;
    t->frames = f;
}

/* Is F, which had the serial number SERIAL at the depth DEPTH, still on
 * the chain?  F is read only once the chain is known to hold it. */
static bool in_chain(DyFrame *f, uint64_t serial, intptr_t depth) {
    DyThread *t = dy_thread;
    return t->frames && depth <= t->frames->depth && t->frame_at[depth] == f
        && f->serial == serial;
}

/* ------------------------------------------------- Values in flight */

typedef struct { intptr_t count; D primary; D *values; } Saved;

static Saved save_values(D primary) {
    DyThread *t = dy_thread;
    Saved s = { t->mv_count, primary, NULL };
    if (s.count != 1 && s.count > 0) {
        s.values = dy_alloc_words(s.count);
        memcpy(s.values, t->mv, s.count * sizeof(D));
    }
    return s;
}

/* One value is put back in mv[0] too: an exit in flight reads it there
 * (dy_call_with_exit), and the cleanup run in between may have left its
 * own values, or its own exit's, in the thread. */
static D restore_values(Saved s) {
    DyThread *t = dy_thread;
    dy_reserve_values(s.count);
    t->mv_count = s.count;
    if (s.values) memcpy(t->mv, s.values, s.count * sizeof(D));
    else if (s.count == 1) t->mv[0] = s.primary;
    return s.primary;
}

/* ---------------------------------------------------------------- Exits */

/* Leave every frame above TARGET, then jump to it.  The values to return
 * are in the thread.  A cleanup runs where its unwind-protect is, once
 * the exit has left what it protected (chapter 8), not on top of the
 * code that exits, whose stack may be nearly gone: the exit jumps to the
 * cleanup's frame first, which runs it and goes on to TARGET
 * (dy_unwind_protect). */
_Noreturn void dy_unwind_to(DyFrame *target) {
    DyThread *t = dy_thread;
    while (t->frames != target) {
        DyFrame *f = t->frames;
        t->frames = f->prev;
        if (f->kind == DY_FRAME_CLEANUP) {
            f->b = (D)target;
            longjmp(f->jump, 1);
        }
    }
    /* longjmp, not _longjmp, which ThreadSanitizer does not see (the
     * jump buffer, made by _setjmp, holds no signal mask to restore). */
    longjmp(target->jump, 1);
}

/* env[0]: the frame; env[1]: its serial number; env[2]: its depth */
static D exit_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    DyFunction *e = DY_PTR(self);
    DyFrame *target = (DyFrame *)e->env[0];
    if (!in_chain(target, (uint64_t)DY_INT_VALUE(e->env[1]), DY_INT_VALUE(e->env[2])))
        dy_error("an exit procedure was called after its bind-exit returned", 0);
    DyThread *t = dy_thread;
    D in_registers[4] = { a0, a1, a2, a3 };
    dy_reserve_values(argc);
    for (intptr_t i = 0; i < argc; i++)
        t->mv[i] = i < 4 ? in_registers[i] : *dy_argument_slot(i);
    t->mv_count = argc;
    dy_unwind_to(target);
}

D dy_call_with_exit(D body) {
    DY_CHECK_STACK();
    DyFrame f;
    dy_push_frame(&f, DY_FRAME_EXIT);
    D exit = dy_make_closure(exit_entry, 3);
    ((DyFunction *)DY_PTR(exit))->env[0] = (D)&f;
    ((DyFunction *)DY_PTR(exit))->env[1] = DY_INT(f.serial);
    ((DyFunction *)DY_PTR(exit))->env[2] = DY_INT(f.depth);
    if (_setjmp(f.jump) == 0) {
        D r = DY_CALL(body, exit, 0, 0, 0, 1);
        dy_thread->frames = f.prev;
        return r;
    }
    DyThread *t = dy_thread;
    t->frames = f.prev;
    /* Out of the error's handling, if it left a recursion too deep */
    if ((char *)&f > t->stack_soft) dy_stack_guard = t->stack_soft;
    return t->mv_count > 0 ? t->mv[0] : DY_FALSE;
}

D dy_unwind_protect(D protected, D cleanup) {
    DY_CHECK_STACK();
    DyFrame f;
    f.a = cleanup;
    dy_push_frame(&f, DY_FRAME_CLEANUP);
    if (_setjmp(f.jump) != 0) {
        /* An exit to the frame in f.b is leaving PROTECTED, with its
         * values in the thread; dy_unwind_to took this frame off. */
        DyThread *t = dy_thread;
        DyFrame *target = (DyFrame *)((volatile DyFrame *)&f)->b;
        /* Out of the error's handling, if it left a recursion too deep */
        if ((char *)&f > t->stack_soft) dy_stack_guard = t->stack_soft;
        Saved s = save_values(t->mv_count > 0 ? t->mv[0] : DY_FALSE);
        DY_CALL(cleanup, 0, 0, 0, 0, 0);
        restore_values(s);
        dy_unwind_to(target);
    }
    D r = DY_CALL(protected, 0, 0, 0, 0, 0);
    dy_thread->frames = f.prev;
    Saved s = save_values(r);
    DY_CALL(cleanup, 0, 0, 0, 0, 0);
    return restore_values(s);
}

D dy_handler_bind(D type, D function, D test, D description, D thunk) {
    DY_CHECK_STACK();
    /* Chapter 13: evaluated before the forms are, and checked then, so
     * that no search for a handler meets a bad one */
    if (!dy_kind_p(type, DY_KIND_CLASS) && !dy_kind_p(type, DY_KIND_SINGLETON))
        dy_error("handler-bind: not a class or singleton", type);
    if (!dy_function_p(function)) dy_error("handler-bind: not a function", function);
    if (test != DY_FALSE && !dy_function_p(test))
        dy_error("handler-bind: the test: is not a function", test);
    DyFrame f;
    f.a = type; f.b = function; f.c = test; f.d = description;
    dy_push_frame(&f, DY_FRAME_HANDLER);
    D r = DY_CALL(thunk, 0, 0, 0, 0, 0);
    dy_thread->frames = f.prev;
    return r;
}

/* ------------------------------------------------------------ Signals */

/* The first handler from START on that applies to CONDITION, or NULL. */
static DyFrame *find_handler(D condition, DyFrame *start) {
    for (DyFrame *f = start; f; f = f->prev) {
        if (f->kind != DY_FRAME_HANDLER) continue;
        if (!dy_specializer_matches(condition, f->a)) continue;
        if (f->c != DY_FALSE && DY_CALL(f->c, condition, 0, 0, 0, 1) == DY_FALSE) continue;
        return f;
    }
    return NULL;
}

/* env[0]: the condition; env[1]: the frame to search from (0 for none);
 * env[2]: its serial number; env[3]: its depth */
static D next_handler_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc);

static D next_handler(D condition, DyFrame *start) {
    D next = dy_make_closure(next_handler_entry, 4);
    DyFunction *n = DY_PTR(next);
    n->env[0] = condition;
    n->env[1] = (D)start;
    n->env[2] = DY_INT(start ? start->serial : 0);
    n->env[3] = DY_INT(start ? start->depth : 0);
    return next;
}

/* Call the first handler from START on that applies to CONDITION, with
 * a next-handler; or, if none does, default-handler.  A macro, since it
 * makes tail calls and so must be in a uniform entry.  The values are the
 * handler's: the tests' are not counted. */
#define SIGNAL_FROM(condition, start) do {                                \
        D c_ = (condition);                                             \
        DyFrame *f_ = find_handler(c_, (start));                        \
        dy_thread->mv_count = 1;                                        \
        if (f_) DY_TAIL_CALL(f_->b, c_, next_handler(c_, f_->prev), 0, 0, 2); \
        if (!default_handler)                                           \
            dy_error("a condition was signalled before the library was initialized", c_); \
        DY_TAIL_CALL(default_handler, c_, 0, 0, 0, 1);                  \
    } while (0)

static D next_handler_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    (void)a0; (void)a1; (void)a2; (void)a3;
    if (argc != 0) dy_wrong_argument_count(self, argc);
    DyFunction *n = DY_PTR(self);
    DyFrame *start = (DyFrame *)n->env[1];
    if (start && !in_chain(start, (uint64_t)DY_INT_VALUE(n->env[2]), DY_INT_VALUE(n->env[3])))
        dy_error("a next-handler was called outside its handler", 0);
    SIGNAL_FROM(n->env[0], start);
}

/* (%signal condition) */
PRIMITIVE(signal_condition) {
    need(self, argc, 1, 1);
    SIGNAL_FROM(a0, dy_thread->frames);
}

static D always_true_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    (void)self; (void)a0; (void)a1; (void)a2; (void)a3; (void)argc;
    return DY_TRUE;
}

DyFunction dy_always_true = { &dy_wrapper_method, always_true_entry, DY_FALSE,
                              DY_FALSE, DY_FALSE, NULL };

/* (do-handlers funarg): funarg on each active handler's type, test,
 * function and description, the most recent first. */
PRIMITIVE(do_handlers) {
    DY_CHECK_STACK();
    need(self, argc, 1, 1);
    for (DyFrame *f = dy_thread->frames; f; f = f->prev)
        if (f->kind == DY_FRAME_HANDLER)
            DY_CALL(a0, f->a, f->c == DY_FALSE ? DY_OBJ(&dy_always_true) : f->c, f->b,
                    f->d, 4);
    dy_thread->mv_count = 1;            /* #f alone, not funarg's values */
    return DY_FALSE;
}

/* (%set-error-hooks error type-error default-handler): what the runtime
 * calls to signal the errors it finds, and default-handler. */
PRIMITIVE(set_error_hooks) {
    need(self, argc, 3, 3);
    error_hook = a0;
    type_error_hook = a1;
    default_handler = a2;
    return DY_FALSE;
}

/* ----------------------------------------------- The runtime's errors */

/* Each report the runtime writes to stderr holds stdio's lock on it from
 * its first piece to its newline, so that a report from another thread
 * does not come between them (Bugs10 C10).  Nothing written meanwhile
 * runs Dylan code. */
static _Noreturn void report(const char *kind, const char *message, D irritant) {
    fflush(stdout);
    flockfile(stderr);
    fprintf(stderr, "Dylan %s: ", kind);
    /* A NUL character of a name is the two bytes C0 80 (dy_symbol_utf8) */
    for (const char *c = message; *c; c++) {
        if ((unsigned char)c[0] == 0xC0 && (unsigned char)c[1] == 0x80) {
            fputc(0, stderr);
            c++;
        } else fputc(*c, stderr);
    }
    if (irritant) {
        fputs(": ", stderr);
        dy_debug_write(stderr, irritant);
    }
    fputc('\n', stderr);
    funlockfile(stderr);
    exit(1);
}

/* The end of a thread's stack, as two reserves above its lowest address.
 * A recursion that reaches the upper one, the soft limit, signals an
 * error, which its handlers have the space between the two to handle.
 * There is no "condition wall" (chapter 13): every handler is in force
 * while a handler runs, so an error a handler causes, and also handles,
 * recurs until the stack is exhausted.  Below the lower one, the hard
 * limit, the runtime's errors are reported, not signalled.  Each reserve
 * is an eighth of the stack, at most 64 KB and 192 KB.  While the error
 * is handled, a function finds the stack exhausted only below the floor,
 * half way through the hard reserve: an error the runtime signals in each
 * round of a recursion that never ends -- a handler of the wrong arity,
 * called on its own error -- is reached first, below the hard limit, and
 * reported, whatever the stack's layout, as in the interactive
 * implementation. */
#define DY_HARD_RESERVE (64 * 1024)
#define DY_SOFT_RESERVE (192 * 1024)

/* With no limit on the stack (ulimit -s unlimited), the main thread's
 * stack is reported as all the address space below it, terabytes, which
 * a runaway recursion would fill with all of memory before it reached
 * the limits.  It is taken to be this much instead, the stack the
 * interactive implementation has. */
#define DY_UNLIMITED_STACK ((size_t)1 << 30)

_Thread_local char *dy_stack_guard;

void dy_find_stack(void) {
    DyThread *t = dy_thread;
    char *low;
    size_t size;
#ifdef __APPLE__
    pthread_t self = pthread_self();
    size = pthread_get_stacksize_np(self);
    low = (char *)pthread_get_stackaddr_np(self) - size;
#else
    pthread_attr_t attributes;
    void *base;
    if (pthread_getattr_np(pthread_self(), &attributes) != 0) return;
    int found = pthread_attr_getstack(&attributes, &base, &size);
    pthread_attr_destroy(&attributes);
    if (found != 0) return;
    low = base;
#endif
    struct rlimit limit;
    if (size > DY_UNLIMITED_STACK && getrlimit(RLIMIT_STACK, &limit) == 0
        && limit.rlim_cur == RLIM_INFINITY) {
        low += size - DY_UNLIMITED_STACK;
        size = DY_UNLIMITED_STACK;
    }
    size_t eighth = size / 8;
    size_t hard = eighth < DY_HARD_RESERVE ? eighth : DY_HARD_RESERVE;
    size_t soft = eighth < DY_SOFT_RESERVE ? eighth : DY_SOFT_RESERVE;
    t->stack_floor = low + hard / 2;
    t->stack_hard = low + hard;
    t->stack_soft = dy_stack_guard = low + hard + soft;
}

/* The guard is lowered to the floor while the error is handled, and
 * raised again by an exit to a frame above the soft limit
 * (dy_call_with_exit). */
_Noreturn void dy_stack_exhausted(void) {
    dy_stack_guard = dy_thread->stack_floor;
    dy_error("the stack is exhausted", 0);
}

/* Whether a runtime error can be signalled: the library is ready, and the
 * stack has room for it. */
static bool can_signal(D hook) {
    DyThread *t = dy_thread;
    if (!hook || !t) return false;
    char here;
    return !t->stack_hard || &here > t->stack_hard;
}

/* Signal a <simple-error> through the library, if it is ready and the
 * stack is not nearly exhausted; else report it and stop. */
_Noreturn void dy_error(const char *message, D irritant) {
    if (can_signal(error_hook)) {
        /* MESSAGE, which may hold a name with a ~ in it, is text: each ~
         * is doubled to stand for itself in the format string. */
        size_t n = strlen(message), tildes = 0;
        for (size_t i = 0; i < n; i++) tildes += message[i] == '~';
        char *format = dy_alloc_bytes(n + tildes + 5);
        size_t j = 0;
        for (size_t i = 0; i < n; i++) {
            format[j++] = message[i];
            if (message[i] == '~') format[j++] = '~';
        }
        strcpy(format + j, irritant ? ": ~s" : "");
        DY_CALL(error_hook, dy_make_string_from_utf8(format, strlen(format)),
                irritant ? dy_pair(irritant, DY_EMPTY) : DY_EMPTY, 0, 0, 2);
    }
    report("error", message, irritant);
}

/* Signal a <simple-error> with the format string FORMAT and the list
 * ARGUMENTS, if the library is ready; else report FORMAT and stop. */
_Noreturn void dy_error_format(const char *format, D arguments) {
    if (can_signal(error_hook)) {
        DY_CALL(error_hook, dy_make_string_from_utf8(format, strlen(format)),
                arguments, 0, 0, 2);
    }
    report("error", format, arguments == DY_EMPTY ? 0 : arguments);
}

/* dy_error with the message BEFORE NAME AFTER, however long NAME is. */
_Noreturn void dy_error_naming(const char *before, const char *name, const char *after,
                               D irritant) {
    size_t a = strlen(before), b = strlen(name), c = strlen(after);
    char *message = dy_alloc_bytes(a + b + c + 1);
    memcpy(message, before, a);
    memcpy(message + a, name, b);
    memcpy(message + a + b, after, c + 1);
    dy_error(message, irritant);
}

void dy_check_type(D value, D type) {
    if (dy_specializer_matches(value, type)) return;
    if (can_signal(type_error_hook)) {
        DY_CALL(type_error_hook, value, type, 0, 0, 2);
    }
    fflush(stdout);
    flockfile(stderr);
    fputs("Dylan error: ", stderr);
    dy_debug_write(stderr, value);
    fputs(" is not an instance of ", stderr);
    dy_debug_write(stderr, type);
    fputc('\n', stderr);
    funlockfile(stderr);
    exit(1);
}

/* ---------------------------------------------------------- Messages */

/* As ~a (print without escapes) writes X: a string's or a character's
 * own text, anything else as ~s. */
static void display(FILE *out, D x) {
    if (DY_IS_CHAR(x)) dy_put_char(out, DY_CHAR_CODE(x));
    else if (!dy_put_string(out, x)) dy_debug_write(out, x);
}

/* (%format-message string arguments): STRING with ~a (display), ~s
 * (write), ~d, ~% and ~~ done, as the manual's examples use them;
 * arguments no directive uses follow, each after a space.  The text is
 * made as UTF-8, and the string answered holds its characters. */
PRIMITIVE(format_message) {
    need(self, argc, 2, 2);
    char *buffer = NULL;
    size_t size = 0;
    FILE *out = open_memstream(&buffer, &size);
    D args = a1;
    bool narrow = dy_kind_p(a0, DY_KIND_BYTE_STRING);
    if (!narrow && !dy_kind_p(a0, DY_KIND_UNICODE_STRING)) {
        display(out, a0);
    } else {
        intptr_t n = DY_INT_VALUE(((DyByteString *)DY_PTR(a0))->size);
#define CHAR_AT(i) (narrow ? (uint32_t)(unsigned char)((DyByteString *)DY_PTR(a0))->data[i] \
                           : ((DyUnicodeString *)DY_PTR(a0))->data[i])
        for (intptr_t i = 0; i < n; i++) {
            uint32_t c = CHAR_AT(i);
            if (c != '~' || i + 1 == n) { dy_put_char(out, c); continue; }
            uint32_t d = CHAR_AT(++i);
            switch (d) {
            case 'a': case 'A': case 'd': case 'D': case 's': case 'S':
                if (dy_kind_p(args, DY_KIND_PAIR)) {
                    if (d == 's' || d == 'S') dy_debug_write(out, dy_head(args));
                    else display(out, dy_head(args));
                    args = dy_tail(args);
                }
                break;
            case '%': case '&': fputc('\n', out); break;
            case '~': fputc('~', out); break;
            default: fputc('~', out); dy_put_char(out, d);
            }
        }
#undef CHAR_AT
    }
    for (; dy_kind_p(args, DY_KIND_PAIR); args = dy_tail(args)) {
        fputc(' ', out);
        display(out, dy_head(args));
    }
    fclose(out);
    D string = dy_make_string_from_utf8(buffer, size);
    free(buffer);
    return string;
}

/* The debugger of last resort: (%die message) reports and stops;
 * (%warn message) and (%break message) report and return #f. */
PRIMITIVE(die) {
    need(self, argc, 1, 1);
    fflush(stdout);
    flockfile(stderr);
    fputs("Dylan error: ", stderr);
    display(stderr, a0);
    fputc('\n', stderr);
    funlockfile(stderr);
    exit(1);
}
PRIMITIVE(warn) {
    need(self, argc, 1, 1);
    fflush(stdout);
    flockfile(stderr);
    fputs("Dylan warning: ", stderr);
    display(stderr, a0);
    fputc('\n', stderr);
    funlockfile(stderr);
    return DY_FALSE;
}
void dy_redefining_variable(const char *name) {
    fflush(stdout);
    flockfile(stderr);
    fputs("Dylan warning: redefining variable ", stderr);
    fputs(name, stderr);
    fputc('\n', stderr);
    funlockfile(stderr);
}
PRIMITIVE(break_message) {
    need(self, argc, 1, 1);
    fflush(stdout);
    flockfile(stderr);
    fputs("Dylan break: ", stderr);
    display(stderr, a0);
    fputc('\n', stderr);
    funlockfile(stderr);
    return DY_FALSE;
}
