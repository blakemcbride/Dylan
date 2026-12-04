/* Copyright 2026 Blake McBride.  See ../../LICENSE.
 *
 * Support for the object system (chapters 10 and 11): specializers,
 * keyword checking by generic functions, next methods, instances, and
 * the errors of dispatch and slots.  The dispatch itself is compiled: see
 * compiler/backend/objects.lisp.
 */

#include "dylan.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>

/* id? (chapter 9): objects no program can tell apart.  Numbers of one
 * class and value are; but not a float and its negative zero, which are =
 * yet print differently. */
bool dy_identical(D x, D y) {
    if (x == y) return true;
    if (dy_number_p(x) && dy_number_p(y) && dy_wrapper_of(x) == dy_wrapper_of(y)) {
        if (dy_compare(x, y) != 0) return false;
        if (dy_kind_p(x, DY_KIND_SINGLE_FLOAT) || dy_kind_p(x, DY_KIND_DOUBLE_FLOAT)
            || dy_kind_p(x, DY_KIND_EXTENDED_FLOAT))
            return signbit(dy_float_value(x)) == signbit(dy_float_value(y));
        return true;
    }
    return false;
}

bool dy_specializer_matches(D x, D spec) {
    if (dy_kind_p(spec, DY_KIND_CLASS))
        return dy_instance_p(x, ((DyClass *)DY_PTR(spec))->instance_wrapper);
    if (dy_kind_p(spec, DY_KIND_SINGLETON))
        return dy_identical(x, ((DySingleton *)DY_PTR(spec))->object);
    dy_error("not a class or singleton", spec);
}

void dy_check_specializer(D spec) {
    if (!dy_kind_p(spec, DY_KIND_CLASS) && !dy_kind_p(spec, DY_KIND_SINGLETON))
        dy_error("not a class or singleton", spec);
}

static const char *generic_name(D generic) {
    D symbol = ((DyGeneric *)DY_PTR(generic))->name;
    if (symbol == DY_FALSE) return "an anonymous generic function";
    return dy_symbol_utf8(symbol);
}

_Noreturn void dy_no_applicable_method(D generic) {
    dy_error_naming("no applicable method for ", generic_name(generic), "", 0);
}

static bool dropped(D x, D method, const D *replaced, intptr_t n) {
    if (x == method) return true;
    for (intptr_t j = 0; j < n; j++)
        if (x == replaced[j]) return true;
    return false;
}

/* Held while a method is attached (dylan.h) */
static pthread_mutex_t methods_lock = PTHREAD_MUTEX_INITIALIZER;

void dy_lock_methods(void) { pthread_mutex_lock(&methods_lock); }
void dy_unlock_methods(void) { pthread_mutex_unlock(&methods_lock); }

void dy_check_addable(D generic) {
    if (((DyGeneric *)DY_PTR(generic))->read_only)
        dy_error("the generic function is read-only", generic);
}

void dy_add_method(D generic, D method, const D *replaced, intptr_t n) {
    DyGeneric *g = DY_PTR(generic);
    DyVector *old = DY_PTR(g->methods);
    intptr_t size = DY_INT_VALUE(old->size), kept = 0;
    for (intptr_t i = 0; i < size; i++)
        if (!dropped(old->data[i], method, replaced, n)) kept++;
    D v = dy_make_vector((size_t)kept + 1, DY_FALSE);
    DyVector *new = DY_PTR(v);
    intptr_t k = 0;
    for (intptr_t i = 0; i < size; i++)
        if (!dropped(old->data[i], method, replaced, n)) new->data[k++] = old->data[i];
    new->data[k] = method;
    __atomic_store_n(&g->methods, v, __ATOMIC_RELEASE);
}

void dy_remove_methods(D generic, const D *removed, intptr_t n) {
    DyGeneric *g = DY_PTR(generic);
    DyVector *old = DY_PTR(g->methods);
    intptr_t size = DY_INT_VALUE(old->size), kept = 0;
    for (intptr_t i = 0; i < size; i++)
        if (!dropped(old->data[i], DY_UNBOUND, removed, n)) kept++;
    D v = dy_make_vector((size_t)kept, DY_FALSE);
    DyVector *new = DY_PTR(v);
    intptr_t k = 0;
    for (intptr_t i = 0; i < size; i++)
        if (!dropped(old->data[i], DY_UNBOUND, removed, n)) new->data[k++] = old->data[i];
    __atomic_store_n(&g->methods, v, __ATOMIC_RELEASE);
}

/* The variable NAME, which define-method defines, holds VALUE; it must be
   GENERIC, the generic function the compiler made for it (chapter 6). */
void dy_check_generic_variable(D value, D generic, const char *name) {
    if (value == generic) return;
    if (!dy_kind_p(value, DY_KIND_GENERIC))
        dy_error_naming("", name, dy_kind_p(value, DY_KIND_CLASS)
                        ? " is defined both as a class and otherwise"
                        : " is defined both as a variable and as a generic function", 0);
    dy_error_naming("", name, " holds another generic function, which a compiled program cannot add a method to", 0);
}

/* Do the keys of two parameter lists, as function-arguments has them --
   #f, () for #key alone, or a list of keywords -- agree? */
static bool same_keys(D a, D b) {
    if (a == DY_FALSE || b == DY_FALSE) return a == b;
    if (a == DY_EMPTY || b == DY_EMPTY) return a == b;
    for (D l = a; l != DY_EMPTY; l = dy_tail(l)) {
        D m = b;
        while (m != DY_EMPTY && dy_head(m) != dy_head(l)) m = dy_tail(m);
        if (m == DY_EMPTY) return false;
    }
    for (D l = b; l != DY_EMPTY; l = dy_tail(l)) {
        D m = a;
        while (m != DY_EMPTY && dy_head(m) != dy_head(l)) m = dy_tail(m);
        if (m == DY_EMPTY) return false;
    }
    return true;
}

/* A define-generic-function of a variable a module imports from another,
   which holds its value already (chapter 6): it must be a generic
   function, and the declaration consistent with it. */
void dy_redeclare_generic(D value, const char *name, intptr_t required, bool rest, D keys) {
    if (!dy_kind_p(value, DY_KIND_GENERIC))
        dy_error_naming("", name, dy_kind_p(value, DY_KIND_CLASS)
                        ? " is defined both as a class and otherwise"
                        : " is defined both as a variable and as a generic function", 0);
    DyVector *info = DY_PTR(((DyGeneric *)DY_PTR(value))->info);
    if (DY_INT_VALUE(info->data[0]) != required || (info->data[1] != DY_FALSE) != rest
        || !same_keys(info->data[2], keys))
        dy_error_naming("define-generic-function: ", name,
                        " is inconsistent with the existing generic function", 0);
}

_Noreturn void dy_unbound_slot(const char *getter) {
    dy_error_naming("the slot ", getter, " is not initialized", 0);
}

_Noreturn void dy_not_a_slot(const char *getter, D instance) {
    dy_error_naming("", getter, " is not a slot of the object", instance);
}

/* Chapter 6: the arguments from START on are keyword/value pairs, each
 * key a keyword -- checked first, as the interactive implementation
 * checks them -- and then, unless ACCEPTED is NULL, each key one of the N
 * it accepts. */
void dy_check_keywords(D f, intptr_t argc, intptr_t start, D a0, D a1, D a2,
                       D a3, const D *accepted, size_t n) {
    D in_registers[4] = { a0, a1, a2, a3 };
    if ((argc - start) % 2 != 0) dy_odd_keyword_arguments(f);
    for (intptr_t i = start; i < argc; i += 2) {
        D key = i < 4 ? in_registers[i] : *dy_argument_slot(i);
        if (!dy_kind_p(key, DY_KIND_KEYWORD)) dy_odd_keyword_arguments(f);
    }
    if (accepted) {
        for (intptr_t i = start; i < argc; i += 2) {
            D key = i < 4 ? in_registers[i] : *dy_argument_slot(i);
            size_t j = 0;
            while (j < n && accepted[j] != key) j++;
            if (j == n) dy_unknown_keyword(f, key);
        }
    }
}

void dy_check_keyword_list(D f, D pairs, const D *accepted, size_t n) {
    for (D l = pairs; l != DY_EMPTY; l = dy_tail(dy_tail(l)))
        if (!dy_kind_p(dy_head(l), DY_KIND_KEYWORD)) dy_odd_keyword_arguments(f);
    for (D l = pairs; l != DY_EMPTY; l = dy_tail(dy_tail(l))) {
        D key = dy_head(l);
        size_t j = 0;
        while (j < n && accepted[j] != key) j++;
        if (j == n) dy_unknown_keyword(f, key);
    }
}

/* Is the type A, a class or singleton, within the type B? */
static bool type_within(D a, D b) {
    if (dy_kind_p(a, DY_KIND_SINGLETON))
        return dy_specializer_matches(((DySingleton *)DY_PTR(a))->object, b);
    return dy_kind_p(b, DY_KIND_CLASS)
        && dy_wrapper_subtype(((DyClass *)DY_PTR(a))->instance_wrapper,
                              ((DyClass *)DY_PTR(b))->instance_wrapper);
}

/* Add to the format string at OUT the text TEXT, each ~ doubled. */
static char *add_text(char *out, const char *text) {
    for (; *text; text++) {
        *out++ = *text;
        if (*text == '~') *out++ = '~';
    }
    return out;
}

/* Add to the format string at OUT the type T: a class by its name, a
 * singleton as (singleton ~s), its object added to the end of *ARGUMENTS. */
static char *add_type(char *out, D t, D *arguments) {
    if (dy_kind_p(t, DY_KIND_SINGLETON)) {
        D cell = dy_pair(((DySingleton *)DY_PTR(t))->object, DY_EMPTY);
        if (*arguments == DY_EMPTY) *arguments = cell;
        else dy_set_tail(*arguments, cell);
        strcpy(out, "(singleton ~s)");
        return out + strlen(out);
    }
    D name = ((DyClass *)DY_PTR(t))->name;
    return add_text(out, name == DY_FALSE ? "an anonymous class" : dy_symbol_utf8(name));
}

static size_t type_text_length(D t) {
    if (dy_kind_p(t, DY_KIND_SINGLETON)) return 14;
    D name = ((DyClass *)DY_PTR(t))->name;
    return name == DY_FALSE ? 18 : strlen(dy_symbol_utf8(name));
}

void dy_check_slot_type_within(D type, D inherited, const char *getter) {
    if (inherited == DY_UNBOUND || type_within(type, inherited)) return;
    size_t room = 2 * (strlen(getter) + type_text_length(type) + type_text_length(inherited))
        + 80;
    char *format = dy_alloc_bytes(room), *out = format;
    D arguments = DY_EMPTY;
    out = add_text(out, "slot ");
    out = add_text(out, getter);
    out = add_text(out, ": the new slot type ");
    out = add_type(out, type, &arguments);
    out = add_text(out, " is not a subtype of the inherited type ");
    out = add_type(out, inherited, &arguments);
    *out = 0;
    dy_error_format(format, arguments);
}

/* The name of the slot D, its getter's */
static const char *slot_name(DySlotDescriptor *s) {
    D getter = s->getter;
    if (dy_kind_p(getter, DY_KIND_GENERIC))
        return dy_symbol_utf8(((DyGeneric *)DY_PTR(getter))->name);
    return "?";
}

static DySlotDescriptor *descriptor(D d);
static bool class_within(D a, D b);

/* The check of dy_check_slot_respecified, against the N descriptors OLDS
 * (#f for none) */
static void check_respecified(D d, const D *olds, intptr_t n) {
    DySlotDescriptor *s = descriptor(d);
    if (s->kind == 4) return;
    const char *name = slot_name(s);
    for (intptr_t i = 0; i < n; i++) {
        D old = olds[i];
        if (old == DY_FALSE) continue;
        DySlotDescriptor *o = descriptor(old);
        const char *missing = NULL;
        if (o->type != DY_UNBOUND && s->type == DY_UNBOUND) missing = "type:";
        else if ((o->init_value != DY_UNBOUND || o->init_function != DY_UNBOUND)
                 && s->init_value == DY_UNBOUND && s->init_function == DY_UNBOUND)
            missing = "init-value: or init-function:";
        else if (o->init_keyword != DY_FALSE && s->init_keyword == DY_FALSE)
            missing = "init-keyword:";
        /* Chapter 6: "allocation must be specified if it was anything
         * besides instance in the old definition"; an explicit instance
         * is specified (Bugs10 B13) */
        else if (o->kind != 0 && s->kind == 0 && !s->allocation_given) missing = "allocation:";
        else if (o->setter != DY_FALSE && s->setter == DY_FALSE) missing = "setter:";
        if (missing) {
            char *format = dy_alloc_bytes(2 * strlen(name) + 80), *out = format;
            out = add_text(out, "slot ");
            out = add_text(out, name);
            out = add_text(out, ": redefining an inherited slot must respecify its ");
            out = add_text(out, missing);
            *out = 0;
            dy_error_format(format, DY_EMPTY);
        }
    }
    if (s->type == DY_UNBOUND) return;
    for (intptr_t i = 0; i < n; i++)
        if (olds[i] != DY_FALSE && descriptor(olds[i])->type != DY_UNBOUND)
            dy_check_slot_type_within(s->type, descriptor(olds[i])->type, name);
}

void dy_check_slot_respecified(D d, const D *supers, intptr_t n) {
    D olds[n > 0 ? n : 1];
    for (intptr_t i = 0; i < n; i++)
        olds[i] = dy_find_slot_descriptor(supers[i], descriptor(d)->getter);
    check_respecified(d, olds, n);
}

/* A slot's type as L compares it: none is <object>, the class with no
   superclass */
static D compared_type(D type) {
    if (type != DY_UNBOUND && dy_kind_p(type, DY_KIND_CLASS)
        && DY_VECTOR_SIZE(((DyClass *)DY_PTR(type))->direct_superclasses) == 0)
        return DY_UNBOUND;
    return type;
}

/* Are the definitions S and O of a slot the same, every option id? */
static bool same_definition(DySlotDescriptor *s, DySlotDescriptor *o) {
    return s->kind == o->kind && s->setter == o->setter
        && s->init_keyword == o->init_keyword && s->required == o->required
        && dy_identical(compared_type(s->type), compared_type(o->type))
        && dy_identical(s->init_value, o->init_value)
        && dy_identical(s->init_function, o->init_function);
}

void dy_check_inherited_slots(const char *name, const D *supers, intptr_t n,
                              const D *own, intptr_t m) {
    intptr_t total = 0;
    for (intptr_t i = 0; i < n; i++)
        if (supers[i] != DY_UNBOUND) total += DY_VECTOR_SIZE(supers[i]);
    D kept[total > 0 ? total : 1];
    intptr_t count = 0;
    for (intptr_t i = 0; i < n; i++) {
        if (supers[i] == DY_UNBOUND) continue;
        for (intptr_t k = 0; k < DY_VECTOR_SIZE(supers[i]); k++) {
            D d = DY_VECTOR_DATA(supers[i])[k];
            DySlotDescriptor *s = descriptor(d);
            bool defined = false;
            for (intptr_t j = 0; j < m && !defined; j++)
                defined = descriptor(own[j])->getter == s->getter;
            if (defined) continue;
            intptr_t at = -1;
            for (intptr_t j = 0; j < count && at < 0; j++)
                if (descriptor(kept[j])->getter == s->getter) at = j;
            if (at < 0) { kept[count++] = d; continue; }
            DySlotDescriptor *o = descriptor(kept[at]);
            /* The same slot, or one overridden along the other path */
            if (class_within(o->owner, s->owner)) continue;
            if (class_within(s->owner, o->owner)) { kept[at] = d; continue; }
            if (same_definition(s, o)) continue;
            const char *slot = slot_name(s);
            const char *first = dy_symbol_utf8(((DyClass *)DY_PTR(o->owner))->name);
            const char *second = dy_symbol_utf8(((DyClass *)DY_PTR(s->owner))->name);
            char *format = dy_alloc_bytes(strlen(name) + strlen(slot) + strlen(first)
                                          + strlen(second) + 80), *out = format;
            out = add_text(out, name);
            out = add_text(out, " inherits two different definitions of the slot ");
            out = add_text(out, slot);
            out = add_text(out, ", from ");
            out = add_text(out, first);
            out = add_text(out, " and ");
            out = add_text(out, second);
            *out = 0;
            dy_error_format(format, DY_EMPTY);
        }
    }
}

/* ------------------------------------------------------- Next methods */

/* The changes to which methods are attached (dylan.h): DY_METHODS_NOW is
 * a #[address, old value, next, resolved] whose next is #f, which the
 * next change fills; resolved is the next methods resolved as of it
 * (dy_next_as_of).  A method entered holds the one current then; those no
 * method holds are garbage. */
_Atomic(D) dy_methods_now = DY_FALSE;

static DyNextIndex *next_index;
static intptr_t next_count;

static int by_next(const void *a, const void *b) {
    uintptr_t x = (uintptr_t)((const DyNextIndex *)a)->next;
    uintptr_t y = (uintptr_t)((const DyNextIndex *)b)->next;
    return x < y ? -1 : x > y;
}

void dy_set_next_index(DyNextIndex *index) {
    intptr_t n = 0;
    while (index[n].next) n++;
    qsort(index, (size_t)n, sizeof *index, by_next);
    next_index = index;
    next_count = n;
    if (atomic_load(&dy_methods_now) == DY_FALSE) atomic_store(&dy_methods_now, dy_make_vector(4, DY_FALSE));
}

static const DyNextIndex *next_steps(D next) {
    intptr_t low = 0, high = next_count;
    while (low < high) {
        intptr_t mid = low + (high - low) / 2;
        uintptr_t m = (uintptr_t)next_index[mid].next;
        if (m == (uintptr_t)next) return &next_index[mid];
        if (m < (uintptr_t)next) low = mid + 1; else high = mid;
    }
    return NULL;
}

static void note_change(const void *address, D old) {
    if (atomic_load(&dy_methods_now) == DY_FALSE) atomic_store(&dy_methods_now, dy_make_vector(4, DY_FALSE));
    D fresh = dy_make_vector(4, DY_FALSE);
    DyVector *v = DY_PTR(atomic_load_explicit(&dy_methods_now, memory_order_relaxed));
    v->data[0] = DY_INT((intptr_t)address);
    v->data[1] = old;
    __atomic_store_n(&v->data[2], fresh, __ATOMIC_RELEASE);
    atomic_store_explicit(&dy_methods_now, fresh, memory_order_release);
}

void dy_set_method_flag(_Atomic unsigned char *flag, int on) {
    unsigned char old = atomic_load_explicit(flag, memory_order_relaxed);
    if (old == on) return;
    note_change((const void *)flag, DY_INT(old));
    atomic_store_explicit(flag, (unsigned char)on, memory_order_release);
}

void dy_set_method_closure(_Atomic(D) *variable, D closure) {
    D old = atomic_load_explicit(variable, memory_order_relaxed);
    if (old == closure) return;
    note_change((const void *)variable, old);
    atomic_store_explicit(variable, closure, memory_order_release);
}

/* What was at ADDRESS, which holds NOW, when AT was current: the old value
 * of its first change after.  NOW is read first: a change is noted before
 * it is made. */
static D value_at(const void *address, D now, D at) {
    D key = DY_INT((intptr_t)address);
    for (D n = at;;) {
        DyVector *v = DY_PTR(n);
        D next = __atomic_load_n(&v->data[2], __ATOMIC_ACQUIRE);
        if (next == DY_FALSE) return now;
        if (v->data[0] == key) return v->data[1];
        n = next;
    }
}

static int attached_at(const DyNextStep *s, D at) {
    if (!s->flag) return 1;
    D now = DY_INT(atomic_load_explicit(s->flag, memory_order_acquire));
    return value_at((const void *)s->flag, now, at) != DY_INT(0);
}

/* The first of X's steps attached as of AT, or NULL */
static const DyNextStep *attached_step(const DyNextIndex *x, D at) {
    for (intptr_t i = 0; i < x->count; i++)
        if (attached_at(&x->steps[i], at)) return &x->steps[i];
    return NULL;
}

/* A compiled next method as it was at a place: env[0] is the step that
 * was attached first (DY_INT of its address), or DY_INT(0) if none was;
 * env[1] the step's method, or the generic function if none; env[2] the
 * next method after it, likewise resolved. */
static D resolved_next_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    DyFunction *c = DY_PTR(self);
    if (c->env[0] == DY_INT(0)) dy_no_applicable_method(c->env[1]);
    const DyNextStep *s = (const DyNextStep *)DY_INT_VALUE(c->env[0]);
    D object = c->env[1];
    dy_thread->next_method = c->env[2];
    if (s->entry) DY_TAIL_CALL_DIRECT(s->entry, object, a0, a1, a2, a3, argc);
    DY_TAIL_CALL_DIRECT(dy_entry(object), object, a0, a1, a2, a3, argc);
}

static D resolve_next(const DyNextIndex *x, D at) {
    const DyNextStep *s = attached_step(x, at);
    D object = x->generic, after = DY_FALSE;
    if (s) {
        object = s->object;
        if (s->closure)
            object = value_at((const void *)s->closure,
                              atomic_load_explicit(s->closure, memory_order_acquire), at);
        if (s->next && attached_step(next_steps(DY_OBJ(s->next)), at))
            after = dy_next_as_of(DY_OBJ(s->next), at);
    }
    D c = dy_make_closure(resolved_next_entry, 3);
    DyFunction *f = DY_PTR(c);
    f->env[0] = s ? DY_INT((intptr_t)s) : DY_INT(0);
    f->env[1] = object;
    f->env[2] = after;
    return c;
}

/* What was attached at a place never changes, though finding it means
 * walking every change since, so a next method is resolved as of a place
 * once: the place's fourth element is a list of #[next, resolved, rest],
 * which threads add to with no lock. */
D dy_next_as_of(D next, D at) {
    if (next == DY_FALSE || at == DY_FALSE
        || at == atomic_load_explicit(&dy_methods_now, memory_order_acquire))
        return next;
    const DyNextIndex *x = next_steps(next);
    if (!x) return next;
    _Atomic(D) *resolved = (_Atomic(D) *)&((DyVector *)DY_PTR(at))->data[3];
    for (D e = atomic_load_explicit(resolved, memory_order_acquire); e != DY_FALSE;
         e = ((DyVector *)DY_PTR(e))->data[2])
        if (((DyVector *)DY_PTR(e))->data[0] == next) return ((DyVector *)DY_PTR(e))->data[1];
    D r = resolve_next(x, at);
    D e = dy_make_vector(3, DY_FALSE);
    DyVector *v = DY_PTR(e);
    v->data[0] = next;
    v->data[1] = r;
    /* AT itself, kept on the stack, holds it where it was */
    resolved = (_Atomic(D) *)&((DyVector *)DY_PTR(at))->data[3];
    D old = atomic_load_explicit(resolved, memory_order_acquire);
    do v->data[2] = old;
    while (!atomic_compare_exchange_weak_explicit(resolved, &old, e, memory_order_release,
                                                  memory_order_acquire));
    return r;
}

/* The next method a kept or captured one holds in ENV[0], as of the place
 * in ENV[1].  Once resolved, it is kept in ENV[0], and ENV[1] is #f, so
 * the changes since need not be kept. */
static D settled_next(D *env) {
    D at = __atomic_load_n(&env[1], __ATOMIC_ACQUIRE);
    D next = __atomic_load_n(&env[0], __ATOMIC_RELAXED);
    if (at == DY_FALSE) return next;
    D resolved = dy_next_as_of(next, at);
    if (resolved != next) {
        __atomic_store_n(&env[0], resolved, __ATOMIC_RELAXED);
        __atomic_store_n(&env[1], DY_FALSE, __ATOMIC_RELEASE);
    }
    return resolved;
}

/* env[0] is the next method, env[1] the place it runs as of */
static D kept_next_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    DyFunction *c = DY_PTR(self);
    D next = settled_next(c->env);
    DY_TAIL_CALL(next, a0, a1, a2, a3, argc);
}

D dy_keep_next(D next, D at) {
    if (next == DY_FALSE || !next_steps(next)) return next;
    D c = dy_make_closure(kept_next_entry, 2);
    DyFunction *f = DY_PTR(c);
    f->env[0] = next;
    f->env[1] = at;
    return c;
}

/* env[0] is the next method, env[1] the place it runs as of, env[2] the
 * argument count, env[3..] the arguments. */
static D captured_next_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    DyFunction *c = DY_PTR(self);
    D next = settled_next(c->env);
    if (argc == 0) {
        argc = DY_INT_VALUE(c->env[2]);
        dy_reserve_arguments(argc);
        for (intptr_t i = 4; i < argc; i++) *dy_argument_slot(i) = c->env[3 + i];
        a0 = argc > 0 ? c->env[3] : 0;
        a1 = argc > 1 ? c->env[4] : 0;
        a2 = argc > 2 ? c->env[5] : 0;
        a3 = argc > 3 ? c->env[6] : 0;
    }
    DY_TAIL_CALL(next, a0, a1, a2, a3, argc);
}

D dy_capture_next(D next, D at, intptr_t argc, D a0, D a1, D a2, D a3) {
    size_t n = argc < 4 ? 4 : (size_t)argc;
    D c = dy_make_closure(captured_next_entry, 3 + n);
    DyFunction *f = DY_PTR(c);
    f->env[0] = next;
    f->env[1] = at;
    f->env[2] = DY_INT(argc);
    f->env[3] = a0; f->env[4] = a1; f->env[5] = a2; f->env[6] = a3;
    for (intptr_t i = 4; i < argc; i++) f->env[3 + i] = *dy_argument_slot(i);
    return c;
}

/* ---------------------------------------------------------- Instances */

D dy_make_instance(DyWrapper *wrapper) {
    DyInstance *x = dy_alloc(wrapper, DY_INSTANCE_BYTES(wrapper->size));
    for (uint32_t i = 0; i < wrapper->size; i++) x->slots[i] = DY_UNBOUND;
    return DY_OBJ(x);
}

D dy_find_keyword(D pairs, D keyword) {
    for (D l = pairs; l != DY_EMPTY; l = dy_tail(dy_tail(l)))
        if (dy_head(l) == keyword) return dy_head(dy_tail(l));
    return DY_UNSUPPLIED;
}

D dy_call_list(D f, D first, D list) {
    DY_CHECK_STACK();
    intptr_t n = 1;
    for (D l = list; l != DY_EMPTY; l = dy_tail(l)) n++;
    dy_reserve_arguments(n);
    D a[4] = { first, 0, 0, 0 };
    intptr_t i = 1;
    for (D l = list; l != DY_EMPTY; l = dy_tail(l), i++) {
        if (i < 4) a[i] = dy_head(l);
        else *dy_argument_slot(i) = dy_head(l);
    }
    dy_thread->next_method = DY_FALSE;
    return DY_CALL(f, a[0], a[1], a[2], a[3], n);
}

/* initialize's method on <object> (chapter 6: instance #key...): the
 * init arguments must be keyword/value pairs, of any keywords. */
static D default_initialize_entry(D self, D a0, D a1, D a2, D a3, intptr_t argc) {
    dy_check_keywords(self, argc, 1, a0, a1, a2, a3, NULL, 0);
    return a0;
}

DyFunction dy_default_initialize = { &dy_wrapper_method, default_initialize_entry,
                                     DY_FALSE, DY_FALSE, DY_FALSE, NULL };

/* ------------------------------------------- Slots define-slot may change */

static DySlotDescriptor *descriptor(D d) { return (DySlotDescriptor *)DY_PTR(d); }

/* Is the class A the class B or a subclass of it? */
static bool class_within(D a, D b) {
    return dy_wrapper_subtype(((DyClass *)DY_PTR(a))->instance_wrapper,
                              ((DyClass *)DY_PTR(b))->instance_wrapper);
}

static intptr_t slot_position(const D *slots, intptr_t n, D getter) {
    for (intptr_t i = 0; i < n; i++)
        if (descriptor(slots[i])->getter == getter) return i;
    return -1;
}

static D copy_slots(D work, intptr_t n) {
    D v = dy_make_vector((size_t)n, DY_FALSE);
    memcpy(DY_VECTOR_DATA(v), DY_VECTOR_DATA(work), (size_t)n * sizeof(D));
    return v;
}

D dy_combine_slots(const D *supers, intptr_t n, const D *own, intptr_t m) {
    intptr_t total = m;
    for (intptr_t i = 0; i < n; i++)
        if (supers[i] != DY_UNBOUND) total += DY_VECTOR_SIZE(supers[i]);
    D work = dy_make_vector((size_t)total, DY_FALSE);
    D *r = DY_VECTOR_DATA(work);
    intptr_t count = 0;
    for (intptr_t i = 0; i < n; i++) {
        if (supers[i] == DY_UNBOUND) continue;
        intptr_t size = DY_VECTOR_SIZE(supers[i]);
        const D *data = DY_VECTOR_DATA(supers[i]);
        for (intptr_t j = 0; j < size; j++) {
            D d = data[j], getter = descriptor(d)->getter;
            intptr_t at = slot_position(r, count, getter);
            if (at < 0) { r[count++] = d; continue; }
            if (slot_position(own, m, getter) >= 0) continue;   /* the class's own */
            D origin = descriptor(d)->owner, was = descriptor(r[at])->owner;
            if (origin != was && !class_within(was, origin) && class_within(origin, was))
                r[at] = d;
        }
    }
    for (intptr_t i = 0; i < m; i++) {
        intptr_t at = slot_position(r, count, descriptor(own[i])->getter);
        if (at >= 0) r[at] = own[i];
        else r[count++] = own[i];
    }
    return copy_slots(work, count);
}

D dy_reported_slots(D slots) {
    if (slots == DY_UNBOUND) return dy_make_vector(0, DY_FALSE);
    intptr_t n = DY_VECTOR_SIZE(slots), kept = 0;
    for (intptr_t i = 0; i < n; i++)
        if (!descriptor(DY_VECTOR_DATA(slots)[i])->hidden) kept++;
    D v = dy_make_vector((size_t)kept, DY_FALSE);
    D *out = DY_VECTOR_DATA(v), *in = DY_VECTOR_DATA(slots);
    for (intptr_t i = 0, k = 0; i < n; i++)
        if (!descriptor(in[i])->hidden) out[k++] = in[i];
    return v;
}

D dy_find_slot_descriptor(D slots, D getter) {
    if (slots == DY_UNBOUND) return DY_FALSE;
    intptr_t at = slot_position(DY_VECTOR_DATA(slots), DY_VECTOR_SIZE(slots), getter);
    return at < 0 ? DY_FALSE : DY_VECTOR_DATA(slots)[at];
}

/* SLOTS with D in the place of the one with its getter, or after the rest */
static D put_slot(D slots, D d) {
    if (slots == DY_UNBOUND) slots = dy_make_vector(0, DY_FALSE);
    intptr_t n = DY_VECTOR_SIZE(slots);
    intptr_t at = slot_position(DY_VECTOR_DATA(slots), n, descriptor(d)->getter);
    D v = dy_make_vector((size_t)(at < 0 ? n + 1 : n), DY_FALSE);
    memcpy(DY_VECTOR_DATA(v), DY_VECTOR_DATA(slots), (size_t)n * sizeof(D));
    DY_VECTOR_DATA(v)[at < 0 ? n : at] = d;
    return v;
}

/* The early instances (weak lists), and the counts of the define-slots
 * that may still run, with what changes them in other threads */
static pthread_mutex_t early_lock = PTHREAD_MUTEX_INITIALIZER;

/* While a define-slot gives the early instances of a class the value of a
 * slot (initialize_early), each copy made of one of them (in another
 * thread, or by an init function) is noted in COPIES_DURING, as
 * #[class, copy, source, state]: a copy made before its source was given
 * the value is marked (state #t) when the source is, and then given a
 * value of its own (state 0), as an instance made early is.  INITIALIZING
 * lists the classes whose early instances are being given a value, once
 * for each define-slot doing so.  Both with early_lock held; for a class,
 * kept till its last define-slot is done (dy_define_slot_done). */
static D initializing = DY_EMPTY;
static D copies_during = DY_EMPTY;

static bool initializing_p(D key) {
    for (D l = initializing; l != DY_EMPTY; l = dy_tail(l))
        if (dy_head(l) == key) return true;
    return false;
}

/* KEY's first entry in INITIALIZING removed, or, if ALL, every one, and
 * then, with none left, its copies noted */
static void done_initializing(D key, bool all) {
    D kept = DY_EMPTY;
    bool found = false;
    for (D l = initializing; l != DY_EMPTY; l = dy_tail(l))
        if (dy_head(l) != key || (found && !all)) kept = dy_pair(dy_head(l), kept);
        else found = true;
    initializing = kept;
    if (initializing_p(key)) return;
    kept = DY_EMPTY;
    for (D l = copies_during; l != DY_EMPTY; l = dy_tail(l))
        if (DY_VECTOR_DATA(dy_head(l))[0] != key) kept = dy_pair(dy_head(l), kept);
    copies_during = kept;
}

/* Give each instance of K made early, and alive, the initial value of the
 * slot D; the value is written with early_lock held, under which a copy
 * is made and noted at once (dy_copy_instance) */
static void initialize_early(const DyProgramClass *k, D d) {
    DY_CHECK_STACK();
    D key = DY_INT((intptr_t)k);
    pthread_mutex_lock(&early_lock);
    initializing = dy_pair(key, initializing);
    D todo = dy_weak_members(*k->early);
    pthread_mutex_unlock(&early_lock);
    while (todo != DY_EMPTY) {
        for (; todo != DY_EMPTY; todo = dy_tail(todo)) {
            DySlotDescriptor *s = descriptor(d);
            D value = s->init_function != DY_UNBOUND
                ? DY_CALL(s->init_function, 0, 0, 0, 0, 0) : s->init_value;
            if (value != DY_UNBOUND && s->type != DY_UNBOUND) dy_check_type(value, s->type);
            D x = dy_head(todo);
            pthread_mutex_lock(&early_lock);
            D *place = dy_instance_slot(x, (int32_t)s->number);
            if (place) *place = value;
            for (D l = copies_during; l != DY_EMPTY; l = dy_tail(l)) {
                D *e = DY_VECTOR_DATA(dy_head(l));
                if (e[0] == key && e[2] == x && e[3] == DY_FALSE) e[3] = DY_TRUE;
            }
            pthread_mutex_unlock(&early_lock);
        }
        pthread_mutex_lock(&early_lock);
        for (D l = copies_during; l != DY_EMPTY; l = dy_tail(l)) {
            D *e = DY_VECTOR_DATA(dy_head(l));
            if (e[0] == key && e[3] == DY_TRUE) {
                todo = dy_pair(e[1], todo);
                e[3] = DY_INT(0);
            }
        }
        pthread_mutex_unlock(&early_lock);
    }
    pthread_mutex_lock(&early_lock);
    done_initializing(key, false);
    pthread_mutex_unlock(&early_lock);
    /* The init function's first value alone (Bugs08 C16) */
    dy_thread->mv_count = 1;
}

/* A copy of the USED classes of OLD with room for ROOM, in scratch
 * memory: an init function or a check that signals leaves it to the
 * collector, where malloc'd memory would be lost */
static const DyProgramClass **class_array(const DyProgramClass **old, intptr_t used,
                                          intptr_t room) {
    const DyProgramClass **a = (const DyProgramClass **)dy_alloc_bytes((size_t)room * sizeof *a);
    if (used) memcpy(a, old, (size_t)used * sizeof *a);
    return a;
}

/* Append to QUEUE (of *SIZE, with room for *ROOM) the subclasses of K
 * defined so far, the most recently defined first */
static const DyProgramClass **queue_subclasses(const DyProgramClass **queue, intptr_t *size,
                                               intptr_t *room, const DyProgramClass *k) {
    intptr_t start = *size;
    for (intptr_t i = 0; i < k->subclass_count; i++) {
        const DyProgramClass *c = k->subclasses[i];
        if (!*c->ready) continue;
        if (*size == *room) {
            *room = *room * 2 + 8;
            queue = class_array(queue, *size, *room);
        }
        intptr_t j = (*size)++;
        while (j > start && *queue[j - 1]->ready < *c->ready) { queue[j] = queue[j - 1]; j--; }
        queue[j] = c;
    }
    return queue;
}

void dy_check_slot_owner(D class) {
    DyClass *c = DY_PTR(class);
    /* A sealed class is read-only too (chapter 11) */
    if (c->read_only || c->sealed) dy_error("define-slot: the class is read-only", class);
}

static void check_slot_below(const DyProgramClass *owner, D d);

void dy_check_define_slot(const DyProgramClass *owner, D d, const D *supers, intptr_t n) {
    D current = dy_find_slot_descriptor(dy_class_slots(owner->slots), descriptor(d)->getter);
    if (current != DY_FALSE && descriptor(current)->owner != owner->class)
        dy_check_slot_respecified(d, supers, n);
    check_slot_below(owner, d);
}

/* A class's slot descriptors are changed with this lock held: by a
 * define-slot, and by a define-class, which combines its superclasses'
 * (dy_combine_slots), until it is ready.  Threads may run them at once. */
static pthread_mutex_t slots_lock = PTHREAD_MUTEX_INITIALIZER;

void dy_lock_slots(void) { pthread_mutex_lock(&slots_lock); }
void dy_unlock_slots(void) { pthread_mutex_unlock(&slots_lock); }

/* What dy_define_class_slot checks of OWNER's subclasses, checked before
 * it changes anything, so that a define-slot refused changes nothing
 * (Bugs08 L1): the subclasses it would reach, as it walks them, that have
 * a slot of their own with the getter must respecify what D specifies */
static void check_slot_below(const DyProgramClass *owner, D d) {
    D getter = descriptor(d)->getter;
    dy_lock_slots();
    D replaced = dy_find_slot_descriptor(*owner->slots, getter);
    dy_unlock_slots();
    intptr_t size = 0, room = 0, next = 0, seen_size = 0;
    const DyProgramClass **queue = queue_subclasses(NULL, &size, &room, owner);
    intptr_t seen_room = room + 1;
    const DyProgramClass **seen = class_array(NULL, 0, seen_room);
    while (next < size) {
        const DyProgramClass *c = queue[next++];
        bool done = false;
        for (intptr_t i = 0; i < seen_size; i++) if (seen[i] == c) done = true;
        if (done) continue;
        if (seen_size == seen_room) {
            seen_room = seen_room * 2;
            seen = class_array(seen, seen_size, seen_room);
        }
        seen[seen_size++] = c;
        dy_lock_slots();
        D had = dy_find_slot_descriptor(*c->slots, getter);
        dy_unlock_slots();
        if (had != DY_FALSE && had != replaced) {
            if (descriptor(had)->owner == c->class) check_respecified(had, &d, 1);
            continue;
        }
        queue = queue_subclasses(queue, &size, &room, c);
    }
}

void dy_define_class_slot(const DyProgramClass *owner, D d) {
    dy_check_slot_owner(owner->class);
    D getter = descriptor(d)->getter;
    bool instance = descriptor(d)->kind == 0;
    /* The slot replaced, if any, which the subclasses that inherit it
     * share */
    dy_lock_slots();
    D replaced = dy_find_slot_descriptor(*owner->slots, getter);
    dy_set_class_slots(owner->slots, put_slot(*owner->slots, d));
    dy_unlock_slots();
    if (instance) initialize_early(owner, d);
    /* Every instance of the owner is given the slot (chapter 6): down
     * through the subclasses, breadth first, as far as each lacks a slot
     * with the getter or inherits the one replaced */
    intptr_t size = 0, room = 0, next = 0, seen_size = 0;
    const DyProgramClass **queue = queue_subclasses(NULL, &size, &room, owner);
    intptr_t seen_room = room + 1;
    const DyProgramClass **seen = class_array(NULL, 0, seen_room);
    while (next < size) {
        const DyProgramClass *c = queue[next++];
        bool done = false;
        for (intptr_t i = 0; i < seen_size; i++) if (seen[i] == c) done = true;
        if (done) continue;
        if (seen_size == seen_room) {
            seen_room = seen_room * 2;
            seen = class_array(seen, seen_size, seen_room);
        }
        seen[seen_size++] = c;
        dy_lock_slots();
        D slots = *c->slots;
        D had = dy_find_slot_descriptor(slots, getter);
        if (had != DY_FALSE && had != replaced) {
            dy_unlock_slots();
            /* The subclass's own redefinition must still respecify what
             * the new definition specifies */
            if (descriptor(had)->owner == c->class) check_respecified(had, &d, 1);
            continue;
        }
        dy_set_class_slots(c->slots, put_slot(slots, d));
        dy_unlock_slots();
        if (instance) initialize_early(c, d);
        queue = queue_subclasses(queue, &size, &room, c);
    }
}

void dy_note_early(D *early, D x) {
    pthread_mutex_lock(&early_lock);
    *early = dy_weak_add(*early, x);
    pthread_mutex_unlock(&early_lock);
}

/* As initialize_early: the value is computed for each instance, and
 * written with early_lock held */
void dy_initialize_early(D *early, D d) {
    DY_CHECK_STACK();
    pthread_mutex_lock(&early_lock);
    D todo = dy_weak_members(*early);
    pthread_mutex_unlock(&early_lock);
    DySlotDescriptor *s = descriptor(d);
    for (; todo != DY_EMPTY; todo = dy_tail(todo)) {
        D value = s->init_function != DY_UNBOUND
            ? DY_CALL(s->init_function, 0, 0, 0, 0, 0) : s->init_value;
        if (value != DY_UNBOUND && s->type != DY_UNBOUND) dy_check_type(value, s->type);
        pthread_mutex_lock(&early_lock);
        D *place = dy_instance_slot(dy_head(todo), (int32_t)s->number);
        if (place) *place = value;
        pthread_mutex_unlock(&early_lock);
    }
    /* The init function's first value alone (Bugs08 C16) */
    dy_thread->mv_count = 1;
}

void dy_end_early(D *early) {
    pthread_mutex_lock(&early_lock);
    dy_weak_drop(*early);
    *early = DY_EMPTY;
    pthread_mutex_unlock(&early_lock);
}

void dy_define_slot_done(const DyProgramClass *k) {
    pthread_mutex_lock(&early_lock);
    /* Atomic: dy_fill_slots reads it with no lock first */
    if (__atomic_sub_fetch(k->pending, 1, __ATOMIC_RELAXED) == 0) {
        dy_weak_drop(*k->early);
        *k->early = DY_EMPTY;
        /* Left by an init function that signalled, if any */
        done_initializing(DY_INT((intptr_t)k), true);
    }
    pthread_mutex_unlock(&early_lock);
}

/* -------------------------------------------- Slots of native objects */

/* The instance slots define-slot gives a built-in class (chapter 6) that
 * are those of objects that are not instances -- symbols, characters,
 * numbers, functions and the rest, which have no storage of their own.
 * Each slot's getter has a table of them, placed by the object's identity
 * (id?): a <simple-object-vector> of the count of places used, weak keys
 * (dy_weak_keys), and each place's strong key and value.  A place's value
 * is DY_UNBOUND while it is unused.  An object in the heap is held by the
 * weak keys only, its strong key DY_UNBOUND, so that its slot does not
 * keep it alive: when it dies its place is dead, and is dropped when the
 * table is next rebuilt.  Any other object -- an integer, a character, an
 * object outside the heap, or a number, which is id? to every number of
 * its value -- is its place's strong key.  An object's slot takes its
 * initial value when first read. */

static pthread_mutex_t native_lock = PTHREAD_MUTEX_INITIALIZER;

/* A hash of X: the same for objects id? to each other */
static size_t identity_hash(D x) {
    uint64_t h;
    if (DY_IS_INT(x)) h = (uint64_t)DY_INT_VALUE(x);
    else if (DY_IS_POINTER(x) && dy_number_p(x)) {
        /* Numbers of a value are one object (dy_identical) */
        double v = dy_float_value(x);
        memcpy(&h, &v, sizeof h);
    } else {
#ifdef DY_MPS
        h = (uint64_t)DY_INT_VALUE(dy_object_hash(x));
#else
        h = (uint64_t)x;
#endif
    }
    return (size_t)((h * 0x9E3779B97F4A7C15u) >> 16);
}

static intptr_t native_capacity(D table) { return (DY_VECTOR_SIZE(table) - 2) / 2; }

/* Place I of TABLE: its strong key, then its value */
static D *native_place(D table, intptr_t i) { return &DY_VECTOR_DATA(table)[2 + 2 * i]; }

/* Is X held by the weak keys? */
static bool weakly_held(D x) { return dy_in_heap(x) && !dy_number_p(x); }

/* The key of the used place P, I of TABLE: 0 if its object has died */
static D native_key(D table, intptr_t i, D *p) {
    return p[0] != DY_UNBOUND ? p[0] : dy_weak_key(DY_VECTOR_DATA(table)[1], i);
}

/* The index in TABLE of X's place, or of the unused one where it would go */
static intptr_t native_find(D table, D x) {
    intptr_t capacity = native_capacity(table);
    for (intptr_t i = (intptr_t)(identity_hash(x) & (size_t)(capacity - 1));;
         i = (i + 1) & (capacity - 1)) {
        D *p = native_place(table, i);
        if (p[1] == DY_UNBOUND) return i;
        D key = native_key(table, i, p);
        if (key && dy_identical(key, x)) return i;
    }
}

static D make_native_table(intptr_t capacity) {
    D keys = dy_weak_keys(capacity);
    D table = dy_make_vector((size_t)(2 + 2 * capacity), DY_UNBOUND);
    DY_VECTOR_DATA(table)[0] = DY_INT(0);
    DY_VECTOR_DATA(table)[1] = keys;
    return table;
}

/* X in place I of TABLE, unused, with VALUE */
static void native_fill(D table, intptr_t i, D x, D value) {
    D *p = native_place(table, i);
    if (weakly_held(x)) dy_set_weak_key(DY_VECTOR_DATA(table)[1], i, x);
    else p[0] = x;
    p[1] = value;
    D *count = &DY_VECTOR_DATA(table)[0];
    *count = DY_INT(DY_INT_VALUE(*count) + 1);
}

/* The capacity of the table that takes OLD's place when it is half
 * used: twice OLD's if the places whose objects are alive fill more than
 * a quarter of it */
static intptr_t rebuilt_capacity(D old) {
    intptr_t capacity = native_capacity(old);
    intptr_t alive = 0;
    for (intptr_t i = 0; i < capacity; i++) {
        D *p = native_place(old, i);
        if (p[1] != DY_UNBOUND && native_key(old, i, p)) alive++;
    }
    return (alive + 1) * 4 > capacity ? capacity * 2 : capacity;
}

/* OLD's places whose objects are alive, into NEW, which is empty */
static void move_native_table(D old, D new) {
    intptr_t capacity = native_capacity(old);
    for (intptr_t i = 0; i < capacity; i++) {
        D *p = native_place(old, i);
        if (p[1] == DY_UNBOUND) continue;
        D key = native_key(old, i, p);  /* on the stack: alive while it moves */
        if (key) native_fill(new, native_find(new, key), key, p[1]);
    }
    dy_weak_keys_drop(DY_VECTOR_DATA(old)[1]);
}

/* *TABLE with X's value VALUE.  A table is made with NATIVE_LOCK free:
 * making one may signal "out of memory", which a handler may catch, and
 * the lock must not stay held then (as intern, string.c).  Another thread
 * may have changed *TABLE meanwhile, so what it needs is looked at again
 * once the lock is held. */
static void native_put(D *table, D x, D value) {
    D fresh = DY_UNBOUND;
    for (;;) {
        intptr_t capacity = 8;
        pthread_mutex_lock(&native_lock);
        if (*table != DY_UNBOUND) {
            intptr_t i = native_find(*table, x);
            D *p = native_place(*table, i);
            bool used = p[1] != DY_UNBOUND;
            /* A new place: the dead dropped first if the table is half used */
            bool room = (DY_INT_VALUE(DY_VECTOR_DATA(*table)[0]) + 1) * 2
                            <= native_capacity(*table);
            if (used) p[1] = value;
            else if (room) native_fill(*table, i, x, value);
            if (used || room) {
                pthread_mutex_unlock(&native_lock);
                return;
            }
            capacity = rebuilt_capacity(*table);
        }
        if (fresh != DY_UNBOUND && native_capacity(fresh) >= capacity) {
            if (*table != DY_UNBOUND) move_native_table(*table, fresh);
            *table = fresh;
            native_fill(fresh, native_find(fresh, x), x, value);
            pthread_mutex_unlock(&native_lock);
            return;
        }
        pthread_mutex_unlock(&native_lock);
        fresh = make_native_table(capacity);
    }
}

/* X's place in *TABLE: true, with its value in *VALUE, if X has one */
static bool native_get(D *table, D x, D *value) {
    pthread_mutex_lock(&native_lock);
    bool found = false;
    if (*table != DY_UNBOUND) {
        D *p = native_place(*table, native_find(*table, x));
        if (p[1] != DY_UNBOUND) {
            *value = p[1];
            found = true;
        }
    }
    pthread_mutex_unlock(&native_lock);
    return found;
}

D dy_native_slot(D *table, D x, D d) {
    DY_CHECK_STACK();
    D value;
    if (native_get(table, x, &value)) return value;
    DySlotDescriptor *s = descriptor(d);
    value = s->init_function != DY_UNBOUND ? DY_CALL(s->init_function, 0, 0, 0, 0, 0)
                                           : s->init_value;
    /* The init function's first value alone: the getter and slot-value
     * answer one (Bugs08 C16) */
    dy_thread->mv_count = 1;
    if (value != DY_UNBOUND && s->type != DY_UNBOUND) dy_check_type(value, s->type);
    /* The init-function may have given X the slot already */
    D had;
    if (native_get(table, x, &had)) return had;
    if (value == DY_UNBOUND) return value;
    native_put(table, x, value);
    return value;
}

void dy_set_native_slot(D *table, D x, D value) {
    native_put(table, x, value);
}

bool dy_native_slot_initialized(D *table, D x, D d) {
    D value;
    if (native_get(table, x, &value)) return value != DY_UNBOUND;
    DySlotDescriptor *s = descriptor(d);
    return s->init_function != DY_UNBOUND || s->init_value != DY_UNBOUND;
}

/* The slot whose storage D, one of K's slots, initializes: D, or for a
 * virtual slot the one it keeps; NULL if none */
static DySlotDescriptor *storage_of(const DyProgramClass *k, D d) {
    DySlotDescriptor *s = descriptor(d);
    if (s->kind != 4) return s;
    for (intptr_t i = 0; i < k->storage_count; i++)
        if (descriptor(k->storage[i])->getter == s->getter) return descriptor(k->storage[i]);
    return NULL;
}

/* As the interpreter makes an instance: the required init-keywords first,
 * then each slot in order, then the keywords nothing takes */
D dy_fill_slots(D x, const DyProgramClass *k, D self, intptr_t argc, D a0, D a1,
                D a2, D a3) {
    DY_CHECK_STACK();
    D slots = dy_class_slots(k->slots);
    intptr_t n = DY_VECTOR_SIZE(slots);
    dy_check_keywords(self, argc, 1, a0, a1, a2, a3, NULL, 0);
    D keys = dy_collect_arguments(argc, 1, a0, a1, a2, a3);
    for (intptr_t i = 0; i < n; i++) {
        DySlotDescriptor *s = storage_of(k, DY_VECTOR_DATA(slots)[i]);
        if (s && s->kind == 0 && s->required
            && dy_find_keyword(keys, s->init_keyword) == DY_UNSUPPLIED)
            dy_error("make: the required init-keyword is missing", s->init_keyword);
    }
    for (intptr_t i = 0; i < n; i++) {
        DySlotDescriptor *s = storage_of(k, DY_VECTOR_DATA(slots)[i]);
        if (!s || s->kind != 0) continue;
        D v = s->init_keyword != DY_FALSE ? dy_find_keyword(keys, s->init_keyword) : DY_UNSUPPLIED;
        if (v == DY_UNSUPPLIED)
            v = s->init_function != DY_UNBOUND ? DY_CALL(s->init_function, 0, 0, 0, 0, 0)
                                               : s->init_value;
        if (v == DY_UNBOUND) continue;
        if (s->type != DY_UNBOUND) dy_check_type(v, s->type);
        D *place = dy_instance_slot(x, (int32_t)s->number);
        if (place) *place = v;
    }
    bool any = k->any_keys;
    for (intptr_t i = 0; !any && i < k->any_flag_count; i++) any = *k->any_flags[i];
    if (!any) {
        D accepted = dy_make_vector((size_t)(n + k->init_key_count), DY_FALSE);
        D *names = DY_VECTOR_DATA(accepted);
        intptr_t count = 0;
        for (intptr_t i = 0; i < n; i++) {
            DySlotDescriptor *s = storage_of(k, DY_VECTOR_DATA(slots)[i]);
            if (s && s->init_keyword != DY_FALSE) names[count++] = s->init_keyword;
        }
        for (intptr_t i = 0; i < k->init_key_count; i++)
            if (!k->init_key_flags || !k->init_key_flags[i] || *k->init_key_flags[i])
                names[count++] = k->init_keys[i];
        /* From KEYS: the init functions may have reused the argument area */
        dy_check_keyword_list(self, keys, names, (size_t)count);
    }
    if (__atomic_load_n(k->pending, __ATOMIC_RELAXED) > 0) {
        pthread_mutex_lock(&early_lock);
        if (*k->pending > 0) {
            *k->early = dy_weak_add(*k->early, x);
            /* For a copy of X (dy_copy_instance, which reads it with no
             * lock) */
            DyClass *c = DY_PTR(dy_object_class(x));
            if (c == DY_PTR(k->class)) __atomic_store_n(&c->program, k, __ATOMIC_RELEASE);
        }
        pthread_mutex_unlock(&early_lock);
    }
    return keys;
}

D dy_copy_instance(D x) {
    DyWrapper *w = dy_wrapper_of(x);
    DyInstance *copy = dy_alloc(w, DY_INSTANCE_BYTES(w->size));
    size_t bytes = sizeof(DyInstance) + w->size * sizeof(D);
    const DyProgramClass *k =
        __atomic_load_n(&((DyClass *)DY_PTR(dy_object_class(x)))->program, __ATOMIC_ACQUIRE);
    if (!k || __atomic_load_n(k->pending, __ATOMIC_RELAXED) == 0) {
        memcpy(copy, DY_PTR(x), bytes);
        return DY_OBJ(copy);
    }
    pthread_mutex_lock(&early_lock);
    memcpy(copy, DY_PTR(x), bytes);
    if (*k->pending > 0) {
        *k->early = dy_weak_add(*k->early, DY_OBJ(copy));
        D key = DY_INT((intptr_t)k);
        if (initializing_p(key)) {
            D e = dy_make_vector(4, DY_FALSE);
            D *data = DY_VECTOR_DATA(e);
            data[0] = key;
            data[1] = DY_OBJ(copy);
            data[2] = x;
            copies_during = dy_pair(e, copies_during);
        }
    }
    pthread_mutex_unlock(&early_lock);
    return DY_OBJ(copy);
}
