/* Copyright 2026 Blake McBride.  See ../../LICENSE.
 *
 * Strings, symbols and keywords.
 *
 * Symbols and keywords are not case sensitive, but keep the case of their
 * first spelling (chapter 15).  Each kind has one table, an open-addressed
 * hash table keyed by the name folded to lower case, holding every symbol
 * (keyword) that exists: the program's own, which the compiler emits as
 * static objects and dy_init interns, and those made at run time by as.
 * A mutex guards each table, so any thread may intern.
 */

#include "dylan.h"
#include <stdlib.h>
#include <string.h>
#include <stdatomic.h>

D dy_make_byte_string(const char *bytes, size_t size) {
    if (size > (size_t)DY_INT_MAX) dy_error("out of memory", 0);
    DyByteString *s = dy_alloc_atomic_sized(&dy_wrapper_byte_string,
                                            sizeof(DyByteString) + size + 1, DY_INT(size));
    memcpy(s->data, bytes, size);
    s->data[size] = '\0';
    return DY_OBJ(s);
}

D dy_make_c_string(const char *s) { return dy_make_byte_string(s, strlen(s)); }

D dy_make_unicode_string(const uint32_t *chars, size_t size) {
    if (size > (size_t)DY_INT_MAX / 4) dy_error("out of memory", 0);
    DyUnicodeString *s = dy_alloc_atomic_sized(&dy_wrapper_unicode_string,
                                               sizeof(DyUnicodeString) + size * 4,
                                               DY_INT(size));
    memcpy(s->data, chars, size * 4);
    return DY_OBJ(s);
}

D dy_make_string_from_utf8(const char *bytes, size_t size) {
    uint32_t *chars = malloc((size ? size : 1) * sizeof(uint32_t));
    if (!chars) dy_error("out of memory", 0);
    const unsigned char *b = (const unsigned char *)bytes;
    size_t n = 0;
    bool wide = false;
    for (size_t i = 0; i < size; ) {
        uint32_t c = b[i];
        /* the continuation bytes a lead byte says follow */
        size_t more = c >= 0xF8 ? 0 : c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : c >= 0xC0 ? 1 : 0;
        bool ok = more > 0 && i + more < size;
        uint32_t v = c & (0x3F >> more);
        for (size_t k = 1; ok && k <= more; k++) {
            if ((b[i + k] & 0xC0) != 0x80) ok = false;
            else v = (v << 6) | (b[i + k] & 0x3F);
        }
        if (ok) { c = v; i += more + 1; }
        else i++;
        if (c > 0xFF) wide = true;
        chars[n++] = c;
    }
    D string;
    if (wide) {
        string = dy_make_unicode_string(chars, n);
    } else {
        char *narrow = malloc(n ? n : 1);
        if (!narrow) dy_error("out of memory", 0);
        for (size_t i = 0; i < n; i++) narrow[i] = (char)chars[i];
        string = dy_make_byte_string(narrow, n);
        free(narrow);
    }
    free(chars);
    return string;
}

/* ------------------------------------------------------------ Symbols */

/* The case of a character, as Common Lisp's char-downcase and
 * char-upcase give it, from the interactive implementation's own tables
 * (casemap.h, made by runtime/casemap.lisp), not the C library's, which
 * depend on the host. */
#include "casemap.h"

static uint32_t case_lookup(const uint32_t table[][2], size_t n, uint32_t c) {
    size_t low = 0, high = n;
    while (low < high) {
        size_t mid = low + (high - low) / 2;
        if (table[mid][0] == c) return table[mid][1];
        if (table[mid][0] < c) low = mid + 1; else high = mid;
    }
    return c;
}

uint32_t dy_char_downcase(uint32_t c) {
    if (c < 0x80) return (c >= 'A' && c <= 'Z') ? c + ('a' - 'A') : c;
    return case_lookup(dy_downcase_table,
                       sizeof dy_downcase_table / sizeof dy_downcase_table[0], c);
}

uint32_t dy_char_upcase(uint32_t c) {
    if (c < 0x80) return (c >= 'a' && c <= 'z') ? c - ('a' - 'A') : c;
    return case_lookup(dy_upcase_table,
                       sizeof dy_upcase_table / sizeof dy_upcase_table[0], c);
}

/* A name to look up: the characters of a <byte-string> or of a
 * <unicode-string>, or bytes from C. */
typedef struct {
    const unsigned char *narrow;       /* or NULL, and then WIDE           */
    const uint32_t *wide;
    size_t size;
} Name;

static Name name_of(D string) {
    Name n = { NULL, NULL, (size_t)DY_INT_VALUE(((DyByteString *)DY_PTR(string))->size) };
    if (dy_kind_p(string, DY_KIND_BYTE_STRING))
        n.narrow = (const unsigned char *)((DyByteString *)DY_PTR(string))->data;
    else
        n.wide = ((DyUnicodeString *)DY_PTR(string))->data;
    return n;
}

static inline uint32_t name_char(const Name *n, size_t i) {
    return n->narrow ? n->narrow[i] : n->wide[i];
}

static uint64_t name_hash(const Name *n) {
    uint64_t h = 14695981039346656037u;            /* FNV-1a */
    for (size_t i = 0; i < n->size; i++) {
        h ^= dy_char_downcase(name_char(n, i));
        h *= 1099511628211u;
    }
    return h ? h : 1;
}

static bool same_name(const DySymbol *symbol, const Name *n) {
    Name m = name_of(symbol->name);
    if (m.size != n->size) return false;
    for (size_t i = 0; i < n->size; i++)
        if (dy_char_downcase(name_char(&m, i)) != dy_char_downcase(name_char(n, i)))
            return false;
    return true;
}

typedef struct {
    DySymbol **entries;                /* NULL where empty               */
    size_t capacity;                   /* a power of two                 */
    size_t count;
    pthread_mutex_t lock;
    DyWrapper *wrapper;
} SymbolTable;

static SymbolTable symbols = { NULL, 0, 0, PTHREAD_MUTEX_INITIALIZER, &dy_wrapper_symbol };
static SymbolTable keywords = { NULL, 0, 0, PTHREAD_MUTEX_INITIALIZER, &dy_wrapper_keyword };

static void table_insert(SymbolTable *t, DySymbol *symbol) {
    size_t mask = t->capacity - 1;
    size_t i = symbol->hash & mask;
    while (t->entries[i]) i = (i + 1) & mask;
    t->entries[i] = symbol;
    t->count++;
}

/* The capacity T needs to take one more symbol: 0 if it has the room */
static size_t table_wants(const SymbolTable *t) {
    if ((t->count + 1) * 2 <= t->capacity) return 0;
    return t->capacity ? t->capacity * 2 : 256;
}

/* Empty entries for a table of CAPACITY.  A root: the table holds every
 * symbol.  Exact, so that the collector may move them, and updates the
 * table when it does.  With Boehm's collector a large one may be refused
 * as the error "out of memory" (dy_boehm_cannot_allocate). */
static DySymbol **table_entries(size_t capacity) {
    DySymbol **entries = dy_alloc_exact_root(capacity * sizeof(DySymbol *));
    memset(entries, 0, capacity * sizeof(DySymbol *));
    return entries;
}

/* T's symbols in ENTRIES, empty and of CAPACITY, which become T's */
static void table_grow(SymbolTable *t, DySymbol **entries, size_t capacity) {
    DySymbol **old = t->entries;
    size_t old_capacity = t->capacity;
    t->entries = entries;
    t->capacity = capacity;
    t->count = 0;
    for (size_t i = 0; i < old_capacity; i++)
        if (old[i]) table_insert(t, old[i]);
    if (old) dy_free_root(old);
}

/* The symbol named N in T, or NULL.  T must be locked. */
static DySymbol *table_find(SymbolTable *t, const Name *n, uint64_t hash) {
    if (!t->capacity) return NULL;
    size_t mask = t->capacity - 1;
    for (size_t i = hash & mask; t->entries[i]; i = (i + 1) & mask) {
        DySymbol *s = t->entries[i];
        if (s->hash == hash && same_name(s, n)) return s;
    }
    return NULL;
}

/* For the program's own symbols, when it starts: no handler is there to
 * catch an error with T locked. */
static void table_add(SymbolTable *t, DySymbol *symbol) {
    size_t capacity = table_wants(t);
    if (capacity) table_grow(t, table_entries(capacity), capacity);
    table_insert(t, symbol);
}

/* A new string of N's characters: a <byte-string> if each fits in a
 * byte, else a <unicode-string>.  They are copied out before anything is
 * allocated, so that N may be in a string the collector could move. */
static D copy_name(const Name *n) {
    bool wide = false;
    for (size_t i = 0; i < n->size && !wide; i++) wide = name_char(n, i) > 0xFF;
    D string;
    if (wide) {
        uint32_t *chars = malloc((n->size ? n->size : 1) * sizeof(uint32_t));
        if (!chars) dy_error("out of memory", 0);
        memcpy(chars, n->wide, n->size * sizeof(uint32_t));
        string = dy_make_unicode_string(chars, n->size);
        free(chars);
    } else {
        char *bytes = malloc(n->size ? n->size : 1);
        if (!bytes) dy_error("out of memory", 0);
        for (size_t i = 0; i < n->size; i++) bytes[i] = (char)name_char(n, i);
        string = dy_make_byte_string(bytes, n->size);
        free(bytes);
    }
    return string;
}

/* The program's top-level forms begun so far.  A static symbol whose form
 * is later has not been read yet, as it were, in the read-eval-print
 * loop: the program has it, so that it is the one symbol of its name, but
 * as, finding it, makes it then, with as's spelling. */
static _Atomic intptr_t forms_begun;

void dy_symbols_through(intptr_t form) {
    atomic_store_explicit(&forms_begun, form, memory_order_release);
}

/* Must the symbol S, found by as, take its spelling from as's name? */
static bool respelled(const DySymbol *s, bool as) {
    return as && s->form > atomic_load_explicit(&forms_begun, memory_order_acquire);
}

/* AS: for as, which makes a symbol not yet read with its own spelling.
 * The name, the symbol and a larger table are made with the table
 * unlocked: making them may signal "out of memory", which a handler may
 * catch, and the table must not stay locked then.  Another thread may
 * have made the symbol meanwhile, which is then the one, or have made the
 * table larger. */
static D intern(SymbolTable *t, const Name *n, bool as) {
    uint64_t hash = name_hash(n);
    pthread_mutex_lock(&t->lock);
    DySymbol *s = table_find(t, n, hash);
    bool found = s != NULL, respell = found && respelled(s, as);
    pthread_mutex_unlock(&t->lock);
    if (found && !respell) return DY_OBJ(s);
    /* N's characters are copied before anything is allocated (copy_name);
     * after that N may have moved, and the copy is looked up. */
    D string = copy_name(n);
    DySymbol *made = found ? NULL : dy_alloc(t->wrapper, sizeof(DySymbol));
    Name copy = name_of(string);
    DySymbol **larger = NULL;
    size_t capacity = 0;
    for (;;) {
        pthread_mutex_lock(&t->lock);
        s = table_find(t, &copy, hash);
        size_t wanted = s ? 0 : table_wants(t);
        if (wanted <= capacity) break;
        pthread_mutex_unlock(&t->lock);
        if (larger) dy_free_root(larger);
        larger = NULL;
        capacity = 0;
        larger = table_entries(wanted);
        capacity = wanted;
    }
    if (!s) {
        /* (Not found before either: symbols are never dropped.) */
        made->name = string;
        made->hash = hash;
        made->form = 0;
        if (table_wants(t)) {
            table_grow(t, larger, capacity);
            larger = NULL;
        }
        table_insert(t, made);          /* its root, or the end */
        s = made;
    } else if (respelled(s, as)) {
        s->name = string;
        s->form = 0;
    }
    pthread_mutex_unlock(&t->lock);
    if (larger) dy_free_root(larger);
    return DY_OBJ(s);
}

/* NAME, SIZE bytes, holds the characters of the first 256 code points */
D dy_intern_symbol(const char *name, size_t size) {
    Name n = { (const unsigned char *)name, NULL, size };
    return intern(&symbols, &n, false);
}

/* The symbol named NAME, SIZE bytes as for dy_intern_symbol, if there is
 * one yet; else #f */
D dy_find_symbol(const char *name, size_t size) {
    Name n = { (const unsigned char *)name, NULL, size };
    uint64_t hash = name_hash(&n);
    pthread_mutex_lock(&symbols.lock);
    DySymbol *s = table_find(&symbols, &n, hash);
    pthread_mutex_unlock(&symbols.lock);
    return s ? DY_OBJ(s) : DY_FALSE;
}

D dy_intern_keyword(const char *name, size_t size) {
    Name n = { (const unsigned char *)name, NULL, size };
    return intern(&keywords, &n, false);
}

/* STRING is a <byte-string> or a <unicode-string>.  AS: for as. */
D dy_intern_symbol_string(D string, bool as) {
    Name n = name_of(string);
    return intern(&symbols, &n, as);
}

D dy_intern_keyword_string(D string, bool as) {
    Name n = name_of(string);
    return intern(&keywords, &n, as);
}

/* A new string of the name of SYMBOL, a symbol or keyword */
D dy_symbol_name(D symbol) {
    Name n = name_of(((DySymbol *)DY_PTR(symbol))->name);
    return copy_name(&n);
}

/* The name of SYMBOL as UTF-8, in memory of the collector's.  A NUL
 * character of the name is the two bytes C0 80, as the compiler writes
 * it, so that the C string is not cut there: dy_make_string_from_utf8
 * reads them as the one character. */
const char *dy_symbol_utf8(D symbol) {
    char *buffer = NULL;
    size_t size = 0;
    FILE *out = open_memstream(&buffer, &size);
    dy_put_string(out, ((DySymbol *)DY_PTR(symbol))->name);
    fclose(out);
    size_t nuls = 0;
    for (size_t i = 0; i < size; i++) if (buffer[i] == 0) nuls++;
    char *text = dy_alloc_bytes(size + nuls + 1), *to = text;
    for (size_t i = 0; i < size; i++) {
        if (buffer[i] == 0) { *to++ = (char)0xC0; *to++ = (char)0x80; }
        else *to++ = buffer[i];
    }
    *to = 0;
    free(buffer);
    return text;
}

void dy_intern_static_symbols(void) {
    for (size_t i = 0; i < dy_static_symbol_count; i++) {
        DySymbol *s = dy_static_symbols[i];
        SymbolTable *t = s->wrapper == &dy_wrapper_keyword ? &keywords : &symbols;
        Name n = name_of(s->name);
        s->hash = name_hash(&n);
        pthread_mutex_lock(&t->lock);
        if (table_find(t, &n, s->hash))
            dy_error("the compiler emitted a symbol twice", DY_OBJ(s));
        table_add(t, s);
        pthread_mutex_unlock(&t->lock);
    }
}
