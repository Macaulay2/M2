#include "exptable.h"
#include "interface/m2-mem.h"
#include <assert.h>
#include <limits.h>
#include <string.h>

/* Preserve Table_new's bucket numbers and original order. A secondary
   index can only remove comparisons from a primary chain. */
enum { page_size = 128, block_size = 64, wide_key = 32 };

typedef struct {
  unsigned count, capacity;
  unsigned slots[];
} Index;

typedef struct {
  const int *key;
  union {
    long value;
    Index *index; /* Only for a sentinel with a null key. */
  } data;
  unsigned next, subnext;
} Entry;

struct exponent_table {
  int nvars, size, length;
  unsigned used, capacity;
  Entry **blocks;
  unsigned *pages[];
};

static inline unsigned original(const exponent_table *t, const int *v)
{
  unsigned h = 0;
  for (int i = 0; i < t->nvars; ++i) h += (unsigned)v[i] << 3;
  return h % t->size;
}

static inline unsigned secondary(const exponent_table *t, const int *v)
{
  /* Weight every coordinate, including the component. Equal total
     degrees otherwise give the same primary hash. */
  unsigned h = 0;
  for (int i = 0; i < t->nvars; ++i) {
    unsigned w = (i + 1u) * 0x9e3779b9u;
    h += (unsigned)v[i] * (w ^ (w >> 16));
  }
  return h ^ (h >> 16);
}

/* A second full hash is expensive on wide vectors. Keep short chains
   linear for longer when comparisons can often reject the first word. */
static inline unsigned threshold(const exponent_table *t)
{
  return t->nvars >= wide_key ? 16 : 8;
}

static inline int equal(const exponent_table *t, const int *a, const int *b)
{
  if (t->nvars >= wide_key)
    return a[0] == b[0] && !memcmp(a, b, t->nvars * sizeof(int));
  for (int i = 0; i < t->nvars; ++i)
    if (a[i] != b[i]) return 0;
  return 1;
}

exponent_table *exponent_table_new(int hint, int nvars)
{
  /* Match Table_new exactly. The order of Table_toArray affects the
     subsequent sort in Matrix::monomials. */
  static const int primes[] = {
      509, 509, 1021, 2053, 4093, 8191, 16381, 32771, 65521, INT_MAX};
  assert(hint >= 0);
  int i = 1;
  while (primes[i] < hint) ++i;
  int size = primes[i - 1];
  int np = (size + page_size - 1) / page_size;
  exponent_table *t = (void *)getmem_clear(sizeof(*t) + np * sizeof(unsigned *));
  t->nvars = nvars;
  t->size = size;
  return t;
}

/* Links are one-based identifiers. Only the directory of blocks moves.
   At most one extra sentinel for every nine keys, so unsigned suffices
   for all tables whose length is representable by the int API. */
static inline Entry *entry(const exponent_table *t, unsigned id)
{
  --id;
  return t->blocks[id / block_size] + id % block_size;
}

static unsigned allocate_entry(exponent_table *t)
{
  if (t->used % block_size == 0) {
    unsigned n = t->used / block_size;
    if (n == t->capacity) {
      t->capacity = n ? 2 * n : 4;
      Entry **blocks = (void *)getmem_clear(t->capacity * sizeof(Entry *));
      if (n) {
        memcpy(blocks, t->blocks, n * sizeof(Entry *));
        freemem(t->blocks);
      }
      t->blocks = blocks;
    }
    t->blocks[n] = (void *)getmem_clear(block_size * sizeof(Entry));
  }
  return ++t->used;
}

static inline void add(exponent_table *t, Index *b, unsigned hash, unsigned id)
{
  unsigned *slot = &b->slots[hash & (b->capacity - 1)];
  entry(t, id)->subnext = *slot;
  *slot = id;
  ++b->count;
}

/* Rebuild oldest first. Even if the second hash is constant, the search
   examines keys in precisely the same order as before refinement. */
static Index *refine(exponent_table *t, unsigned *link, Index *prior)
{
  if (!prior) {
    unsigned id = allocate_entry(t);
    entry(t, id)->next = *link;
    *link = id;
  }
  Entry *root = entry(t, *link);
  unsigned capacity = prior ? 2 * prior->capacity : 2 * threshold(t);
  Index *b = (void *)getmem_atomic_clear(sizeof(*b) + capacity * sizeof(unsigned));
  b->capacity = capacity;
  unsigned rev = 0;
  for (unsigned j = root->next; j;) {
    Entry *p = entry(t, j);
    p->subnext = rev;
    rev = j;
    j = p->next;
  }
  while (rev) {
    unsigned j = rev;
    Entry *p = entry(t, j);
    rev = p->subnext;
    add(t, b, secondary(t, p->key), j);
  }
  root->data.index = b;
  if (prior) freemem(prior);
  return b;
}

/* Until promotion, the head can use its spare link as a bit set of
   first coordinates modulo 32. A missing bit rules out the entire chain. */
static inline unsigned first_bit(const exponent_table *t, const int *v)
{
  return 1u << (t->nvars ? (unsigned)v[0] & 31u : 0);
}

static inline long lookup(exponent_table *t, const int *v, long value, int put)
{
  assert(v);
  unsigned i = original(t, v);
  unsigned **page = &t->pages[i / page_size];
  if (!*page) {
    if (!put) return 0;
    *page = (void *)getmem_atomic_clear(page_size * sizeof(unsigned));
  }
  unsigned *link = &(*page)[i % page_size];
  Entry *head = *link ? entry(t, *link) : NULL;
  Index *b = head && !head->key ? head->data.index : NULL;
  if (!put && !b && head && !(head->subnext & first_bit(t, v))) return 0;
  unsigned h = b ? secondary(t, v) : 0;
  unsigned j = b ? b->slots[h & (b->capacity - 1)] : *link;
  unsigned steps = 0;
  while (j) {
    Entry *p = entry(t, j);
    ++steps;
    if (equal(t, p->key, v)) {
      long old = p->data.value;
      if (put) p->data.value = value;
      return old;
    }
    j = b ? p->subnext : p->next;
  }
  if (!put) return 0;
  if ((!b && steps == threshold(t)) || (b && b->count == b->capacity)) {
    if (!b) h = secondary(t, v);
    b = refine(t, link, b);
  }
  assert(t->length < INT_MAX);
  unsigned id = allocate_entry(t);
  Entry *p = entry(t, id);
  p->key = v;
  p->data.value = value;
  unsigned *chain = b ? &entry(t, *link)->next : link;
  p->next = *chain;
  *chain = id;
  if (b) add(t, b, h, id);
  else p->subnext = first_bit(t, v) | (head ? head->subnext : 0);
  ++t->length;
  return 0;
}

long exponent_table_get(exponent_table *t, const exponent v)
{
  return lookup(t, v, 0, 0);
}

long exponent_table_put(exponent_table *t, const exponent v, long value)
{
  return lookup(t, v, value, 1);
}

int exponent_table_length(exponent_table *t) { return t->length; }

const void **exponent_table_to_array(exponent_table *t)
{
  const void **a = (void *)getmem((2 * (size_t)t->length + 1) * sizeof(void *));
  size_t k = 0;
  for (int i = 0; i * page_size < t->size; ++i) {
    unsigned *page = t->pages[i];
    if (!page) continue;
    for (int j = 0; j < page_size; ++j) {
      unsigned id = page[j];
      while (id) {
        Entry *p = entry(t, id);
        if (p->key) {
          a[k++] = p->key;
          a[k++] = (void *)p->data.value;
        }
        id = p->next;
      }
    }
  }
  a[k] = NULL;
  return a;
}

void exponent_table_free(exponent_table **pt)
{
  exponent_table *t = *pt;
  for (unsigned i = 0; i < t->used; i += block_size) {
    Entry *block = t->blocks[i / block_size];
    for (unsigned j = 0; j < block_size && i + j < t->used; ++j)
      if (!block[j].key) freemem(block[j].data.index);
    freemem(block);
  }
  if (t->blocks) freemem(t->blocks);
  for (int i = 0; i * page_size < t->size; ++i)
    if (t->pages[i]) freemem(t->pages[i]);
  freemem(t);
  *pt = NULL;
}
