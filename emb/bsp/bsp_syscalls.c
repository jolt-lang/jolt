/* bsp_syscalls.c — freestanding syscall shims for bare-metal targets (ESP32
   picolibc, ARM newlib). Provides sbrk/_sbrk (a static bump heap) and a
   minimal malloc/realloc/free/calloc.

   Deliberately NO <errno.h>: on the xtensa toolchain that header's `errno`
   macro expands to `(*__errno())`, which pulls the toolchain's WINDOWED newlib
   __errno/__getreent into the link (entry/retw fault under call0). Failure is
   signalled by return values alone: _sbrk returns -1, malloc returns NULL, and
   the runtime's je_alloc renders "out of memory" and halts.

   Why own malloc: newlib's _malloc_r walks an arena free list that is
   uninitialized (NULL) on these bare-metal loads, so it returns a bogus 0x8
   pointer. Rather than initialize newlib's arena, the runtime's render buffers
   only need basic alloc, so a small first-fit allocator over the same bump heap
   is provided here and takes precedence over the libc one. */
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include <string.h>

/* ---- static bump heap ---- */
#ifndef JE_HEAP_SIZE
#define JE_HEAP_SIZE (64 * 1024)
#endif

static char je_heap[JE_HEAP_SIZE] __attribute__((aligned(8)));
static char *je_heap_ptr;   /* .bss: NULL until je_heap_init */

static void je_heap_init(void) { if (!je_heap_ptr) je_heap_ptr = je_heap; }

void *_sbrk(ptrdiff_t incr) {
  je_heap_init();
  char *prev = je_heap_ptr;
  char *next = je_heap_ptr + incr;
  if (next > je_heap + JE_HEAP_SIZE) return (void *)-1;
  je_heap_ptr = next;
  return (void *)prev;
}
void *sbrk(ptrdiff_t incr) { return _sbrk(incr); }

/* ---- minimal first-fit allocator over the bump heap ----
   Each block: [16-byte header: payload size (8-multiple, 0 = free)][payload].
   The pad keeps every payload 8-aligned (je_obj/je_val carry int64/double
   fields). Freed blocks are coalesced with an adjacent free block.
   Single-threaded (M1 has no threads), so no locking. */
typedef struct je_blk { size_t size; struct je_blk *next; int free; int pad; } je_blk;

static je_blk *je_blocks;   /* head of block list, .bss NULL */

static void je_blk_push(je_blk *b) { b->next = je_blocks; je_blocks = b; }

static je_blk *je_find_free(size_t need) {
  for (je_blk *b = je_blocks; b; b = b->next)
    if (b->free && b->size >= need) return b;
  return NULL;
}

static void je_unlink(je_blk *b) {
  je_blk **pp = &je_blocks;
  while (*pp && *pp != b) pp = &(*pp)->next;
  if (*pp) *pp = b->next;
}

static void je_coalesce(je_blk *b) {
  /* b must leave the free list before merging: an absorbed block that stays
     listed would later be handed out, overlapping a live block. */
  je_unlink(b);
  bool merged = true;
  while (merged) {                     /* absorb the physically-previous free block, repeatedly */
    merged = false;
    for (je_blk *cur = je_blocks; cur; cur = cur->next)
      if ((char *)cur + sizeof(je_blk) + cur->size == (char *)b) {
        cur->size += sizeof(je_blk) + b->size;
        b = cur;
        merged = true;
        break;
      }
  }
  /* merge with the physically-following block if it is free */
  je_blk *nxt = (je_blk *)((char *)b + sizeof(je_blk) + b->size);
  if ((char *)nxt + sizeof(je_blk) <= je_heap + JE_HEAP_SIZE && nxt->free) {
    b->size += sizeof(je_blk) + nxt->size;
    je_unlink(nxt);
  }
}

void *malloc(size_t n) {
  je_heap_init();
  if (n == 0) n = 1;
  size_t need = (n + 7) & ~(size_t)7;          /* 8-align payload */
  je_blk *b = je_find_free(need);
  if (b) {
    /* split if the free block is much larger */
    if (b->size >= need + sizeof(je_blk) + 16) {
      je_blk *rest = (je_blk *)((char *)b + sizeof(je_blk) + need);
      rest->size = b->size - need - sizeof(je_blk);
      rest->free = 1;
      rest->next = b->next;
      b->size = need;
      b->next = rest;
    }
    b->free = 0;
    return (char *)b + sizeof(je_blk);
  }
  /* carve a new block off the bump heap */
  size_t total = sizeof(je_blk) + need;
  char *raw = _sbrk((ptrdiff_t)total);
  if (raw == (void *)-1) return NULL;
  je_blk *nb = (je_blk *)raw;
  nb->size = need;
  nb->free = 0;
  nb->next = NULL;
  je_blk_push(nb);
  return raw + sizeof(je_blk);
}

void free(void *p) {
  if (!p) return;
  je_blk *b = (je_blk *)((char *)p - sizeof(je_blk));
  if (b->free) return;             /* double free: ignore */
  b->free = 1;
  je_coalesce(b);
}

void *realloc(void *p, size_t n) {
  if (!p) return malloc(n);
  je_blk *b = (je_blk *)((char *)p - sizeof(je_blk));
  if (b->size >= n) return p;      /* big enough: keep */
  void *np = malloc(n);
  if (np) { memcpy(np, p, b->size < n ? b->size : n); free(p); }
  return np;
}

void *calloc(size_t nmemb, size_t size) {
  if (size != 0 && nmemb > SIZE_MAX / size) return NULL;  /* guard nmemb*size overflow */
  size_t n = nmemb * size;
  void *p = malloc(n);
  if (p) memset(p, 0, n);
  return p;
}
