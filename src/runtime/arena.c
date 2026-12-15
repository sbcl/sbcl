#include <stdlib.h>
#include <stdio.h>
#include <errno.h>
#include <string.h>
#include <inttypes.h>
#include "genesis/sbcl.h"
#include "runtime.h"
#include "globals.h"
#include "gc.h"
#include "lispregs.h"
#include "genesis/arena.h"
#include "genesis/gc-tables.h"
#include "thread.h"
#include "genesis/instance.h"
#include "genesis/hash-table.h"
#include "graphvisit.h"

static __attribute__((unused)) inline void* arena_mutex(struct arena* a) {
    return (void*)((char*)a + ALIGN_UP(sizeof (struct arena), 2*N_WORD_BYTES));
}

#if defined LISP_FEATURE_SB_FUTEX && !defined LISP_FEATURE_SB_SAFEPOINT \
  && defined LISP_FEATURE_X86_64
#include "tiny-lock.h"
#define ARENA_USER_EXTENSION_PREDICATE
#define ARENA_MUTEX_ACQUIRE(a) acquire_lock(arena_mutex(a))
#define ARENA_MUTEX_RELEASE(a) release_lock(arena_mutex(a))
#define ARENA_MUTEX_ACQUIRE_GC_MAYBE(a) acquire_lock_allowing_gc(arena_mutex(a))
#else
#define ARENA_MUTEX_ACQUIRE(a) ignore_value(mutex_acquire(arena_mutex(a)))
#define ARENA_MUTEX_RELEASE(a) ignore_value(mutex_release(arena_mutex(a)))
#define ARENA_MUTEX_ACQUIRE_GC_MAYBE(a) ARENA_MUTEX_ACQUIRE(a)
#endif

// Arena memory block. At least one is associated with each arena,
// and potentially more than one, depending on allowance for growth.
struct arena_memblk {
    char* freeptr;
    char* limit;
    struct arena_memblk* next;
    // The first memblk contains a 'struct arena' and a pthread mutex
    // and the arena_memblk itself. Other memblks only have the memblk.
    // Either way, Lisp objects commence at the 'allocator_base'.
    char* allocator_base;
    uword_t* markbits; // object visited
};

#if 1
# define ARENA_GET_OS_MEMORY(size) malloc(size)
# define ARENA_DISPOSE_MEMORY(addr,size) free(addr)
#else
/* The use-case for this is to reliably detect access to deleted arenas
 * instead of "possibly" depending on what free() did.
 * But malloc() + free() generally give you more control over the
 * release rate back to the OS if you use TCMalloc */
void* ARENA_GET_OS_MEMORY(size_t size) {
    void* result = os_allocate(size);
    fprintf(stderr, "os_allocate -> %p\n", result);
    return result;
}
void ARENA_DISPOSE_MEMORY(void* addr, size_t size)
{
    fprintf(stderr, "about to os_deallocate %p + %lx\n", addr, size);
    os_deallocate(addr,size);
}
#endif

lispobj sbcl_new_arena(size_t size, int hidable)
{
    // First 3 objects in the arena:
    //   Arena
    //   Mutex
    //   Memblk
    uword_t alignment;
    size_t alloc_size;
    struct arena* arena;
    if (hidable) {
        // Use os_allocate() rather than malloc() so mprotect() operates on
        // OS-page-aligned memory outside the malloc heap. Reserve one leading
        // page for the arena/mutex/memblk headers so they stay accessible.
        alignment = os_reported_page_size;
        alloc_size = alignment + ALIGN_UP(size, alignment);
        arena = (void*)os_allocate(alloc_size);
    } else {
        alignment = 2*N_WORD_BYTES;
        alloc_size = size;
        arena = ARENA_GET_OS_MEMORY(alloc_size);
    }
    memset(arena, 0, sizeof *arena);
    arena->header = ((sizeof (struct arena) / N_WORD_BYTES) << INSTANCE_LENGTH_SHIFT)
      | INSTANCE_WIDETAG;
    struct arena_memblk* block =
      (void*)((char*)arena + ALIGN_UP(sizeof (struct arena), 2*N_WORD_BYTES));
    // arenas require threads, but the header for the mutex definition
    // might not have been included if #-sb-thread
#ifdef LISP_FEATURE_SB_THREAD
#ifdef LISP_FEATURE_WIN32
    CRITICAL_SECTION *mutex = (void*)block;
    InitializeCriticalSection(mutex);
#elif defined ARENA_USER_EXTENSION_PREDICATE
    lock_t *mutex = (void*)block; // tiny lock
    mutex->grabbed = 0;
#else
    pthread_mutex_t* mutex = (void*)block;
    pthread_mutex_init(mutex, 0);
#endif
    block = (void*)((char*)block + ALIGN_UP(sizeof *mutex, 2*N_WORD_BYTES));
#endif
    char* mem_base = (char*)block + sizeof *block;
    // Prevent user allocations from starting at an address that is not
    // a multiple of the OS page size. In this manner it is possible to
    // mprotect all user allocations instead of having to skip the first
    // batch so that the arena struct always remains accessible.
    char* aligned_mem_base = PTR_ALIGN_UP(mem_base, alignment);
    block->freeptr = block->allocator_base = aligned_mem_base;
    char *limit = (char*)arena + alloc_size;
    char *aligned_limit = PTR_ALIGN_DOWN(limit, alignment);
    block->limit = aligned_limit;
    block->next = NULL;
    block->markbits = 0;
    arena->uw_original_size = size;
    arena->uw_length = size;
    arena->uw_current_block = arena->uw_first_block = (uword_t)block;
    arena->hidden = hidable ? NIL : 0;
    return make_lispobj(arena, INSTANCE_POINTER_LOWTAG);
}

#define ARENA(x) ((struct arena*)INSTANCE(x))

/* Release successor blocks of this arena, keeping only the first */
/* TODO: in debug mode, assert that no threads are using the arena */
void arena_release_memblks(lispobj arena_taggedptr)
{
    struct arena* arena = ARENA(arena_taggedptr);
    // Avoid a race with GC in scavenge_arenas(). We're messing up the chain
    // of blocks and can't have anything else looking at them.
    bool hidable = arena->hidden != 0; // 0 = non-hidable, nonzero = hidable
    if (hidable) {
        __attribute__((unused)) lispobj old_hidden
            = __sync_val_compare_and_swap(&arena->hidden, NIL, LISP_T);
        gc_assert(old_hidden == NIL);
    }
    ARENA_MUTEX_ACQUIRE(arena);
    struct arena_memblk* first = (void*)arena->uw_first_block;
    struct arena_memblk* block = first->next;
    while (block) {
        struct arena_memblk* next = block->next;
        if (hidable) os_deallocate((os_vm_address_t)block, block->limit - (char*)block);
        else ARENA_DISPOSE_MEMORY(block, arena->uw_growth_amount);
        block = next;
    }
    arena->uw_current_block = arena->uw_first_block;
    first->freeptr = first->allocator_base;
    first->next = NULL;
    // Release huge-object blocks
    block = (void*)arena->uw_huge_objects;
    while (block) {
        struct arena_memblk* next = block->next;
        if (hidable) os_deallocate((os_vm_address_t)block, block->limit - (char*)block);
        else free(block);
        block = next;
    }
    arena->uw_huge_objects = 0;
    arena->uw_length = arena->uw_original_size;
    if (arena->hidden == LISP_T) arena->hidden = NIL;
    ARENA_MUTEX_RELEASE(arena);
}

void sbcl_delete_arena(lispobj arena_taggedptr)
{
    arena_release_memblks(arena_taggedptr);
    struct arena* arena = ARENA(arena_taggedptr);
#ifdef LISP_FEATURE_WIN32
    DeleteCriticalSection(arena_mutex(arena));
#elif defined LISP_FEATURE_SB_THREAD && !defined ARENA_USER_EXTENSION_PREDICATE
    pthread_mutex_destroy(arena_mutex(arena));
#endif
    if (arena->link) {
        acquire_gc_page_table_lock(); // Page table lock guards the arena chain
        // The usual singly-linked-list deletion algorithm with no initial dummy node.
        if (arena_taggedptr == arena_chain) { // was head of the chain
            lispobj next = arena->link;
            // Arena chain becomes 0 (not NIL) if there are no arenas.
            arena_chain = next == NIL ? 0 : next;
        } else {
            struct arena* prev = (void*)native_pointer(arena_chain);
            while (prev->link != arena_taggedptr) {
                if (!prev->link || prev->link == NIL) lose("Arena chain corrupted");
                prev = (void*)native_pointer(prev->link);
            }
            prev->link = arena->link;
        }
        release_gc_page_table_lock();
    }
    if (arena->hidden) {
        struct arena_memblk* first = (void*)arena->uw_first_block;
        os_deallocate((os_vm_address_t)arena, first->limit - (char*)arena);
    } else {
        ARENA_DISPOSE_MEMORY(arena, arena->uw_original_size);
    }
}

static page_index_t close_heap_region(struct alloc_region* r, int page_type) {
    page_index_t result = -1;
    if (r->start_addr) {
        result = find_page_index(r->start_addr);
        gc_close_region(r, page_type);
    }
    return result;
}

int inhibit_arena_use = 0;
void switch_to_arena(lispobj arena_taggedptr)
{
    if (inhibit_arena_use) return;
    struct arena* arena = (void*)native_pointer(arena_taggedptr); // could be nullptr
    struct thread* th = get_sb_vm_thread();
    struct extra_thread_data *extra_data = thread_extra_data(th);
    if (arena) { // switching from the dynamic space to an arena
        if (th->arena)
            lose("arena error: can't switch from %p to %p", (void*)th->arena,
                 (void*)arena_taggedptr);
        // Page table lock guards the arena chain, as well as the page table
        acquire_gc_page_table_lock();
        // See if this arena has ever been switched to,
        // and if not, then add it into 'arena_chain'.
        if (!arena->link) {
            arena->link = arena_chain ? arena_chain : NIL;
            arena_chain = arena_taggedptr;
        }
        // Close only the non-system regions
        extra_data->mixed_page_hint = close_heap_region(&th->mixed_tlab, PAGE_TYPE_MIXED);
        extra_data->cons_page_hint = close_heap_region(&th->cons_tlab, PAGE_TYPE_CONS);
        release_gc_page_table_lock();
#if 0 // this causes a data race, the very thing it's trying to avoid
        int arena_index = fixnum_value(arena->index);
        /* If this thread has potentially used this arena previously, see if
         * the TLAB pointers can be restored based on token validity */
        if (arena_index <= extra_data->arena_count) {
            // Note that arena indices start at 1 so subtract 1 to get an array index
            arena_state* state = &extra_data->arena_savearea[arena_index-1];
            if (state->token == arena->uw_token) { // arena was not rewound since last use
                th->mixed_tlab = state->mixed;
                th->cons_tlab  = state->cons;
            }
            memset(state, 0, sizeof (arena_state));
        }
#endif
    } else { // finished with the arena
        gc_assert(th->arena); // must have been an arena in use
#if 0
        struct arena* old_arena = ARENA(th->arena);
        int arena_index = fixnum_value(old_arena->index);
        // Ensure that this thread has enough space in its save area for the arena index.
        if (arena_index > extra_data->arena_count) {
            /* Theoretically using realloc() here might work, but realloc does not zero-fill
             * the new portion, and it has to be zero-filled to avoid seeing random tokens */
            arena_state* new = calloc(arena_index, sizeof (arena_state));
            if (extra_data->arena_count > 0) {
                memcpy(new, extra_data->arena_savearea,
                       extra_data->arena_count * sizeof (arena_state));
                free(extra_data->arena_savearea);
            }
            extra_data->arena_count = arena_index;
            extra_data->arena_savearea = new;
        }
        arena_state* state = &extra_data->arena_savearea[arena_index-1];
        // Copy the TLABs to the thread's arena save area
        state->token = old_arena->uw_token;
        state->mixed = th->mixed_tlab;
        state->cons  = th->cons_tlab;
#endif
        // Indicate that the tlabs have no space remaining.
        gc_set_region_empty(&th->mixed_tlab);
        gc_set_region_empty(&th->cons_tlab);
    }
    th->arena = arena_taggedptr;
}

void* extend_lisp_arena(struct arena* a, long request, int oversized)
{
    bool hidable = a->hidden == NIL;
    // Alignment serves the needs of hide/unhide because mprotect()
    // operates only on boundaries as dictated by the OS and/or CPU.
    uword_t alignment = hidable ? (uword_t)os_reported_page_size : 2*N_WORD_BYTES;
    long alloc_size;
    char* new_mem;
    if (hidable) {
        if (!oversized) gc_assert(request == (long)a->uw_growth_amount);
        alloc_size = (long)(alignment + ALIGN_UP((uword_t)request, alignment));
        new_mem = os_allocate(alloc_size);
    } else if (oversized) {
        // Use malloc() for oversized objects instead of the macro because we
        // don't actually remember the originally requested size to pass to
        // ARENA_DISPOSE_MEMORY in arena_release_memblks.
        alloc_size = (long)(request + sizeof (struct arena_memblk) + 2*N_WORD_BYTES);
        new_mem = malloc(alloc_size);
    } else {
        gc_assert(request == (long)a->uw_growth_amount);
        alloc_size = request;
        new_mem = ARENA_GET_OS_MEMORY(request);
    }
    if (new_mem == 0) {
        ARENA_MUTEX_RELEASE(a);
        lose("Fatal: arena memory exhausted and could not obtain more memory");
    }
    struct arena_memblk* extension= (void*)new_mem;
    char* mem_base = new_mem + sizeof (struct arena_memblk);
    char* aligned_mem_base = PTR_ALIGN_UP(mem_base, alignment);
    extension->freeptr = extension->allocator_base = aligned_mem_base;
    char* limit = new_mem + alloc_size;
    char* aligned_limit = PTR_ALIGN_DOWN(limit, alignment);
    extension->limit = aligned_limit;
    extension->markbits = 0;
    // tally up the total length
    // For huge objects, count only the directly requested space,
    // not the "bookends" (alignment chunks)
    a->uw_length += request;
    if (oversized) {
        long usable_space = aligned_limit - aligned_mem_base;
        // This should assert() because it's very bad, but assertions can be
        // disabled, so explicitly lose() if it happens.
        if (request > usable_space) lose("alignment glitch");
        extension->next = (void*)a->uw_huge_objects;
        a->uw_huge_objects = (uword_t)extension;
        // Ok to release the mutex before zero-filling. This is pseudo-atomic
        // so we won't stop for GC (which could allowing GC to see junk)
        ARENA_MUTEX_RELEASE(a);
        // A huge object needs to be zero-filled. It probably was, because it
        // probably just got mmapped() but there's no way to know.
        memset(aligned_mem_base, 0, request);
        return aligned_mem_base;
    }
    extension->next = NULL;
    struct arena_memblk* current = (void*)a->uw_current_block;
    current->next = extension;
    // Other threads can start using the new block already
    a->uw_current_block = (lispobj)extension;
    ARENA_MUTEX_RELEASE(a);
    return 0;
}

static void* memblk_claim_subrange(struct arena* a, struct arena_memblk* mem,
                                   sword_t nbytes, int page_type)
{
    char* where = mem->freeptr;
    while (1) {
        char* new_freeptr = where + nbytes;
        if (new_freeptr > mem->limit) {
            ARENA_MUTEX_ACQUIRE_GC_MAYBE(a);
            // It's possible somebody already extended this and we're late to notice,
            // due to a->current_block being speculatively loaded w/o the mutex.
            struct arena_memblk* actual_current_block = (void*)a->uw_current_block;
            if (mem != actual_current_block) { // oops - looking at the wrong memblk
                ARENA_MUTEX_RELEASE(a);
                // C compiler should self-tail-call in optimized build
                return memblk_claim_subrange(a, actual_current_block, nbytes, page_type);
            }
#ifdef ARENA_USER_EXTENSION_PREDICATE
            // Keeping the mutex held, return failure, and allow Lisp to decide
            // how to proceed. Mutex forces exactly one thread to decide.
            return 0;
#else
            int oversized = page_type != PAGE_TYPE_CONS && (uword_t)nbytes > a->uw_huge_object_threshold;
            long request = oversized ? nbytes : (sword_t)a->uw_growth_amount;
            if (a->uw_length + request > a->uw_size_limit) { // limit reached
                ARENA_MUTEX_RELEASE(a);
                lose("Fatal: won't add arena %s block. Arena %p length=%#lx request=%#lx max=%#lx",
                     oversized ? "huge-object" : "extension", a,
                     (long)a->uw_length, (long)request, (long)a->uw_size_limit);
            }
            void* result = extend_lisp_arena(a, request, oversized);
            if (oversized) return result;
            // get new current_block
            return memblk_claim_subrange(a, (void*)a->uw_current_block, nbytes, page_type);
#endif
        }
        char* old = __sync_val_compare_and_swap(&mem->freeptr, where, new_freeptr);
        if (old == where) break;
        where = old;
    }
    /* What's the point of a different filler for CONS? Well, once upon a time
     * I figured that an ambiguous pointer having LIST-POINTER-LOWTAG could be excluded
     * if it points to (uword_t)-1 because no valid cons can hold those bits in the CAR.
     * However, mark-region always zero-fills unused lines, and so the compiler takes
     * advantage of that by using a :DWORD operand when storing NIL to the CDR of a
     * fresh cons. Since the two GCs have different behaviors here, as does the compiler,
     * any unused ranges in an arenas must resemble an unused range in the heap */
#ifdef LISP_FEATURE_MARK_REGION_GC
    int filler = 0;
#else
    int filler = (page_type == PAGE_TYPE_CONS) ? 255 : 0;
#endif
    memset(where, filler, nbytes);
    return where;
}

static void* claim_new_subrange(struct arena* a, sword_t nbytes, int page_type) {
    return memblk_claim_subrange(a, (void*)a->uw_current_block, nbytes, page_type);
}

lispobj* handle_arena_alloc(struct thread* th, struct alloc_region* region,
                            int page_type, sword_t nbytes)
{
    /*  - if the TLAB is for type CONS and has less than K1 (arb) bytes more,
     *    or non-cons and has less than K2 (arb) bytes more,
     *    then discard that whole TLAB and start a new one.
     *  - AND allocate the current request directly from the arena.
     */
    int avail = (char*)region->end_addr - (char*)region->free_pointer;
    int min_keep = (page_type == PAGE_TYPE_CONS) ? 4*CONS_SIZE*N_WORD_BYTES : 128;

    /* Precondition: free space in the TLAB was not enough to satisfy the request.
     * We want to do exactly one claim_new_subrange operation. There are 2 cases:
     *
     *  1. amount remaining in the TLAB is not significant. Just toss it out.
     *     Refill the TLAB with the default quantum plus the user's actual request.
     *     Then carve out the new object from the beginning of the TLAB.
     *     Exception: if 'nbytes' exceeds 64KiB then always treat it as case 2.
     *     This avoids an anomaly in the situation where 'nbytes' so large that it
     *     can not be obtained from the current arena block, but instead uses malloc()
     *     directly. In such case, attempting to refill the TLAB from the same
     *     block is futile.
     *
     *  2. amount remaining in the TLAB is worth keeping.
     *     Don't refill the TLAB; just make the new object as a discrete claim.
     */
    struct arena* in_use_arena = ARENA(th->arena);
    if (avail < min_keep && nbytes <= 65536) { // case 1
        __sync_fetch_and_add(&in_use_arena->uw_bytes_wasted, avail);
        long total_request = nbytes + 8192;
        char* object = claim_new_subrange(in_use_arena, total_request, page_type);
#ifdef ARENA_USER_EXTENSION_PREDICATE
        if (!object) return NULL;
#endif
        region->start_addr = object;
        region->end_addr = object + total_request;
        region->free_pointer = object + nbytes;
        return (lispobj*)object;
    }
    // case 2
    return claim_new_subrange(in_use_arena, nbytes, page_type);
}

// When denying a request to grow the arena, it must be unlocked first
// to unblock any othe threads trying to extend. They'll fail too of course.
void acquire_lisp_arena_lock(__attribute__((unused)) struct arena* arena) {
    ARENA_MUTEX_ACQUIRE(arena);
}
void release_lisp_arena_lock(__attribute__((unused)) struct arena* arena) {
    ARENA_MUTEX_RELEASE(arena);
}

long arena_bytes_used(lispobj arena_taggedptr)
{
    long sum = 0;
    struct arena* arena = ARENA(arena_taggedptr);
    ARENA_MUTEX_ACQUIRE(arena);
    struct arena_memblk* block = (void*)arena->uw_first_block;
    do {
        sum += block->freeptr - block->allocator_base;
    } while ((block = block->next) != NULL);
    for ( block = (void*)arena->uw_huge_objects ; block ; block = block->next) {
        sum += block->limit - block->allocator_base;
    }
    ARENA_MUTEX_RELEASE(arena);
    return sum;
}

int scavenge_arenas = 1;
void gc_scavenge_arenas()
{
    if (!scavenge_arenas) {
      if (gencgc_verbose) fprintf(stderr, "GC will NOT scavenge arena contents\n");
      return;
    }
    lispobj chain = arena_chain;
    /*
     * If there are arenas in use, then treat them as roots.
     * TODO: devise a way to avoid scanning all of all arenas.
     */
    // scavenge(&arena_chain, 1); // don't need this. the arena struct isn't on the heap
    chain = arena_chain;
    if (chain) {
        do {
            // Trace all objects below the free pointer, unless hidden
            struct arena* a = (void*)native_pointer(chain);
            if (a->hidden != LISP_T) {
                struct arena_memblk* block = (void*)a->uw_first_block;
                do {
                    if (gencgc_verbose)
                        fprintf(stderr, "Arena @ %p: scavenging %p..%p\n",
                                a, block->allocator_base, block->freeptr);
#ifdef LISP_FEATURE_MARK_REGION_GC
                    mr_trace_bump_range((lispobj*)block->allocator_base, (lispobj*)block->freeptr);
#else
                    heap_scavenge((lispobj*)block->allocator_base, (lispobj*)block->freeptr);
#endif
                } while ((block = block->next) != NULL);
                for ( block = (void*)a->uw_huge_objects ; block ; block = block->next ) {
                    lispobj* obj = (lispobj*)block->allocator_base;
#ifdef LISP_FEATURE_MARK_REGION_GC
                    // fprintf(stderr, "arena huge object @ %p: %lx %lx\n", obj, obj[0], obj[1]);
                    // probably could call trace_other_object directly here?
                    lispobj* end = obj + object_size(obj);
                    mr_trace_bump_range(obj, end);
#else
                    lispobj header = *obj;
                    scavtab[header_widetag(header)](obj, header);
#endif
                }
            }
            chain = a->link;
        } while (chain != NIL);
    }
}

static struct result {
  struct vector* v;
  int count;
} searchresult;

lispobj find_containing_arena(lispobj ptr) {
    if (!arena_chain) return 0;
    lispobj chain = arena_chain;
    do {
        struct arena* arena = ARENA(chain);
        struct arena_memblk* block = (void*)arena->uw_first_block;
        do {
            if ((lispobj)block <= ptr && (char*)ptr < block->freeptr) return chain;
        } while ((block = block->next) != NULL);
        chain = arena->link;
    } while (chain != NIL);
    return 0;
}

static lispobj target_arena;
static inline int interesting_arena_pointer_p(lispobj ptr)
{
    lispobj arena = is_lisp_pointer(ptr) ? find_containing_arena(ptr) : 0;
    if (!arena) return 0; // uninteresting
    // If 'ptr' is exactly to some arena _regardless_ of which arena
    // we're actually interested in, then 'ptr' is not interesting.
    if (ptr == arena) return 0;
    // If the arena we're interested in ('target_arena') is not the arena to which
    // 'ptr' points, ignore it. target_arena 0 implies interest in all arenas.
    if (target_arena != 0 && target_arena != arena) return 0;
    return 1;
}

extern void gc_stop_the_world(), gc_start_the_world();
extern void prepare_for_full_mark_phase(), execute_full_mark_phase(), dispose_markbits();
extern int (*stray_pointer_detector_fn)(lispobj);
extern lispobj stray_pointer_source_obj;

static void add_to_result(lispobj val)
{
    if (searchresult.count >= vector_len(searchresult.v)) {
        fprintf(stderr, "WARNING: out of buffer space\n");
    } else {
        int ct = searchresult.count;
        searchresult.v->data[ct] = val;
        searchresult.count++;
    }
}

static int record_if_points_to_arena_interior(lispobj ptr) {
    if (!interesting_arena_pointer_p(ptr)) return 0;
    add_to_result(stray_pointer_source_obj);
    return 0; // Returned value does nothing now.
}

/* Be aware that reading an arbitrary word and interpreting it is somewhat fragile. */
static int valid_arena_obj_ptr_p(lispobj ptr)
{
    if (listp(ptr)) return is_cons_half(ptr);
    return is_header(*native_pointer(ptr));
}

static void __attribute__((unused)) NO_SANITIZE_ADDRESS NO_SANITIZE_MEMORY
scan_thread_control_stack(lispobj* start, lispobj* end, lispobj lispthread)
{
    lispobj* where = start;
    for ( ; where < end ; ++where) {
        lispobj word = *where;
        if (is_lisp_pointer(word) && interesting_arena_pointer_p(word)
            && valid_arena_obj_ptr_p(word))
            printf("lispthread %p, word @ %p -> %p\n",
                   (void*)lispthread, where, (void*)word);
    }
}

static void scan_thread_words(lispobj* start, lispobj* end)
{
    gc_assert(arena_chain);
    lispobj* where = start;
    for ( ; where < end ; ++where) {
        lispobj word = *where;
        if (interesting_arena_pointer_p(word)) add_to_result((lispobj)where);
    }
}

int find_dynspace_to_arena_ptrs(lispobj arena, lispobj result_buffer)
{
    gc_stop_the_world();
    if (!arena_chain) {
        fprintf(stderr, "No arenas to examine\n");
        gc_start_the_world();
        return 0;
    }
    target_arena = arena;
    // check for suspcious pointers to arena from thread roots
    searchresult.v = VECTOR(result_buffer);
    stray_pointer_detector_fn = record_if_points_to_arena_interior;

    prepare_for_full_mark_phase();
    fprintf(stderr, "Checking threads...\n");
    struct thread* th;
    for_each_thread(th) {
        if (th->state_word.state == STATE_DEAD) continue;
        stray_pointer_source_obj = (lispobj)th;
#ifdef LISP_FEATURE_C_STACK_IS_CONTROL_STACK
        /* This produces false positives, don't return potential pointers, but instead print them.
         * Using the output, you can try to probe the suspect memory with SB-VM:HEXDUMP */
        if (th == get_sb_vm_thread()) {
            scan_thread_control_stack(&arena, // = the approximate stack pointer
                                      th->control_stack_end,
                                      th->lisp_thread);
        } else {
            lispobj *sp;
#ifdef LISP_FEATURE_SB_SAFEPOINT
             sp = os_get_csp(th);
#else
#ifdef LISP_FEATURE_NONSTOP_FOREIGN_CALL
            lispobj* csp = th->control_stack_pointer;
            if (csp) {
                sp = csp;
            }
            else
#endif
            {
                int ici = fixnum_value(read_TLS(FREE_INTERRUPT_CONTEXT_INDEX, th));
                if (ici == 0) lose("can't find interrupt context");
                sp = (lispobj*)*os_context_register_addr(nth_interrupt_context(ici-1, th), reg_SP);
            }
#endif
            scan_thread_control_stack(sp, th->control_stack_end, th->lisp_thread);
        }
#endif
        scan_thread_words(th->binding_stack_start, get_binding_stack_pointer(th));
        lispobj* from = &th->lisp_thread;
        lispobj* to = (lispobj*)(SYMBOL(FREE_TLS_INDEX)->value + (char*)th);
        scan_thread_words(from, to);
    }
    fprintf(stderr, "Checking dynamic space...\n");
    execute_full_mark_phase();
    dispose_markbits();
    gc_start_the_world();
    searchresult.v = 0;
    int result = searchresult.count;
    stray_pointer_detector_fn = 0;
    searchresult.count = 0;
    target_arena = 0;
    return result;
}

static int count_arena_objects(lispobj arena, int *pnchunks)
{
    struct arena* a = ARENA(arena);
    struct arena_memblk* blk = (void*)a->uw_first_block;
    int nobjects = 0;
    int nchunks = 0;
    do {
        ++nchunks;
        lispobj* where = (void*)blk->allocator_base;
        lispobj* limit = (void*)blk->freeptr;
        while (where < limit) {
            if (*where == (uword_t)-1) { // filler
                where += 2;
            } else {
                ++nobjects;
                where += object_size(where);
            }
        }
        blk = blk->next;
    } while (blk);
    *pnchunks = nchunks;
    return nobjects;
}

void arena_mprotect(lispobj arena, int option)
{
#ifndef LISP_FEATURE_WIN32
    if (option) { // protecting
        int nchunks;
        int count = count_arena_objects(arena, &nchunks); // mainly as a sanity-check
        fprintf(stderr, "arena_mprotect %p: %d objects in %d chunk(s)\n",
                (void*)arena, count, nchunks);
    }
    // PROT_EXEC is not needed. Code blobs always go to dynamic or immobile space
    int prot = option ? PROT_NONE : (PROT_READ|PROT_WRITE /*|PROT_EXEC*/);
    struct arena* a = ARENA(arena);
    struct arena_memblk* blk = (void*)a->uw_first_block;
    do {
        char* base = blk->allocator_base;
        char* limit = blk->limit;
        if (mprotect(base, limit - base, prot) != 0)
            lose("arena_mprotect(%p, %#lx, %d) failed: %s",
                 base, (unsigned long)(limit - base), prot, strerror(errno));
        // the block itself is not within [base,limit] and so can be read even if prot==PROT_NONE
        blk = blk->next;
    } while (blk);
    // TODO: mprotect huge-object blocks
#endif
}

lispobj arena_find_containing_object(lispobj arena, char* ptr)
{
    struct arena* a = ARENA(arena);
    struct arena_memblk* blk = (void*)a->uw_first_block;
    do {
        lispobj* where = (void*)blk->allocator_base;
        lispobj* limit = (void*)blk->freeptr;
        while (where < limit) {
            if (*where == (uword_t)-1) { // filler
                where += 2;
            } else {
                sword_t objsize = object_size(where);
                if (ptr >= (char*)where && ptr < (char*)(where + objsize))
                    return compute_lispobj(where);
                where += objsize;
            }
        }
        blk = blk->next;
    } while (blk);
    return 0;
}

int diagnose_arena_fault(os_context_t* context, char *addr)
{
#ifndef LISP_FEATURE_WIN32
    if (!arena_chain) return 0; // not handled
    lispobj arena = find_containing_arena((lispobj)addr);
    struct thread* th = get_sb_vm_thread();
    struct thread_instance* instance = (void*)native_pointer(th->lisp_thread);
    lispobj name = instance->_name;
    char *c_string = 0;
    if (name != NIL) {
        struct vector* string = (void*)native_pointer(name);
        if (header_widetag(string->header) == SIMPLE_BASE_STRING_WIDETAG)
            c_string = (char*)string->data;
    }
    fprintf(stderr, "trying diagnose_arena_fault(%p,'%s')\n",
            addr, c_string);
    if (!arena) {
        fprintf(stderr, "fault is not in an arena\n");
        fflush(stderr);
        return 0; // not handled
    }
    int hidden = ARENA(arena)->hidden == LISP_T;
    fprintf(stderr, "fault in arena %p [%s]\n", (void*)arena, (hidden ? "HIDDEN" : "visible"));
    fflush(stderr);
    if (!hidden) return 0;
    arena_mprotect(arena, 0); // unprotect it and find the object
    fprintf(stderr, "unprotected OK\n");
    fflush(stderr);
    lispobj obj = arena_find_containing_object(arena, addr);
    if (!obj) {
        fprintf(stderr, "could not find containing lispobj\n");
        fflush(stderr);
        return 0;
    }
    fprintf(stderr, "access of object @ %p\n", (void*)obj);
    fflush(stderr);
    lisp_memory_fault_error(context, addr);
#endif
    return 1;
}

#if defined LISP_FEATURE_GENCGC && defined LISP_FEATURE_X86_64
struct visitor {
    lispobj arena;
    long nwords;
};

static long compute_bitmap_bytes(struct arena_memblk* blk)
{
    long nbytes = (char*)blk->limit - (char*)blk->allocator_base;
    long nconses = nbytes / (2*N_WORD_BYTES);
    long nmarkbits = ALIGN_UP(nconses, N_WORD_BITS);
    long nmarkbytes = nmarkbits / 8;
    return ALIGN_UP(nmarkbytes, 4096);
}

static inline sword_t dword_index(uword_t ptr, char* base) {
    return ((char*)ptr - base) >> (1+WORD_SHIFT);
}

static inline void memblk_set_markbit(struct arena_memblk* blk, lispobj* obj)
{
    unsigned int offset = dword_index((uword_t)obj, blk->allocator_base);
    blk->markbits[offset / N_WORD_BITS] |= (uword_t)1 << (offset % N_WORD_BITS);
}
static inline int memblk_get_markbit(struct arena_memblk* blk, lispobj* obj)
{
    unsigned int offset = dword_index((uword_t)obj, blk->allocator_base);
    return (blk->markbits[offset / N_WORD_BITS] >> (offset % N_WORD_BITS)) & 1;
}

struct visitor_arg {
  struct arena* arena;
  struct hopscotch_table* roots;
  int registerp;
};

lispobj find_potential_root(lispobj word, struct arena* arena)
{
    // Return the lispobj corresponding to 'word' if there is one.
    // Check all the following ranges:
    //  - dynamic space, code space, fixedobj space
    //  - the arena under examination
    extern lispobj dynamic_space_obj_from_ambiguous_ptr(void*,page_index_t);
    extern lispobj immobile_space_obj_from_ambiguous_ptr(void*,int);
    page_index_t page = find_page_index((void*)word);
    if (page >= 0)
        return dynamic_space_obj_from_ambiguous_ptr((void*)word, page);
    if (immobile_space_p(word))
        return immobile_space_obj_from_ambiguous_ptr((void*)word, -1);
    struct arena_memblk* blk = (void*)arena->uw_first_block;
    // Dynamic and immobile spaces have program counters pointing to them.
    // Arenas can not, so rule out words that won't pass the filter.
    if (!is_lisp_pointer(word)) return 0;
    do {
        if (word >= (lispobj)blk->allocator_base && word < (lispobj)blk->freeptr) {
            lispobj* candidate = native_pointer(word);
            if (memblk_get_markbit(blk, candidate) && word == compute_lispobj(candidate))
                return word;
            return 0;
        }
    } while ((blk = blk->next) != NULL);
    for (blk = (void*)arena->uw_huge_objects ; blk ; blk = blk->next) {
        lispobj* candidate = (lispobj*)blk->allocator_base;
        if (widetag_of(candidate) != FILLER_WIDETAG && word == compute_lispobj(candidate))
            return word;
    }
    return 0;
}

void consider_potential_root(os_context_register_t word, void* void_arg)
{
    struct visitor_arg* arg = void_arg;
    lispobj taggedptr = find_potential_root(word, arg->arena);
    __attribute__((unused)) int r = 0;
    if (taggedptr) r = hopscotch_put(arg->roots, taggedptr, 1);
}

void NO_SANITIZE_ADDRESS NO_SANITIZE_MEMORY
determine_stack_roots(struct thread* th,
                      lispobj* cur_thread_approx_stackptr,
                      struct arena* arena,
                      struct hopscotch_table* roots)
{
    struct visitor_arg arg = {arena, roots, 1};
    bool is_cur_thread = (th == get_sb_vm_thread());
    void* esp = is_cur_thread ? cur_thread_approx_stackptr : (void*)-1;

    int n_contexts = fixnum_value(read_TLS(FREE_INTERRUPT_CONTEXT_INDEX,th));
    for (int i = n_contexts-1; i>=0; i--) {
        os_context_t *c = nth_interrupt_context(i, th);
        visit_context_registers(consider_potential_root, c, (void*)&arg);
        lispobj* esp1 = (lispobj*) *os_context_register_addr(c,reg_SP);
        if (is_cur_thread) {
            gc_assert((void*)esp1 >= esp);
        } else if (esp1 >= th->control_stack_start && esp1 < th->control_stack_end
                   && (void*)esp1 < esp) {
            esp = esp1;
        }
    }
    arg.registerp = 0;
    lispobj* ptr;
    for (ptr = esp; ptr < th->control_stack_end; ptr++) {
        consider_potential_root(*ptr, &arg);
    }
}

int in_arena_p(lispobj obj, struct arena* arena)
{
    struct arena_memblk* b = (void*)arena->uw_first_block;
    do {
        if (obj >= (lispobj)b->allocator_base && obj < (lispobj)b->freeptr) return 1;
    } while ((b = b->next) != NULL);
    for (b = (void*)arena->uw_huge_objects ; b ; b = b->next) {
        if (obj >= (lispobj)b->allocator_base && obj < (lispobj)b->freeptr) return 1;
    }
    return 0;
}

// Return 1,0 for marked,unmarked; or -1 if not in this arena
int markedp_in_arena(lispobj obj, struct arena* arena)
{
    struct arena_memblk* b = (void*)arena->uw_first_block;
    do {
        if (obj >= (lispobj)b->allocator_base && obj < (lispobj)b->freeptr) {
            unsigned int mark_index = dword_index(obj, b->allocator_base);
            return (b->markbits[mark_index / N_WORD_BITS] >> (mark_index % N_WORD_BITS)) & 1;
        }
    } while ((b = b->next) != NULL);
    for (b = (void*)arena->uw_huge_objects ; b ; b = b->next) {
        if (obj >= (lispobj)b->allocator_base && obj < (lispobj)b->limit) {
            return b->markbits != (uword_t*)0;
        }
    }
    return -1;
}

// Return 1,0 for old marked,unmarked; or -1 if not in this arena
int arena_set_mark_bit(lispobj obj, struct arena* arena)
{
    struct arena_memblk* b = (void*)arena->uw_first_block;
    do {
        if (obj >= (lispobj)b->allocator_base && obj < (lispobj)b->freeptr) {
            unsigned int mark_index = dword_index(obj, b->allocator_base);
            unsigned int wordindex = mark_index / N_WORD_BITS;
            unsigned int bit = mark_index % N_WORD_BITS;
            int was_marked = (b->markbits[wordindex] >> bit) & 1;
            if (!was_marked) b->markbits[wordindex] |= (uword_t)1 << bit;
            return was_marked;
        }
    } while ((b = b->next) != NULL);
    for (b  = (void*)arena->uw_huge_objects ; b ; b = b->next) {
        if (obj >= (lispobj)b->allocator_base && obj < (lispobj)b->limit) {
            int was_marked = b->markbits != (uword_t*)0;
            if (!was_marked) b->markbits = (uword_t*)1;
            return was_marked;
        }
    }
    return -1;
}

void compute_lisp_arena_liveness(struct arena* arena,
                                 lispobj* cur_thread_approx_stackptr,
                                 lispobj output[6])
{
    ensure_region_closed(code_region, PAGE_TYPE_CODE);
    struct thread* th;
    for_each_thread(th) {
        gc_close_thread_regions(th, 0);
        if (th->mixed_tlab.free_pointer < th->mixed_tlab.end_addr
            && in_arena_p((lispobj)th->mixed_tlab.free_pointer, arena)) {
            /* If the mixed_tlab points to an arena, we MUST NOT set 'valid' bits
             * for every apparent cons cell in the to-be-allocated frontier.
             * If cons_tlab points the arena, we're already going to ignore the
             * unused parts because the normal cons fill pattern is 0xFF */
            memset(th->mixed_tlab.free_pointer, 0xFF,
                   (char*)th->mixed_tlab.end_addr - (char*)th->mixed_tlab.free_pointer);
        }
    }

    /* Allocate mark bits for every chunk of 'arena' but not other arenas.
     * In each chunk, set the mark bit for each object. We will then use these bitmaps
     * to accept/reject ambiguous pointers from the stack to the arena. */
    struct arena_memblk* blk = (void*)arena->uw_first_block;
    do {
        int bitmap_size = compute_bitmap_bytes(blk);
        blk->markbits = (void*)os_allocate(bitmap_size);
        if (gencgc_verbose)
            fprintf(stderr, "blk is %lx bytes, will use bitmap size %d @ %p\n",
                    (long)((char*)blk->limit - (char*)blk->allocator_base),
                    bitmap_size, blk->markbits);
        lispobj* where = (void*)blk->allocator_base;
        lispobj *limit = (void*)blk->freeptr;
        while (where < limit) {
            if (*where == (uword_t)-1) { // filler
                where += 2;
            } else {
                if (widetag_of(where) != FILLER_WIDETAG)
                    memblk_set_markbit(blk, where);
                where += object_size(where);
            }
        }

    } while ((blk = blk->next) != NULL);
    for (blk = (void*)arena->uw_huge_objects ; blk ; blk = blk->next) {
        gc_assert(blk->markbits == 0);
        lispobj* allocated_obj = (lispobj*)blk->allocator_base;
        lispobj* obj_end = object_size(allocated_obj) + allocated_obj;
        blk->freeptr = (void*)obj_end;
        if (gencgc_verbose)
            fprintf(stderr, " huge @ %p (%ld bytes wasted)\n",
                    allocated_obj, (long)((char*)blk->limit - (char*)obj_end));
    }
    from_space = -1; // needed for conservative_root_p to ignore page generation
    struct hopscotch_table stack_roots;
    hopscotch_create(&stack_roots, HOPSCOTCH_HASH_FUN_DEFAULT, 0, 32, 0);
    if (is_lisp_pointer(arena->userdata)) hopscotch_put(&stack_roots, arena->userdata, 1);
    for_each_thread(th) {
        if (th->state_word.state == STATE_DEAD) continue;
        determine_stack_roots(th, cur_thread_approx_stackptr, arena, &stack_roots);
    }
    // Reset all arena bitmaps
    blk = (void*)arena->uw_first_block;
    do {
        long bitmap_size = compute_bitmap_bytes(blk);
#ifdef LISP_FEATURE_LINUX
        madvise(blk->markbits, bitmap_size, MADV_DONTNEED);
#else
        memset(blk->markbits, 0, bitmap_size);
#endif
    } while ((blk = blk->next) != NULL);
    extern void gc_set_traced_arena(struct arena*);
    gc_set_traced_arena(arena);
    extern void gc_trace_from_specified_roots(struct hopscotch_table*);
    gc_trace_from_specified_roots(&stack_roots);
    gc_set_traced_arena(0);
    // Count up number of reachable objects
    int nobjects = 0, nhuge = 0, nreachable = 0, nhuge_reachable = 0;
    long sum_nwords = 0, nwords_reachable = 0;
    blk = (void*)arena->uw_first_block;
    do {
        lispobj* where = (void*)blk->allocator_base;
        lispobj *limit = (void*)blk->freeptr;
        while (where < limit) {
            if (*where == (uword_t)-1) { // filler
                where += 2;
            } else {
                ++nobjects;
                sword_t size = object_size(where);
                sum_nwords += size;
                // fprintf(f," object @ %p\n", where);
                if (memblk_get_markbit(blk, where)) {
                    ++nreachable;
                    nwords_reachable += size;
                } else if (widetag_of(where) != FILLER_WIDETAG) {
                    *where = make_filler_header(size);
                    memset(where + 1, 0xFF, (size - 1) * N_WORD_BYTES);
                }
                where += size;
            }
        }
        os_deallocate((void*)blk->markbits, compute_bitmap_bytes(blk));
        blk->markbits = 0;
    } while ((blk = blk->next) != NULL);
    for (blk = (void*)arena->uw_huge_objects ; blk ; blk = blk->next) {
        ++nhuge;
        lispobj* allocated_obj = (lispobj*)blk->allocator_base;
        sword_t size = (lispobj*)blk->freeptr - allocated_obj;
        sum_nwords += size;
        if (blk->markbits) {
            ++nhuge_reachable;
            nwords_reachable += size;
        } else if (widetag_of(allocated_obj) != FILLER_WIDETAG) {
            *allocated_obj = make_filler_header(size);
            memset(allocated_obj + 1, 0xFF, (size - 1) * N_WORD_BYTES);
        }
        blk->markbits = 0;
    }
    /* Now we have to bring the allocatable frontier of any tlab that points
     * to an arena back to a usable state.  It would have gotten stomped on
     * by all the make_filler_header() calls in between its free pointer
     * and its limit. Both mixed and cons tlab need to be made good for use */
    for_each_thread(th) {
        if (th->mixed_tlab.free_pointer < th->mixed_tlab.end_addr
            && in_arena_p((lispobj)th->mixed_tlab.free_pointer, arena)) {
            memset(th->mixed_tlab.free_pointer, 0,
                   (char*)th->mixed_tlab.end_addr - (char*)th->mixed_tlab.free_pointer);
        }
        if (th->cons_tlab.free_pointer < th->cons_tlab.end_addr
            && in_arena_p((lispobj)th->cons_tlab.free_pointer, arena)) {
            memset(th->cons_tlab.free_pointer, 0xFF,
                   (char*)th->cons_tlab.end_addr - (char*)th->cons_tlab.free_pointer);
        }
    }
    extern void dispose_markbits(void);
#if 0
    printf("liveness:  %ld/%ld words, %d/%d regular objects, %d/%d oversized objects\n",
           nwords_reachable, sum_nwords, nreachable, nobjects, nhuge_reachable, nhuge);
#endif
    output[0] = make_fixnum(nobjects);
    output[1] = make_fixnum(nreachable);
    output[2] = make_fixnum(sum_nwords)*N_WORD_BYTES;
    output[3] = make_fixnum(nwords_reachable)*N_WORD_BYTES;
    output[4] = make_fixnum(nhuge);
    output[5] = make_fixnum(nhuge_reachable);

    // Clean up weakness tracking
    struct hash_table *table, *next;
    for (table = weak_hash_tables; table != NULL; table = next) {
        next = table->next_weak_hash_table;
        NON_FAULTING_STORE(table->next_weak_hash_table = (void*)NIL,
                           &table->next_weak_hash_table);
    }
    weak_hash_tables = NULL;

    struct weak_pointer *wp, *next_wp;
    for (wp = weak_pointer_chain; wp != WEAK_POINTER_CHAIN_END; wp = next_wp) {
        gc_assert(widetag_of(&wp->header) == WEAK_POINTER_WIDETAG);
        next_wp = get_weak_pointer_next(wp);
        reset_weak_pointer_next(wp);
    }
    weak_pointer_chain = WEAK_POINTER_CHAIN_END;

    struct cons* vectors = weak_vectors;
    while (vectors) {
        struct vector* vector = (struct vector*)vectors->car;
        vectors = (struct cons*)vectors->cdr;
        UNSET_WEAK_VECTOR_VISITED(vector);
    }
    weak_vectors = 0;

    extern struct hopscotch_table weak_objects; // other than weak pointers
    if (weak_objects.count)
        hopscotch_reset(&weak_objects);

    gc_dispose_private_pages();
    dispose_markbits();
}
#else
int in_arena_p(__attribute__((unused)) lispobj obj,
               __attribute__((unused)) struct arena* arena)
{
  return 0;
}
int markedp_in_arena(__attribute__((unused)) lispobj obj,
                     __attribute__((unused)) struct arena* arena)
{
  return -1;
}
int arena_set_mark_bit(__attribute__((unused)) lispobj obj,
                       __attribute__((unused)) struct arena* arena)
{
  return -1;
}
#endif
