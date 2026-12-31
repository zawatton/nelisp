#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

extern uint64_t nl_cold_reloc_pack_write(uint64_t, uint64_t, uint64_t, uint64_t);
extern uint64_t nl_cold_reloc_table_valid_p(uint64_t, uint64_t, uint64_t);
extern uint64_t nl_cold_reloc(uint64_t, uint64_t, uint64_t, uint64_t, uint64_t);
extern uint64_t nl_cold_reloc_unpack(uint64_t, uint64_t, uint64_t, uint64_t, uint64_t);
extern uint64_t nl_cold_reloc_rebase(uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t);

static uint64_t stream[256];
static size_t used;
uint64_t test_alloc(uint64_t n) { return (uintptr_t)calloc(1, n); }
uint64_t test_free(uint64_t p, uint64_t n) { (void)n; free((void *)p); return 0; }
uint64_t test_write(uint64_t fd, uint64_t p, uint64_t n, uint64_t off) {
    (void)fd; (void)off;
    if (n > sizeof(stream) - used) return 0;
    memcpy((char *)stream + used, (void *)p, n);
    used += n;
    return n;
}
#define CHECK(x) do { if (!(x)) { fprintf(stderr, "line %d\n", __LINE__); return 1; } } while (0)

int main(void) {
    uint64_t entries[8], original[256] = {0}, region[256], intern[8];
    const uint64_t size = sizeof(region), fixed_ds = 0x10000000, fixed_ib = 0x20000000;
    uint64_t ds = (uintptr_t)region, ib = (uintptr_t)intern;
    for (unsigned tag = 0; tag < 8; ++tag) {
        unsigned word = 17 * tag;
        entries[7 - tag] = 8 * word + tag; /* Writer must sort. */
        original[word] = (tag & 1 ? size + 8 : 32) + tag;
    }
    original[200] = 3; /* v1 Lisp nil, distinct from empty word 201. */
    CHECK(nl_cold_reloc_table_valid_p((uintptr_t)entries, 8, size) == 1);
    uint64_t written = nl_cold_reloc_pack_write(0, (uintptr_t)entries, 8, size);
    CHECK(written == used);
    CHECK(stream[0] == 1380732981 && stream[1] == used - 16);
    memcpy(region, original, size);
    CHECK(nl_cold_reloc_unpack((uintptr_t)stream, 8, ds, size, ib) == 1);
    for (unsigned tag = 0; tag < 8; ++tag)
        CHECK(region[tag * 17] == (tag & 1 ? ib + 8 : ds + 32) + tag);
    CHECK(region[200] == 3 && region[201] == 0);
    memcpy(region, original, size);
    nl_cold_reloc((uintptr_t)entries, 8, ds, size, ib);
    for (unsigned tag = 0; tag < 8; ++tag)
        CHECK(region[tag * 17] == (tag & 1 ? ib + 8 : ds + 32) + tag);
    CHECK(region[200] == 3 && region[201] == 0);
    for (unsigned tag = 0; tag < 8; ++tag)
        region[tag * 17] = (tag & 1 ? fixed_ib + 8 : fixed_ds + 32) + tag;
    CHECK(nl_cold_reloc_rebase((uintptr_t)stream, 8, ds, size, ib, fixed_ds, fixed_ib) == 1);
    for (unsigned tag = 0; tag < 8; ++tag)
        CHECK(region[tag * 17] == (tag & 1 ? ib + 8 : ds + 32) + tag);
    CHECK(region[200] == 3 && region[201] == 0);
    entries[0] = size + 7;
    CHECK(nl_cold_reloc_table_valid_p((uintptr_t)entries, 8, size) == 0);
    CHECK(nl_cold_reloc_pack_write(0, (uintptr_t)entries, 8, size) == 0);
    return 0;
}
