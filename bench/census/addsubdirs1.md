# Startup directory-walk census

The comparison uses NeLisp r106 (`a2e390929`), GNU Emacs 31.1, and
Callgrind 3.24.0. The install root is the parent of GNU's `data-directory`.
The synthetic fixture has 60 `pkg-NN` directories each containing a
`sub/` directory and two empty Lisp files.

The premise binds `load-path` to nil, so its length remains zero even on
a successful walk. A successful walk is visible in
`normal-top-level-add-subdirs-inode-list`. When the caller keeps that list
across calls, every repeat still lists the root, obtains its attributes,
tests its identifier against the visited list, and runs the final reverse.
It skips the entry loop. The fresh-walk census clears the inode list before
each call, and the repeat census opens with an untimed fresh walk.

## Calls per walk

The direct source-level call counts follow the bytecode disassembly and
the counts visible through wrapped function cells. GNU folds cons, member,
nconc, nreverse, and the file-identifier accessor into bytecode operations.
The listing controls call `directory-files` directly with and without
sorting. The walk itself always requests sorting.

| Operation | Fresh install | Fresh synthetic | Either repeat |
| --- | ---: | ---: | ---: |
| `directory-files`, sorted | 87 | 121 | 1 |
| `directory-files`, unsorted | 0 | 0 | 0 |
| `file-attributes`, then identifier | 87 | 121 | 1 |
| `string-match`, initial alphanumeric | 4,568 | 482 | 0 |
| `member`, RCS/CVS exclusions | 4,394 | 240 | 0 |
| `member`, visited inode | 87 | 121 | 1 |
| `file-directory-p` | 4,394 | 240 | 0 |
| `expand-file-name`, direct calls | 172 | 240 | 0 |
| `file-exists-p`, .nosearch | 86 | 120 | 0 |
| Push onto visited inode list | 87 | 121 | 0 |
| Push onto visited directory list | 87 | 121 | 1 |
| Queue insertion, list1 plus nconc | 86 | 120 | 0 |
| `nreverse` | 1 | 1 | 1 |

On the measured GNU 31.1 definition, the dot-entry rejection path executes
12 bytecode operations including loop control. An ordinary non-directory
name executes 20, and an admitted subdirectory executes 36. The paths above
also execute the outer directory loop and the final `nreverse`.

## Retired instructions

Callgrind counts user-space instructions. The table reports
`(Ir(N) - Ir(0)) / N`. Fresh walks use two iterations and the repeat
and isolated listing controls use 500. The NeLisp dump SHA-1 is
`00e64096a4709220dd8fe4253dae85bd3be770f2` and its linked binary SHA-1 is
`6e1d314020ca9807de3ed188452af8e88a8fbc18`.

| Mode | GNU install | NeLisp install | GNU synthetic | NeLisp synthetic |
| --- | ---: | ---: | ---: | ---: |
| Fresh walk | 290,037,253 | 237,370,459 | 20,461,813 | 36,661,670 |
| Repeat walk | 141,932 | 276,925 | 182,802 | 423,851 |
| Sorted root listing | 56,225 | 58,469 | 141,319 | 260,019 |
| Unsorted root listing | 54,756 | 49,539 | 68,917 | 97,279 |

These are exclusive instruction counts for the named entry points over
one fresh walk. Costs of child calls are excluded. Shared symbols can
also be reached by other primitives in the walk, most visibly GNU's
`expand-file-name` and the Lisp VM. Some bytecode opcodes execute their
payload in the VM itself.

| Operation or instruction group | GNU install | NeLisp install | GNU synthetic | NeLisp synthetic |
| --- | ---: | ---: | ---: | ---: |
| directory-files, sorted | 180,937 | 5,581,284 | 34,413 | 534,575 |
| file-attributes | 2,523 | 50,821 | 3,509 | 70,677 |
| string-match entry | 22,840 | 2,922,141 | 2,410 | 306,557 |
| member | 629,424 | 1,964,799 | 173,374 | 585,647 |
| file-directory-p | 101,062 | 3,110,961 | 5,520 | 169,929 |
| expand-file-name | 4,636,483 | 69,257 | 388,250 | 96,627 |
| file-exists-p | 258 | 49,889 | 360 | 69,609 |
| Cons allocation entry, shared | 180,029 | 239,705 | 97,593 | 144,838 |
| nconc | 28,089 | 0 | 72,437 | 0 |
| nreverse, shared | 53,669 | 0 | 10,049 | 0 |
| Bytecode interpreter, shared | 2,063,999 | 4,235,244 | 327,971 | 761,424 |

Both images enter the walk through bytecode. NeLisp's
`wf_bytecode_w_fast_run` calls `wf_bytecode_call` 9,482 times per fresh
install walk and 1,446 per fresh synthetic walk, matching the explicit
call opcodes, including the final load-path splice. Its interpreter's
shared self cost corresponds to about 927 and 1,580 instructions per
examined entry, respectively. GNU's `exec_byte_code'2` corresponds to about
452 and 680. These quotients include the per-directory outer loop and
other bytecode in the profile interval. They are upper bounds on the
entry loop's dispatch cost.

On the install repeat, NeLisp's listing and attributes use 63,854 and
40,591 inclusive Ir. The local handler checks inside them account for
30,365 and 28,154 of those instructions. The visited-set `member` costs
45,031 inclusive Ir. The install inodes on this host have the high bit
set, and 87 comparisons descend into structural equality and bignums.
On the synthetic repeat, sorting 62 names adds about 154,000 Ir over an
unsorted root listing. The unsorted control shows the raw read and name
allocation costs without the merge or comparison costs.

In the fresh walks, the native alphanumeric regexp entry and the
file-name-handler proof are prominent. On the install walk alone the
local handler check underneath `file-directory-p` accounts for about
95.6 million Ir. These paths belong to the regexp and handler lanes.
The reported real init tree and its 176 ms self-time attribution were
unavailable in this public-fixture environment.

To reproduce, load `bench/census/addsubdirs1.el` and call
`addsubdirs-census` in GNU `-Q --batch` or after
`nemacs-runtime-dump-reinit`. Set `ADDSUBDIRS_ROOT` to a public fixture
root, `ADDSUBDIRS_N` to the number of walks, and `ADDSUBDIRS_MODE` to
`fixture` to populate an empty directory, `counts` to count calls, or
`sort` and `nosort` for the listing controls. Set both
`ADDSUBDIRS_REUSE=1` and `ADDSUBDIRS_WARM=1` for the repeat profile.
Pass the zero-iteration and timed Callgrind traces to
`addsubdirs1-ir.py`, adding `--binary target/nelisp` for the linked
NeLisp addresses.
