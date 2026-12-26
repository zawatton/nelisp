# Step c design notes (decided, not implemented)

SB = scripts/nelisp-standalone-build.el. Line numbers are of commit 78be6fdf.

## Product files
- The writer turns the linked runtime itself into the library; same image and build digest.
- `.so`: ET_DYN, same vaddrs as target/nelisp, new program headers over the old
  interp/hash area (free 0x40..0x1730, `.plt` starts at 0x401730). Pages of .rodata that
  hold abs64 sites: own RW + RELRO segment, the rest R. After .bss: dynsym/gnu.hash/versions/rela,
  glue code, glue data, page-aligned payload (image, files, index, start form), PT_NOTE "NeLisp".
- `.a`: ET_REL with .text, .rodata, .data, .bss, .got and relocations from the linker's site lists.
- `.dll`: sections of nelisp.exe at the same RVAs, plus .reloc, exports, glue, payload, DllMain.
  Redirect import thunks (VirtualAlloc, VirtualFree, ExitProcess, GetStdHandle, Read/WriteFile) at write time.
- `.lib`: COFF; more than 65535 relocations need IMAGE_SCN_LNK_NRELOC_OVFL.
- Linker map (new file beside the runtime): abs64 sites, cross-section pc32 sites, symbols.
  ELF symbols can also be read from .symtab. .rodata should start on a new page.
- The glue is compiled by the step a compiler when the library is written, not into the runtime.

## Hooks needed in the runtime
- New BSS block `nl_library_hooks` in its own unit (not in the arena BSS unit: its shape is tested and proved).
- Rewrite at SB 2827 and 4077 (Linux x86-64), after the protocol proofs:
  `(syscall-direct 9 ..)` -> `nl_library_mmap`, `11` -> `nl_library_munmap`,
  `231` with 88, 97 or `code` -> `nl_library_exit` (NOT 0 or 127: fork children must really exit),
  `1` with fd 1/2 -> `nl_library_write`, `0` with fd 0 -> `nl_library_read`.
- Lisp level syscalls all pass through `nl_os_interpreted_syscall` (SB 68397): handle 9, 11, 1, 0 there.
- `nl_os_sigpipe`: nothing in library mode; the glue blocks SIGPIPE per thread; exec children must unblock it.
- `nl_boot_application` / `_source` (scripts/nelisp-boot-image.el): in library mode take fd or handle,
  image offset and size, start form pointer and size from the hook block. Origin 0 = plain image file.

## Runtime model
- The runtime runs as a coroutine on its own 1 GiB NORESERVE stack; `driver(sp0)` gets a synthetic
  argc/argv/envp block. An asm switch moves between host and runtime stack (Windows: also the TEB stack fields).
  So all Lisp values are on the scanned runtime stack, whichever thread calls.
- The start form is Lisp and loops: yield through `ptr-call`, serve the request, yield the status.
  Callbacks run on the host stack; nested calls resume the coroutine.
- Entry thunk (id in r11) saves argument registers in a frame; marshalling by signature is Lisp.
- Lock: recursive by thread pointer + futex / SRWLOCK. Status codes: OK, ERROR_SIGNAL, THROW, EXIT, BUSY,
  STATE, ARGUMENT, MEMORY, IMAGE, VERSION.
- One runtime: Linux `dl_iterate_phdr` note scan, elected inside a nested iteration; Windows named mapping
  with the pid. Different ABI or build digest -> VERSION with text. Provider kept by dlopen(RTLD_NOLOAD).
- Library file found from the payload address: /proc/self/maps, or GetModuleHandleEx + section headers.
- Shutdown with held handles or inside a callback -> BUSY. The last user's shutdown unmaps the interval table,
  clears .bss, restores .data. DT_FINI/DllMain free what is left.
- Heap limit is enforced in the mmap hook. Exit code 88 -> MEMORY, `kill-emacs` -> EXIT.
- Returned strings, bytes and vectors are malloc copies (Windows: process heap), freed with PREFIX_free.
- C value: 24 bytes, type + size + union, vectors recursive. Last error: per thread (pthread key / Fls).
- Image words that point into the binary: only `nl_empty_vector|6` (687 in the editor dump, 198 in .cold);
  the writer stores their offsets, the glue patches them. Six movabs in .text -> lea at write time.
