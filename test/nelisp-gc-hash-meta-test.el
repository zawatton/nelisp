;;; nelisp-gc-hash-meta-test.el --- Non-owning hash identity cache -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)

(defconst nelisp-gc-hash-meta-test--c
 "#include <stdint.h>
#include <stdio.h>
#include <string.h>
uint64_t nl_gc_typed_state[16];
static uint64_t fresh=1,strong,storage,typed;
uint64_t nl_string_read64(uint64_t p,uint64_t o){uint64_t v;memcpy(&v,(void*)(p+o),8);return v;}
uint64_t nl_string_read8(uint64_t p,uint64_t o){return *(uint8_t*)(p+o);}
uint64_t nl_word_payload(uint64_t w){return w-6;}
uint64_t nl_gc_mark_block(uint64_t p){return fresh;}
uint64_t nl_gc_typed_vectorlike(uint64_t p,uint64_t kind,uint64_t n,uint64_t mr){typed+=(kind==8 && mr==2)?1:100;return 0;}
uint64_t nl_gc_mark_slots(uint64_t p,uint64_t first,uint64_t n){for(uint64_t i=first;i<first+n;i++)strong|=1ULL<<(i-1);return 0;}
uint64_t nl_vector_slot_word(uint64_t w,uint64_t i){return 100+i;}
uint64_t nl_gc_weak_mark_word(uint64_t w){strong|=1ULL<<(w-100);return 0;}
uint64_t nl_gc_weak_preserve_vector_storage(uint64_t w){storage|=1ULL<<(w-100);return 0;}
extern uint64_t nl_gc_mark_hash_meta(uint64_t);
extern uint64_t nl_gc_weak_preserve_meta(uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
 _Alignas(8) uint64_t meta[32]={0};uint64_t w=(uint64_t)meta+6;
 const uint64_t modes[]={0,1,4};
 for(unsigned mode=0;mode<3;mode++)for(unsigned kind=1;kind<=2;kind++)for(unsigned n=0;n<=15;n++){
  nl_gc_typed_state[0]=modes[mode];
  meta[0]=8|((uint64_t)n<<8);uint64_t expected=((1ULL<<n)-1)&~(1ULL<<7);
  strong=storage=typed=0;fresh=kind;nl_gc_mark_hash_meta(w);CHECK(strong==expected && !storage && typed==(kind==2 && mode!=0));
  strong=storage=typed=0;fresh=0;nl_gc_mark_hash_meta(w);CHECK(!strong && !storage && !typed);
  strong=storage=typed=0;fresh=kind;nl_gc_weak_preserve_meta(w);
  CHECK(strong==(expected&~(1ULL<<11)) && storage==(expected&(1ULL<<11)) && !typed);
 }
 puts(\"HASH-META-ROOTS PASS\");return 0;
}")

(ert-deftest nelisp-gc-hash-meta/non-owning-cache-and-broken-controls ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((root (expand-file-name ".." (file-name-directory
                                     (locate-library "nelisp-lookup-status-test"))))
         (file (expand-file-name "scripts/nelisp-standalone-build.el" root))
         (strong (nelisp-lookup-status-test--definition file 'nl_gc_mark_hash_meta))
         (weak (nelisp-lookup-status-test--definition file 'nl_gc_weak_preserve_meta))
         (dir (make-temp-file "hash-meta-roots-" t)))
    (unwind-protect
        (dolist (broken '(nil strong weak))
          (let* ((stem (expand-file-name (if broken (symbol-name broken) "fixed") dir))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 (strong-form
                  (if (eq broken 'strong)
                      (cl-subst '(if (< n 8) n 8) '(if (< n 7) n 7)
                                strong :test #'equal)
                    strong))
                 (weak-form (if (eq broken 'weak)
                                (cl-subst 0 '(= i 7) weak :test #'equal) weak)))
            (with-temp-file (concat stem ".c") (insert nelisp-gc-hash-meta-test--c))
            (nelisp-aot-compile-to-object `(seq ,strong-form ,weak-form) (concat stem ".o"))
            (with-temp-buffer
              (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie"
                                       (concat stem ".c") (concat stem ".o") "-o" stem) 0)
                (error "C hash metadata oracle build: %s" (buffer-string))))
            (let ((rc (call-process stem nil nil nil)))
              (if broken (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))

(provide 'nelisp-gc-hash-meta-test)
