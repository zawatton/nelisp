;;; nelisp-lookup-status-leaves-test.el --- Status lookup leaf oracles -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)

(defconst nelisp-lookup-status-leaves-test--c
  "#include <stdint.h>
#include <stdio.h>
#include <string.h>
uint64_t nl_thread_registry, nl_root_pin_control[7], local_choice, bad_tag, alias_marker;
uint64_t wf_bytecode_w_local_cell(uint64_t e,uint64_t r){return local_choice;}
uint64_t nl_string_read64(uint64_t p,uint64_t o){uint64_t v;memcpy(&v,(void*)(p+o),8);return v;}
uint64_t nl_string_read8(uint64_t p,uint64_t o){return *(uint8_t*)(p+o);}
uint64_t nl_val_tag(uint64_t w){if(w<8)bad_tag=1;return 16;}
uint64_t nl_uninterned_symbol_equal(uint64_t w,uint64_t marker){return w==marker || w==alias_marker;}
extern uint64_t wf_bytecode_w_unbound_p(uint64_t,uint64_t);
extern uint64_t nl_lex_walk_s(uint64_t,uint64_t,uint64_t,uint64_t);
extern uint64_t nl_gv_fast_s(uint64_t,uint64_t,uint64_t);
extern uint64_t wf_bytecode_w_local_read_s(uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
 _Alignas(8) uint64_t env[24]={0}, sym[4]={4,0,0,0}, rec[4]={0};
 _Alignas(8) uint64_t backing[2]={0}, frame[3]={12|(1<<8),0,0};
 _Alignas(8) uint64_t spine[2]={0,3}, pair[2]={0,0};
 uint64_t name=(uint64_t)sym+6,out=99;
 const uint64_t words[]={0,2,3,1,7,9};
 rec[2]=(uint64_t)backing+6;rec[3]=5;
 backing[1]=(uint64_t)frame+6;frame[2]=(uint64_t)spine+2;
 spine[0]=(uint64_t)pair+2;pair[0]=name;
 for(unsigned i=0;i<6;i++){
  pair[1]=words[i];sym[2]=words[i];out=99;
  CHECK(nl_lex_walk_s((uint64_t)rec+6,name,2,(uint64_t)&out)==0 && out==words[i]);
  out=99;CHECK(nl_gv_fast_s((uint64_t)env,name,(uint64_t)&out)==0 && out==words[i]);
  CHECK(wf_bytecode_w_unbound_p((uint64_t)env,words[i])==0 && !bad_tag);
 }
 CHECK(wf_bytecode_w_unbound_p((uint64_t)env,(uint64_t)(env+8))==1 && !bad_tag);
 _Alignas(8) uint64_t objects[6][3]={{4},{8},{11},{16},{17},{18}};
 for(unsigned i=0;i<6;i++){
  CHECK(wf_bytecode_w_unbound_p((uint64_t)env,(uint64_t)objects[i]+6)==0 && !bad_tag);
 }
 alias_marker=(uint64_t)objects[3]+6;
 CHECK(wf_bytecode_w_unbound_p((uint64_t)env,alias_marker)==1 && !bad_tag);
 alias_marker=0;
 pair[0]=name+8;out=99;
 CHECK(nl_lex_walk_s((uint64_t)rec+6,name,2,(uint64_t)&out)==2 && out==99);
 backing[1]=3;out=99;
 CHECK(nl_lex_walk_s((uint64_t)rec+6,name,2,(uint64_t)&out)==3 && out==99);
 env[21]=1;out=99;
 CHECK(nl_gv_fast_s((uint64_t)env,name,(uint64_t)&out)==3 && out==99);
 _Alignas(8) uint64_t lsym[3]={516,0,0},blv[3]={0},lcell[3]={4,0,0};
 lsym[2]=(uint64_t)blv+6;blv[1]=8198;
 for(unsigned i=0;i<6;i++){
  blv[2]=words[i];lcell[2]=words[i];local_choice=UINT64_MAX;out=99;
  CHECK(wf_bytecode_w_local_read_s((uint64_t)env,(uint64_t)lsym+6,(uint64_t)&out)==0 && out==words[i]);
  local_choice=(uint64_t)lcell+6;out=99;
  CHECK(wf_bytecode_w_local_read_s((uint64_t)env,(uint64_t)lsym+6,(uint64_t)&out)==0 && out==words[i]);
 }
 local_choice=0;out=99;
 CHECK(wf_bytecode_w_local_read_s((uint64_t)env,(uint64_t)lsym+6,(uint64_t)&out)==2 && out==99);
 local_choice=(uint64_t)lcell+6;lcell[0]=260;out=99;
 CHECK(wf_bytecode_w_local_read_s((uint64_t)env,(uint64_t)lsym+6,(uint64_t)&out)==2 && out==99);
 puts(\"LOOKUP-LEAVES-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-lookup-status/lexical-global-and-broken-control ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((root (expand-file-name ".." (file-name-directory
                                     (locate-library "nelisp-lookup-status-test"))))
         (file (expand-file-name "lisp/nelisp-cc-frame-stack-find.el" root))
         (lex (nelisp-lookup-status-test--definition file 'nl_lex_walk_s))
         (global (nelisp-lookup-status-test--definition file 'nl_gv_fast_s))
         (local (nelisp-lookup-status-test--definition
                 (expand-file-name "scripts/nelisp-standalone-build.el" root)
                 'wf_bytecode_w_local_read_s))
         (unbound (nelisp-lookup-status-test--definition
                   (expand-file-name "scripts/nelisp-standalone-build.el" root)
                   'wf_bytecode_w_unbound_p))
         (dir (make-temp-file "lookup-leaves-status-" t)))
    (unwind-protect
        (dolist (broken '(nil lexical localized unbound))
          (let* ((stem (expand-file-name (if broken (symbol-name broken) "fixed") dir))
                 (object (concat stem ".o")) (cfile (concat stem ".c"))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 (source (if (eq broken 'lexical)
                             `(defun nl_lex_walk_s (frames name mode outw)
                                (let* ((rc ,(car (last lex))))
                                  (if (= rc 0)
                                      (if (= (ptr-read-u64 outw 0) 0) 2 rc) rc)))
                           lex))
                 (local-source
                  (if (eq broken 'localized)
                      `(defun wf_bytecode_w_local_read_s (env obj outw)
                         (let* ((rc ,(car (last local))))
                           (if (= rc 0)
                               (if (= (ptr-read-u64 outw 0) 0) 2 rc) rc)))
                    local))
                 (unbound-source
                  (if (eq broken 'unbound)
                      '(defun wf_bytecode_w_unbound_p (env w)
                         (if (= (logand w 1) 1) 0
                           (if (= (nl_val_tag w) 16)
                               (nl_uninterned_symbol_equal w (+ env 64)) 0)))
                    unbound)))
            (with-temp-file cfile (insert nelisp-lookup-status-leaves-test--c))
            (nelisp-aot-compile-to-object `(seq ,source ,global ,local-source ,unbound-source) object)
            (with-temp-buffer
              (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie"
                                       cfile object "-o" stem) 0)
                (error "C oracle build: %s" (buffer-string))))
            (let ((rc (call-process stem nil nil nil)))
              (if broken (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))

(provide 'nelisp-lookup-status-leaves-test)

(ert-deftest nelisp-lookup-status/generic-binding-kinds-patch ()
  ;; The reader connects lexical-before-dynamic selection by function name.
  ;; A newly split entry must enter that same transform; otherwise it reads
  ;; the generic frame order during cold bootstrap (defun declarations).
  (let* ((root (expand-file-name ".." (file-name-directory
                                     (locate-library "nelisp-lookup-status-test"))))
         (driver (expand-file-name "scripts/nelisp-standalone-build.el" root))
         (provider (expand-file-name "lisp/nelisp-cc-env-lookup-value.el" root))
         (patch (nelisp-lookup-status-test--definition
                 driver 'nelisp-standalone--patch-binding-kinds))
         (entry (nelisp-lookup-status-test--definition provider 'nelisp_env_lookup_value_s)))
    (eval patch t)
    (cl-letf (((symbol-function 'nelisp-standalone--patch-n3) #'identity))
      (dolist (broken '(nil t))
        (let* ((form (if broken
                         (cons 'defun (cons 'unrecognized-status-entry (cddr entry)))
                       entry))
               (actual (nelisp-standalone--patch-binding-kinds (list 'seq form)))
               (text (prin1-to-string actual)))
          (should (eq (not (null (string-match-p
                                 "extern-call nelisp_frame_stack_find_value_raw " text)))
                      (not broken)))
          (should (eq (not (null (string-match-p
                                 "nelisp_frame_stack_find_kind frames-ptr name-ptr 0 1" text)))
                      (not broken))))))))
