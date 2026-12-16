;;; nelisp-lookup-status-test.el --- Plain-cell status ABI -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'nelisp-aot-compiler)

(defun nelisp-lookup-status-test--definition (file name)
  "Read one generated definition without loading the complete build driver."
  (with-temp-buffer
    (insert-file-contents file)
    (catch 'found
      (condition-case nil
          (while t
            (let ((pending (list (read (current-buffer)))))
              (while pending
                (let ((node (pop pending)))
                  (when (consp node)
                    (when (and (eq (car node) 'defun) (eq (cadr node) name))
                      (throw 'found node))
                    (push (car node) pending)
                    (push (cdr node) pending))))))
        (end-of-file (error "No generated definition %s" name))))))

(defconst nelisp-lookup-status-test--c
  "#include <stdint.h>
#include <stdio.h>
#include <string.h>
uint64_t nl_string_read64(uint64_t p,uint64_t off){uint64_t v;memcpy(&v,(void*)(p+off),8);return v;}
extern uint64_t nl_ent_plain_value_s(uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
  _Alignas(8) uint64_t obj[9]={4,0,0,0,0,0,0,0,0};
  uint64_t w=(uint64_t)obj+6, out=99;
  const uint64_t values[]={0,2,3,1,7,8198};
  for(unsigned i=0;i<6;i++){
    obj[0]=4;obj[2]=values[i];out=99;
    CHECK(nl_ent_plain_value_s(w,(uint64_t)&out)==0 && out==values[i]);
    obj[0]=4|(3<<8);out=99;
    CHECK(nl_ent_plain_value_s(w,(uint64_t)&out)==0 && out==values[i]);
    obj[0]=12|(9<<8);obj[6]=3;obj[7]=3;out=99;
    CHECK(nl_ent_plain_value_s(w,(uint64_t)&out)==0 && out==values[i]);
  }
  const uint64_t declined[]={4|(1<<8),4|(2<<8),8,12|(9<<8)};
  for(unsigned i=0;i<4;i++){
    obj[0]=declined[i];obj[6]=7;out=99;
    CHECK(nl_ent_plain_value_s(w,(uint64_t)&out)==2 && out==99);
  }
  out=99;CHECK(nl_ent_plain_value_s(3,(uint64_t)&out)==2 && out==99);
  puts(\"LOOKUP-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-lookup-status/native-and-broken-control ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((root (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name
                                                              (locate-library "nelisp-lookup-status-test")))))
         (form (nelisp-lookup-status-test--definition
                (expand-file-name "scripts/nelisp-standalone-build.el" root)
                'nl_ent_plain_value_s))
         (dir (make-temp-file "lookup-status-" t)))
    (unwind-protect
        (dolist (broken '(nil t))
          (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
                 (object (concat stem ".o")) (cfile (concat stem ".c"))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 ;; Mutate successful zero back into a decline. The independent
                 ;; oracle must fail, even though every current-v1 value works.
                 (source (if broken
                             `(defun nl_ent_plain_value_s (entry outw)
                                (let* ((rc ,(car (last form))))
                                  (if (= rc 0)
                                      (if (= (heap-read-u64 outw 0) 0) 2 rc) rc)))
                           form)))
            (with-temp-file cfile (insert nelisp-lookup-status-test--c))
            (nelisp-aot-compile-to-object `(seq ,source) object)
            (with-temp-buffer
              (let ((rc (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem)))
                (unless (= rc 0) (error "C oracle build: %s" (buffer-string)))))
            (let ((rc (call-process stem nil nil nil)))
              (if broken (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))


(defconst nelisp-lookup-status-test--generic-c
  "#include <stdint.h>
#include <stdio.h>
#include <string.h>
uint64_t nl_string_read64(uint64_t p,uint64_t off){uint64_t v;memcpy(&v,(void*)(p+off),8);return v;}
static uint64_t object, redirect, payload, unbound, fallback;
static unsigned local_hit,dynamic_calls;
uint64_t nelisp_mirror_lookup_entry_owned(uint64_t e,uint64_t s){return object;}
uint64_t nl_sym_direct_env_p(uint64_t e){return 1;}
uint64_t nl_sym_redirect(uint64_t o){return redirect;}
uint64_t nl_ent_w(uint64_t o,uint64_t k){return k==4?o:payload;}
uint64_t wf_bytecode_w_unbound_p(uint64_t e,uint64_t w){return unbound;}
uint64_t wf_bytecode_w_local_read(uint64_t e,uint64_t o){return fallback;}
uint64_t wf_bytecode_w_local_read_s(uint64_t e,uint64_t o,uint64_t out){if(!local_hit)return 2;*(uint64_t*)out=payload;return 0;}
uint64_t bf_dynamic_lookup_s(uint64_t e,uint64_t s,uint64_t p){dynamic_calls++;return fallback==0?1:2;}
extern uint64_t nl_sym_find_value_general_s(uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
 uint64_t out=99; object=8198;
 const uint64_t words[]={0,2,3,1,7,8198};
 for(unsigned r=0;r<2;r++)for(unsigned i=0;i<6;i++){
  redirect=r?3:0;payload=words[i];out=99;
  CHECK(nl_sym_find_value_general_s(0,8198,(uint64_t)&out)==0 && out==words[i]);
 }
 object=0;out=99;
 CHECK(nl_sym_find_value_general_s(0,8198,(uint64_t)&out)==2 && out==99);
 object=8198;unbound=1;redirect=0;out=99;
 CHECK(nl_sym_find_value_general_s(0,8198,(uint64_t)&out)==2 && out==99);
 unbound=0;redirect=1;fallback=0;out=99;
 CHECK(nl_sym_find_value_general_s(0,8198,(uint64_t)&out)==1 && out==99);
 redirect=2;fallback=2;out=99;
 CHECK(nl_sym_find_value_general_s(0,8198,(uint64_t)&out)==2 && out==99);
 local_hit=1;redirect=2;unbound=0;
 for(unsigned i=0;i<6;i++){
  payload=words[i];out=99;dynamic_calls=0;
  CHECK(nl_sym_find_value_general_s(0,8198,(uint64_t)&out)==0 && out==words[i] && dynamic_calls==0);
 }
 puts(\"GENERIC-LOOKUP-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-lookup-status/generic-and-broken-control ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((root (expand-file-name ".." (file-name-directory
                                     (locate-library "nelisp-lookup-status-test"))))
         (file (expand-file-name "scripts/nelisp-standalone-build.el" root))
         (form (nelisp-lookup-status-test--definition file 'nl_sym_find_value_general_s))
         (dir (make-temp-file "generic-status-" t)))
    (unwind-protect
        (dolist (broken '(nil zero cache))
          (let* ((stem (expand-file-name (if broken (symbol-name broken) "fixed") dir))
                 (object (concat stem ".o")) (cfile (concat stem ".c"))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 (source (cond ((eq broken 'zero)
                             `(defun nl_sym_find_value_general_s (env sym outw)
                                (let* ((rc ,(car (last form))))
                                  (if (= rc 0)
                                      (if (= (ptr-read-u64 outw 0) 0) 2 rc) rc)))
                           )
                          ((eq broken 'cache)
                           (cl-subst 2 '(wf_bytecode_w_local_read_s env obj outw) form :test #'equal))
                          (t form))))
            (with-temp-file cfile (insert nelisp-lookup-status-test--generic-c))
            (nelisp-aot-compile-to-object `(seq ,source) object)
            (with-temp-buffer
              (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie"
                                       cfile object "-o" stem) 0)
                (error "C oracle build: %s" (buffer-string))))
            (let ((rc (call-process stem nil nil nil)))
              (if broken (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))

(provide 'nelisp-lookup-status-test)
