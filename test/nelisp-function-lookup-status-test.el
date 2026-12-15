;;; nelisp-function-lookup-status-test.el --- Function cell result protocol -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)
(require 'nelisp-cc-env-lookup-function)

(defconst nelisp-function-lookup-status-test--c
 "#include <stdint.h>
#include <stdio.h>
#include <string.h>
static uint64_t entry=8198,payload;
uint64_t nl_string_read64(uint64_t p,uint64_t o){uint64_t v;memcpy(&v,(void*)(p+o),8);return v;}
uint64_t nl_string_read8(uint64_t p,uint64_t o){return *(uint8_t*)(p+o);}
uint64_t nelisp_mirror_lookup_entry_owned(uint64_t m,uint64_t n){return entry;}
uint64_t nl_record_slot_word(uint64_t e,uint64_t k){return payload;}
uint64_t nl_val_tag(uint64_t w){return w==payload && payload>4095 && !(w&7)?16:0;}
uint64_t nl_word_payload(uint64_t w){return *(uint64_t*)(w+8);}
extern uint64_t nelisp_env_lookup_function_raw_s(uint64_t,uint64_t,uint64_t,uint64_t);
extern uint64_t nelisp_env_lookup_function_s(uint64_t,uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
 _Alignas(8) uint64_t sym[4]={4,0,0,0},marker[4]={16,123456,0,0},subr[2]={20,8194};
 uint64_t out,name=(uint64_t)sym+6,unbound=(uint64_t)marker;
 const uint64_t words[]={0,2,3,1,7};
 for(unsigned i=0;i<5;i++){
  sym[3]=payload=words[i];out=99;
  CHECK(nelisp_env_lookup_function_raw_s(0,unbound,name,(uint64_t)&out)==0 && out==words[i]);
  out=99;CHECK(nelisp_env_lookup_function_s(0,unbound,name,(uint64_t)&out)==0 && out==words[i]);
  out=99;CHECK(nelisp_env_lookup_function_raw_s(0,unbound,3,(uint64_t)&out)==0 && out==words[i]);
 }
 sym[3]=(uint64_t)subr+6;out=99;
 CHECK(nelisp_env_lookup_function_raw_s(0,unbound,name,(uint64_t)&out)==0 && out==(uint64_t)subr+6);
 out=99;CHECK(nelisp_env_lookup_function_s(0,unbound,name,(uint64_t)&out)==0 && out==8194);
 sym[3]=payload=unbound;out=99;
 CHECK(nelisp_env_lookup_function_raw_s(0,unbound,name,(uint64_t)&out)==2 && out==99);
 out=99;CHECK(nelisp_env_lookup_function_raw_s(0,unbound,3,(uint64_t)&out)==2 && out==99);
 entry=0;out=99;
 CHECK(nelisp_env_lookup_function_raw_s(0,unbound,3,(uint64_t)&out)==2 && out==99);
 puts(\"FUNCTION-LOOKUP-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-function-lookup-status/native-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((forms (cdr nelisp-cc-env-lookup-function--source))
        (raw (cl-find 'nelisp_env_lookup_function_raw_s forms :key #'cadr))
        (legacy (cl-find 'nelisp_env_lookup_function_s forms :key #'cadr))
        (dir (make-temp-file "function-status-" t)))
  (should raw) (should legacy)
  (unwind-protect
   (dolist (broken '(nil t))
    (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
           (object (concat stem ".o")) (cfile (concat stem ".c"))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
           (source (if broken
                       `(defun nelisp_env_lookup_function_raw_s (mirror-ptr unbound-ptr name-ptr outw)
                          (let* ((rc ,(car (last raw))))
                            (if (= rc 0) (if (= (ptr-read-u64 outw 0) 2) 2 rc) rc))) raw)))
     (with-temp-file cfile (insert nelisp-function-lookup-status-test--c))
     (nelisp-aot-compile-to-object `(seq ,source ,legacy) object)
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem) 0)
       (error "C oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))

(provide 'nelisp-function-lookup-status-test)
