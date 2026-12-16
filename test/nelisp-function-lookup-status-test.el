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

(defconst nelisp-function-lookup-status-test--predicate-c
 "#include <stdint.h>
#include <stdio.h>
#include <string.h>
static uint64_t fallback,generic_calls,identity_calls,marker_identity=123456;
uint64_t nl_string_read64(uint64_t p,uint64_t o){uint64_t v;memcpy(&v,(void*)(p+o),8);return v;}
uint64_t nl_string_read8(uint64_t p,uint64_t o){return *(uint8_t*)(p+o);}
uint64_t wf_word_view(uint64_t w){return w;}
uint64_t nelisp_env_lookup_function_raw_w(uint64_t e,uint64_t u,uint64_t n,uint64_t pad){return fallback;}
uint64_t nl_uninterned_symbol_equal(uint64_t w,uint64_t marker){
 identity_calls++;
 if(w<8 || (w&1))return 0;
 uint64_t low=w&7,p=w-(low==6?6:0);
 if(low!=0 && low!=6)return 0;
 return ((*(uint64_t*)p)&63)==16 && *(uint64_t*)marker==16 && *(uint64_t*)(p+8)==*(uint64_t*)(marker+8);
}
uint64_t wf_bytecode_w_unbound_p(uint64_t e,uint64_t w){generic_calls++;return nl_uninterned_symbol_equal(w,e+64);}
extern uint64_t bf_function_cell_w(uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
 _Alignas(8) uint64_t env[24]={0},sym[4]={4,0,0,0};
 _Alignas(8) uint64_t obj[3]={0,0,0};
 uint64_t name=(uint64_t)sym+6;
 env[8]=16;env[9]=marker_identity;
 const uint64_t tiny[]={0,2,3,1,7},want[]={3,3,3,1,7};
 for(unsigned i=0;i<5;i++){
  sym[3]=fallback=tiny[i];
  CHECK(bf_function_cell_w(name,(uint64_t)env)==want[i]);
  CHECK(bf_function_cell_w(7,(uint64_t)env)==want[i]);
 }
 const uint64_t kinds[]={4,8,11,16,17,18,20};
 for(unsigned i=0;i<7;i++)for(unsigned direct=0;direct<2;direct++){
  uint64_t old_calls=identity_calls;
  obj[0]=kinds[i];obj[1]=987654;
  sym[3]=fallback=(uint64_t)obj+(direct?6:0);
  CHECK(bf_function_cell_w(name,(uint64_t)env)==fallback);
  CHECK(bf_function_cell_w(7,(uint64_t)env)==fallback);
  if(kinds[i]!=16)CHECK(identity_calls==old_calls);
  if(kinds[i]==16){
   obj[1]=marker_identity;
   CHECK(bf_function_cell_w(name,(uint64_t)env)==3);
   CHECK(bf_function_cell_w(7,(uint64_t)env)==3);
  }
 }
 CHECK(generic_calls==0);
 puts(\"FUNCTION-CELL-PREDICATE PASS\");return 0;
}")

(ert-deftest nelisp-function-lookup-status/predicate-word-and-broken-control ()
  ;; commandp/functionp already classified the cell WORD. Keep their hot
  ;; path independent of the general status consumer's classification.
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((root (expand-file-name ".." (file-name-directory
                                     (locate-library "nelisp-lookup-status-test"))))
         (form (nelisp-lookup-status-test--definition
                (expand-file-name "scripts/nelisp-standalone-build.el" root)
                'bf_function_cell_w))
         (dir (make-temp-file "function-predicate-" t)))
    (unwind-protect
        (dolist (broken '(nil t))
          (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 (source (if broken
                             (cl-subst '(wf_bytecode_w_unbound_p env w)
                                       '(nl_uninterned_symbol_equal w (+ env 64))
                                       form :test #'equal)
                           form)))
            (when broken (should-not (equal source form)))
            (with-temp-file (concat stem ".c")
              (insert nelisp-function-lookup-status-test--predicate-c))
            (nelisp-aot-compile-to-object `(seq ,source) (concat stem ".o"))
            (with-temp-buffer
              (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie"
                                       (concat stem ".c") (concat stem ".o") "-o" stem) 0)
                (error "C predicate oracle build: %s" (buffer-string))))
            (let ((rc (call-process stem nil nil nil)))
              (if broken (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))

(provide 'nelisp-function-lookup-status-test)
