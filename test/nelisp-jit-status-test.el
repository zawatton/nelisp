;;; nelisp-jit-status-test.el --- JIT result protocol -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)

(defconst nelisp-jit-status-test--c
 "#include <stdint.h>
#include <stdio.h>
static uint64_t rec[8],cv[4],rv[4],env[32],pool[4096],next;
static uint64_t payload,callback,lookup=0,disabled=0,calls,fnword=41,interned=1;
static uint64_t func,constants,result;
uint64_t nl_string_read64(uint64_t p,uint64_t off){return *(uint64_t*)(p+off);}
uint64_t nl_alloc_bytes(uint64_t n,uint64_t align){uint64_t p=(uint64_t)(pool+next);next+=(n+7)/8;return p;}
uint64_t nl_record_slot_word(uint64_t f,uint64_t i){return i==0?1:i==1?64:i==2?constants:5;}
uint64_t nl_val_tag(uint64_t w){return w==constants?8:w==64?14:(w&3)==1?2:17;}
uint64_t nl_word_payload(uint64_t w){return (int64_t)w>>2;}
uint64_t wf_bytecode_w_int(uint64_t w){return (int64_t)w>>2;}
uint64_t m5_string_tag_p(uint64_t t){return t==14;}
uint64_t m5_strlen(uint64_t w){return 2;}
uint64_t m5_byte_at(uint64_t w,uint64_t i){return i==0?192:135;}
uint64_t nl_vector_slot_word(uint64_t w,uint64_t i){return w==constants?payload:(i==0?7:payload);}
uint64_t wf_bytecode_w_tag(uint64_t w){return w==result?8:w==7?1:nl_val_tag(w);}
uint64_t nl_intern_lookup(uint64_t name,uint64_t len,uint64_t out){*(uint64_t*)out=41;return interned;}
uint64_t nelisp_env_lookup_function_s(uint64_t mirror,uint64_t unbound,uint64_t name,uint64_t out){if(!lookup)*(uint64_t*)out=fnword;return lookup;}
uint64_t wf_bytecode_jit_dispatch_active_p(uint64_t e){return disabled;}
uint64_t wf_bytecode_w_cons2(uint64_t a,uint64_t d){uint64_t *p=(uint64_t*)nl_alloc_bytes(16,8);p[0]=a;p[1]=d;return (uint64_t)p+2;}
uint64_t nl_cons_car_word(uint64_t w){return *(uint64_t*)(w-2);}
uint64_t nl_cons_cdr_word(uint64_t w){return *(uint64_t*)(w+6);}
uint64_t nl_val_clone_into(uint64_t p,uint64_t out){*(uint64_t*)out=*(uint64_t*)p;return *(uint64_t*)p;}
uint64_t nl_apply_function_s(uint64_t f,uint64_t args,uint64_t e,uint64_t out){calls++;if(!callback)*(uint64_t*)out=result;return callback;}
extern uint64_t wf_bytecode_literal_value_s(uint64_t,uint64_t);
extern uint64_t wf_bytecode_try_jit_frame_s(uint64_t,uint64_t,uint64_t,uint64_t,uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d payload %lu callback %lu calls %lu\\n\",__LINE__,payload,callback,calls);return 1;}}while(0)
int main(void){
 uint64_t out,rc;const uint64_t words[]={0,2,3,1,7,8198};func=(uint64_t)rec+6;constants=(uint64_t)cv+6;result=(uint64_t)rv+6;
 rec[0]=17+(4<<8);cv[0]=8+(1<<8);rv[0]=8+(2<<8);
 for(unsigned i=0;i<6;i++){
  payload=words[i];out=99;CHECK(wf_bytecode_literal_value_s(func,(uint64_t)&out)==0 && out==payload);
  env[14]=0;out=99;CHECK(wf_bytecode_try_jit_frame_s(func,3,0,(uint64_t)env,0,0,(uint64_t)&out)==0 && out==payload);
  for(callback=0;callback<3;callback++){
   env[14]=4;out=99;next=calls=0;rc=wf_bytecode_try_jit_frame_s(func,3,0,(uint64_t)env,0,0,(uint64_t)&out);
   CHECK(rc==callback && calls==1 && out==(callback==0?payload:99));
  }
 }
 out=99;calls=0;lookup=2;CHECK(wf_bytecode_try_jit_frame_s(func,3,0,(uint64_t)env,0,0,(uint64_t)&out)==2 && out==99 && !calls);lookup=0;
 disabled=1;CHECK(wf_bytecode_try_jit_frame_s(func,3,0,(uint64_t)env,0,0,(uint64_t)&out)==2 && out==99 && !calls);disabled=0;
 CHECK(wf_bytecode_try_jit_frame_s(func,3,3,(uint64_t)env,0,0,(uint64_t)&out)==2 && out==99 && !calls);
 rec[0]=17+(3<<8);CHECK(wf_bytecode_literal_value_s(func,(uint64_t)&out)==2 && out==99);
 puts(\"JIT-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-jit-status/native-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((root (expand-file-name ".." (file-name-directory (locate-library "nelisp-lookup-status-test"))))
        (driver (or (getenv "JIT_SOURCE") (expand-file-name "scripts/nelisp-standalone-build.el" root)))
        (forms (mapcar (lambda (name) (nelisp-lookup-status-test--definition driver name))
                       '(wf_bytecode_try_jit_frame_s wf_bytecode_literal_value_s)))
        (dir (make-temp-file "jit-status-" t)))
  (unwind-protect
   (dolist (broken '(nil t))
    (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
           (object (concat stem ".o")) (cfile (concat stem ".c"))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
           (source (if broken
                       (cl-subst '(if (= (nl_vector_slot_word constants index) 0) 2
                                    (seq (ptr-write-u64 outw 0 (nl_vector_slot_word constants index)) 0))
                                 '(seq (ptr-write-u64 outw 0 (nl_vector_slot_word constants index)) 0)
                                 forms :test #'equal)
                     forms)))
     (when broken (should-not (equal source forms)))
     (with-temp-file cfile (insert nelisp-jit-status-test--c))
     (nelisp-aot-compile-to-object `(seq ,@source) object)
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem) 0)
       (error "C oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))

(provide 'nelisp-jit-status-test)
