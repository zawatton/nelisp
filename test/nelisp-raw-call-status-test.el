;;; nelisp-raw-call-status-test.el --- Native result protocol -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)
(require 'nelisp-native-call-v2)

(defconst nelisp-raw-call-status-test--c
 "#include <stdint.h>
#include <stdio.h>
static uint64_t arena[32],roots[128];uint64_t nl_arena_base;
static uint64_t mode,payload,full,kind,calls,released,bad;
uint64_t nl_string_read64(uint64_t p,uint64_t off){return *(uint64_t*)(p+off);}
uint64_t nl_root_mark(uint64_t env){if(env!=7)bad=1;return 88;}
uint64_t nl_root_release(uint64_t env,uint64_t mark){if(env!=7 || mark!=88)bad=1;released++;for(unsigned i=0;i<128;i++)roots[i]=999;return 0;}
uint64_t wf_bytecode_call_root_frame(uint64_t env,uint64_t argc){if(env!=7 || argc!=2)bad=1;return full?0:(uint64_t)roots;}
uint64_t nl_sexp_clone_into(uint64_t word,uint64_t slot){*(uint64_t*)slot=word;return 0;}
uint64_t nl_val_clone_into(uint64_t slot,uint64_t out){if(released)bad=1;*(uint64_t*)out=*(uint64_t*)slot;return *(uint64_t*)out;}
uint64_t wf_bytecode_call_gateway(uint64_t env,uint64_t f,uint64_t args,uint64_t first,uint64_t argc,uint64_t out){
 if(env!=7 || f!=(uint64_t)roots || args!=f || first!=1 || argc!=2 || roots[0]!=41 || roots[4]!=0 || roots[8]!=2)bad=1;
 calls++;*(uint64_t*)out=payload;if(mode==1){arena[2]=kind;arena[3]=49;arena[7]=53;}return mode;
}
extern uint64_t nl_native_call_word_v3(uint64_t,uint64_t,uint64_t,uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d mode %lu payload %lu\\n\",__LINE__,mode,payload);return 1;}}while(0)
int main(void){
 uint64_t fn=41,args[]={0,2},out,exit[3],rc;const uint64_t words[]={0,2,3,1,7,8198};nl_arena_base=(uint64_t)arena;
 for(mode=0;mode<4;mode++)for(unsigned i=0;i<6;i++)for(kind=1;kind<4;kind++){
  payload=words[i];full=mode==3;calls=released=bad=0;out=99;exit[0]=91;exit[1]=92;exit[2]=93;arena[2]=0;
  rc=nl_native_call_word_v3(7,(uint64_t)&fn,(uint64_t)args,2,(uint64_t)&out,(uint64_t)exit);
  CHECK(!bad && released==1 && calls==(full?0:1));
  if(mode==0){CHECK(rc==0 && out==payload && exit[0]==3 && exit[1]==3 && exit[2]==3);}
  else if(mode==1 && kind<3){CHECK(rc==1 && out==99 && exit[0]==kind*4+1 && exit[1]==49 && exit[2]==53 && arena[2]==0);}
  else {CHECK(rc==2 && out==99 && exit[0]==91 && exit[1]==92 && exit[2]==93);}
 }
 released=calls=0;out=99;CHECK(nl_native_call_word_v3(7,0,(uint64_t)args,2,(uint64_t)&out,(uint64_t)exit)==2 && !released && !calls && out==99);
 CHECK(nl_native_call_word_v3(7,(uint64_t)&fn,(uint64_t)args,6,(uint64_t)&out,(uint64_t)exit)==2 && !released && !calls && out==99);
 puts(\"RAW-CALL-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-raw-call-status/native-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((forms (cdr (nelisp-native-call-word-v3-preparation-source)))
        (dir (make-temp-file "raw-call-status-" t)))
  (unwind-protect
   (dolist (broken '(nil t))
    (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
           (object (concat stem ".o")) (cfile (concat stem ".c"))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
           (source (if broken
                       (cl-subst '(if (= (ptr-read-u64 out 0) 0) 0
                                    (nl_val_clone_into out result))
                                 '(nl_val_clone_into out result) forms :test #'equal)
                     forms)))
     (when broken (should-not (equal source forms)))
     (with-temp-file cfile (insert nelisp-raw-call-status-test--c))
     (nelisp-aot-compile-to-object `(seq ,@source) object)
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem) 0)
       (error "C oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))

(provide 'nelisp-raw-call-status-test)
