;;; nelisp-raw-gateway-status-test.el --- Active native gateway protocol -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)

(defconst nelisp-raw-gateway-status-test--c
 "#include <stdint.h>
#include <stdio.h>
#include <string.h>
static uint64_t roots[32],pool[4096],fnobj[8],top,next,mode,payload,full,calls,released,bad,fnword,flat;
static const uint64_t cell=0xabcdef02;
uint64_t nl_root_mark(uint64_t env){if(env!=7)bad=1;return top;}
uint64_t nl_root_frame(uint64_t env,uint64_t n){if(env!=7 || n!=(flat?4:3))bad=1;if(full)return 0;top=n;return (uint64_t)roots;}
uint64_t nl_root_release(uint64_t env,uint64_t mark){if(env!=7 || mark)bad=1;top=mark;released++;return 0;}
uint64_t wf_bytecode_root_exhausted(void){return 1;}
uint64_t nl_val_clone_into(uint64_t view,uint64_t out){*(uint64_t*)out=*(uint64_t*)view;return *(uint64_t*)view;}
uint64_t nl_val_tag(uint64_t word){return flat?4:18;}
uint64_t wf_bytecode_slot(uint64_t base,uint64_t i){return base+i*32;}
uint64_t wf_bytecode_w_cons2(uint64_t a,uint64_t d){uint64_t *p=pool+next;next+=2;p[0]=a;p[1]=d;return (uint64_t)p+2;}
uint64_t nl_alloc_bytes(uint64_t n,uint64_t a){uint64_t p=(uint64_t)(pool+next);next+=(n+7)/8;return p;}
uint64_t nl_apply_function(uint64_t fn,uint64_t args,uint64_t env,uint64_t out){
 if(fn!=fnword || env!=7 || released || top!=(flat?4:3) || roots[0]!=fnword || roots[1]!=0 || roots[2]!=2 || (flat && roots[3]!=7))bad=1;
 uint64_t *p=(uint64_t*)(args-2);if(p[0]!=0)bad=1;p=(uint64_t*)(p[1]-2);if(p[0]!=2)bad=1;
 if(flat){p=(uint64_t*)(p[1]-2);if(p[0]!=7)bad=1;}if(p[1]!=3)bad=1;
 calls++;if(mode==0)*(uint64_t*)out=payload;return mode;
}
uint64_t nl_apply_flat_builtin_frame(uint64_t fn,uint64_t header,uint64_t env,uint64_t out){
 bad=1;calls++;return 7;
}
uint64_t nelisp_env_lookup_function_s(uint64_t a,uint64_t b,uint64_t c,uint64_t d){if(!flat || a!=7 || b!=71 || c!=fnword)bad=1;*(uint64_t*)d=cell;return 0;}
uint64_t nelisp_env_lookup_function_w(uint64_t a,uint64_t b,uint64_t c,uint64_t d){bad=1;return 2;}
uint64_t nl_apply_function_w(uint64_t fn,uint64_t args,uint64_t env,uint64_t pad){uint64_t out;nl_apply_function(fn,args,env,(uint64_t)&out);return mode==0?payload:0;}
uint64_t wf_bytecode_w_load(uint64_t out,uint64_t word){*(uint64_t*)out=word;return 0;}
uint64_t wf_bytecode_flat_path_int_cell(uint64_t w){if(!flat || w!=cell)bad=1;return flat;}
uint64_t wf_bytecode_copy(uint64_t a,uint64_t b){if(!flat)bad=1;memcpy((void*)a,(void*)b,32);return 0;}
uint64_t wf_write_int(uint64_t a,uint64_t b){if(!flat || b!=3)bad=1;uint64_t *p=(uint64_t*)a;p[0]=2;p[1]=b;p[2]=p[3]=0;return 0;}
uint64_t nl_ct_throw_words(uint64_t a,uint64_t b,uint64_t c){bad=1;return 1;}
uint64_t bf_wrong_number_of_args(uint64_t a,uint64_t b){bad=1;return 1;}
extern uint64_t wf_bytecode_call_gateway(uint64_t,uint64_t,uint64_t,uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d flat %lu mode %lu payload %lu bad %lu\\n\",__LINE__,flat,mode,payload,bad);return 1;}}while(0)
int main(void){
 uint64_t fn,slots[12]={0},out[4],rc;const uint64_t words[]={0,2,3,1,7,8198};fn=fnword=(uint64_t)fnobj+6;
 for(unsigned j=0;j<3;j++){slots[j*4]=(j==0?0:j==1?2:7);slots[j*4+1]=100+j;slots[j*4+2]=200+j;slots[j*4+3]=300+j;}
 for(flat=0;flat<2;flat++){
  for(mode=0;mode<3;mode++)for(unsigned i=0;i<6;i++){
   payload=words[i];out[0]=99;out[1]=98;out[2]=97;out[3]=96;top=next=calls=released=bad=full=0;
   rc=wf_bytecode_call_gateway(7,(uint64_t)&fn,(uint64_t)slots,0,flat?3:2,(uint64_t)out);
   CHECK(rc==mode && calls==1 && !bad && released==1 && !top);
   CHECK(out[0]==(mode==0?payload:99) && out[1]==98 && out[2]==97 && out[3]==96);
  }
  calls=released=0;full=1;out[0]=99;CHECK(wf_bytecode_call_gateway(7,(uint64_t)&fn,(uint64_t)slots,0,flat?3:2,(uint64_t)out)==1 && !calls && released==1 && out[0]==99);
  released=0;CHECK(wf_bytecode_call_gateway(7,(uint64_t)&fn,(uint64_t)slots,0,-1,(uint64_t)out)==2 && !calls && !released && out[0]==99);
 }
 puts(\"RAW-GATEWAY-STATUS PASS\");return 0;
}
")

(ert-deftest nelisp-raw-gateway-status/native-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((root (expand-file-name ".." (file-name-directory (locate-library "nelisp-lookup-status-test"))))
        (driver (or (getenv "RAW_GATEWAY_SOURCE") (expand-file-name "scripts/nelisp-standalone-build.el" root)))
        (form (nelisp-lookup-status-test--definition driver 'wf_bytecode_call_gateway))
        (dir (make-temp-file "raw-gateway-status-" t)))
  (unwind-protect
   (dolist (broken '(nil zero flat))
    (let* ((stem (expand-file-name (if broken (symbol-name broken) "fixed") dir))
           (object (concat stem ".o")) (cfile (concat stem ".c"))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
           (source
            (pcase broken
              ('zero
               (cl-subst '(seq (setq rc (nl_apply_function function arglist env out-slot))
                               (if (and (= rc 0) (= (ptr-read-u64 out-slot 0) 0))
                                   (setq rc 1) 0))
                         '(setq rc (nl_apply_function function arglist env out-slot))
                         form :test #'equal))
              ('flat
               (cl-subst '(nl_apply_flat_builtin_frame fcell slots env out-slot)
                         '(nl_apply_function function arglist env out-slot)
                         form :test #'equal))
              (_ form))))
     (when broken (should-not (equal source form)))
     (with-temp-file cfile (insert nelisp-raw-gateway-status-test--c))
     (nelisp-aot-compile-to-object `(seq ,source) object)
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem) 0)
       (error "C oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))

(provide 'nelisp-raw-gateway-status-test)
