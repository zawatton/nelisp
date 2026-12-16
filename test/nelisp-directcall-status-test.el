;;; nelisp-directcall-status-test.el --- Direct result protocol -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)

(defconst nelisp-directcall-status-test--c
 "#include <stdint.h>
#include <stdio.h>
#include <string.h>
static uint64_t roots[512],fnobj[4],cells[8],argv[4];
static uint64_t top,mode,payload,full,calls,releases,bad,valid=1,symword,lookup_rc,lookups;
uint64_t nl_val_tag(uint64_t w){return w==symword?4:((w&7)==2?7:18);}
uint64_t nl_cons_car_word(uint64_t w){return ((uint64_t*)(w-2))[0];}
uint64_t nl_cons_cdr_word(uint64_t w){return ((uint64_t*)(w-2))[1];}
uint64_t nl_word_canon(uint64_t w){return w;}
uint64_t nl_sp_nargs(uint64_t w){uint64_t n=0;while(w!=3){n++;w=nl_cons_cdr_word(w);}return n;}
uint64_t wf_arg_word(uint64_t w,uint64_t i){while(i--)w=nl_cons_cdr_word(w);return nl_cons_car_word(w);}
uint64_t nl_eic_apply_list_ok(uint64_t w){return valid;}
uint64_t nelisp_env_lookup_function_raw_s(uint64_t a,uint64_t b,uint64_t c,uint64_t d){if(a!=7 || b!=71 || c!=symword)bad=1;lookups++;if(!lookup_rc)*(uint64_t*)d=(uint64_t)fnobj+6;return lookup_rc;}
uint64_t nl_sym_sid(uint64_t w){bad=1;return 0;}
uint64_t nl_directcall_id(uint64_t fn,uint64_t orig,uint64_t argc){return fn==(uint64_t)fnobj+6 && (orig==fn || orig==symword);}
uint64_t nl_root_mark(uint64_t env){return top;}
uint64_t nl_root_frame(uint64_t env,uint64_t n){if(full)return 0;uint64_t *p=roots+top;top+=n;return (uint64_t)p;}
uint64_t nl_root_release(uint64_t env,uint64_t mark){for(uint64_t i=mark;i<top;i++)roots[i]=999;top=mark;releases++;return 0;}
uint64_t nl_directcall_invoke(uint64_t fn,uint64_t orig,uint64_t args,uint64_t argc,uint64_t env,uint64_t out){
 if(env!=7 || fn!=(uint64_t)fnobj+6 || (orig!=fn && orig!=symword) || argc!=1 || *(uint64_t*)args!=13 || out<(uint64_t)roots || out>=(uint64_t)(roots+512))bad=1;
 calls++;*(uint64_t*)out=payload;return mode;
}
extern uint64_t nl_directcall_apply_words_s(uint64_t,uint64_t,uint64_t,uint64_t);
extern uint64_t nl_directcall_list_words_s(uint64_t,uint64_t,uint64_t,uint64_t);
extern uint64_t nl_directcall_list_values_s(uint64_t,uint64_t,uint64_t,uint64_t,uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d mode %lu payload %lu top %lu bad %lu\\n\",__LINE__,mode,payload,top,bad);return 1;}}while(0)
int main(void){
 const uint64_t words[]={0,2,3,1,7,8198};uint64_t fn=(uint64_t)fnobj+6,out,rc,list=(uint64_t)cells+2;
 fnobj[0]=20;cells[0]=fn;cells[1]=(uint64_t)(cells+2)+2;cells[2]=13;cells[3]=3;
 argv[0]=fn;argv[1]=13;argv[2]=3;
 for(unsigned route=0;route<4;route++)for(mode=0;mode<3;mode++)for(unsigned i=0;i<6;i++){
  payload=words[i];out=99;top=calls=releases=bad=0;full=0;
  if(route==0)rc=nl_directcall_apply_words_s((uint64_t)argv,3,7,(uint64_t)&out);
  else if(route==1)rc=nl_directcall_list_words_s(list,7,0,(uint64_t)&out);
  else if(route==2)rc=nl_directcall_list_values_s(list,7,0,2,fn,fn,(uint64_t)&out);
  else {cells[3]=(uint64_t)(cells+4)+2;cells[4]=3;cells[5]=3;rc=nl_directcall_list_words_s(list,7,1,(uint64_t)&out);cells[3]=3;}
  CHECK(rc==mode && calls==1 && !bad && top==0 && releases==(route==3?2:1));
  CHECK(out==(mode==0?payload:99));
 }
 /* Lookup success must dominate the OUT read; a declined lookup must
    leave the caller output untouched and never invoke a function. */
 symword=(uint64_t)(fnobj+2)+6;cells[0]=argv[0]=symword;mode=0;payload=0;
 for(lookup_rc=0;lookup_rc<=2;lookup_rc+=2)for(unsigned route=0;route<2;route++){
  out=99;top=calls=releases=bad=lookups=0;
  rc=route?nl_directcall_list_words_s(list,7,0,(uint64_t)&out):nl_directcall_apply_words_s((uint64_t)argv,3,7,(uint64_t)&out);
  CHECK(!bad && lookups==1 && !top && rc==lookup_rc && calls==(!lookup_rc));
  CHECK(out==(lookup_rc?99:0));
 }
 cells[0]=argv[0]=fn;
 out=99;full=1;calls=0;CHECK(nl_directcall_apply_words_s((uint64_t)argv,3,7,(uint64_t)&out)==2 && out==99 && !calls);
 CHECK(nl_directcall_list_words_s(list,7,0,(uint64_t)&out)==2 && out==99 && !calls);
 full=0;valid=0;CHECK(nl_directcall_apply_words_s((uint64_t)argv,3,7,(uint64_t)&out)==2 && out==99 && !calls);
 CHECK(nl_directcall_apply_words_s((uint64_t)argv,1,7,(uint64_t)&out)==2 && out==99 && !calls);
 puts(\"DIRECTCALL-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-directcall-status/native-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((root (expand-file-name ".." (file-name-directory (locate-library "nelisp-lookup-status-test"))))
        (driver (or (getenv "DIRECTCALL_SOURCE") (expand-file-name "scripts/nelisp-standalone-build.el" root)))
        (forms (mapcar (lambda (name)
                         (cl-subst 123 (list (intern ",") '(nelisp-standalone--sid "builtin"))
                                   (nelisp-lookup-status-test--definition driver name) :test #'equal))
                       '(nl_directcall_apply_words_s nl_directcall_list_words_s nl_directcall_list_values_s)))
        (dir (make-temp-file "directcall-status-" t)))
  (unwind-protect
   (dolist (broken '(nil t))
    (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
           (object (concat stem ".o")) (cfile (concat stem ".c"))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
           (source (if broken
                       (cl-subst '(and (= st 0) (/= (heap-read-u64 argv (* argc 8)) 0))
                                 '(= st 0) forms :test #'equal)
                     forms)))
     (when broken (should-not (equal source forms)))
     (with-temp-file cfile (insert nelisp-directcall-status-test--c))
     (nelisp-aot-compile-to-object `(seq ,@source) object)
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem) 0)
       (error "C oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))

(provide 'nelisp-directcall-status-test)
