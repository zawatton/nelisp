;;; nelisp-eval-apply-status-test.el --- Status/result transfer oracle -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)

(defconst nelisp-eval-apply-status-test--c
 "#include <stdint.h>
#include <stdio.h>
static unsigned clones,released,calls,exhausted,bad;static uint64_t mode,payload,view;static int full;
uint64_t nl_root_mark(uint64_t env){if(env!=7)bad=1;return 88;}
uint64_t nl_root_reserve_checked(uint64_t env){if(env!=7)bad=1;return full?0:(uint64_t)&view;}
uint64_t nl_root_release(uint64_t env,uint64_t mark){if(mark!=88 || env!=7)bad=1;released++;return 0;}
uint64_t wf_bytecode_root_exhausted(void){exhausted++;return 1;}
uint64_t nelisp_eval_call(uint64_t f,uint64_t env,uint64_t out){if(f!=11 || env!=7 || out!=(uint64_t)&view)bad=1;calls++;*(uint64_t*)out=payload;return mode;}
uint64_t nl_n4_apply_name(uint64_t f){return f;}
uint64_t nl_n4_named_apply(uint64_t name,uint64_t f,uint64_t args,uint64_t env,uint64_t out){if(name!=11 || f!=11 || args!=16 || env!=7 || out!=(uint64_t)&view)bad=1;calls++;*(uint64_t*)out=payload;return mode;}
uint64_t nl_val_clone_into(uint64_t v,uint64_t out){if(released)bad=1;clones++;*(uint64_t*)out=*(uint64_t*)v;return *(uint64_t*)v;}
extern uint64_t nl_status_view_to_word(uint64_t,uint64_t,uint64_t);
extern uint64_t nelisp_eval_call_s(uint64_t,uint64_t,uint64_t);
extern uint64_t nl_apply_function_s(uint64_t,uint64_t,uint64_t,uint64_t);
#define CHECK(x) do{if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return 1;}}while(0)
int main(void){
 uint64_t value,out,rc;const uint64_t words[]={0,2,3,1,7,8198};
 for(unsigned e=0;e<2;e++)for(unsigned status=0;status<4;status++)for(unsigned i=0;i<6;i++){
  payload=words[i];out=99;clones=released=calls=exhausted=bad=0;mode=status;full=status==3;
  rc=e?nl_apply_function_s(11,16,7,(uint64_t)&out):nelisp_eval_call_s(11,7,(uint64_t)&out);
  CHECK(rc==(full?1:mode) && released==1 && !bad);
  CHECK(calls==(full?0:1) && exhausted==(full?1:0));
  CHECK(out==(status==0?payload:99) && clones==(status==0?1:0));
 }
 for(unsigned i=0;i<6;i++){
  value=words[i];out=99;clones=released=0;
  CHECK(nl_status_view_to_word(0,(uint64_t)&value,(uint64_t)&out)==0 && out==value && clones==1);
 }
 for(unsigned status=1;status<3;status++){
  value=0;out=99;clones=0;
  CHECK(nl_status_view_to_word(status,(uint64_t)&value,(uint64_t)&out)==status && out==99 && clones==0);
 }
 puts(\"EVAL-APPLY-STATUS PASS\");return 0;
}")

(ert-deftest nelisp-eval-apply-status/native-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((root (expand-file-name ".." (file-name-directory
                                    (locate-library "nelisp-lookup-status-test"))))
        (form (nelisp-lookup-status-test--definition
               (expand-file-name "scripts/nelisp-standalone-build.el" root)
               'nl_status_view_to_word))
        (driver (expand-file-name "scripts/nelisp-standalone-build.el" root))
        (eval-entry (nelisp-lookup-status-test--definition driver 'nelisp_eval_call_s))
        (apply-entry (nelisp-lookup-status-test--definition driver 'nl_apply_function_s))
        (dir (make-temp-file "eval-apply-status-" t)))
  (unwind-protect
   (dolist (broken '(nil t))
    (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
           (object (concat stem ".o")) (cfile (concat stem ".c"))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
           (source (if broken
                       `(defun nl_status_view_to_word (rc view outw)
                          (let* ((status ,(car (last form))))
                            (if (= status 0)
                                (if (= (ptr-read-u64 outw 0) 0) 1 status) status)))
                     form)))
     (with-temp-file cfile (insert nelisp-eval-apply-status-test--c))
     (nelisp-aot-compile-to-object `(seq ,source ,eval-entry ,apply-entry) object)
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" cfile object "-o" stem) 0)
       (error "C oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))

(provide 'nelisp-eval-apply-status-test)
