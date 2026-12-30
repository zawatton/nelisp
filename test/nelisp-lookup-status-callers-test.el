;;; nelisp-lookup-status-callers-test.el --- Lookup consumer oracle -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)
(defconst nelisp-lookup-status-callers-test--c
 "#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
static uint64_t status,payload;static int bad;
uint64_t nl_alloc_bytes(uint64_t n,uint64_t align){return (uint64_t)calloc(1,n);}
uint64_t nl_alloc_symbol(uint64_t buf,uint64_t len,uint64_t slot){if(len!=22)bad=1;*(uint64_t*)slot=4;return slot;}
uint64_t nl_sym_find_value_s(uint64_t env,uint64_t sym,uint64_t out){if(env!=7 || sym==out || *(uint64_t*)sym!=4)bad=1;if(!status)*(uint64_t*)out=payload;return status;}
extern uint64_t wf_cmpl_var_w(uint64_t,uint64_t,uint64_t,uint64_t,uint64_t);
int main(void){const uint64_t words[]={0,2,3,1,7,8198};
 for(status=0;status<3;status++)for(unsigned i=0;i<6;i++){
  payload=words[i];uint64_t answer=wf_cmpl_var_w(7,0,0,0,22);
  if(bad || answer!=(status?3:payload)){fprintf(stderr,\"lookup consumer rejected status=%lu value=%lu\\n\",status,payload);return 1;}
 }puts(\"LOOKUP-CALLERS PASS\");return 0;
}")
(ert-deftest nelisp-lookup-status/consumer-and-broken-control ()
 (skip-unless (and (eq system-type 'gnu/linux)
                   (string-match-p "x86_64" system-configuration)
                   (executable-find "gcc")))
 (let* ((root (expand-file-name ".." (file-name-directory (locate-library "nelisp-lookup-status-test"))))
        (form (nelisp-value-layout-lower
               (nelisp-lookup-status-test--definition
                (expand-file-name "scripts/nelisp-standalone-build.el" root) 'wf_cmpl_var_w)))
        (dir (make-temp-file "lookup-consumer-" t)))
  (unwind-protect
   (dolist (broken '(nil t))
    (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
           (source (if broken
                       (cl-subst '(if (= rc 0) (if (= (ptr-read-u64 outw 0) 0) 3 (ptr-read-u64 outw 0)) 3)
                                 '(if (= rc 0) (ptr-read-u64 outw 0) 3) form :test #'equal)
                     form))
           (nelisp-aot-compiler--object-hidden-boundary-symbols nil))
     (when broken (should-not (equal source form)))
     (with-temp-file (concat stem ".c") (insert nelisp-lookup-status-callers-test--c))
     (nelisp-aot-compile-to-object `(seq ,source) (concat stem ".o"))
     (with-temp-buffer
      (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie" (concat stem ".c") (concat stem ".o") "-o" stem) 0)
       (error "C consumer oracle build: %s" (buffer-string))))
     (let ((rc (call-process stem nil nil nil)))
      (if broken (should (and (integerp rc) (/= rc 0))) (should (= rc 0))))))
   (delete-directory dir t))))
(provide 'nelisp-lookup-status-callers-test)
