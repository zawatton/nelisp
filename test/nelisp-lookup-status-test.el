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

(provide 'nelisp-lookup-status-test)
