;;; nelisp-string-page-probe-test.el --- Native page-index probing -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-lookup-status-test)
(require 'nelisp-cc-string-blocks)

(defconst nelisp-string-page-probe-test--c
 "#include <stdint.h>
#include <stdio.h>
#include <string.h>
uint64_t nl_string_read64(uint64_t p,uint64_t o){uint64_t v;memcpy(&v,(void*)(p+o),8);return v;}
extern uint64_t nl_string_page_probe(uint64_t,uint64_t,uint64_t);
static uint64_t start(uint64_t key,uint64_t cap){uint64_t h=(key/4096)*2654435761ULL;return (h^(h>>32))&(cap-1);}
static uint64_t reference(uint64_t *rows,uint64_t cap,uint64_t key){
 uint64_t i=start(key,cap);
 for(uint64_t n=0;n<cap;n++,i=(i+1)&(cap-1))
  if(rows[3*i]==0 || rows[3*i+1]==key)return (uint64_t)(rows+3*i);
 return 0;
}
int main(void){
 _Alignas(8) uint64_t rows[64*3];
 for(uint64_t cap=2;cap<=64;cap*=2)for(uint64_t page=1;page<=127;page++){
  uint64_t key=page*4096,first=start(key,cap);
  for(uint64_t distance=0;distance<cap;distance++)for(unsigned hit=0;hit<2;hit++){
   memset(rows,0,sizeof(rows));
   /* Include both live and deleted collisions, with wraparound. */
   for(uint64_t j=0;j<distance;j++){
    uint64_t i=(first+j)&(cap-1);rows[3*i]=1+(j&1);rows[3*i+1]=key+4096*(j+1);
   }
   uint64_t last=(first+distance)&(cap-1);
   if(hit){rows[3*last]=1+(distance&1);rows[3*last+1]=key;}
   uint64_t expect=reference(rows,cap,key),actual=nl_string_page_probe((uint64_t)rows,cap,key);
   if(!expect || actual!=expect){fprintf(stderr,\"cap=%lu page=%lu distance=%lu hit=%u\\n\",cap,page,distance,hit);return 1;}
  }
 }
 puts(\"STRING-PAGE-PROBE PASS\");return 0;
}")

(ert-deftest nelisp-string-page-probe/native-and-broken-control ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let ((form (cl-find 'nl_string_page_probe (cdr nelisp-cc-string-blocks--source)
                       :key #'cadr))
        (dir (make-temp-file "string-page-probe-" t)))
    (unwind-protect
        (dolist (broken '(nil t))
          (let* ((stem (expand-file-name (if broken "broken" "fixed") dir))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 ;; Stopping at a deleted collision loses the matching row.
                 (source (if broken
                             (cl-subst '(= (heap-read-u64 row 0) 1)
                                       '(/= (heap-read-u64 row 0) 0)
                                       form :test #'equal)
                           form)))
            (when broken (should-not (equal source form)))
            (with-temp-file (concat stem ".c") (insert nelisp-string-page-probe-test--c))
            (nelisp-aot-compile-to-object `(seq ,source) (concat stem ".o"))
            (with-temp-buffer
              (unless (= (call-process "gcc" nil t nil "-O2" "-no-pie"
                                       (concat stem ".c") (concat stem ".o") "-o" stem) 0)
                (error "String page probe oracle build: %s" (buffer-string))))
            (let ((rc (call-process stem nil nil nil)))
              (if broken (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))

(provide 'nelisp-string-page-probe-test)
;;; nelisp-string-page-probe-test.el ends here
