;;; nelisp-value-layout-test.el --- Isolated representation generators -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'nelisp-value-layout)
(require 'nelisp-heap-accessors)
(require 'nelisp-aot-compiler)

(ert-deftest nelisp-value-layout/default-and-physical-namespaces ()
  (let ((nelisp-value-layout-profile 'v1))
    (should (= (nelisp-value-layout-constant :nil) 3))
    (should (= (nelisp-value-layout-constant :fixnum-tag) 1))
    (should (equal (nelisp-value-layout-load-view 'w 's)
                   '(if (= (logand w 7) 0) w
                      (extern-call nl_sexp_clone_into w s))))
    (should (equal (nelisp-value-layout-cons-load 'w nil)
                   '(ptr-read-u64 (- w 2) 0)))
    (should (equal (nelisp-value-layout-word-inline-string-test 'w 'k0)
                   '(if (= (logand w 7) 0)
                        (let* ((k0 (heap-read-u8 w 0)))
                          (if (= k0 5) 1 (= k0 14))) 0))))
  (dolist (nelisp-value-layout-profile '(v1 doc252))
    (should (= (nelisp-value-layout-kind 'cons) 7))
    (should (= (nelisp-value-layout-kind 'int) 2))
    (should (equal (nelisp-value-layout-slot-tag 's) '(heap-read-u8 s 0)))
    (should (equal (nelisp-value-layout-slot-inline-string-test 'tag)
                   '(if (= tag 5) 1 (= tag 14)))))
  (should-error (nelisp-value-layout-kind 'unknown))
  (should-error (nelisp-value-layout-constant :unknown)))

(ert-deftest nelisp-value-layout/scratch-is-not-runtime-activation ()
  (let ((nelisp-value-layout-profile 'doc252))
    (should (= (logand (nelisp-value-layout-constant :exit) 7) 1))
    (should (= (logand (nelisp-value-layout-constant :decline) 7) 1))
    (should (equal (nelisp-value-layout-word-test :view 'w) 0))
    (should (equal (nelisp-value-layout-load-view 'w 's)
                   '(extern-call nl_sexp_clone_into w s)))
    (should-error (nelisp-value-layout-word-address :symbol 'w))
    (should-error (nelisp-value-layout-reference-word :symbol 'p))
    (should-error (nelisp-value-layout-require-runtime-v1)))
  (let ((nelisp-value-layout-profile 'v1))
    (should-not (nelisp-value-layout-require-runtime-v1))))

(defun nelisp-value-layout-test--source ()
  "Build a self-contained native unit from the selected profile."
  `(seq
    (defun nl_val_layout_kind (w) ,(nelisp-value-layout-word-kind 'w))
    (defun nl_val_layout_fixnum (n) ,(nelisp-value-layout-fixnum 'n))
    (defun nl_val_layout_nil () ,(nelisp-value-layout-constant :nil))
    (defun nl_val_layout_t () ,(nelisp-value-layout-constant :t))
    (defun nl_val_layout_consp (w) ,(nelisp-value-layout-word-test :cons 'w))
    (defun nl_val_layout_car (w) ,(nelisp-value-layout-cons-load 'w nil t))
    (defun nl_val_layout_cdr (w) ,(nelisp-value-layout-cons-load 'w t t))
    (defun nl_val_layout_view (w s) ,(nelisp-value-layout-load-view 'w 's))
    (defun nl_val_layout_slot (s) ,(nelisp-value-layout-slot-tag 's))
    (defun nl_val_layout_inline (w)
      ,(nelisp-value-layout-word-inline-string-test 'w 'tag))))

(defconst nelisp-value-layout-test--c
  "#include <stdint.h>
#include <stdio.h>
extern uint64_t nl_val_layout_kind(uint64_t), nl_val_layout_fixnum(int64_t);
extern uint64_t nl_val_layout_nil(void), nl_val_layout_t(void);
extern uint64_t nl_val_layout_consp(uint64_t), nl_val_layout_car(uint64_t), nl_val_layout_cdr(uint64_t);
extern uint64_t nl_val_layout_view(uint64_t,uint64_t), nl_val_layout_slot(uint64_t), nl_val_layout_inline(uint64_t);
static unsigned clones;
uint64_t nl_sexp_clone_into(uint64_t w, uint64_t s){clones++;*(uint64_t*)s=w;return s;}
#define CHECK(x) do {if(!(x)){fprintf(stderr,\"line %d\\n\",__LINE__);return __LINE__;}}while(0)
int main(void){
  _Alignas(8) uint64_t cell[2]={NIL_WORD,ZERO_WORD}, obj[4]={12|192,0,0,0};
  _Alignas(8) uint64_t str[4]={5,3,0,3}, ustr[4]={14,UINT64_MAX,0,3}, scratch[4]={0};
  uint64_t c=(uint64_t)cell+CONS_TAG, o=(uint64_t)obj+VECTOR_TAG;
  uint64_t s=(uint64_t)str, u=(uint64_t)ustr, out=(uint64_t)scratch;
  CHECK(nl_val_layout_nil()==NIL_WORD && nl_val_layout_t()==T_WORD);
  CHECK(nl_val_layout_kind(NIL_WORD)==0 && nl_val_layout_kind(T_WORD)==1);
  CHECK(nl_val_layout_fixnum(0)==ZERO_WORD && nl_val_layout_kind(ZERO_WORD)==2);
  const int64_t nums[]={-1,1,2,-2,INT64_C(-2305843009213693952),INT64_C(2305843009213693951)};
  for(unsigned i=0;i<6;i++){
    uint64_t w=((uint64_t)nums[i]<<2)|ZERO_WORD;
    CHECK(nl_val_layout_fixnum(nums[i])==w && nl_val_layout_kind(w)==2);
  }
  CHECK(nl_val_layout_consp(c)==1 && nl_val_layout_kind(c)==7);
  CHECK(nl_val_layout_consp(NIL_WORD)==0 && nl_val_layout_consp(ZERO_WORD)==0);
  CHECK(nl_val_layout_car(c)==NIL_WORD && nl_val_layout_cdr(c)==ZERO_WORD);
  CHECK(nl_val_layout_kind(o)==12);
  CHECK(nl_val_layout_kind(s+4)==5 && nl_val_layout_kind(u+4)==14);
  CHECK(nl_val_layout_slot(s)==5 && nl_val_layout_slot(u)==14);
  CHECK(nl_val_layout_inline(s)==HAS_VIEW && nl_val_layout_inline(u)==HAS_VIEW);
  CHECK(nl_val_layout_inline(s+4)==0 && nl_val_layout_inline(NIL_WORD)==0);
  CHECK(nl_val_layout_view(ZERO_WORD,out)==out && clones==1 && scratch[0]==ZERO_WORD);
  CHECK(nl_val_layout_view(s,out)==(HAS_VIEW?s:out) && clones==(HAS_VIEW?1:2));
  if(!HAS_VIEW){CHECK(nl_val_layout_kind(64)==4);CHECK(nl_val_layout_kind((uint64_t)obj+7)==3);}
  puts(\"VALUE-LAYOUT-NATIVE PASS\");return 0;
}
"
  "An independent C oracle uses literal v1 and Doc 252 expectations.
Only the emitted DSL is selected by the generator profile.")

(ert-deftest nelisp-value-layout/native-profiles-and-negative-control ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let ((dir (make-temp-file "value-layout-" t)))
    (unwind-protect
        (dolist (case '((v1 3 7 1 2 6 1) (doc252 0 48 2 3 5 0)
                        ;; A v1 generator cannot pass the Doc 252 oracle.
                        (v1 0 48 2 3 5 0)))
          (let* ((nelisp-value-layout-profile (car case))
                 (stem (expand-file-name (format "p-%S-%S" (car case) (cadr case)) dir))
                 (object (concat stem ".o")) (cfile (concat stem ".c"))
                 (nelisp-aot-compiler--object-hidden-boundary-symbols nil)
                 (defs (cl-mapcar (lambda (name value) (format "#define %s %d\n" name value))
                                  '(NIL_WORD T_WORD ZERO_WORD CONS_TAG VECTOR_TAG HAS_VIEW)
                                  (cdr case))))
            (with-temp-file cfile (insert (apply #'concat defs) nelisp-value-layout-test--c))
            (nelisp-aot-compile-to-object (nelisp-value-layout-test--source) object)
            (should (= (call-process "gcc" nil nil nil "-O2" "-no-pie" cfile object "-o" stem) 0))
            (let ((rc (call-process stem nil nil nil)))
              (if (and (eq (car case) 'v1) (= (cadr case) 0))
                  (should (and (integerp rc) (/= rc 0)))
                (should (= rc 0))))))
      (delete-directory dir t))))

(provide 'nelisp-value-layout-test)
