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
    (should-error (nelisp-value-layout-require-runtime)))
  (let ((nelisp-value-layout-profile 'v1))
    (should-not (nelisp-value-layout-require-runtime))))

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
                        (swap 3 7 1 6 2 1) (swap-wide 3 7 1 6 2 1)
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

(defun nelisp-value-layout-test--eval (form word)
  "Evaluate the lowered arithmetic FORM with W bound to WORD; 1 is true."
  (pcase form
    ('w word)
    ((pred symbolp) (error "Unknown operand %S" form))
    ((pred integerp) form)
    (`(let* ((,name ,value)) ,body)
     (nelisp-value-layout-test--eval
      (cl-subst (nelisp-value-layout-test--eval value word) name body) word))
    (`(if ,test ,then ,else)
     (nelisp-value-layout-test--eval
      (if (/= 0 (nelisp-value-layout-test--eval test word)) then else) word))
    (`(,op . ,args)
     (let ((v (mapcar (lambda (a) (nelisp-value-layout-test--eval a word)) args)))
       (pcase op
         ('= (if (= (car v) (cadr v)) 1 0)) ('< (if (< (car v) (cadr v)) 1 0)) ('/= (if (/= (car v) (cadr v)) 1 0))
         ('+ (apply #'+ v)) ('- (apply #'- v)) ('* (apply #'* v)) ('/ (apply #'/ v))
         ('logand (apply #'logand v)) ('logior (apply #'logior v)) ('logxor (apply #'logxor v))
         ('shl (ash (car v) (cadr v)))
         ('sar (ash (car v) (- (cadr v))))
         ('shr (ash (logand (car v) (1- (ash 1 64))) (- (cadr v))))
         (_ (error "Unknown operator %S" op)))))))

(ert-deftest nelisp-value-layout/word-forms-round-trip ()
  "Every form agrees with the profile's own constants, in each profile."
  (dolist (nelisp-value-layout-profile '(v1 swap swap-sv swap-nt status swap-wide fx3))
    (let* ((run (lambda (form word)
                  (nelisp-value-layout-test--eval (nelisp-value-layout-lower form) word)))
           (base 65536)
           (words (append
                   (mapcar (lambda (c) (cons c (funcall run `(vw-ref ,c w) base)))
                           '(cons string vectorlike))
                   (list (cons 'fixnum (funcall run '(vw-fixnum 5) 0))
                         (cons 'nil (funcall run '(vw-nil) 0))
                         (cons 't (funcall run '(vw-t) 0))))))
      (should (= (length words) (length (delete-dups (mapcar #'cdr words)))))
      (dolist (n '(-17 -1 0 1 17))
        (let ((w (funcall run `(vw-fixnum-shl ,n) 0)))
          (should (= n (funcall run '(vw-fixnum-sar w) w)))
          (should (= n (funcall run '(vw-fixnum-div w) w)))))
      (should (= 32 (funcall run '(vw-slot) 0)))
      (let* ((shift (nelisp-value-layout-constant :fixnum-shift))
             (limit (ash 1 (- 63 shift))))
        (should (= limit (funcall run '(vw-fixnum-limit) 0)))
        (should (= (- limit) (funcall run '(vw-fixnum-min) 0)))
        (should (= (1- limit) (funcall run '(vw-fixnum-max) 0)))
        (should (= (ash 3 shift) (funcall run '(vw-fixnum-delta 3) 0)))
        (should (= (ash 3 shift) (funcall run '(vw-fixnum-scale-shl 3) 0)))
        (should (= (- 64 shift) (funcall run '(vw-fixnum-width) 0)))
        (should (= (- shift 64) (funcall run '(vw-fixnum-width -1) 0)))
        (should (= (+ shift 8) (funcall run '(vw-fixnum-shift 8) 0)))
        (should (= 7 (funcall run '(vw-fixnum-shr w)
                              (funcall run '(vw-fixnum-literal 7) 0))))
        (dolist (n '(-3 -1 0 1 3))
          (let* ((w (funcall run `(vw-fixnum-literal ,n) 0))
                 (shifted (funcall run '(logior (logand (sar w 1) (vw-fixnum-delta -1))
                                               (vw-fixnum-literal 0)) w))
                 (inverted (funcall run '(logxor w (vw-fixnum-delta -1)) w)))
            (should (= (ash n -1) (funcall run '(vw-fixnum-sar w) shifted)))
            (should (= (lognot n) (funcall run '(vw-fixnum-sar w) inverted)))))
        (should (= (funcall run '(vw-fixnum-literal -7) 0)
                   (funcall run '(vw-fixnum-shl -7) 0)))
        (should (= (- limit) (funcall run '(vw-fixnum-sar w)
                                       (funcall run '(vw-fixnum-word-min) 0))))
        (should (= (1- limit) (funcall run '(vw-fixnum-sar w)
                                         (funcall run '(vw-fixnum-word-max) 0)))))
      (dolist (class '(cons string vectorlike fixnum nil t))
        (dolist (entry words)
          (let ((same (if (eq class (car entry)) 1 0)) (w (cdr entry)))
            (should (= same (funcall run `(vw-is ,class w) w)))
            (should (= (- 1 same) (funcall run `(vw-isnt ,class w) w))))))
      (dolist (entry words)
        (let ((immediate (if (memq (car entry) '(fixnum nil t)) 1 0)))
          (should (= immediate (funcall run '(vw-is immediate w) (cdr entry))))
          (should (= (- 1 immediate) (funcall run '(vw-is heap w) (cdr entry))))
          ;; A compound operand is evaluated in either shape of the test.
          (should (= immediate (funcall run '(vw-is immediate (+ w 0)) (cdr entry))))
          (should (= (- 1 immediate) (funcall run '(vw-isnt immediate w) (cdr entry))))))
      (dolist (class '(cons string vectorlike))
        (let ((w (cdr (assq class words))))
          (should (= (+ w 16) (funcall run `(vw-ref ,class w 16) base)))
          (should (= base (funcall run `(vw-addr ,class w) w)))
          (should (= (+ base 8) (+ w (funcall run `(vw-off ,class 8) w))))
          (should (= (funcall run '(vw-bits w) w) (funcall run `(vw-tag ,class) 0)))
          (should (= (cdr (assq 'string words))
                     (funcall run `(vw-retag ,class string w) w))))))))

(ert-deftest nelisp-value-layout/paired-immediate-tests ()
  (let ((nelisp-value-layout-profile 'v1))
    (should (equal (nelisp-value-layout-lower '(vw-both-immediate a b))
                   '(= (logand (logand a b) 1) 1))))
  (dolist (nelisp-value-layout-profile '(v1 swap swap-sv swap-nt status swap-wide fx3))
    (let ((words (mapcar (lambda (form)
                          (nelisp-value-layout-test--eval
                           (nelisp-value-layout-lower form) 0))
                        '((vw-fixnum 5) (vw-nil) (vw-t)
                          (vw-ref cons 65536) (vw-ref string 65536)
                          (vw-ref vectorlike 65536)))))
      (dolist (left words)
        (dolist (right words)
          (should (= (if (and (memq left (cl-subseq words 0 3))
                              (memq right (cl-subseq words 0 3))) 1 0)
                     (nelisp-value-layout-test--eval
                      (nelisp-value-layout-lower
                       `(vw-both-immediate ,left ,right)) 0))))))))

(ert-deftest nelisp-value-layout/union-class-tests ()
  (let ((nelisp-value-layout-profile 'v1))
    (should (equal (nelisp-value-layout-lower '(vw-is view-or-cons w))
                   '(= (logand w 5) 0)))
    (should (equal (nelisp-value-layout-lower '(vw-is cons-or-vectorlike w))
                   '(= (logand w 3) 2))))
  (dolist (nelisp-value-layout-profile '(v1 swap swap-sv swap-nt status))
    (dolist (union '((view-or-cons view cons)
                     (cons-or-vectorlike cons vectorlike)))
      (dolist (class '(view cons string vectorlike))
        (let* ((word (nelisp-value-layout-lower `(vw-ref ,class 65536)))
               (w (nelisp-value-layout-test--eval word 0))
               (expected (if (memq class (cdr union)) 1 0)))
          (should (= expected (nelisp-value-layout-test--eval
                               (nelisp-value-layout-lower `(vw-is ,(car union) w)) w)))
          (should (= (- 1 expected) (nelisp-value-layout-test--eval
                                     (nelisp-value-layout-lower `(vw-isnt ,(car union) w)) w))))))))

(ert-deftest nelisp-value-layout/status-and-guard-forms ()
  (dolist (nelisp-value-layout-profile '(v1 swap swap-sv swap-nt status))
    (should (= (nelisp-value-layout-lower '(vw-exit))
               (nelisp-value-layout-constant :exit)))
    (should (= (nelisp-value-layout-lower '(vw-decline))
               (nelisp-value-layout-constant :decline)))
    (should (equal (nelisp-value-layout-lower '(vw-tiny w)) '(< w 8)))
    (should (equal (nelisp-value-layout-lower '(vw-pin-small w)) '(< w 262145)))
    (should (equal (nelisp-value-layout-lower '(vw-null-page w)) '(< w 4096))))
  (dolist (nelisp-value-layout-profile '(swap swap-wide))
    (should (= 0 (nelisp-value-layout-test--eval
                  (nelisp-value-layout-lower '(vw-is vectorlike (vw-decline))) 0)))))

;; These passes choose by the shape or size of unit source.  Each one silently
;; chose differently when it saw the forms instead of what they stand for.
(ert-deftest nelisp-value-layout/source-passes-see-lowered-forms ()
  (let ((load-path (cons (expand-file-name "scripts") load-path))
        (max-lisp-eval-depth 100000))
    (require 'nelisp-standalone-build))
  (should (equal (nelisp-cc-fxir-native--closed-scalar-helpers) '(nc_mul_fast)))
  (should (assq 'data-blob
                (nelisp-standalone--fx-dense-dispatch nelisp-standalone--applyfn-m5-helpers)))
  (dolist (nelisp-value-layout-profile '(v1 fx3 swap-wide))
    (let* ((plan (nelisp-standalone--fx-dispatch-table
                  '(if (= op 0) 10 (if (= op 1) 11 (if (= op 2) 12 (if (= op 3) 13 0))))))
           (table (car plan))
           (scale (ash 1 (nelisp-value-layout-constant :fixnum-shift))))
      (should (= (length table) (* 64 scale)))
      (dotimes (opcode 4)
        (should (= (aref table (+ (* opcode scale) 1)) opcode)))))
  (dolist (table (list (nelisp-standalone--argframe-inline-table)
                       (nelisp-standalone--argframe-helper-defs)))
    (maphash (lambda (name def)
               (should (equal (cons name def)
                              (cons name (nelisp-value-layout-lower def)))))
             table))
  (let ((source '(seq (defun nl_dk () (vw-is cons w)))))
    (should (equal (nelisp-standalone--applyfn-split-units source)
                   (list (nelisp-value-layout-lower source))))))

(ert-deftest nelisp-value-layout/v1-symbol-float-spellings ()
  (let ((nelisp-value-layout-profile 'v1))
    (dolist (class '(symbol float))
      (should (= (nelisp-value-layout-constant (intern (concat ":" (symbol-name class))))
                 (nelisp-value-layout-constant :vectorlike)))
      (dolist (form '((vw-is vectorlike w) (vw-isnt vectorlike w)
                      (vw-tag vectorlike) (vw-addr vectorlike w)
                      (vw-ref vectorlike p) (vw-ref vectorlike p 8)
                      (vw-off vectorlike 16) (vw-retag vectorlike cons w)))
        (should (equal (nelisp-value-layout-lower form)
                       (nelisp-value-layout-lower (cl-subst class 'vectorlike form))))))))

(ert-deftest nelisp-value-layout/split-absolute-classes ()
  (let ((nelisp-value-layout-profile 'split-absolute))
    (should (= (nelisp-value-layout-image-number) 9))
    (dolist (row '(((vw-is symbol w) 3 0) ((vw-is float w) 7 0)
                   ((vw-is symbol w) 65539 1) ((vw-is float w) 65543 1)
                   ((vw-is immediate w) 3 1) ((vw-is immediate w) 7 1)
                   ((vw-is immediate w) 65539 0) ((vw-is immediate w) 65543 0)
                   ((vw-is vectorlike w) 65539 1) ((vw-is vectorlike w) 65543 1)
                   ((vw-is vectorlike w) 65542 1) ((vw-is vectorlike w) 3 0)
                   ((vw-is vectorlike-only w) 65539 0) ((vw-is vectorlike-only w) 65543 0)
                   ((vw-is vectorlike-only w) 65542 1)
                   ((vw-addr vectorlike w) 65539 65536)
                   ((vw-addr vectorlike w) 65543 65536)
                   ((vw-class-is vectorlike 3 w) 65539 1)
                   ((vw-bits w) 65543 7)))
      (should (= (nelisp-value-layout-test--eval
                  (nelisp-value-layout-lower (nth 0 row)) (nth 1 row))
                 (nth 2 row))))))

(ert-deftest nelisp-value-layout/word-forms-refuse-an-unknown-class ()
  (should-error (nelisp-value-layout-lower '(seq (vw-is flota w))))
  ;; A local may be named like a Lisp quoting form.
  (should (equal (nelisp-value-layout-lower '(let* ((function (vw-tag string))) function))
                 '(let* ((function 4)) function)))
  (let ((source '(seq (defun f (w) (+ w 1)))))
    (should (eq source (nelisp-value-layout-lower source)))))

(ert-deftest nelisp-value-layout/split-absolute-mixed-field-offsets ()
  (let ((nelisp-value-layout-profile 'v1))
    (should (equal (nelisp-value-layout-lower '(vw-off vectorlike 24 w))
                   (nelisp-value-layout-lower '(vw-off vectorlike 24)))))
  (let ((nelisp-value-layout-profile 'split-absolute))
    (dolist (word '(65539 65542 65543))
      (should (= (+ word (nelisp-value-layout-test--eval
                            (nelisp-value-layout-lower '(vw-off vectorlike 24 w)) word))
                 65560)))))

(ert-deftest nelisp-value-layout/split-absolute-dump-string-marker ()
  (let ((nelisp-value-layout-profile 'v1))
    (should (equal (nelisp-value-layout-lower '(vw-string-property-p w 2))
                   '(/= w 0))))
  (let ((nelisp-value-layout-profile 'split-absolute))
    (dolist (row '((0 0 0) (65543 0 1) (7 0 1) (5 1 0) (7 1 0)
                   (198575 2 0) (198573 2 0) (65539 2 1)))
      (should (= (nelisp-value-layout-test--eval
                  (nelisp-value-layout-lower
                   `(vw-string-property-p w ,(nth 1 row))) (car row))
                 (nth 2 row))))))

(provide 'nelisp-value-layout-test)
