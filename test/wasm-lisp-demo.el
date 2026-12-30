;;; -*- lexical-binding: t; -*-
;; A demonstration application: a warehouse that keeps stock, runs order
;; scripts in a small stack language, and reports.  The same file runs in
;; GNU Emacs, in NeLisp and as a wasm module.

(defmacro nlw-test (form)
  `(progn (prin1 (condition-case e ,form (error e))) (terpri)))
(require 'cl-lib)
(require 'subr-x)

(define-error 'shop-error "Shop error")
(define-error 'shop-no-such-item "No such item" 'shop-error)
(define-error 'shop-out-of-stock "Out of stock" 'shop-error)
(define-error 'shop-bad-script "Bad script" 'shop-error)

;;; Stock

(cl-defstruct (item (:constructor item-create) (:copier item-copy))
  sku name (count 0) price (sold 0) tags)

(defvar shop-stock (make-hash-table :test 'equal))
(defvar shop-journal nil)
(defvar shop-discount 0)

(defun shop-reset ()
  (clrhash shop-stock)
  (setq shop-journal nil))

(defun shop-log (event &rest details)
  (push (cons event details) shop-journal))

(defun shop-add (sku name count price &rest tags)
  "Add an item, or add COUNT to the one already there."
  (let ((old (gethash sku shop-stock)))
    (if old
        (cl-incf (item-count old) count)
      (puthash sku (item-create :sku sku :name name :count count
                                :price price :tags tags)
               shop-stock))
    (shop-log 'add sku count)
    (item-count (gethash sku shop-stock))))

(defun shop-find (sku)
  (or (gethash sku shop-stock)
      (signal 'shop-no-such-item (list sku))))

(defun shop-take (sku n)
  "Sell N of SKU and return the price in cents."
  (let ((item (shop-find sku)))
    (when (> n (item-count item))
      (signal 'shop-out-of-stock (list sku n (item-count item))))
    (cl-decf (item-count item) n)
    (cl-incf (item-sold item) n)
    (shop-log 'sell sku n)
    (let ((gross (* n (item-price item))))
      (- gross (/ (* gross shop-discount) 100)))))

(defun shop-items ()
  "The items, ordered by sku."
  (sort (hash-table-values shop-stock)
        (lambda (a b) (string< (item-sku a) (item-sku b)))))

(defun shop-tagged (tag)
  (mapcar #'item-sku
          (cl-remove-if-not (lambda (item) (memq tag (item-tags item)))
                            (shop-items))))

(defun shop-value ()
  "What the stock is worth, in cents."
  (cl-reduce (lambda (sum item) (+ sum (* (item-count item) (item-price item))))
             (shop-items) :initial-value 0))

(defun shop-money (cents)
  (let ((sign (if (< cents 0) "-" ""))
        (cents (abs cents)))
    (format "%s%d.%02d" sign (/ cents 100) (% cents 100))))

;;; Order scripts: words separated by spaces, run on a stack.

(defvar shop-words (make-hash-table :test 'equal))

(defun shop-defword (name arity function)
  "NAME pops ARITY values, the last pushed being FUNCTION's last argument,
and pushes what FUNCTION returns, unless that is nil."
  (puthash name (cons arity function) shop-words))

(defun shop-define-words ()
  (shop-defword "+" 2 #'+)
  (shop-defword "-" 2 #'-)
  (shop-defword "*" 2 #'*)
  (shop-defword "/" 2 #'/)
  (shop-defword "sell" 2 (lambda (sku n) (shop-take sku n)))
  (shop-defword "stock" 1 (lambda (sku) (item-count (shop-find sku))))
  (shop-defword "price" 1 (lambda (sku) (item-price (shop-find sku))))
  (shop-defword "restock" 2 (lambda (sku n) (shop-add sku nil n nil)))
  (shop-defword "say" 1 (lambda (x) (princ (format "  say: %s\n" x)) nil)))

(defun shop-read-word (word)
  "The value WORD stands for: a number, a quoted sku or a word."
  (cond
   ((and (> (length word) 1) (string-prefix-p "'" word))
    (cons 'value (substring word 1)))
   ((or (string= word "0") (/= (string-to-number word) 0))
    (cons 'value (string-to-number word)))
   (t (cons 'word word))))

(defun shop-run (script)
  "Run SCRIPT and return the stack, top first."
  (let ((stack nil))
    (dolist (word (split-string script " " t))
      (pcase-let ((`(,kind . ,x) (shop-read-word word)))
        (cond
         ((eq kind 'value) (push x stack))
         ((string= x "dup") (push (car stack) stack))
         ((string= x "drop") (pop stack))
         ((string= x "stop") (throw 'shop-stop (cons 'stopped stack)))
         (t
          (let ((definition (gethash x shop-words)) (arguments nil))
            (unless definition
              (signal 'shop-bad-script (list "unknown word" x)))
            (when (< (length stack) (car definition))
              (signal 'shop-bad-script (list "stack underflow" x)))
            (dotimes (_ (car definition))
              (push (pop stack) arguments))
            (let ((result (apply (cdr definition) arguments)))
              (when result (push result stack))))))))
    stack))

(defun shop-order (script)
  "Run SCRIPT as one order: a failing order changes nothing."
  (let ((before (mapcar #'item-copy (shop-items)))
        (done nil))
    (unwind-protect
        (let ((result (catch 'shop-stop (shop-run script))))
          (setq done t)
          (cons 'ok result))
      (unless done
        (dolist (item before)
          (puthash (item-sku item) item shop-stock))
        (shop-log 'rollback script)))))

(defun shop-try (script)
  (condition-case err
      (shop-order script)
    (shop-out-of-stock (list 'short (cadr err) (nth 2 err) (nth 3 err)))
    (shop-error (cons 'failed err))
    (arith-error '(failed arithmetic))))

;;; Reports

(defun shop-line (item)
  (format "%-6s %-10s %4d x %8s %5d sold  %s"
          (item-sku item) (item-name item) (item-count item)
          (shop-money (item-price item)) (item-sold item)
          (mapconcat #'symbol-name (item-tags item) ",")))

(defun shop-report ()
  (dolist (item (shop-items))
    (princ (shop-line item))
    (terpri))
  (princ (format "stock value: %s\n" (shop-money (shop-value)))))

(defun shop-best-sellers (n)
  (let ((sorted (sort (copy-sequence (shop-items))
                      :key #'item-sold :lessp #'> :in-place t))
        (names nil))
    (while (and sorted (> n 0))
      (push (item-name (pop sorted)) names)
      (setq n (1- n)))
    (nreverse names)))

(defun shop-average-price ()
  (let ((items (shop-items)))
    (/ (float (apply #'+ (mapcar #'item-price items)))
       (length items))))

(defun shop-serial (sku)
  "A check number for SKU, too large for a fixnum."
  (let ((n 1))
    (mapc (lambda (c) (setq n (+ (* n 131) c))) (append sku sku sku nil))
    n))

;;; Closures: one till per cashier.

(defun shop-make-till (name)
  (let ((total 0) (sales 0))
    (lambda (command &optional cents)
      (cond ((eq command 'ring)
             (setq total (+ total cents))
             (setq sales (1+ sales))
             total)
            ((eq command 'close)
             (format "%s: %d sales, %s" name sales (shop-money total)))
            (t (error "Unknown command %S" command))))))

;;; The day

(defun shop-open ()
  (shop-reset)
  (shop-define-words)
  (shop-add "A-100" "apple" 120 35 'fruit 'fresh)
  (shop-add "B-200" "bread" 15 280 'fresh 'bakery)
  (shop-add "C-300" "coffee" 8 1250 'dry)
  (shop-add "D-400" "dates" 40 410 'fruit 'dry)
  (shop-add "E-500" "eggs" 30 320 'fresh)
  (hash-table-count shop-stock))

(nlw-test (shop-open))
(nlw-test (shop-report))
(nlw-test (list (shop-tagged 'fresh) (shop-tagged 'fruit) (shop-tagged 'frozen)))

(nlw-test (shop-try "'A-100 12 sell 'B-200 2 sell +"))
(nlw-test (shop-try "'C-300 3 sell 'C-300 stock say 'C-300 price"))
(nlw-test (shop-try "'B-200 1 sell 'C-300 9 sell"))
(nlw-test (shop-try "'B-200 stock"))
(nlw-test (shop-try "'Z-999 price"))
(nlw-test (shop-try "'A-100 1 sell grind"))
(nlw-test (shop-try "1 +"))
(nlw-test (shop-try "1 0 /"))
(nlw-test (shop-try "6 7 * dup * stop 'A-100 100 sell"))
(nlw-test (shop-try "'E-500 12 restock 'E-500 stock"))
(nlw-test (shop-try ""))

(nlw-test (let ((shop-discount 10))
            (list (shop-try "'D-400 7 sell") (shop-money (shop-take "A-100" 30)))))
(nlw-test shop-discount)

(nlw-test (let ((ann (shop-make-till "Ann"))
                (bob (shop-make-till "Bob")))
            (dolist (sale '(("A-100" 6) ("B-200" 3) ("E-500" 5) ("A-100" 1)))
              (funcall ann 'ring (apply #'shop-take sale)))
            (funcall bob 'ring (shop-take "C-300" 2))
            (list (funcall ann 'close) (funcall bob 'close))))
(nlw-test (funcall (shop-make-till "Cy") 'open))

(nlw-test (shop-report))
(nlw-test (shop-best-sellers 3))
(nlw-test (shop-average-price))
(nlw-test (format "average %.2f, %.3e" (shop-average-price) (shop-value)))
(nlw-test (mapcar (lambda (item) (cons (item-sku item) (shop-serial (item-sku item))))
                  (shop-items)))
(nlw-test (apply #'+ (mapcar (lambda (item) (shop-serial (item-sku item))) (shop-items))))
(nlw-test (let ((counts (make-hash-table)))
            (dolist (entry shop-journal)
              (puthash (car entry) (1+ (gethash (car entry) counts 0)) counts))
            (sort (let (pairs)
                    (maphash (lambda (k v) (push (cons k v) pairs)) counts)
                    pairs)
                  :key #'car)))
(nlw-test (cl-remove-if-not (lambda (entry) (eq (car entry) 'rollback))
                            (reverse shop-journal)))
(nlw-test (shop-take "A-100" 100000))
(nlw-test (item-name (shop-find "Q-000")))
