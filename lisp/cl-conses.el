;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 14, Conses.

(IN-PACKAGE "EMACS-CL")

;;; System Class LIST
;;; System Class NULL
;;; System Class CONS
;;; Type ATOM

(fset 'CONS (symbol-function 'cons))

(defun CONSP (object)
  (if (consp object) 'T nil))

(defun ATOM (object)
  (if (atom object) 'T nil))

(defun RPLACA (cons object)
  (setcar cons object)
  cons)

(defun RPLACD (cons object)
  (setcdr cons object)
  cons)

(fset 'CAR (symbol-function 'car))

(DEFSETF CAR (cons) (car)
  `(PROGN
     (RPLACA ,cons ,car)
     ,car))

(fset 'CDR (symbol-function 'cdr))

(DEFSETF CDR (cons) (cdr)
  `(PROGN
     (RPLACD ,cons ,cdr)
     ,cdr))

(defun build-cxr (string index var fn)
  (case (aref string index)
    (?A		(funcall fn 'CAR (build-cxr string (1+ index) var fn)))
    (?D		(funcall fn 'CDR (build-cxr string (1+ index) var fn)))
    (t		var)))

(defun plain-cxr (fn arg)
  `(,fn ,arg))

(defun backquoted-cxr (fn arg)
  `(list ',fn ,arg))

(macrolet ((def (sym)
	     (let ((name (symbol-name sym)))
	       `(progn
		 (defun ,sym (cons)
		   ,(build-cxr name 1 'cons #'plain-cxr))
		 (DEFSETF ,sym (cons) (obj)
		   (list ',(if (eq (aref name 1) ?A) 'setcar 'setcdr)
			 ,(build-cxr name 2 'cons #'backquoted-cxr)
			 obj))))))
  (def CAAR) (def CADR) (def CDAR) (def CDDR)
  (def CAAAR) (def CAADR) (def CADAR) (def CADDR)
  (def CDAAR) (def CDADR) (def CDDAR) (def CDDDR)
  (def CAAAAR) (def CAAADR) (def CAADAR) (def CAADDR)
  (def CADAAR) (def CADADR) (def CADDAR) (def CADDDR)
  (def CDAAAR) (def CDAADR) (def CDADAR) (def CDADDR)
  (def CDDAAR) (def CDDADR) (def CDDDAR) (def CDDDDR))

;;; The functions that take :KEY, :TEST, :TEST-NOT or a predicate use
;;; item-test, predicate-test and comparison from cl-sequences.el.

(defun alist-replacement (alist test test-not key)
  "A function that finds the pair in ALIST which replaces its argument."
  (let ((key (key-function key))
	(fn (comparison test test-not)))
    (lambda (tree)
      (when key
	(setq tree (funcall key tree)))
      (if (compared-by-eq-p tree test test-not)
	  (assq tree alist)
	  (let ((list alist))
	    (while (and list
			(not (and (car list)
				  (funcall fn tree (car (car list))))))
	      (setq list (cdr list)))
	    (car list))))))

(defun item-replacement (new test)
  "A function that returns (nil . NEW) if its argument satisfies TEST."
  (let ((pair (cons nil new)))
    (lambda (tree) (and (funcall test tree) pair))))

(defun replace-in-tree (fn tree copyp)
  "Replace each subtree of TREE for which FN returns a pair with its cdr."
  (let ((head (cons nil tree))
	(pair nil)
	last)
    (setq last head)
    ;; Loop over the cdrs, since long lists would exhaust the stack.
    (while (and (null (setq pair (funcall fn tree)))
		(consp tree))
      (when copyp
	(setq tree (cons (car tree) (cdr tree)))
	(setcdr last tree))
      (setcar tree (replace-in-tree fn (car tree) copyp))
      (setq last tree
	    tree (cdr tree)))
    (when pair
      (setcdr last (cdr pair)))
    (setq nvals 1 mvals nil)
    (cdr head)))

(cl:defun SUBLIS (alist tree &KEY KEY TEST TEST-NOT)
  (replace-in-tree (alist-replacement alist TEST TEST-NOT KEY) tree t))

(cl:defun NSUBLIS (alist tree &KEY KEY TEST TEST-NOT)
  (replace-in-tree (alist-replacement alist TEST TEST-NOT KEY) tree nil))

(cl:defun SUBST (new old tree &KEY KEY TEST TEST-NOT)
  (replace-in-tree (item-replacement new (item-test old TEST TEST-NOT KEY))
		   tree t))

(cl:defun SUBST-IF (new predicate tree &KEY KEY)
  (replace-in-tree (item-replacement new (predicate-test predicate KEY))
		   tree t))

(cl:defun SUBST-IF-NOT (new predicate tree &KEY KEY)
  (replace-in-tree (item-replacement new (predicate-test predicate KEY t))
		   tree t))

(cl:defun NSUBST (new old tree &KEY KEY TEST TEST-NOT)
  (replace-in-tree (item-replacement new (item-test old TEST TEST-NOT KEY))
		   tree nil))

(cl:defun NSUBST-IF (new predicate tree &KEY KEY)
  (replace-in-tree (item-replacement new (predicate-test predicate KEY))
		   tree nil))

(cl:defun NSUBST-IF-NOT (new predicate tree &KEY KEY)
  (replace-in-tree (item-replacement new (predicate-test predicate KEY t))
		   tree nil))

(defun trees-equal-p (fn tree1 tree2)
  (while (and (consp tree1) (consp tree2)
	      (trees-equal-p fn (car tree1) (car tree2)))
    (setq tree1 (cdr tree1)
	  tree2 (cdr tree2)))
  (and (atom tree1) (atom tree2)
       (funcall fn tree1 tree2)))

(cl:defun TREE-EQUAL (tree1 tree2 &KEY TEST TEST-NOT)
  (let ((result (trees-equal-p (comparison TEST TEST-NOT) tree1 tree2)))
    (cl:values (if result 'T nil))))

(fset 'COPY-LIST (indirect-function 'copy-list))

(fset 'LIST (symbol-function 'list))

(fset 'LIST* (indirect-function 'list*))

(defun LISTP (object)
  (if (listp object) 'T nil))

(cl:defun MAKE-LIST (size &KEY INITIAL-ELEMENT)
  (make-list size INITIAL-ELEMENT))

(cl:defmacro PUSH (object place &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    (with-gensyms (obj)
      `(LET* ((,obj ,object)
	      ,@(MAPCAR #'list temps values)
	      (,(first variables) (CONS ,obj ,getter)))
	 ,setter))))

(cl:defmacro POP (place &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    (with-gensyms (car get)
      `(LET* (,@(MAPCAR #'list temps values)
	      (,get ,getter)
	      (,car (CAR ,get))
	      (,(first variables) (CDR ,get)))
	 ,setter
	 ,car))))

(fset 'FIRST (symbol-function 'car))

(DEFSETF FIRST (list) (new)
  `(PROGN
     (RPLACA ,list ,new)
     ,new))

(defun SECOND (list)
  (CADR list))

(DEFSETF SECOND (list) (new)
  `(PROGN
     (RPLACA (CDR ,list) ,new)
     ,new))

(defun THIRD (list)
  (CADDR list))

(DEFSETF THIRD (list) (new)
  `(PROGN
     (RPLACA (CDDR ,list) ,new)
     ,new))

(defun FOURTH (list)
  (CADDDR list))

(DEFSETF FOURTH (list) (new)
  `(PROGN
     (RPLACA (CDDDR ,list) ,new)
     ,new))

(defun FIFTH (list)
  (CAR (CDDDDR list)))

(DEFSETF FIFTH (list) (new)
  `(PROGN
     (RPLACA (CDDDDR ,list) ,new)
     ,new))

(defun SIXTH (list)
  (CADR (CDDDDR list)))

(DEFSETF SIXTH (list) (new)
  `(PROGN
     (RPLACA (CDR (CDDDDR ,list)) ,new)
     ,new))

(defun SEVENTH (list)
  (CADDR (CDDDDR list)))

(DEFSETF SEVENTH (list) (new)
  `(PROGN
     (RPLACA (CDDR (CDDDDR ,list)) ,new)
     ,new))

(defun EIGHTH (list)
  (CADDDR (CDDDDR list)))

(DEFSETF EIGHTH (list) (new)
  `(PROGN
     (RPLACA (CDDDR (CDDDDR ,list)) ,new)
     ,new))

(defun NINTH (list)
  (CAR (CDDDDR (CDDDDR list))))

(DEFSETF NINTH (list) (new)
  `(PROGN
     (RPLACA (CDDDDR (CDDDDR ,list)) ,new)
     ,new))

(defun TENTH (list)
  (CADR (CDDDDR (CDDDDR list))))

(DEFSETF TENTH (list) (new)
  `(PROGN
     (RPLACA (CDR (CDDDDR (CDDDDR ,list))) ,new)
     ,new))

(defun NTH (n list)
  (let ((tail (and (natnump n) (nthcdr n list))))
    (car (or tail (NTHCDR n list)))))

(DEFSETF NTH (n list) (new)
  `(PROGN
     (RPLACA (NTHCDR ,n ,list) ,new)
     ,new))

(defun ENDP (object)
  (cond
    ((null object)	'T)
    ((consp object)	nil)
    (t			(type-error object 'LIST))))

(defun NULL (list)
  (if list nil 'T))

(fset 'NCONC (symbol-function 'nconc))

(fset 'APPEND (symbol-function 'append))

(defun REVAPPEND (list tail)
  (nconc (reverse list) tail))

(cl:defun BUTLAST (list &OPTIONAL (n 1))
  (LDIFF list (LAST list n)))

(cl:defun NBUTLAST (list &OPTIONAL (n 1))
  (check-list-and-count list n)
  (do ((l list (cdr l))
       (r nil)
       (i 0 (binary+ i 1)))
      ((atom l)
       (when (consp r)
	 (setcdr r nil)
	 list))
    (cond
      ((binary= n i) (setq r list))
      ((binary< n i) (pop r)))))

(defun check-list-and-count (list n)
  (unless (listp list)
    (type-error list 'LIST))
  (unless (and (integerp n) (>= n 0))
    (type-error n '(INTEGER 0))))

(cl:defun LAST (list &OPTIONAL (n 1))
  (check-list-and-count list n)
  (let ((ahead list))
    (while (and (> n 0) (consp ahead))
      (setq ahead (cdr ahead)
	    n (1- n)))
    (while (consp ahead)
      (setq ahead (cdr ahead)
	    list (cdr list)))
    list))

(defun LDIFF (list object)
  (unless (listp list)
    (type-error list 'LIST))
  (if (consp object)
      (let ((result nil))
	(while (and (consp list) (not (eq list object)))
	  (push (car list) result)
	  (setq list (cdr list)))
	(if (consp list)
	    (nreverse result)
	  (nconc (nreverse result) list)))
  (catch 'LDIFF
    (do ((list list (cdr list))
	 (r '() (cons (car list) r)))
	((atom list)
	 (if (EQL list object) (nreverse r) (nconc (nreverse r) list)))
      (when (EQL object list)
	(throw 'LDIFF (nreverse r)))))))

(defun TAILP (object list)
  (unless (listp list)
    (type-error list 'LIST))
  (catch 'TAILP
    (do ((list list (cdr list)))
	((atom list) (EQL list object))
      (if (EQL object list)
	  (throw 'TAILP T)))))

(defun NTHCDR (n list)
  (check-list-and-count list n)
  (let ((tail (nthcdr n list)))
    ;; The host stops at the end of a dotted list.
    (when (and (null tail) list (cdr (last list)))
      (type-error (cdr (last list)) 'LIST))
    tail))

(fset 'REST (symbol-function 'cdr-safe))

(DEFSETF REST (cons) (cdr)
  `(setcdr ,cons ,cdr))

(defun find-tail (test list)
  "The part of LIST that starts with an element which satisfies TEST."
  (while (and list (not (funcall test (car list))))
    (setq list (cdr list)))
  (setq nvals 1 mvals nil)
  list)

(cl:defun MEMBER (object list &KEY KEY TEST TEST-NOT)
  (find-tail (item-test object TEST TEST-NOT KEY) list))

(cl:defun MEMBER-IF (predicate list &KEY KEY)
  (find-tail (predicate-test predicate KEY) list))

(cl:defun MEMBER-IF-NOT (predicate list &KEY KEY)
  (find-tail (predicate-test predicate KEY t) list))

(defun map-lists (fn lists tailsp collectp)
  "Call FN with successive elements of LISTS, or tails if TAILSP is true.
Return its values if COLLECTP is true."
  (let ((fn (sequence-function fn))
	(result nil))
    (if (null (cdr lists))
	(let ((list (car lists)))
	  (while (consp list)
	    (let ((value (funcall fn (if tailsp list (car list)))))
	      (when collectp
		(push value result)))
	    (setq list (cdr list)))
	  (when list
	    (type-error list 'LIST)))
	(while (not (memq nil lists))
	  ;; This also checks that the tails are lists.
	  (let* ((elements (mapcar #'car lists))
		 (value (apply fn (if tailsp lists elements))))
	    (when collectp
	      (push value result)))
	  (setq lists (mapcar #'cdr lists))))
    (setq nvals 1 mvals nil)
    (nreverse result)))

(defun MAPC (fn list &rest lists)
  (map-lists fn (cons list lists) nil nil)
  list)

(defun MAPCAR (fn list &rest lists)
  (map-lists fn (cons list lists) nil t))

(defun MAPCAN (fn list &rest lists)
  (apply #'nconc (map-lists fn (cons list lists) nil t)))

(defun MAPL (fn list &rest lists)
  (map-lists fn (cons list lists) t nil)
  list)

(defun MAPLIST (fn list &rest lists)
  (map-lists fn (cons list lists) t t))

(defun MAPCON (fn list &rest lists)
  (apply #'nconc (map-lists fn (cons list lists) t t)))

(defun ACONS (key datum alist)
  (CONS (CONS key datum) alist))

(defun find-pair (test alist accessor)
  "The first pair in ALIST whose car or cdr, as ACCESSOR says, satisfies TEST."
  (let ((result nil))
    (while (and alist (null result))
      (let ((pair (pop alist)))
	(when (and pair (funcall test (funcall accessor pair)))
	  (setq result pair))))
    (setq nvals 1 mvals nil)
    result))

(cl:defun ASSOC (item alist &KEY KEY TEST TEST-NOT)
  (find-pair (item-test item TEST TEST-NOT KEY) alist #'car))

(cl:defun ASSOC-IF (predicate alist &KEY KEY)
  (find-pair (predicate-test predicate KEY) alist #'car))

(cl:defun ASSOC-IF-NOT (predicate alist &KEY KEY)
  (find-pair (predicate-test predicate KEY t) alist #'car))

(defun COPY-ALIST (alist)
  (mapcar (lambda (pair) (if (consp pair) (cons (car pair) (cdr pair)) pair))
	  alist))

(defun PAIRLIS (keys data &optional alist)
  (NCONC (MAPCAR #'CONS keys data) alist))

(cl:defun RASSOC (item alist &KEY KEY TEST TEST-NOT)
  (find-pair (item-test item TEST TEST-NOT KEY) alist #'cdr))

(cl:defun RASSOC-IF (predicate alist &KEY KEY)
  (find-pair (predicate-test predicate KEY) alist #'cdr))

(cl:defun RASSOC-IF-NOT (predicate alist &KEY KEY)
  (find-pair (predicate-test predicate KEY t) alist #'cdr))

(defun* GET-PROPERTIES (plist indicators)
  (check-proper-list indicators)
  (do ((plist plist (cddr plist)))
      ((null plist)
       (cl:values nil nil nil))
    (when (memq (car plist) indicators)
      (return-from GET-PROPERTIES
	(cl:values (car plist) (cadr plist) plist)))))

(defun* GETF (plist indicator &optional default)
  (do ((plist plist (cddr plist)))
      ((null plist)
       default)
    (when (eq (car plist) indicator)
      (return-from GETF (cadr plist)))))

(defun put-property (plist indicator value)
  (let ((tail (find-keyword-argument indicator plist)))
    (cond
      (tail
       (setcar (cdr tail) value)
       plist)
      (t
       (list* indicator value plist)))))

(DEFINE-SETF-EXPANDER GETF (plist indicator &optional (default nil default-p)
				  &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION plist env)
    (with-gensyms (itemp dtemp obj)
      (cl:values `(,@temps ,itemp ,@(when default-p `(,dtemp)))
		 `(,@values ,indicator ,@(when default-p `(,default)))
		 (list obj)
		 `(LET ((,(first variables) (put-property ,getter ,itemp ,obj)))
		    ,setter
		    ,obj)
		 `(GETF ,getter ,itemp ,@(when default-p `(,dtemp)))))))

(defun remove-property (plist indicator)
  "Return PLIST without INDICATOR, and whether it was there."
  (let ((tail (find-keyword-argument indicator plist)))
    (cond
      ((null tail)
       (cl:values plist nil))
      ((eq tail plist)
       (cl:values (cddr plist) T))
      (t
       (let ((before plist))
	 (while (not (eq (cddr before) tail))
	   (setq before (cddr before)))
	 (setcdr (cdr before) (cddr tail))
	 (cl:values plist T))))))

(cl:defmacro REMF (place indicator &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    (with-gensyms (itemp found)
      `(LET* (,@(MAPCAR #'list temps values)
	      (,itemp ,indicator))
	 (MULTIPLE-VALUE-BIND (,(first variables) ,found)
	     (remove-property ,getter ,itemp)
	   ,setter
	   ,found)))))

(defun check-proper-list (list)
  (unless (listp list)
    (type-error list 'LIST))
  ;; This signals an error if the list is dotted or circular.
  (length list)
  list)

(defun set-member-test (test test-not key swap)
  "A function of X and a list that tells whether X matches an element.
The keys of X and the element are compared in this order, or in the other
one if SWAP is true."
  (let ((key (key-function key))
	(fn (comparison test test-not)))
    (lambda (x list)
      (when key
	(setq x (funcall key x)))
      (if (and (null key) (compared-by-eq-p x test test-not))
	  (memq x list)
	  (while (and list
		      (let ((y (if key (funcall key (car list)) (car list))))
			(not (if swap (funcall fn y x) (funcall fn x y)))))
	    (setq list (cdr list)))
	  list))))

(defun select-members (list1 list2 memberp test test-not key &optional swap)
  "The elements of LIST1 that match one of LIST2, or if MEMBERP is nil,
those that don't.  The test's first argument is from LIST1 unless SWAP is
true."
  (check-proper-list list1)
  (check-proper-list list2)
  (let ((match (set-member-test test test-not key swap))
	(result nil))
    (dolist (x list1)
      (when (if (funcall match x list2) memberp (not memberp))
	(push x result)))
    (setq nvals 1 mvals nil)
    (nreverse result)))

(cl:defun INTERSECTION (list1 list2 &KEY KEY TEST TEST-NOT)
  (select-members list1 list2 t TEST TEST-NOT KEY))

(fset 'NINTERSECTION (symbol-function 'INTERSECTION))

(cl:defun ADJOIN (object list &KEY KEY TEST TEST-NOT)
  (if (funcall (set-member-test TEST TEST-NOT KEY nil) object list)
      (cl:values list)
      (cl:values (cons object list))))

(cl:defmacro PUSHNEW (object place &rest keys &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    (with-gensyms (obj)
      `(LET* ((,obj ,object)
	      ,@(MAPCAR #'list temps values)
	      (,(first variables) (ADJOIN ,obj ,getter ,@keys)))
	 ,setter))))

(cl:defun SET-DIFFERENCE (list1 list2 &KEY KEY TEST TEST-NOT)
  (select-members list1 list2 nil TEST TEST-NOT KEY))

(fset 'NSET-DIFFERENCE (symbol-function 'SET-DIFFERENCE))

(cl:defun SET-EXCLUSIVE-OR (list1 list2 &KEY KEY TEST TEST-NOT)
  (nconc (select-members list1 list2 nil TEST TEST-NOT KEY)
	 (select-members list2 list1 nil TEST TEST-NOT KEY t)))

(fset 'NSET-EXCLUSIVE-OR (symbol-function 'SET-EXCLUSIVE-OR))

(cl:defun SUBSETP (list1 list2 &KEY KEY TEST TEST-NOT)
  (check-proper-list list1)
  (check-proper-list list2)
  (let ((match (set-member-test TEST TEST-NOT KEY nil)))
    (while (and list1 (funcall match (car list1) list2))
      (setq list1 (cdr list1)))
    (cl:values (if list1 nil 'T))))

(cl:defun UNION (list1 list2 &KEY KEY TEST TEST-NOT)
  (append (select-members list1 list2 nil TEST TEST-NOT KEY)
	  list2))

(fset 'NUNION (symbol-function 'UNION))
