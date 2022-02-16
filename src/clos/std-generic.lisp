;;; -*- mode:lisp; coding:utf-8 -*-

;;;
;;; Generic function metaobjects and standard-generic-function
;;;
;;; Original code closette.lisp, lines 729-918
;;; Modification for JSCL  @vlad-km, 2019
;;;
;;; JSCL compilation mode - :both
;;;
;;; Release note
;;; - The names of some functions have been changed from !name to !name, to prevent naming conflicts
;;;   when host compiling. See FSET section from macros.lisp for full list.
;;; - Some forms (setf ...) have been replaced by (setf-...).
;;;   So, added setf-... functions
;;; - In some places the argument lists were corrected for JSCL.
;;; - Macro DEFGENERIC moved to macros.lisp
;;; - all modification marked with tag @vlad-km
;;;

(/debug "loading std-generic")

;;; @vlad-km note: its artefact from original
;;;not used in jscl release
#+nil
(defparameter *the-defclass-standard-generic-function*
  '(!defclass standard-generic-function ()
    ((name :initarg :name)      ; :accessor generic-function-name
     (lambda-list               ; :accessor generic-function-lambda-list
      :initarg :lambda-list)
     (methods :initform ())     ; :accessor generic-function-methods
     (method-class              ; :accessor generic-function-method-class
      :initarg :method-class)
     (discriminating-function)  ; :accessor generic-function-
                                        ;    -discriminating-function
     (classes-to-emf-table      ; :accessor classes-to-emf-table
      :initform (make-hash-table :test #'equal)))))


(defvar *the-class-standard-gf*) ;standard-generic-function's class metaobject


;;; generic-function-name
(defun generic-function-name (gf)
  (!slot-value gf 'name))

;;; @vlad-km
(defun setf-generic-function-name (gf new-value)
  (setf-slot-value gf 'name new-value))



;;; generic-function-lambda-list
(defun generic-function-lambda-list (gf)
  (!slot-value gf 'lambda-list))

;;; @vlad-km
(defun setf-generic-function-lambda-list (gf new-value)
  (setf-slot-value gf 'lambda-list new-value))



;;; generic-function-methods
(defun generic-function-methods (gf)
  (!slot-value gf 'methods))

;;; @vlad-km
(defun setf-generic-function-methods (gf new-value)
  (setf-slot-value gf 'methods new-value))

;;; for (push method (generic-function-method gf))
(defun push-generic-function-methods (new-value gf)
  (let ((lst (!slot-value gf 'methods)))
    (setf-slot-value gf 'methods (cons new-value lst))))


;;; generic-function-discriminating-function
(defun generic-function-discriminating-function (gf)
  (!slot-value gf 'discriminating-function))

;;; @vlad-km
(defun setf-generic-function-discriminating-function (gf new-value)
  (setf-slot-value gf 'discriminating-function new-value))


;;; generic-function-method-class
(defun generic-function-method-class (gf)
  (!slot-value gf 'method-class))

;;; @vlad-km
(defun setf-generic-function-method-class (gf new-value)
  (setf-slot-value gf 'method-class new-value))


;;; Internal accessor for effective method function table
(defun classes-to-emf-table (gf)
  (!slot-value gf 'classes-to-emf-table))

;;; @vlad-km
(defun setf-classes-to-emf-table (gf new-value)
  (setf-slot-value gf 'classes-to-emf-table new-value))



;;;
;;; Method metaobjects and standard-method
;;;

;;; @vlad-km. This artefact from original
#+nil
(defparameter *the-defclass-standard-method*
  '(!defclass standard-method ()
    ((lambda-list :initarg :lambda-list)     ; :accessor method-lambda-list
     (qualifiers :initarg :qualifiers)       ; :accessor method-qualifiers
     (specializers :initarg :specializers)   ; :accessor method-specializers
     (body :initarg :body)                   ; :accessor method-body
     (generic-function :initform nil)        ; :accessor method-generic-function
     (function))))                           ; :accessor method-function


(defvar *the-class-standard-method*)    ;standard-method's class metaobject


;;; method-lambda-list
(defun method-lambda-list (method)
  (!slot-value method 'lambda-list))

;;; @vlad-km
(defun setf-method-lambda-list (method new-value)
  (setf-slot-value method 'lambda-list new-value))


;;; method-qualifiers
(defun !method-qualifiers (method)
  (!slot-value method 'qualifiers))

;;; @vlad-km
(defun setf-method-qualifiers (method new-value)
  (setf-slot-value method 'qualifiers new-value))


;;; method-specializers
(defun !method-specializers (method)
  (!slot-value method 'specializers))

;;; @vlad-km
(defun setf-method-specializers (method new-value)
  (setf-slot-value method 'specializers new-value))



;;; method-body
(defun method-body (method)
  (!slot-value method 'body))

;;; @vlad-km
(defun setf-method-body (method new-value)
  (setf-slot-value method 'body new-value))


;;; method-generic-function
(defun method-generic-function (method)
  (!slot-value method 'generic-function))

;;; @vlad-km
(defun setf-method-generic-function (method new-value)
  (setf-slot-value method 'generic-function new-value))


;;; method-function
(defun method-function (method)
  (!slot-value method 'function))

;;; @vlad-km
(defun setf-method-function (method new-value)
  (setf-slot-value method 'function new-value))

;;; @vlad-km
(defun (setf method-function) (new-value method)
  (setf-slot-value method 'function new-value))

(eval-always
 (defun canonicalize-defgeneric-ll (lst)
  (if lst
      `',lst
      '())))

(eval-always
 (defun canonicalize-defgeneric-option (option)
   (case (car option)
     (:generic-function-class
      (list ':generic-function-class
            `(!find-class ',(cadr option))))
     (:method-class
      (list ':method-class
            `(!find-class ',(cadr option))))
     (:documentation
      (list ':documentation ,(cadr option)))
     (t (list `',(car option) `',(cadr option)))))

 (defun canonicalize-defgeneric-options (options)
   (mapappend #'canonicalize-defgeneric-option options)))

;;; das canonicalize-defgeneric
(defun %canonicalize-defgeneric-option (option)
   (let*
       ((gfc-n mc-n doc-n))
     (case (car option)
       (:generic-function-class
        (if gfc-n
            (%clos-gf-double-option :generic-function-class)
            (setq gfc-n t))
        (list :generic-function-class
              `(!find-class ',(cadr option))))
       (:method-class
        (if mc-n
            (%clos-gf-double-option :method-class)
            (setq gfc-n t))
        (list :method-class
              (if mc-n
                  (%clos-gf-double-option :method-class)
                  `(!find-class ',(cadr option))))
        (:documentation
         (if doc-n
             (%clos-gf-double-option :documentation)
             (list :documentation  ,(cadr option)))
         (:method ,option))))))

 (defun %canonicalize-defgeneric-options (options)
   (mapappend #'%canonicalize-defgeneric-option options))


;;; find-generic-function looks up a generic function by name.  It's an
;;; artifact of the fact that our generic function metaobjects can't legally
;;; be stored a symbol's function value.

;;; @vlad-km. must be equal predicate. its worked? dont touch it!
(defparameter *generic-function-table* (make-hash-table :test #'equal))

(defun find-generic-function (symbol &optional (errorp t))
  (let ((gf (gethash symbol *generic-function-table* nil)))
    (if (and (null gf) errorp)
        (error "No generic function named ~S." symbol)
        gf)))

;;; @vlad-km
(defun setf-find-generic-function (symbol new-value)
  (setf (gethash symbol *generic-function-table*) new-value))



;;; ensure-generic-function
;;; @vlad-km
;;; Issue #423
;;  https://github.com/jscl-project/jscl/issues/423#:~:text=generic%2Dfunction%20refactoring-,%23423,-Open
;;;
(defvar *clos-override-general-function* nil "Enable/Disable override general-function. Default - disable")
(defun %clos-check-over-gf-mode nil *clos-override-general-function*)
(defun clos-override-gf (&optional (enable t)) (setq *clos-override-general-function* enable))

(defparameter +clos-prevent-gf-name-table+
  (list 
   'block      'let*                  'return-from      
   'catch      'load-time-value       'setq             
   'eval-when  'locally               'symbol-macrolet  
   'flet       'macrolet              'tagbody          
   'function   'multiple-value-call   'the              
   'go         'multiple-value-prog1  'throw            
   'if         'progn                 'unwind-protect   
   'labels     'progv                                  
   'let        'quote ))

(defparameter +clos-prevent-name-msg+
  #("Special form is an illegal DEFGENERIC name: ~S."
    "The NAME argument to DEFGENERIC, ~S, is not a function name."))

(defun %clos-forbiden-gf-name (name &optional (eidx 0))
  (error (aref +clos-prevent-name-msg+ eidx) name))

(defun %clos-prevent-special-form-gf-name (name)
  (if (jscl::memq name +clos-prevent-gf-name-table+)
      (%clos-forbiden-gf-name name)
      t))

(defun correct-setf-pair-name-p (x)
  (and (= (length name) 2)
       (eq (car name) 'setf)
       (symbolp (car name))))

(defun %clos-check-gf-setf-name (name)
  (unless (correct-setf-pair-p name)
    (%clos-forbiden-gf-name name 1)))

(defun %clos-check-gf-setf-name (name)
  (cond ((correct-setf-pair-p name)
         (%clos-prevent-special-form-gf-name (cadr name))
    ;; The NAME argument to DEFGENERIC, (SETF xxx), is not a function name.
    (%clos-forbiden-gf-name name)))

(defun %clos-prevent-ordinary-gf-name (name)
  (if (fboundp name)
      (cond ((find-generic-function name nil)
             ;; exists gf
             (if *clos-override-general-function*
                 t
                 (%clos-forbiden-gf-name name)))
            ;; exists function - not GF
            (t (%clos-forbiden-gf-name name)))))


(defun %clos-incompatible-gf-classes (name)
  (error "New ~S GF definition has incompatible classes." name))

(defun !ensure-generic-function (function-name &rest all-keys)
  (let ((egf (find-generic-function function-name nil)))
    (if egf
        ;; return exists
        egf
        ;; or create this
        (let*
            ((generic-function-class (get-keyword-from all-keys :generic-function-class *the-class-standard-gf*))
             (method-class (get-keyword-from all-keys :method-class *the-class-standard-method*))
             (gf (apply (if (eq generic-function-class *the-class-standard-gf*)
                            #'make-instance-standard-generic-function
                            #'make-instance)
                        generic-function-class
                        :name function-name
                        :method-class method-class
                        all-keys)))
          (setf-find-generic-function function-name gf)
          gf))))

(defun %clos-check-congruence-gfs (exists-gf new-gf-class new-method-class new-ll)
  (let ((exists (class-of exists-gf))
        (exists-gf-name (!slot-value exists-gf 'name))
        (exists-lll)
        (new-lll))
    ;; check general-function class
    (unless (eq (class-of exists-gf) new-gf-class)
      (%clos-incompatible-gf-classes (!slot-value exists-gf 'name)))
    ;; check method class
    (unless (eq (!slot-value exists-gf 'method-class) new-method-class)
      (%clos-incompatible-gf-classes (!slot-value exists-gf 'name)))
    ;; check lambda-list
    (setq exists-lll (length (!slot-value exists-gf 'lambda-list))
          new-lll (length new-ll))
    (unless (eq exists-lll new-lll)
      (if *clos-override-general-function*
          (warn "New ~S GF definition lambda list overriden exists.
         CLOS system may be unstable. " exists-gf-name)
          (error "New GF ~s definition incompatible with exists." exists-gf-name)))
    t))


(defun das!compile-method-function  (fname ll fn-body) 
  `(lambda (args next-emfun) 
     (flet ((call-next-method (&rest cnm-args) 
                              (if (null next-emfun) 
                                  (error "No next method for the generic function ~S." ,fname) 
                                (funcall next-emfun (or cnm-args args)))) 
            (next-method-p () 
                           (not (null next-emfun)))) 
       (apply #'(lambda ,ll 
                  ,@fn-body) 
              args))))

(defun %clos-gf-double-option-forbiden (function-name item)
  (error "GF ~S - double option ~S forbiden" function-name item))
  
(defun %ensure-generic-function (function-name lambda-list &rest options-methods)
  (cond ((consp function-name)
         (%clos-check-gf-setf-name function-name))
        ((symbolp function-name)
         (%clos-prevent-special-gf-name function-name)
         (%clos-prevent-ordinary-gf-name function-name))
        (t (error "Wrong GF name ~a" function-name)))
  (let* ((egf (find-generic-function function-name nil))
         (generic-function-class)
         (method-class)
         (methods)
         (documentation)
         (gf-options (remove :method options :key #'first)) 
         (gf-lambda-list (%lmapcar
                          (lambda (x) (if (consp x) (car x) x))
                          lambda-list)))
    (labels ((option-class-extract (key default-class)
               (let ((v (remove key gf-options :key #'first)))
                 (if (> (length v) 1)
                     (%clos-gf-double-option-forbiden function-name (car v)))
                 (cond ((null v) default-class)
                       (t (!find-class (cadr v))))))
             (option-document-extract
                 ()
               (let ((v (member :documentation gf-options)))
                 (if (> (length v) 1)
                     (%clos-gf-double-option-forbiden function-name :documentation))
                 ;; none
                 ))
             (option-methods-extract
                 ()
               (let ((v (remove :method gf-options :key #'first :test-not #'eql)))
                 (when v
                   (dolist (elt v)
                     (rplaca elt function-name))
                   (setq methods v))))
             (override-gf
                 ()
               ;; override gf descriptor
               (%clos-check-congruence-gfs egf generic-function-class method-class gf-lambda-list)
               (setf-generic-function-lambda-list egf lambda-list)
               (setf-generic-function-methods egf '())
               (finalize-generic-function egf)
               egf)
             (make-instance-standard-gf
                 ()
               (let (gf (std-allocate-instance *the-class-standard-gf*))
                 (setf-generic-function-name gf function-name)
                 (setf-generic-function-lambda-list lambda-list)
                 (setf-generic-function-methods gf ())
                 (setf-generic-function-method-class gf method-class)
                 (finalize-generic-function gf)
                 gf))
             #+nil
             (create-new-gf ()
               ;; create new gf descriptor
               (let*
                   ((gf (apply (if (eq generic-function-class *the-class-standard-gf*)
                                   #'make-instance-standard-generic-function
                                   #'make-instance)
                               generic-function-class
                               :name function-name
                               :method-class method-class
                               all-keys)))
                 (setf-find-generic-function function-name gf)
                 (setq egf gf)))
             (create-new-gf
                 ()
               ;; create new gf descriptor
               (let ((gf (make-instance-standard-gf)))
                 (setf-find-generic-function function-name gf)
                 (setq egf gf)))
             (expand-emf
                 (g!ll g!qus g!spec g!fn-code)
               `(ensure-method egf  
                               :lambda-list ,g!ll  
                               :qualifiers ,g!qus
                               :specializers g!spec
                               :body ',g!fn-code  
                               :cmf (,@(das!compile-method-function
                                        `,function-name  
                                        `,g!ll  
                                        `,g!fn-code)))
               ))
      (setq generic-function-class (option-class-extract :generic-function-class *the-class-standard-gf*)
            method-class (option-class-extract :generic-function-class *the-class-standard-method*)
            methods (option-method-extract))
      
      (if egf
          (override-gf)
          (create-new-gf))
      (setq methods-expander
            (with-collect
              (dolist (el methods)
                (multiple-value-bind (function-name qualifiers lambda-list specializers body)
                    (parse-defmethod el)
                  (collect
                      (expand-emf lambda-list qualifiers specializers body))))))
      (values
       methods-expander
       egf))))


;;; end issue #423


;;; finalize-generic-function
;;; N.B. Same basic idea as finalize-inheritance.  Takes care of recomputing
;;; and storing the discriminating function, and clearing the effective method
;;; function table.


;;; @vlad-km
;;; hardcode version macro for (setf generic name) syntax
;;; note: no good idea.
;;; note: makdefgf 
(defun makdefgf (sfn sname fn)
  (let ()
    (FSET sfn fn)
    (PUSH (CONS sname
                (LAMBDA (&REST args)
                  (DESTRUCTURING-BIND (&REST ARGUMENTS) args
                    (LET ((G!ARGS (MAPCAR (LAMBDA (IT) (GENSYM)) ARGUMENTS))
                          (G!NEWVALUE (GENSYM))
                          (G!SETTER sfn)
                          (G!GETTER sname))
                      (VALUES
                       (list G!ARGS)
                       ARGUMENTS
                       (LIST G!NEWVALUE)
                       (LIST* G!SETTER G!NEWVALUE ARGUMENTS)
                       (CONS G!GETTER ARGUMENTS))))))
          JSCL::*SETF-EXPANDERS*) ))

;;; @vlad-km
(defun finalize-generic-function (gf)
  (setf-generic-function-discriminating-function
   gf
   (funcall (if (eq (!class-of gf) *the-class-standard-gf*)
                #'std-compute-discriminating-function
                #'compute-discriminating-function)
            gf))
  (let* ((fname (generic-function-name gf))
         (sfname (setf-function-symbol fname)))
    (cond ((and (consp fname) (equal (car fname) 'setf))
           (makdefgf sfname (cadr fname) (generic-function-discriminating-function gf)))
          (t
           (fset sfname (generic-function-discriminating-function gf))))
    ;; @vlad-km
    ;; classes-to-emf-table must be under equal hash-function
    ;; for function cashed
    (setf-classes-to-emf-table gf (make-hash-table :test #'equal))
    (values)))


;;; make-instance-standard-generic-function creates and initializes an
;;; instance of standard-generic-function without falling into method lookup.
;;; However, it cannot be called until standard-generic-function exists.

;;; @vlad-km
(defun make-instance-standard-generic-function (generic-function-class &rest all-keys)
  (declare (ignore generic-function-class))
  (let ((name (get-keyword-from all-keys :name))
        (lambda-list (get-keyword-from all-keys :lambda-list))
        (method-class (get-keyword-from all-keys :method-class))
        (gf (std-allocate-instance *the-class-standard-gf*)))
    (setf-generic-function-name gf name)
    (setf-generic-function-lambda-list gf lambda-list)
    (setf-generic-function-methods gf ())
    (setf-generic-function-method-class gf method-class)
    (finalize-generic-function gf)
    gf))


;;; EOF
