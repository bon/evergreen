;;; SPDX-FileCopyrightText: Copyright (C) 2026 Anthony Green <green@moxielogic.com>
;;; SPDX-License-Identifier: GPL-3.0-or-later WITH Classpath-exception-2.0
;;; A DEFSTRUCT names a class at once: FIND-CLASS finds it before any
;;; instance or method has used it (eg2-1odt).
(progn (defstruct dc-a a) (defstruct (dc-b (:include dc-a)) b) t)
(list (class-name (find-class 'dc-a)) (class-name (find-class 'dc-b))
      (mapcar #'class-name (remove-if-not (lambda (c) (member (class-name c) '(dc-a dc-b)))
                                          (list (find-class 'dc-a) (find-class 'dc-b))))
      (class-name (class-of (find-class 'dc-b)))
      (eq (find-class 'dc-a) (class-of (make-dc-a)))
      (subtypep (find-class 'dc-b) (find-class 'dc-a))
      (find-class 'dc-no-such-structure nil))

;;; Identity of an uninterned structure name is observable through CLASS-OF.
(let ((name (make-symbol "PRIVATE-RECORD")))
  (eval `(defstruct ,name value))
  (let* ((object (funcall (symbol-function 'make-private-record)))
         (class (find-class name)))
    (list (eq name (class-name class)) (eq class (class-of object))
          (typep object name) (typep object 'structure-object)
          (typep class 'structure-class) (subtypep name 'structure-object))))

;;; Slot defaults run only when omitted and share the defining environment.
(let ((counter 0))
  (flet ((read-counter () counter))
    (defstruct captured-slots (serial (incf counter)) (reader #'read-counter)))
  :defined)
(let* ((a (make-captured-slots :serial 10))
       (reader (captured-slots-reader a)))
  (list (funcall reader) (captured-slots-serial a)
        (captured-slots-serial (make-captured-slots))
        (captured-slots-serial (make-captured-slots))
        (funcall reader)))

;;; With a common :CONC-NAME NIL, an included structure keeps the parent's
;;; accessor function for an inherited slot of the same name.
(progn (defstruct (ds-base (:conc-name nil)) (ds-u 0))
       (defstruct (ds-child (:include ds-base) (:conc-name nil)) (ds-y 0))
       (defstruct (ds-child2 (:include ds-base) (:conc-name nil)) (ds-z 0))
       t)
(let ((b (make-ds-base :ds-u 1)) (c (make-ds-child :ds-u 2 :ds-y 3)))
  (list (ds-u b) (ds-u c) (ds-y c) (type-of b) (type-of c)))

;;; MAKE-INSTANCE on a structure class allocates a structure with its
;;; defaults and runs INITIALIZE-INSTANCE methods.
(progn (defstruct (ds-init (:conc-name nil)) (ds-i 0))
       (defmethod initialize-instance :after ((o ds-init) &key ds-v)
         (when ds-v (setf (ds-i o) ds-v)))
       t)
(list (let ((o (make-instance (find-class 'ds-init) :ds-v 7)))
        (list (typep o 'ds-init) (ds-i o)))
      (let ((o (make-instance (find-class 'ds-init))))
        (list (typep o 'ds-init) (ds-i o)))
      (handler-case (make-instance (find-class 'ds-init) :bogus 1)
        (error () :error)))
