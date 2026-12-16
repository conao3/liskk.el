;;; liskk-polyfill.el --- Legacy compatibility helpers for Liskk -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Compatibility helpers for older configurations.  Only the legacy
;; overlay helpers require the optional ov package.

;;; Code:

(declare-function ov "ext:ov")
(declare-function ov-regexp "ext:ov")
(declare-function ov-p "ext:ov")
(declare-function ov-set "ext:ov")
(declare-function ov-make "ext:ov")
(declare-function ov-length "ext:ov")
(declare-function ov-move "ext:ov")
(declare-function ov-clear "ext:ov")
(declare-function ov-val "ext:ov")


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  General alist functions
;;

(defalias 'liskk-alist-get 'alist-get)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  General overlay functions
;;

(defun liskk-ov-discard (ov-or-ovs-or-regexp &rest properties)
  "Discard overlay PROPERTIES.
OV-OR-OVS-OR-REGEXP can be an overlay, overlays or a regexp."
  (when ov-or-ovs-or-regexp
    (require 'ov)
    (unless (and ov-or-ovs-or-regexp properties)
      (error "Arguments are OV and PROPERTIES"))
    (when (listp (car-safe properties))
      (setq properties (car properties)))
    (let (return-type)
      (cond ((stringp ov-or-ovs-or-regexp)
             (setq ov-or-ovs-or-regexp (ov-regexp ov-or-ovs-or-regexp))
             (setq return-type 'ov-list))
            ((ov-p ov-or-ovs-or-regexp)
             (setq ov-or-ovs-or-regexp (cons ov-or-ovs-or-regexp nil))
             (setq return-type 'ov))
            ((listp ov-or-ovs-or-regexp)
             (setq return-type 'ov-list)))
      (mapc
       (lambda (ov)
         (mapc (lambda (prop) (ov-set ov prop nil)) properties))
       ov-or-ovs-or-regexp)
      (if (eq 'ov return-type)
          (car ov-or-ovs-or-regexp)
        ov-or-ovs-or-regexp))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Make ov here functions
;;

(defun liskk-ov-here (point &rest properties)
  "Make an overlay on POINT with PROPERTIES.  See `ov'."
  (require 'ov)
  (apply #'ov `(,point ,point ,@properties)))

(defalias 'liskk-ov-create-here 'liskk-ov-make-here)
(defun liskk-ov-make-here (point &optional buffer)
  "Create a new overlay at POINT in BUFFER and return it.  See `ov-make'."
  (require 'ov)
  (apply #'ov-make `(,point ,point ,buffer)))

(defun liskk-ov-move-here (ov point &optional buffer shrink)
  "Set the endpoints of OV to POINT in BUFFER.  See `ov-move'.
If SHRINK is non-nil, OV shrinks to zero width."
  (require 'ov)
  (apply #'ov-move
         `(,ov ,point ,(if shrink point (+ point (ov-length ov))) ,buffer)))

(defun liskk-ov-clear-here (point)
  "Clear overlays on POINT.  See `ov-clear'."
  (require 'ov)
  (apply #'ov-clear `(,point ,point)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Anaphoric ov macros
;;

(defmacro liskk-ov-aset (sym property new)
  "Update PROPERTY using NEW with the current value bound.
SYM has the form (ASYM OV), where ASYM is the binding and OV is an overlay.

\\(fn (ASYM OV) PROPERTY NEW)"
  (declare (indent 2))
  (let ((asym (car sym))
        (ov   (cadr sym)))
    `(let ((,asym (ov-val ,ov ,property)))
       (ov-set ,ov ,property ,new)
       ,ov)))

(provide 'liskk-polyfill)
;;; liskk-polyfill.el ends here
