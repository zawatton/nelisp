;;; dcl-fixture.el --- Class definitions for the compiled-load benchmark -*- lexical-binding: t; -*-

;; This standalone fixture uses the slot options and inheritance common in
;; command interfaces.  Keep it independent of external packages.
(require 'eieio)

(defclass selfgate-dcl-fixture-command ()
  ((command-label :initarg :command-label :initform "command" :type string
                :documentation "Label shown to the user.")
   (command-level :initarg :command-level :initform 1 :type integer)
   (command-state :allocation :class :initform 'command :type symbol))
  "Definition for a command in the class fixture.")

(defclass selfgate-dcl-fixture-group (selfgate-dcl-fixture-command)
  ((group-label :initarg :group-label :initform "group" :type string
                :documentation "Label shown to the user.")
   (group-level :initarg :group-level :initform 2 :type integer)
   (group-state :allocation :class :initform 'group :type symbol))
  "Definition for a group in the class fixture.")

(defclass selfgate-dcl-fixture-suffix (selfgate-dcl-fixture-command)
  ((suffix-label :initarg :suffix-label :initform "suffix" :type string
                :documentation "Label shown to the user.")
   (suffix-level :initarg :suffix-level :initform 3 :type integer)
   (suffix-state :allocation :class :initform 'suffix :type symbol))
  "Definition for a suffix in the class fixture.")

(defclass selfgate-dcl-fixture-option (selfgate-dcl-fixture-suffix)
  ((option-label :initarg :option-label :initform "option" :type string
                :documentation "Label shown to the user.")
   (option-level :initarg :option-level :initform 4 :type integer)
   (option-state :allocation :class :initform 'option :type symbol))
  "Definition for a option in the class fixture.")

(defclass selfgate-dcl-fixture-switch (selfgate-dcl-fixture-option)
  ((switch-label :initarg :switch-label :initform "switch" :type string
                :documentation "Label shown to the user.")
   (switch-level :initarg :switch-level :initform 5 :type integer)
   (switch-state :allocation :class :initform 'switch :type symbol))
  "Definition for a switch in the class fixture.")

(defclass selfgate-dcl-fixture-argument (selfgate-dcl-fixture-option)
  ((argument-label :initarg :argument-label :initform "argument" :type string
                :documentation "Label shown to the user.")
   (argument-level :initarg :argument-level :initform 6 :type integer)
   (argument-state :allocation :class :initform 'argument :type symbol))
  "Definition for a argument in the class fixture.")

(defclass selfgate-dcl-fixture-value (selfgate-dcl-fixture-option)
  ((value-label :initarg :value-label :initform "value" :type string
                :documentation "Label shown to the user.")
   (value-level :initarg :value-level :initform 7 :type integer)
   (value-state :allocation :class :initform 'value :type symbol))
  "Definition for a value in the class fixture.")

(defclass selfgate-dcl-fixture-toggle (selfgate-dcl-fixture-switch)
  ((toggle-label :initarg :toggle-label :initform "toggle" :type string
                :documentation "Label shown to the user.")
   (toggle-level :initarg :toggle-level :initform 8 :type integer)
   (toggle-state :allocation :class :initform 'toggle :type symbol))
  "Definition for a toggle in the class fixture.")

(defclass selfgate-dcl-fixture-menu (selfgate-dcl-fixture-group)
  ((menu-label :initarg :menu-label :initform "menu" :type string
                :documentation "Label shown to the user.")
   (menu-level :initarg :menu-level :initform 9 :type integer)
   (menu-state :allocation :class :initform 'menu :type symbol))
  "Definition for a menu in the class fixture.")

(defclass selfgate-dcl-fixture-prefix (selfgate-dcl-fixture-command)
  ((prefix-label :initarg :prefix-label :initform "prefix" :type string
                :documentation "Label shown to the user.")
   (prefix-level :initarg :prefix-level :initform 10 :type integer)
   (prefix-state :allocation :class :initform 'prefix :type symbol))
  "Definition for a prefix in the class fixture.")
