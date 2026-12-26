;;; liskk.el --- SKK Japanese input  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: i18n
;; Version: 0.1.0
;; URL: https://github.com/conao3/liskk.el
;; Package-Requires: ((emacs "25.1"))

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

;; Enable liskk-mode to type Japanese.  Start a reading with an uppercase
;; letter, press SPC to look it up in an SKK dictionary, and press RET
;; to commit the selected candidate.

;;; Code:

(require 'cl-lib)
(require 'japan-util)
(require 'liskk-polyfill)
(require 'liskk-rule)
(require 'url-handlers)

(defgroup liskk nil
  "Yet another ddskk (Daredevil Simple Kana to Kanji conversion)."
  :group 'lisp)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Customization
;;

(defvar liskk-initialize-p nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Minor-mode Lighter
;;

(defcustom liskk-mode-base-lighter " liskk"
  "Base lighter for `liskk-mode'."
  :type 'string
  :group 'liskk)

(defcustom liskk-kana-mode-lighter '("[かな]" "[カナ]" "[半カナ]")
  "Mode line indicators for hiragana, katakana, and half-width kana."
  :type '(list string string string)
  :group 'liskk)

(defcustom liskk-ascii-mode-lighter '("[半英]" "[全英]")
  "Mode line indicators for ASCII and full-width Latin characters."
  :type '(list string string)
  :group 'liskk)

(defcustom liskk-abbrev-mode-lighter '("[aあ]")
  "Mode line indicator for abbreviation input."
  :type '(list string)
  :group 'liskk)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Buffer name
;;

(defcustom liskk-dict-buffer-name " *liskk-dict-%s*"
  "Buffer name for `liskk-mode' dictionary buffer."
  :type 'string
  :group 'liskk)

(defcustom liskk-debug-buffer-name "*liskk-debug*"
  "Buffer name for `liskk-mode' debug buffer."
  :type 'string
  :group 'liskk)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Dictionary
;;

(defvar liskk-well-known-dictionary-name
  '("SKK-JISYO.L" "SKK-JISYO.ML" "SKK-JISYO.M" "SKK-JISYO.S"
    "SKK-JISYO.JIS2" "SKK-JISYO.JIS3_4" "SKK-JISYO.pubdic+"
    "SKK-JISYO.wrong.annotated" "SKK-JISYO.okinawa" "SKK-JISYO.geo"
    "SKK-JISYO.jinmei" "SKK-JISYO.law" "SKK-JISYO.mazegaki"
    "SKK-JISYO.assoc" "SKK-JISYO.itaiji" "SKK-JISYO.itaiji.JIS3_4"
    "SKK-JISYO.china_taiwan" "SKK-JISYO.propernoun" "SKK-JISYO.station"
    "SKK-JISYO.requested" "SKK-JISYO.fullname" "SKK-JISYO.JIS2004"
    "SKK-JISYO.lisp"))

(defcustom liskk-dict-download-url
  "https://raw.githubusercontent.com/conao3/liskk-dict.el/master/utf-8/%s"
  "URL format for downloading a dictionary by name."
  :type 'string
  :group 'liskk)

(defcustom liskk-preface-dict-path-list
  (list (locate-user-emacs-file "liskk/preface.L"))
  "Dictionary list to search before searching the personal dictionary.
個人辞書の検索の前に検索する辞書。
Non-nilであれば、指定された辞書を検索のためバッファに読み込み、検索を行う。

`liskk-well-known-dictionary-name'に含まれるファイル名を指定した場合、
ファイルが存在しなければ自動的にダウンロードする。"
  :type 'sexp
  :group 'liskk)

(defcustom liskk-personal-dict-path
  (locate-user-emacs-file "liskk/personal.L")
  "Path to the writable personal dictionary, or nil to disable learning."
  :type '(choice file (const nil))
  :group 'liskk)

(defcustom liskk-shared-dict-path-list
  (list (locate-user-emacs-file "liskk/SKK-JISYO.L"))
  "Dictionary list to search after searching the personal dictionary.
個人辞書の検索の後に検索する辞書。
Non-nilであれば、指定された辞書を検索のためバッファに読み込み、検索を行う。

`liskk-well-known-dictionary-name'に含まれるファイル名を指定した場合、
ファイルが存在しなければ自動的にダウンロードする。"
  :type 'sexp
  :group 'liskk)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Roman-kana conversion rule
;;

(defconst liskk-rule-roman-kana-base-alist
  `((roman . ,liskk-rule-roman-kana-base))
  "Built-in rules keyed by input method.
Each rule is (KEYS NEXT OUTPUT), where KEYS is the typed string and NEXT
is a string to carry over or nil.  OUTPUT can be a kana string, a
no-argument function, or an undefined symbol that inserts nothing.")

(defcustom liskk-rule-roman-kana-alist nil
  "Additional rules for Roman-to-kana conversion.
This alist uses the same format as `liskk-rule-roman-kana-base-alist'.
When the same key sequence appears in both lists, this list takes precedence.

Function outputs are called only outside a conversion reading.
Their return values are ignored, so use a string output for reading text.
After changing this variable, call `liskk-compile-rule-tree-make' with
the argument \\='roman to apply your changes."
  :type '(alist :key-type symbol
                :value-type (repeat (list string
                                          (choice string (const nil))
                                          (choice string symbol function))))
  :group 'liskk)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Input state
;;

(defvar liskk-mode)
(defvar liskk-debug-mode)
(defvar liskk-kana-mode)
(defvar liskk-ascii-mode)
(defvar liskk-abbrev-mode)
(defvar liskk-rule-tree nil)
(defvar liskk--registering nil)
(defvar-local liskk-internal-type 0)
(defvar-local liskk-current-rule-node nil)
(defvar-local liskk--roman "")
(defvar-local liskk--preview nil)
(defvar-local liskk--reading nil)
(defvar-local liskk--abbrev-previous-kana-type nil)
(defvar-local liskk--okuri-start nil)
(defvar-local liskk--okuri-key nil)
(defvar-local liskk--candidates nil)
(defvar-local liskk--candidate-index 0)

(defvar liskk-mode-map (make-sparse-keymap)
  "Keymap for the main Liskk mode.")

(defun liskk--while-composing (command)
  "Return COMMAND only while there is pending input."
  (when (or liskk--reading liskk-current-rule-node)
    command))

(defun liskk--while-selecting (command)
  "Return COMMAND only while there are candidates."
  (when liskk--candidates command))

(defun liskk--input-map (composition)
  "Create an input keymap, with COMPOSITION controls when enabled."
  (let ((map (make-sparse-keymap)))
    (dotimes (i 95)
      (define-key map (char-to-string (+ i 32)) #'liskk-self-insert))
    (define-key map (kbd "C-j") #'liskk-hiragana-mode)
    (when composition
      (dolist (binding '(("RET" . liskk-return)
                         ("<return>" . liskk-return)
                         ("DEL" . liskk-backward-delete)
                         ("<backspace>" . liskk-backward-delete)
                         ("C-g" . liskk-cancel)
                         ("C-c C-r" . liskk-register-word)))
        (define-key map (kbd (car binding))
          (list 'menu-item "" (cdr binding) :filter #'liskk--while-composing)))
      (dolist (key '("TAB" "<tab>"))
        (define-key map (kbd key)
          (list 'menu-item "" #'liskk-select-candidate
                :filter #'liskk--while-selecting))))
    map))

(defvar liskk-kana-mode-map (liskk--input-map t)
  "Keymap for kana input.")

(defvar liskk-ascii-mode-map (liskk--input-map nil)
  "Keymap for Latin input.")

(defvar liskk-abbrev-mode-map (liskk--input-map t)
  "Keymap for abbreviation input.")

(defun liskk--lighter ()
  "Return the current input mode indicator."
  (concat liskk-mode-base-lighter
          (cond (liskk-kana-mode
                 (nth liskk-internal-type liskk-kana-mode-lighter))
                (liskk-ascii-mode
                 (nth liskk-internal-type liskk-ascii-mode-lighter))
                (liskk-abbrev-mode (car liskk-abbrev-mode-lighter)))))

(defun liskk--clear-roman ()
  "Clear the pending Roman input."
  (setq liskk-current-rule-node nil
        liskk--roman ""))

(defun liskk--clear-input ()
  "Remove the temporary composition and reset input state."
  (when liskk--preview
    (delete-overlay liskk--preview)
    (setq liskk--preview nil))
  (liskk--clear-roman)
  (setq liskk--reading nil
        liskk--okuri-start nil
        liskk--okuri-key nil
        liskk--candidates nil
        liskk--candidate-index 0))

(defun liskk--okuri ()
  "Return the kana suffix of the current reading."
  (when liskk--okuri-start
    (substring liskk--reading liskk--okuri-start)))

(defun liskk--candidate ()
  "Return the selected candidate with its kana suffix."
  (concat (nth liskk--candidate-index liskk--candidates) (liskk--okuri)))

(defun liskk--show-input ()
  "Display the reading, selected candidate, or pending Roman input."
  (let ((preview
         (cond
          (liskk--candidates
           (format "▼%s [%d/%d]" (liskk--candidate)
                   (1+ liskk--candidate-index) (length liskk--candidates)))
          (liskk--reading
           (concat "▽"
                   (if liskk--okuri-start
                       (concat (substring liskk--reading 0 liskk--okuri-start)
                               "*" (liskk--okuri))
                     liskk--reading)
                   liskk--roman))
          (t liskk--roman))))
    (if (equal preview "")
        (when liskk--preview
          (delete-overlay liskk--preview)
          (setq liskk--preview nil))
      (unless liskk--preview
        (setq liskk--preview (make-overlay (point) (point))))
      (move-overlay liskk--preview (point) (point))
      (overlay-put liskk--preview 'after-string
                   (propertize preview 'face 'font-lock-warning-face)))))

(defun liskk--finish-input ()
  "Clear composition and restore the previous kana style after abbreviation."
  (liskk--clear-input)
  (when liskk-abbrev-mode
    (liskk--set-kana-style liskk--abbrev-previous-kana-type)))

(defun liskk--pre-command ()
  "Clear pending input before leaving the composition."
  (unless (memq this-command '(liskk-self-insert liskk-return
                                liskk-backward-delete liskk-cancel
                                liskk-select-candidate liskk-register-word
                                liskk-cycle-kana))
    (liskk--finish-input)))

(defun liskk--emit-kana (text)
  "Append TEXT to the reading or insert it in the current kana style."
  (if liskk--reading
      (setq liskk--reading (concat liskk--reading text))
    (insert (if (= liskk-internal-type 0)
                text
              (japanese-katakana text (= liskk-internal-type 2))))))

(defun liskk-set-henkan-point-subr ()
  "Start a kana reading at point."
  (setq liskk--reading ""))

(defun liskk-kana-insert (node)
  "Apply the output and continuation of Roman rule NODE."
  (let ((next (nth 2 node))
        (output (nth 3 node)))
    (cond
     ((stringp output) (liskk--emit-kana output))
     ((and (not liskk--reading) (functionp output))
      (if (eq output 'liskk-abbrev-mode)
          (liskk-abbrev-mode 1)
        (funcall output))))
    (when next
      (mapc #'liskk-kana-input next))))

(defun liskk-kana-input (key)
  "Process Roman input KEY using the current rule tree."
  (let* ((state (or liskk-current-rule-node liskk-rule-tree))
         (next (assoc key (nth 4 state))))
    (cond
     ((and next (nth 4 next))
      (setq liskk-current-rule-node next
            liskk--roman (concat liskk--roman (string key))))
     (next
      (liskk--clear-roman)
      (liskk-kana-insert next))
     (liskk-current-rule-node
      (let ((roman liskk--roman))
        (liskk--clear-roman)
        (if (nth 1 state)
            (liskk-kana-insert state)
          (liskk--emit-kana roman)))
      (liskk--input-key key))
     (t (liskk--emit-kana (string key))))))

(defun liskk--flush-roman ()
  "Commit pending Roman input using its rule or literal spelling."
  (let ((state liskk-current-rule-node)
        (roman liskk--roman))
    (liskk--clear-roman)
    (unless (equal roman "")
      (if (nth 1 state)
          (liskk-kana-insert state)
        (liskk--emit-kana roman)))))

(defun liskk--dictionary-key ()
  "Return the SKK key for the current reading."
  (if liskk--okuri-start
      (concat (substring liskk--reading 0 liskk--okuri-start)
              (string liskk--okuri-key))
    liskk--reading))

(defun liskk--valid-dictionary-key-p (key)
  "Return non-nil if KEY can be stored in an SKK dictionary."
  (and key (not (equal key "")) (not (string-match-p "[[:space:];]" key))))

(defun liskk--convert ()
  "Look up the reading or offer to register a missing word."
  (unless liskk-abbrev-mode
    (liskk--flush-roman))
  (let ((key (liskk--dictionary-key)))
    (unless (equal key "")
      (setq liskk--candidates (liskk--dict-candidates key (liskk--okuri))
            liskk--candidate-index 0)
      (unless liskk--candidates
        (if (and liskk-personal-dict-path
                 (not liskk--registering)
                 (liskk--valid-dictionary-key-p key))
            (liskk-register-word)
          (message "Liskk: no candidate for %s" key))))))

(defun liskk--commit (&optional word)
  "Insert WORD, the selected candidate, or the unconverted reading."
  (unless (or word liskk--candidates liskk-abbrev-mode)
    (liskk--flush-roman))
  (let ((candidate (or word (nth liskk--candidate-index liskk--candidates)))
        (key (liskk--dictionary-key))
        (okuri (liskk--okuri)))
    (insert (if candidate (concat candidate okuri) liskk--reading))
    (liskk--finish-input)
    (when (and candidate liskk-personal-dict-path)
      (condition-case err
          (liskk--remember-candidate key okuri candidate)
        (error (message "Liskk: %s" (error-message-string err)))))))

(defun liskk-register-word ()
  "Read a new word for the current reading and commit it."
  (interactive)
  (unless (and liskk-personal-dict-path liskk--reading (not liskk--registering))
    (user-error "A reading and a personal dictionary are required"))
  (liskk--flush-roman)
  (let ((key (liskk--dictionary-key))
        (okuri (liskk--okuri)))
    (unless (liskk--valid-dictionary-key-p key)
      (user-error "Enter a valid SKK reading before registering"))
    (liskk--show-input)
    (let* ((liskk--registering t)
           (prompt (if okuri
                       (format "Register %s (stem, followed by %s): " key okuri)
                     (format "Register %s: " key)))
           (word (condition-case nil
                     (minibuffer-with-setup-hook (lambda () (liskk-mode 1))
                       (read-string prompt))
                   (quit nil))))
      (when (and word (not (equal word "")))
        (liskk--commit word)))))

(defun liskk-select-candidate ()
  "List numbered candidates and commit the selected word."
  (interactive)
  (when liskk--candidates
    (let* ((enable-recursive-minibuffers t)
           (index 0)
           (okuri (liskk--okuri))
           (choices (mapcar (lambda (word) (cons (number-to-string (cl-incf index)) word))
                            liskk--candidates))
           (table
            (lambda (input predicate action)
              (if (eq action 'metadata)
                  (list 'metadata
                        (cons 'annotation-function
                              (lambda (number)
                                (concat "  " (cdr (assoc number choices)) okuri)))
                        (cons 'display-sort-function #'identity))
                (complete-with-action action choices input predicate))))
           (selected
            (condition-case nil
                (minibuffer-with-setup-hook #'minibuffer-completion-help
                  (completing-read "Liskk candidate: " table nil t nil nil
                                   (car (nth liskk--candidate-index choices))))
              (quit nil))))
      (when selected
        (liskk--commit (cdr (assoc selected choices)))))))

(defun liskk--kana-key (key)
  "Process KEY, including conversion points and okurigana."
  (let ((lower (downcase key))
        (old-okuri (liskk--okuri))
        (fallback (and liskk-current-rule-node
                       (not (assoc key (nth 4 liskk-current-rule-node))))))
    (if (and (not liskk-current-rule-node)
             (<= ?A key ?Z)
             (not (assoc key (nth 4 liskk-rule-tree)))
             (assoc lower (nth 4 liskk-rule-tree)))
        (progn
          (cond
           ((null liskk--reading) (setq liskk--reading ""))
           ((and (not liskk--okuri-start) (> (length liskk--reading) 0))
            (setq liskk--okuri-start (length liskk--reading)
                  liskk--okuri-key lower)))
          (liskk-kana-input lower))
      (liskk-kana-input key))
    (when (and (not fallback)
               liskk--okuri-start
               (not liskk-current-rule-node)
               (or (null old-okuri) (equal old-okuri ""))
               (> (length liskk--reading) liskk--okuri-start))
      (liskk--convert))))

(defun liskk--input-key (key)
  "Handle a printable KEY in the current input state."
  (cond
   ((and liskk--candidates (memq key '(32 ?x)))
    (setq liskk--candidate-index
          (mod (+ liskk--candidate-index (if (eq key ?x) -1 1))
               (length liskk--candidates))))
   (liskk--candidates
    (liskk--commit)
    (liskk--input-key key))
   ((and liskk--reading (= key 32)
         (not (assoc key (nth 4 liskk-current-rule-node))))
    (liskk--convert))
   (liskk-abbrev-mode
    (setq liskk--reading (concat liskk--reading (string key))))
   (liskk-ascii-mode
    (if (= liskk-internal-type 0)
        (self-insert-command 1)
      (insert (if (= key 32) #x3000 (+ key #xfee0)))))
   (t (liskk--kana-key key))))

(defun liskk-self-insert (arg)
  "Process the current key ARG times using Liskk."
  (interactive "p")
  (dotimes (_ arg)
    (when liskk-debug-mode
      (let ((key last-command-event))
        (with-current-buffer (get-buffer-create liskk-debug-buffer-name)
          (goto-char (point-max))
          (insert (format "self-insert: %c\n" key)))))
    (liskk--input-key last-command-event))
  (liskk--show-input))

(defun liskk-return ()
  "Commit current input, or insert a newline."
  (interactive)
  (if liskk--reading
      (liskk--commit)
    (liskk--flush-roman)
    (liskk--show-input)
    (if (minibufferp)
        (exit-minibuffer)
      (call-interactively #'newline))))

(defun liskk-cancel ()
  "Discard pending input, or run keyboard quit."
  (interactive)
  (if (or liskk--reading liskk-current-rule-node)
      (liskk--finish-input)
    (keyboard-quit)))

(defun liskk-backward-delete (arg)
  "Delete ARG characters, editing the composition when active."
  (interactive "p")
  (setq arg (max 0 arg))
  (cond
   (liskk--candidates
    (setq liskk--candidates nil
          liskk--candidate-index 0))
   (liskk-current-rule-node
    (let ((prefix (substring liskk--roman 0 (max 0 (- (length liskk--roman) arg)))))
      (liskk--clear-roman)
      (when (and (equal prefix "") liskk--okuri-start
                 (= (length liskk--reading) liskk--okuri-start))
        (setq liskk--okuri-start nil
              liskk--okuri-key nil))
      (mapc #'liskk-kana-input prefix)))
   (liskk--reading
    (setq liskk--reading (substring liskk--reading
                                   0 (max 0 (- (length liskk--reading) arg))))
    (when (and liskk--okuri-start
               (<= (length liskk--reading) liskk--okuri-start))
      (setq liskk--okuri-start nil
            liskk--okuri-key nil))
    (when (equal liskk--reading "")
      (liskk--finish-input)))
   (t (backward-delete-char-untabify arg)))
  (liskk--show-input))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Roman-kana rule
;;

(defun liskk-compile-rule-tree-add (current-node str node)
  "Add NODE and STR to CURRENT-NODE."
  (let* ((nkey     (aref str 0))
         (existing (assoc nkey (nth 4 current-node)))
         (child (or existing (list nkey nil nil nil nil)))
         (terminal (= 1 (length str))))
    (unless existing
      (push child (nth 4 current-node)))
    (if terminal
        (progn
          (setf (nth 1 child) (nth 0 node)
                (nth 2 child) (nth 1 node)
                (nth 3 child) (nth 2 node))
          (and existing (nth 3 child)))
      (liskk-compile-rule-tree-add child (substring str 1) node))))

(defun liskk-compile-rule-tree-make (method)
  "Compile the rules for METHOD into `liskk-rule-tree'.
Each node has the form (KEY KEYS NEXT OUTPUT CHILDREN).
KEY is nil at the root; otherwise it is the most recent character.
KEYS is the complete key sequence, or nil for a prefix-only node.
NEXT is the carry-over string or nil.  OUTPUT is the rule action.
CHILDREN is the list of nodes for the next character."
  (setq liskk-rule-tree (list nil nil nil nil nil))
  (mapc
   (lambda (elm)
     (liskk-compile-rule-tree-add liskk-rule-tree (car elm) elm))
   (append (reverse (liskk-alist-get method liskk-rule-roman-kana-base-alist))
           (reverse (liskk-alist-get method liskk-rule-roman-kana-alist))))
  liskk-rule-tree)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Dictionary
;;

(defvar liskk--dict-buffers nil
  "Dictionary buffers in lookup order.")

(defvar-local liskk--dictionary-path nil)

(defun liskk--read-dictionary-file (file)
  "Insert FILE and return its detected coding system."
  (let ((coding-system-for-read 'undecided))
    (with-coding-priority '(utf-8 japanese-iso-8bit)
      (insert-file-contents file)))
  last-coding-system-used)

(defun liskk-prepare-dict ()
  "Load configured SKK dictionaries in lookup order.
Download missing dictionaries with well-known names."
  (interactive)
  (let ((shared (append liskk-preface-dict-path-list liskk-shared-dict-path-list)))
    (dolist (path shared)
      (let* ((file (expand-file-name path))
             (name (file-name-nondirectory file)))
        (when (and (not (file-exists-p file))
                   (member name liskk-well-known-dictionary-name))
          (condition-case err
              (with-temp-buffer
                (url-insert-file-contents (format liskk-dict-download-url name))
                (make-directory (file-name-directory file) t)
                (let ((coding-system-for-write 'utf-8))
                  (write-region (point-min) (point-max) file nil 'silent)))
            (error (message "Liskk: %s" (error-message-string err))))))))
  (let ((old-buffers liskk--dict-buffers)
        (paths (append liskk-preface-dict-path-list
                       (list liskk-personal-dict-path)
                       liskk-shared-dict-path-list))
        buffers)
    (unwind-protect
        (progn
          (dolist (path paths)
            (when (and path (or (equal path liskk-personal-dict-path)
                                (and (file-regular-p path) (file-readable-p path))))
              (let ((file (file-truename path))
                    (buffer (generate-new-buffer
                             (format liskk-dict-buffer-name (1+ (length buffers))))))
                (push buffer buffers)
                (with-current-buffer buffer
                  (setq liskk--dictionary-path file)
                  (when (and (file-regular-p file) (file-readable-p file))
                    (liskk--read-dictionary-file file))
                  (set-buffer-modified-p nil)
                  (setq buffer-read-only t)))))
          (setq liskk--dict-buffers (nreverse buffers)
                buffers old-buffers))
      (mapc #'kill-buffer buffers))))

(defun liskk--dict-word (field)
  "Return the candidate in FIELD, dropping any annotation.
Interpret SKK concat expressions containing only string literals as data."
  (let ((word (car (split-string field ";"))))
    (if (string-prefix-p "(concat " word)
        (condition-case nil
            (let* ((read-result (read-from-string word))
                   (form (car read-result)))
              (when (and (= (cdr read-result) (length word))
                         (eq (car-safe form) 'concat)
                         (cl-list-length form)
                         (cl-every #'stringp (cdr form)))
                (apply #'concat (cdr form))))
          (error nil))
      word)))

(defun liskk--encode-dict-word (word)
  "Encode WORD as an SKK candidate field."
  (if (or (string-match-p "[/;\n\r]" word)
          (string-prefix-p "[" word)
          (equal word "]")
          (string-prefix-p "(concat " word))
      (let* ((print-escape-newlines t)
             (quoted (prin1-to-string word))
             (escaped (replace-regexp-in-string
                       "[/;\r]"
                       (lambda (char)
                         (cdr (assoc char '(("/" . "\\057") (";" . "\\073") ("\r" . "\\015")))))
                       quoted t t)))
        (concat "(concat " escaped ")"))
    word))

(defun liskk--promote-dict-word (word fields)
  "Place WORD first in FIELDS while retaining its annotation."
  (let ((stored (cl-find-if (lambda (field) (equal word (liskk--dict-word field)))
                            fields)))
    (cons (or stored (liskk--encode-dict-word word))
          (cl-remove-if (lambda (field) (equal word (liskk--dict-word field)))
                        fields))))

(defun liskk--updated-dict-fields (fields okuri word)
  "Return FIELDS with WORD promoted for OKURI."
  (let* ((block-start (cl-position-if (lambda (field) (string-prefix-p "[" field)) fields))
         (plain (cl-subseq fields 0 block-start))
         (blocks (and block-start (nthcdr block-start fields))))
    (when okuri
      (let* ((label (concat "[" okuri))
             (start (cl-position label blocks :test #'equal))
             (end (and start (cl-position "]" blocks :start (1+ start) :test #'equal))))
        (setq blocks
              (if end
                  (append (cl-subseq blocks 0 (1+ start))
                          (liskk--promote-dict-word word (cl-subseq blocks (1+ start) end))
                          (nthcdr end blocks))
                (append (list label (liskk--encode-dict-word word) "]") blocks)))))
    (append (liskk--promote-dict-word word plain) blocks)))

(defun liskk--update-dict-entry (key okuri word)
  "In the current dictionary buffer, promote WORD for KEY and OKURI."
  (let ((case-fold-search nil)
        (pattern (concat "^" (regexp-quote key) "[ \t]+/"))
        (header (if okuri ";; okuri-ari entries." ";; okuri-nasi entries.")))
    (goto-char (point-min))
    (if (re-search-forward pattern nil t)
        (let* ((end (line-end-position))
               (old (buffer-substring-no-properties (point) end))
               (fields (liskk--updated-dict-fields (split-string old "/" t) okuri word))
               (new (concat (mapconcat #'identity fields "/") "/")))
          (unless (equal old new)
            (delete-region (point) end)
            (insert new)))
      (when (eobp)
        (insert ";; okuri-ari entries.\n;; okuri-nasi entries.\n")
        (goto-char (point-min)))
      (if (search-forward header nil t)
          (progn
            (forward-line 1)
            (unless (bolp) (insert "\n")))
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert header "\n"))
      (insert key " /" (mapconcat #'identity
                                   (liskk--updated-dict-fields nil okuri word) "/")
              "/\n"))))

(defun liskk--dictionary-file-stamp (file)
  "Return modification and change times, size, inode, and device for FILE."
  (let ((attributes (file-attributes file)))
    (when attributes
      (list (nth 5 attributes) (nth 6 attributes) (nth 7 attributes)
            (nth 10 attributes) (nth 11 attributes)))))

(defun liskk--write-personal-dictionary (file coding attributes)
  "Write the buffer to FILE using CODING if ATTRIBUTES still match."
  (when (unencodable-char-position (point-min) (point-max) coding)
    (error "The personal dictionary encoding cannot represent this word"))
  (let ((temp (make-temp-file (expand-file-name ".liskk-" (file-name-directory file))))
        (coding-system-for-write coding))
    (unwind-protect
        (progn
          (when (file-exists-p file)
            (set-file-modes temp (file-modes file)))
          (write-region (point-min) (point-max) temp nil 'silent)
          (unless (equal attributes (liskk--dictionary-file-stamp file))
            (user-error "The personal dictionary changed during saving"))
          (rename-file temp file t))
      (when (file-exists-p temp) (delete-file temp)))))

(defun liskk--remember-candidate (key okuri word)
  "Promote WORD for KEY and OKURI in the personal dictionary."
  (unless (liskk--valid-dictionary-key-p key)
    (error "This reading cannot be written to an SKK dictionary"))
  (let* ((file (file-truename liskk-personal-dict-path))
         (existing (get-file-buffer file))
         (locked (file-locked-p file))
         (create-lockfiles t)
         snapshot)
    (when (or (stringp locked) (and existing (buffer-modified-p existing)))
      (user-error "The personal dictionary is being edited"))
    (when (and (file-exists-p file) (not (file-regular-p file)))
      (user-error "The personal dictionary path must be a regular file"))
    (make-directory (file-name-directory file) t)
    (setq snapshot
          (with-temp-buffer
            (set-buffer-modified-p t)
            (unless locked (lock-buffer file))
            (unwind-protect
                (with-temp-buffer
                  (let* ((attributes (liskk--dictionary-file-stamp file))
                         (coding (if attributes
                                     (let ((detected (liskk--read-dictionary-file file)))
                                       (if (eq (coding-system-base detected) 'undecided)
                                           (if (integerp (coding-system-eol-type detected))
                                               (coding-system-change-text-conversion detected 'utf-8)
                                             'utf-8-unix)
                                         detected))
                                   'utf-8-unix)))
                    (set-buffer-modified-p nil)
                    (liskk--update-dict-entry key okuri word)
                    (when (buffer-modified-p)
                      (liskk--write-personal-dictionary file coding attributes))
                    (buffer-string)))
              (unless locked
                (let ((buffer-file-name file)
                      (buffer-file-truename file))
                  (unlock-buffer))))))
    (dolist (buffer liskk--dict-buffers)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (equal file liskk--dictionary-path)
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert snapshot)
              (set-buffer-modified-p nil))))))))

(defvar liskk--dict-state nil
  "Ordered dictionary buffers, edit ticks and search bounds for cached lookups.")

(defvar liskk--dict-cache nil
  "Up to 32 recent successful dictionary lookups.")

(defun liskk--dict-candidates (key okuri)
  "Return independent SKK candidates for KEY, preferring those for OKURI."
  (let (state)
    (dolist (buffer liskk--dict-buffers)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (push (list buffer (buffer-chars-modified-tick) (point-min) (point-max))
                state))))
    (unless (equal state liskk--dict-state)
      (setq liskk--dict-state state
            liskk--dict-cache nil)))
  (let ((hit (assoc (cons key okuri) liskk--dict-cache)))
    (if hit
        (mapcar #'copy-sequence (cdr hit))
      (let ((words (liskk--scan-dictionaries key okuri)))
        (when words
          (push (cons (cons (copy-sequence key) (copy-sequence okuri))
                      (mapcar #'copy-sequence words))
                liskk--dict-cache)
          (when (nthcdr 32 liskk--dict-cache)
            (setcdr (nthcdr 31 liskk--dict-cache) nil)))
        words))))

(defun liskk--scan-dictionaries (key okuri)
  "Return SKK candidates for KEY, preferring those for OKURI."
  (let ((pattern (concat "^" (regexp-quote key) "[ \t]+/"))
        words)
    (dolist (buffer liskk--dict-buffers)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (save-excursion
            (goto-char (point-min))
            (let ((case-fold-search nil) plain matching)
              (while (re-search-forward pattern nil t)
                (let ((fields (split-string
                               (buffer-substring-no-properties (point) (line-end-position))
                               "/" t))
                      suffix)
                  (dolist (field fields)
                    (cond
                     ((string-prefix-p "[" field) (setq suffix (substring field 1)))
                     ((equal field "]") (setq suffix nil))
                     (t
                      (let ((word (liskk--dict-word field)))
                        (when (and word (not (equal word "")))
                          (cond ((null suffix) (push word plain))
                                ((equal okuri suffix) (push word matching))))))))))
              (setq words (nconc words (nreverse matching) (nreverse plain))))))))
    (delete-dups words)))

(define-minor-mode liskk-debug-mode
  "Log input keys while Liskk is active."
  :group 'liskk)

(defun liskk--enter-mode (mode)
  "Clear input and deactivate other modes before entering MODE."
  (unless liskk-mode (liskk-mode 1))
  (liskk--clear-input)
  (unless (eq mode 'kana) (when liskk-kana-mode (liskk-kana-mode -1)))
  (unless (eq mode 'ascii) (when liskk-ascii-mode (liskk-ascii-mode -1)))
  (unless (eq mode 'abbrev) (when liskk-abbrev-mode (liskk-abbrev-mode -1)))
  (setq liskk-internal-type 0)
  (force-mode-line-update))

(define-minor-mode liskk-kana-mode
  "Type kana with Liskk."
  :keymap liskk-kana-mode-map
  :group 'liskk
  (if liskk-kana-mode
      (liskk--enter-mode 'kana)
    (liskk--clear-input)))

(define-minor-mode liskk-ascii-mode
  "Type Latin characters with Liskk."
  :keymap liskk-ascii-mode-map
  :group 'liskk
  (when liskk-ascii-mode (liskk--enter-mode 'ascii)))

(define-minor-mode liskk-abbrev-mode
  "Look up a Latin abbreviation with Liskk."
  :keymap liskk-abbrev-mode-map
  :group 'liskk
  (if liskk-abbrev-mode
      (progn
        (unless liskk--abbrev-previous-kana-type
          (setq liskk--abbrev-previous-kana-type
                (if liskk-kana-mode liskk-internal-type 0)))
        (liskk--enter-mode 'abbrev)
        (setq liskk--reading "")
        (liskk--show-input))
    (setq liskk--abbrev-previous-kana-type nil)
    (liskk--clear-input)))

(defun liskk--set-kana-style (type)
  "Enter kana mode and select kana style TYPE."
  (liskk-kana-mode 1)
  (setq liskk-internal-type type)
  (force-mode-line-update))

(defun liskk-hiragana-mode ()
  "Switch to hiragana input."
  (interactive)
  (liskk--set-kana-style 0))

(defun liskk-toggle-kana ()
  "Toggle between hiragana and katakana."
  (interactive)
  (liskk--set-kana-style (if (and liskk-kana-mode (= liskk-internal-type 0)) 1 0)))

(defun liskk-toggle-halfwidth-kana ()
  "Toggle between hiragana and half-width katakana."
  (interactive)
  (liskk--set-kana-style (if (and liskk-kana-mode (= liskk-internal-type 2)) 0 2)))

;;;###autoload
(defun liskk-cycle-kana ()
  "Cycle hiragana, katakana, and half-width katakana.
From a non-kana input mode, switch to hiragana."
  (interactive)
  (liskk--set-kana-style (if liskk-kana-mode (mod (1+ liskk-internal-type) 3) 0)))

(defun liskk-latin-mode ()
  "Switch to ASCII input."
  (interactive)
  (liskk-ascii-mode 1))

(defun liskk-jisx0208-latin-mode ()
  "Switch to full-width Latin input."
  (interactive)
  (liskk-ascii-mode 1)
  (setq liskk-internal-type 1)
  (force-mode-line-update))

;;;###autoload
(define-minor-mode liskk-mode
  "Type Japanese using Roman input and SKK dictionaries."
  :lighter (:eval (liskk--lighter))
  :group 'liskk
  :keymap liskk-mode-map
  (cond
   (liskk-mode
    (unless liskk-initialize-p
      (liskk-prepare-dict)
      (liskk-compile-rule-tree-make 'roman)
      (setq liskk-initialize-p t))
    (add-hook 'pre-command-hook #'liskk--pre-command nil t)
    (add-hook 'change-major-mode-hook #'liskk--clear-input nil t)
    (unless (or liskk-kana-mode liskk-ascii-mode liskk-abbrev-mode)
      (liskk-kana-mode 1)))
   (t
    (remove-hook 'pre-command-hook #'liskk--pre-command t)
    (remove-hook 'change-major-mode-hook #'liskk--clear-input t)
    (liskk--clear-input)
    (when liskk-kana-mode (liskk-kana-mode -1))
    (when liskk-ascii-mode (liskk-ascii-mode -1))
    (when liskk-abbrev-mode (liskk-abbrev-mode -1))
    (when liskk-debug-mode (liskk-debug-mode -1)))))

(provide 'liskk)
;;; liskk.el ends here
