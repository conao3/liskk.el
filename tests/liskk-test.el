;;; liskk-test.el --- Tests for Liskk -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/liskk.el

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

;; Exercise Liskk through its active keymaps.

;;; Code:

(require 'cort)
(require 'liskk)

(defmacro liskk-test-with-input (&rest body)
  "Run BODY with Liskk active in an isolated selected buffer."
  (declare (indent 0))
  (let ((buffer (make-symbol "buffer")))
    `(let ((,buffer (generate-new-buffer " *liskk input test*")))
       (unwind-protect
           (save-window-excursion
             (switch-to-buffer ,buffer)
             (liskk-mode 1)
             ,@body)
         (kill-buffer ,buffer)))))

(defun liskk-test-type (keys)
  "Run KEYS through the active keymaps."
  (execute-kbd-macro (kbd keys)))

(defmacro liskk-test-case (name fixture &rest body)
  "Define a Cort test NAME that runs BODY with FIXTURE."
  (declare (indent 2))
  (let ((form (if (eq fixture 'dictionary)
                  `(liskk-test-with-dictionaries ,@body)
                `(progn ,@body))))
    `(cort-deftest ,name
       '((:eq (liskk-test-with-state ,form) t)))))

(defmacro liskk-test-with-state (&rest body)
  "Run BODY with isolated Liskk rules and dictionary buffers."
  (declare (indent 0))
  `(let ((liskk-preface-dict-path-list nil)
         (liskk-personal-dict-path nil)
         (liskk-shared-dict-path-list nil)
         (liskk--dict-buffers nil)
         (liskk-initialize-p nil)
         (liskk-rule-tree nil))
     (unwind-protect
         (progn ,@body t)
       (mapc #'kill-buffer liskk--dict-buffers))))

(defun liskk-test-write-dictionary (file contents coding)
  "Write dictionary CONTENTS to FILE using CODING."
  (let ((coding-system-for-write coding))
    (write-region contents nil file nil 'silent)))

(defun liskk-test-dictionaries (directory)
  "Create dictionary fixtures in DIRECTORY and set their paths."
  (let ((preface (expand-file-name "preface" directory))
        (personal (expand-file-name "personal" directory))
        (shared (expand-file-name "shared" directory)))
    (liskk-test-write-dictionary preface "かんじ /漢字;annotation/感じ/\n" 'utf-8)
    (liskk-test-write-dictionary personal "かんじ /感じ/幹事/\n" 'euc-jp)
    (liskk-test-write-dictionary
     shared
     (concat ";; okuri-ari entries.\n"
             "かk /書/描/[く/掻/]/[き/欠/]/\n"
             ";; okuri-nasi entries.\n"
             "かんじ /幹事/寛治/\n"
             "emacs /エマックス/(concat \"A\\057B\\073C\")/\n"
             "Emacs /イーマックス/\n"
             "ほん /本/\n"
             "せんたく /選択/洗濯/\n")
     'utf-8)
    (setq liskk-preface-dict-path-list (list preface)
          liskk-personal-dict-path personal
          liskk-shared-dict-path-list (list shared))))

(defmacro liskk-test-with-dictionaries (&rest body)
  "Run BODY using temporary SKK dictionaries."
  (declare (indent 0))
  (let ((directory (make-symbol "directory")))
    `(let ((,directory (make-temp-file "liskk-test-" t)))
       (unwind-protect
           (progn (liskk-test-dictionaries ,directory) ,@body)
         (delete-directory ,directory t)))))

(defmacro liskk-test-replace-function (name function &rest body)
  "Temporarily replace NAME with FUNCTION while running BODY."
  (declare (indent 2))
  `(cl-letf (((symbol-function ',name) ,function))
     ,@body))

(liskk-test-case inserts-hiragana-and-mapped-spaces
    input
  (liskk-test-with-input
    (liskk-test-type "kyouhaiitenki z SPC zL SPC")
    (cl-assert (equal (buffer-string) "きょうはいいてんき　⇒ "))))

(liskk-test-case doubles-consonants-and-flushes-n
    input
  (liskk-test-with-input
    (liskk-test-type "kitten RET hye")
    (cl-assert (equal (buffer-string) "きってん\nひぇ"))))

(liskk-test-case moves-preview-after-a-committed-small-tsu
    input
  (liskk-test-with-input
    (liskk-test-type "tt")
    (cl-assert (equal (buffer-string) "っ"))
    (cl-assert (equal (overlay-start liskk--preview) (point)))))

(liskk-test-case cancels-a-pending-prefix-without-inserting-text
    input
  (liskk-test-with-input
    (liskk-test-type "k C-g a")
    (cl-assert (equal (buffer-string) "あ"))
    (cl-assert (eq liskk--preview nil))
    (cl-assert (eq (key-binding (kbd "C-g")) #'keyboard-quit))))

(liskk-test-case keeps-major-mode-return-delete-bindings-while-idle
    input
  (liskk-test-with-input
    (use-local-map (make-sparse-keymap))
    (local-set-key (kbd "RET") #'ignore)
    (local-set-key (kbd "DEL") #'ignore)
    (cl-assert (eq (key-binding (kbd "RET")) #'ignore))
    (cl-assert (eq (key-binding (kbd "DEL")) #'ignore))
    (liskk-test-type "K")
    (cl-assert (eq (key-binding (kbd "RET")) #'liskk-return))
    (cl-assert (eq (key-binding (kbd "DEL")) #'liskk-backward-delete))))

(liskk-test-case edits-a-pending-roman-prefix-without-deleting-buffer-text
    input
  (liskk-test-with-input
    (liskk-test-type "aky DEL a")
    (cl-assert (equal (buffer-string) "あか"))))

(liskk-test-case switches-styles-and-updates-the-mode-line
    input
  (liskk-test-with-input
    (liskk-test-type "qka")
    (cl-assert (equal (liskk--lighter) " liskk[カナ]"))
    (liskk-test-type "lASCII")
    (cl-assert (equal (liskk--lighter) " liskk[半英]"))
    (liskk-test-type "C-j LAB SPC")
    (cl-assert (equal (liskk--lighter) " liskk[全英]"))
    (liskk-test-type "C-j")
    (liskk-toggle-halfwidth-kana)
    (cl-assert (equal (liskk--lighter) " liskk[半カナ]"))
    (liskk-test-type "ga C-j a")
    (cl-assert (equal (buffer-string) "カASCIIＡＢ　ｶﾞあ"))
    (cl-assert (equal (liskk--lighter) " liskk[かな]"))))

(liskk-test-case does-not-insert-text-for-unimplemented-symbol-rules
    input
  (liskk-test-with-input
    (liskk-test-type "X@ka")
    (cl-assert (equal (buffer-string) "か"))))

(liskk-test-case keeps-input-and-modes-buffer-local
    input
  (liskk-test-with-input
    (liskk-test-type "K")
    (let ((preview liskk--preview))
      (with-temp-buffer
        (cl-assert (eq (key-binding "a") #'self-insert-command))
        (liskk-mode 1)
        (liskk-latin-mode)
        (liskk-mode -1)
        (cl-assert (eq liskk-ascii-mode nil)))
      (cl-assert liskk-kana-mode)
      (cl-assert (eq liskk--preview preview))
      (text-mode)
      (cl-assert (eq liskk-mode nil))
      (cl-assert (eq liskk-kana-mode nil))
      (cl-assert (eq (overlay-buffer preview) nil)))))

(liskk-test-case rebuild-drops-temporary-custom-rules
    input
  (liskk-test-with-input
    (let ((tree (copy-tree liskk-rule-tree)))
      (unwind-protect
          (let ((liskk-rule-roman-kana-alist
                 '((roman . (("hh" "h" "ッ") ("@" nil "＠") ("A" nil "甲"))))))
            (liskk-compile-rule-tree-make 'roman)
            (cl-assert (not (equal liskk-rule-tree tree)))
            (liskk-test-type "hha@A")
            (cl-assert (equal (buffer-string) "ッは＠甲")))
        (liskk-compile-rule-tree-make 'roman))
      (cl-assert (equal liskk-rule-tree tree)))))

(liskk-test-case preserves-rule-extensions-on-terminal-override
    input
  (let ((root (make-list 5 nil)))
    (cl-assert (null (liskk-compile-rule-tree-add root "na" '("na" nil "a"))))
    (let* ((child (car (nth 4 root)))
           (extensions (nth 4 child)))
      (cl-assert (equal (liskk-compile-rule-tree-add root "n" '("n" nil "b")) "b"))
      (cl-assert (eq child (car (nth 4 root))))
      (cl-assert (eq extensions (nth 4 child))))))

(liskk-test-case deletes-only-unfinished-okuri
    dictionary
  (liskk-test-with-input
    (liskk-test-type "KaK DEL a")
    (cl-assert (equal (liskk--dictionary-key) "かあ"))
    (cl-assert (null (liskk--okuri)))
    (cl-assert (null liskk--candidates))
    (liskk-test-type "C-g KaKy DEL u")
    (cl-assert (equal (liskk--dictionary-key) "かk"))
    (cl-assert (equal (liskk--okuri) "く"))
    (liskk-test-type "RET KaKk DEL a")
    (cl-assert (equal (liskk--okuri) "っあ"))))

(liskk-test-case isolates-cached-candidates-and-tracks-dictionaries
    input
  (let ((first (generate-new-buffer " *first*"))
        (second (generate-new-buffer " *second*")))
    (setq liskk--dict-buffers (list first second))
    (with-current-buffer first (insert "key /a/[x/b/]/\n"))
    (with-current-buffer second (insert "key /c/\n"))
    (let* ((key (copy-sequence "key"))
           (words (liskk--dict-candidates key "x")))
      (cl-assert (equal words '("b" "a" "c")))
      (aset key 0 ?z)
      (aset (car words) 0 ?z)
      (setcdr words nil))
    (aset (car (liskk--dict-candidates "key" "x")) 0 ?z)
    (cl-assert (equal (liskk--dict-candidates "key" "x") '("b" "a" "c")))
    (cl-assert (equal (liskk--dict-candidates "key" nil) '("a" "c")))
    (setq liskk--dict-buffers (list second first))
    (cl-assert (equal (liskk--dict-candidates "key" nil) '("c" "a")))
    (with-current-buffer second
      (erase-buffer)
      (insert "key /d/\n"))
    (cl-assert (equal (liskk--dict-candidates "key" nil) '("d" "a")))
    (kill-buffer second)
    (cl-assert (equal (liskk--dict-candidates "key" nil) '("a")))))

(liskk-test-case cycles-and-commits-unique-candidates-in-order
    dictionary
  (liskk-test-with-input
    (liskk-test-type "Kanji SPC")
    (cl-assert (equal (buffer-string) ""))
    (cl-assert (equal liskk--candidates '("漢字" "感じ" "幹事" "寛治")))
    (liskk-test-type "x")
    (cl-assert (equal (liskk--candidate) "寛治"))
    (liskk-test-type "SPC SPC RET")
    (cl-assert (equal (buffer-string) "感じ"))))

(liskk-test-case prefers-exact-okurigana-entries
    dictionary
  (liskk-test-with-input
    (liskk-test-type "KaKu")
    (cl-assert (equal liskk--candidates '("掻" "書" "描")))
    (liskk-test-type "SPC RET")
    (cl-assert (equal (buffer-string) "書く"))))

(liskk-test-case discards-selected-candidate-keeps-previous-text-on-quit
    dictionary
  (liskk-test-with-input
    (liskk-test-type "a Kanji SPC C-g i")
    (cl-assert (equal (buffer-string) "あい"))
    (cl-assert (eq liskk--preview nil))))

(liskk-test-case commits-a-candidate-before-processing-next-printable-key
    dictionary
  (liskk-test-with-input
    (liskk-test-type "Hon SPC ka")
    (cl-assert (equal (buffer-string) "本か"))))

(liskk-test-case expands-escaped-abbreviations-and-returns-to-kana
    dictionary
  (liskk-test-with-input
    (liskk-test-type "/emacs SPC SPC RET ka")
    (cl-assert (equal (buffer-string) "A/B;Cか"))
    (cl-assert liskk-kana-mode)))

(liskk-test-case matches-abbreviation-keys-case-sensitively
    dictionary
  (liskk-test-with-input
    (liskk-test-type "/Emacs SPC RET")
    (cl-assert (equal (buffer-string) "イーマックス"))))

(liskk-test-case commits-unmatched-reading-without-personal-dictionary
    dictionary
  (setq liskk-personal-dict-path nil)
  (liskk-test-with-input
    (liskk-test-type "Zou SPC RET")
    (cl-assert (equal (buffer-string) "ぞう"))
    (cl-assert (equal (length liskk--dict-buffers) 2))))

(liskk-test-case registered-words-survive-dictionary-reload
    dictionary
  (liskk-test-with-input
    (delete-file liskk-personal-dict-path)
    (liskk-test-replace-function read-string (lambda (&rest _) "新語/別名;注記")
      (liskk-test-type "Shingo SPC")
      (cl-assert (equal (buffer-string) "新語/別名;注記"))
      (cl-assert (file-exists-p liskk-personal-dict-path))
      (liskk-prepare-dict)
      (cl-assert (equal (liskk--dict-candidates "しんご" nil) '("新語/別名;注記"))))))

(liskk-test-case keeps-reading-after-registration-cancel
    dictionary
  (liskk-test-with-input
    (liskk-test-replace-function read-string (lambda (&rest _) (signal 'quit nil))
      (liskk-test-type "Shingo SPC")
      (cl-assert (equal (buffer-string) ""))
      (cl-assert (equal liskk--reading "しんご"))
      (liskk-test-type "RET")
      (cl-assert (equal (buffer-string) "しんご"))
      (cl-assert (eq (liskk--dict-candidates "しんご" nil) nil)))))

(liskk-test-case registers-an-alternative-to-existing-candidates
    dictionary
  (liskk-test-with-input
    (liskk-test-replace-function read-string (lambda (&rest _) "新表記")
      (liskk-test-type "Sentaku SPC C-c C-r")
      (cl-assert (equal (buffer-string) "新表記"))
      (cl-assert (equal (liskk--dict-candidates "せんたく" nil) '("新表記" "選択" "洗濯"))))))

(liskk-test-case learns-a-confirmed-candidate-across-dictionary-reloads
    dictionary
  (liskk-test-with-input
    (liskk-test-type "Sentaku SPC SPC RET")
    (cl-assert (equal (buffer-string) "洗濯"))
    (cl-assert (equal (liskk--dict-candidates "せんたく" nil) '("洗濯" "選択")))
    (liskk-prepare-dict)
    (cl-assert (equal (liskk--dict-candidates "せんたく" nil) '("洗濯" "選択")))
    (cl-assert (equal (liskk--dict-candidates "かんじ" nil) '("漢字" "感じ" "幹事" "寛治")))))

(liskk-test-case preserves-external-personal-dictionary-edits
    dictionary
  (liskk-test-with-input
    (let ((coding-system-for-write 'euc-jp))
      (write-region "ついき /追記/\n" nil liskk-personal-dict-path t 'silent))
    (liskk-test-type "Sentaku SPC SPC RET")
    (cl-assert (equal (liskk--dict-candidates "ついき" nil) '("追記")))
    (cl-assert (equal (liskk--dict-candidates "せんたく" nil) '("洗濯" "選択")))))

(liskk-test-case updates-okuri-specific-learning-without-adding-duplicates
    dictionary
  (liskk-test-with-input
    (liskk-test-type "KaKu SPC RET KaKu RET")
    (cl-assert (equal (buffer-string) "書く書く"))
    (with-temp-buffer
      (liskk--read-dictionary-file liskk-personal-dict-path)
      (cl-assert (string-match-p "かk /書/\\[く/書/\\]/" (buffer-string))))))

(liskk-test-case offers-numbered-candidates-through-tab
    dictionary
  (liskk-test-with-input
    (liskk-test-replace-function completing-read
            (lambda (_prompt table &rest _)
              (cl-assert (equal (all-completions "" table) '("1" "2")))
              (let ((annotate (completion-metadata-get
                               (completion-metadata "" table nil)
                               'annotation-function)))
                (cl-assert (equal (funcall annotate "2") "  洗濯")))
              "2")
      (liskk-test-type "Sentaku SPC TAB")
      (cl-assert (equal (buffer-string) "洗濯")))))

(liskk-test-case keeps-candidate-after-numbered-list-cancel
    dictionary
  (liskk-test-with-input
    (liskk-test-replace-function completing-read (lambda (&rest _) (signal 'quit nil))
      (liskk-test-type "Sentaku SPC SPC TAB")
      (cl-assert (equal (buffer-string) ""))
      (cl-assert (equal (liskk--candidate) "洗濯")))))

(liskk-test-case replaces-stale-dictionary-buffers-on-reload
    dictionary
  (liskk-test-with-input
    (let ((old (copy-sequence liskk--dict-buffers)))
      (setq liskk-preface-dict-path-list nil)
      (liskk-prepare-dict)
      (cl-assert (eq (cl-some #'buffer-live-p old) nil))
      (cl-assert (equal (liskk--dict-candidates "かんじ" nil) '("感じ" "幹事" "寛治"))))))

(liskk-test-case preserves-unmatched-prefixes-and-retries-the-key
    input
  (liskk-test-with-input
    (liskk-test-type "k SPC z SPC zn RET ky? zL")
    (cl-assert (equal (buffer-string) "k 　zん\nky?⇒"))
    (cl-assert (null liskk--preview))))

(liskk-test-case calls-named-and-anonymous-rule-functions
    input
  (liskk-test-with-input
    (liskk-test-replace-function liskk-test-insert-mark (lambda () (insert "!"))
      (let ((liskk-rule-roman-kana-alist
             '((roman . (("@" nil liskk-test-insert-mark)
                         ("@a" nil "甲")
                         ("#" nil (lambda () (insert "?")))
                         ("%" nil nil)
                         ("%a" nil "乙"))))))
        (liskk-compile-rule-tree-make 'roman)
        (liskk-test-type "@#@a%# Q # a RET")
        (cl-assert (equal (buffer-string) "!?甲?あ"))))))

(liskk-test-case retries-through-new-mode-after-a-prefix-command
    input
  (liskk-test-with-input
    (let ((liskk-rule-roman-kana-alist '((roman . (("la" nil "ら"))))))
      (liskk-compile-rule-tree-make 'roman)
      (liskk-test-type "lq ABC C-j la")
      (cl-assert (equal (buffer-string) "qABCら"))
      (cl-assert liskk-kana-mode))))

(liskk-test-case enables-and-disables-each-input-mode-independently
    input
  (with-temp-buffer
    (liskk-jisx0208-latin-mode)
    (cl-assert (and liskk-mode liskk-ascii-mode (not liskk-kana-mode)))
    (cl-assert (equal (liskk--lighter) " liskk[全英]"))
    (liskk-abbrev-mode 1)
    (cl-assert (and liskk-mode liskk-abbrev-mode (not liskk-ascii-mode)))
    (liskk-mode -1)
    (cl-assert (not (or liskk-mode liskk-kana-mode liskk-ascii-mode
                        liskk-abbrev-mode liskk--preview)))))

(liskk-test-case cycles-kana-widths-without-rebinding-q
    input
  (liskk-test-with-input
    (use-local-map (make-sparse-keymap))
    (local-set-key (kbd "C-c k") #'liskk-cycle-kana)
    (liskk-test-type "ka C-c k ga C-c k ga C-c k ka q ga")
    (cl-assert (equal (buffer-string) "かガｶﾞかガ"))
    (liskk-test-type "/emacs C-c k ka l C-c k ka")
    (cl-assert (equal (buffer-string) "かガｶﾞかガかか"))
    (cl-assert (equal (liskk--lighter) " liskk[かな]"))))

(liskk-test-case restores-katakana-after-abbreviation-commit-and-cancel
    dictionary
  (liskk-test-with-input
    (liskk-test-type "q/emacs SPC RET ka")
    (cl-assert (equal (buffer-string) "エマックスカ"))
    (liskk-toggle-halfwidth-kana)
    (liskk-test-type "/emacs SPC C-g ga")
    (cl-assert (equal (buffer-string) "エマックスカｶﾞ"))
    (cl-assert (equal (liskk--lighter) " liskk[半カナ]"))))

(liskk-test-case retries-uppercase-key-through-new-mode-after-a-prefix-command
    dictionary
  (liskk-test-with-input
    (let ((liskk-rule-roman-kana-alist '((roman . (("la" nil "ら"))))))
      (liskk-compile-rule-tree-make 'roman)
      (liskk-test-type "lABC C-j nHon SPC RET")
      (cl-assert (equal (buffer-string) "ABCん本"))
      (cl-assert liskk-kana-mode))))

(liskk-test-case flushes-complete-non-string-prefix-rules-without-literal-text
    input
  (liskk-test-with-input
    (let ((liskk-rule-roman-kana-alist
           '((roman . (("@" nil (lambda () (insert "!")))
                       ("@a" nil "甲")
                       ("%" nil nil)
                       ("%a" nil "乙"))))))
      (liskk-compile-rule-tree-make 'roman)
      (liskk-test-type "@ RET % RET Q @ RET")
      (cl-assert (equal (buffer-string) "!\n\n")))))

(liskk-test-case saves-to-empty-or-ascii-personal-dictionary
    dictionary
  (liskk-test-with-input
    (liskk-test-write-dictionary liskk-personal-dict-path "" 'utf-8)
    (liskk-test-type "Sentaku SPC SPC RET")
    (cl-assert (equal (liskk--dict-candidates "せんたく" nil) '("洗濯" "選択")))
    (liskk-prepare-dict)
    (cl-assert (equal (liskk--dict-candidates "せんたく" nil) '("洗濯" "選択")))
    (liskk-test-write-dictionary
     liskk-personal-dict-path
     ";; okuri-ari entries.\n;; okuri-nasi entries."
     'utf-8)
    (liskk-test-type "Hon SPC RET")
    (with-temp-buffer
      (liskk--read-dictionary-file liskk-personal-dict-path)
      (cl-assert (string-match-p "^ほん /本/$" (buffer-string))))))

(liskk-test-case rejects-atomic-personal-dictionary-save-on-conflict-or-encoding
    dictionary
  (let* ((file (file-truename liskk-personal-dict-path))
         (dir (file-name-directory file))
         (original (with-temp-buffer
                     (liskk--read-dictionary-file file)
                     (buffer-string))))
    ;; Unencodable character in EUC-JP personal dictionary
    (cl-assert
     (condition-case nil
         (progn (liskk--remember-candidate "えもじ" nil "😀") nil)
       (error t)))
    (cl-assert (null (file-locked-p file)))
    (cl-assert (null (directory-files dir nil "\\`\\.liskk-")))
    (with-temp-buffer
      (liskk--read-dictionary-file file)
      (cl-assert (equal (buffer-string) original)))
    ;; Concurrent modification during atomic write
    (let ((real-stamp (symbol-function 'liskk--dictionary-file-stamp))
          (calls 0))
      (liskk-test-replace-function liskk--dictionary-file-stamp
          (lambda (path)
            (setq calls (1+ calls))
            (when (= calls 2)
              (liskk-test-write-dictionary file "がいぶ /外部/\n" 'euc-jp))
            (funcall real-stamp path))
        (cl-assert
         (condition-case nil
             (progn (liskk--remember-candidate "せんたく" nil "洗濯") nil)
           (user-error t)))))
    (cl-assert (null (file-locked-p file)))
    (cl-assert (null (directory-files dir nil "\\`\\.liskk-")))
    (with-temp-buffer
      (liskk--read-dictionary-file file)
      (cl-assert (equal (buffer-string) "がいぶ /外部/\n")))
    ;; Modified visiting buffer blocks save
    (let ((visiting (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer visiting
            (goto-char (point-max))
            (insert "へんしゅう /編集/\n")
            (cl-assert
             (condition-case nil
                 (progn (liskk--remember-candidate "せんたく" nil "洗濯") nil)
               (user-error t))))
        (with-current-buffer visiting (set-buffer-modified-p nil))
        (kill-buffer visiting)))))

;;; liskk-test.el ends here
