;;; liskk-test.el --- Tests for Liskk -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/liskk.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the Affero GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the Affero
;; GNU General Public License for more details.

;; You should have received a copy of the Affero GNU General Public
;; License along with this program.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise Liskk through its active keymaps.

;;; Code:

(require 'buttercup)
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

(describe "Liskk input"
  (before-each
    (setq liskk-preface-dict-path-list nil
          liskk-personal-dict-path nil
          liskk-shared-dict-path-list nil
          liskk-initialize-p nil))

  (it "inserts hiragana and preserves explicitly mapped spaces and capitals"
    (liskk-test-with-input
      (liskk-test-type "kyouhaiitenki z SPC zL SPC")
      (expect (buffer-string) :to-equal "きょうはいいてんき　⇒ ")))

  (it "converts doubled consonants and flushes a pending n on return"
    (liskk-test-with-input
      (liskk-test-type "kitten RET hye")
      (expect (buffer-string) :to-equal "きってん\nひぇ")))

  (it "moves the preview after a committed small tsu"
    (liskk-test-with-input
      (liskk-test-type "tt")
      (expect (buffer-string) :to-equal "っ")
      (expect (overlay-start liskk--preview) :to-equal (point))))

  (it "cancels a pending prefix without inserting text"
    (liskk-test-with-input
      (liskk-test-type "k C-g a")
      (expect (buffer-string) :to-equal "あ")
      (expect liskk--preview :to-be nil)
      (expect (key-binding (kbd "C-g")) :to-be #'keyboard-quit)))

  (it "keeps the major mode return and delete bindings while idle"
    (liskk-test-with-input
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "RET") #'ignore)
      (local-set-key (kbd "DEL") #'ignore)
      (expect (key-binding (kbd "RET")) :to-be #'ignore)
      (expect (key-binding (kbd "DEL")) :to-be #'ignore)
      (liskk-test-type "K")
      (expect (key-binding (kbd "RET")) :to-be #'liskk-return)
      (expect (key-binding (kbd "DEL")) :to-be #'liskk-backward-delete)))

  (it "edits a pending Roman prefix without deleting buffer text"
    (liskk-test-with-input
      (liskk-test-type "aky DEL a")
      (expect (buffer-string) :to-equal "あか")))

  (it "switches kana and Latin styles and updates the mode line"
    (liskk-test-with-input
      (liskk-test-type "qka")
      (expect (liskk--lighter) :to-equal " liskk[カナ]")
      (liskk-test-type "lASCII")
      (expect (liskk--lighter) :to-equal " liskk[半英]")
      (liskk-test-type "C-j LAB SPC")
      (expect (liskk--lighter) :to-equal " liskk[全英]")
      (liskk-test-type "C-j")
      (liskk-toggle-halfwidth-kana)
      (expect (liskk--lighter) :to-equal " liskk[半カナ]")
      (liskk-test-type "ga C-j a")
      (expect (buffer-string) :to-equal "カASCIIＡＢ　ｶﾞあ")
      (expect (liskk--lighter) :to-equal " liskk[かな]")))

  (it "does not insert text for unimplemented symbol rules"
    (liskk-test-with-input
      (liskk-test-type "X@ka")
      (expect (buffer-string) :to-equal "か")))

  (it "keeps input and modes local to each buffer"
    (liskk-test-with-input
      (liskk-test-type "K")
      (let ((preview liskk--preview))
        (with-temp-buffer
          (expect (key-binding "a") :to-be #'self-insert-command)
          (liskk-mode 1)
          (liskk-latin-mode)
          (liskk-mode -1)
          (expect liskk-ascii-mode :to-be nil))
        (expect liskk-kana-mode :to-be-truthy)
        (expect liskk--preview :to-be preview)
        (text-mode)
        (expect liskk-mode :to-be nil)
        (expect liskk-kana-mode :to-be nil)
        (expect (overlay-buffer preview) :to-be nil))))

  (it "respects custom rules and removes them when the tree is rebuilt"
    (liskk-test-with-input
      (let ((tree (copy-tree liskk-rule-tree)))
        (unwind-protect
            (let ((liskk-rule-roman-kana-alist
                   '((roman . (("hh" "h" "ッ") ("@" nil "＠") ("A" nil "甲"))))))
              (liskk-compile-rule-tree-make 'roman)
              (expect liskk-rule-tree :not :to-equal tree)
              (liskk-test-type "hha@A")
              (expect (buffer-string) :to-equal "ッは＠甲"))
          (liskk-compile-rule-tree-make 'roman))
        (expect liskk-rule-tree :to-equal tree)))))

(defun liskk-test-dictionary (contents coding)
  "Write dictionary CONTENTS using CODING, and return its filename."
  (let ((file (make-temp-file "liskk-test-"))
        (coding-system-for-write coding))
    (write-region contents nil file nil 'silent)
    file))

(describe "SKK dictionary conversion"
  (let (preface personal shared)
    (before-each
      (setq preface (liskk-test-dictionary
                     "かんじ /漢字;annotation/感じ/\n" 'utf-8)
            personal (liskk-test-dictionary
                      "かんじ /感じ/幹事/\n" 'euc-jp)
            shared (liskk-test-dictionary
                    (concat ";; okuri-ari entries.\n"
                            "かk /書/描/[く/掻/]/[き/欠/]/\n"
                            ";; okuri-nasi entries.\n"
                            "かんじ /幹事/寛治/\n"
                            "emacs /エマックス/(concat \"A\\057B\\073C\")/\n"
                            "Emacs /イーマックス/\n"
                            "ほん /本/\n"
                            "せんたく /選択/洗濯/\n") 'utf-8)
            liskk-preface-dict-path-list (list preface)
            liskk-personal-dict-path personal
            liskk-shared-dict-path-list (list shared)
            liskk-initialize-p nil))

    (after-each
      (mapc #'delete-file (list preface personal shared))
      (mapc #'kill-buffer liskk--dict-buffers)
      (setq liskk--dict-buffers nil))

    (it "cycles unique candidates in dictionary order and commits the selection"
      (liskk-test-with-input
        (liskk-test-type "Kanji SPC")
        (expect (buffer-string) :to-equal "")
        (expect liskk--candidates :to-equal '("漢字" "感じ" "幹事" "寛治"))
        (liskk-test-type "x")
        (expect (liskk--candidate) :to-equal "寛治")
        (liskk-test-type "SPC SPC RET")
        (expect (buffer-string) :to-equal "感じ")))

    (it "looks up okurigana and prefers exact suffix entries"
      (liskk-test-with-input
        (liskk-test-type "KaKu")
        (expect liskk--candidates :to-equal '("掻" "書" "描"))
        (liskk-test-type "SPC RET")
        (expect (buffer-string) :to-equal "書く")))

    (it "discards the selected candidate and keeps previous text on quit"
      (liskk-test-with-input
        (liskk-test-type "a Kanji SPC C-g i")
        (expect (buffer-string) :to-equal "あい")
        (expect liskk--preview :to-be nil)))

    (it "commits a candidate before processing the next printable key"
      (liskk-test-with-input
        (liskk-test-type "Hon SPC ka")
        (expect (buffer-string) :to-equal "本か")))

    (it "returns to kana after an abbreviation and reads escaped literals"
      (liskk-test-with-input
        (liskk-test-type "/emacs SPC SPC RET ka")
        (expect (buffer-string) :to-equal "A/B;Cか")
        (expect liskk-kana-mode :to-be-truthy)))

    (it "matches abbreviation keys case-sensitively"
      (liskk-test-with-input
        (liskk-test-type "/Emacs SPC RET")
        (expect (buffer-string) :to-equal "イーマックス")))

    (it "commits an unmatched reading and accepts an unset personal dictionary"
      (setq liskk-personal-dict-path nil)
      (liskk-test-with-input
        (liskk-test-type "Zou SPC RET")
        (expect (buffer-string) :to-equal "ぞう")
        (expect (length liskk--dict-buffers) :to-equal 2)))

    (it "registers missing words and finds them after reloading the dictionary"
      (liskk-test-with-input
        (delete-file personal)
        (spy-on 'read-string :and-return-value "新語/別名;注記")
        (liskk-test-type "Shingo SPC")
        (expect (buffer-string) :to-equal "新語/別名;注記")
        (expect (file-exists-p personal) :to-be-truthy)
        (liskk-prepare-dict)
        (expect (liskk--dict-candidates "しんご" nil) :to-equal '("新語/別名;注記"))))

    (it "leaves an unmatched reading available when registration is canceled"
      (liskk-test-with-input
        (spy-on 'read-string :and-call-fake (lambda (&rest _) (signal 'quit nil)))
        (liskk-test-type "Shingo SPC")
        (expect (buffer-string) :to-equal "")
        (expect liskk--reading :to-equal "しんご")
        (liskk-test-type "RET")
        (expect (buffer-string) :to-equal "しんご")
        (expect (liskk--dict-candidates "しんご" nil) :to-be nil)))

    (it "registers an alternative when candidates already exist"
      (liskk-test-with-input
        (spy-on 'read-string :and-return-value "新表記")
        (liskk-test-type "Sentaku SPC C-c C-r")
        (expect (buffer-string) :to-equal "新表記")
        (expect (liskk--dict-candidates "せんたく" nil)
                :to-equal '("新表記" "選択" "洗濯"))))

    (it "learns a confirmed candidate across dictionary reloads"
      (liskk-test-with-input
        (liskk-test-type "Sentaku SPC SPC RET")
        (expect (buffer-string) :to-equal "洗濯")
        (expect (liskk--dict-candidates "せんたく" nil)
                :to-equal '("洗濯" "選択"))
        (liskk-prepare-dict)
        (expect (liskk--dict-candidates "せんたく" nil)
                :to-equal '("洗濯" "選択"))
        (expect (liskk--dict-candidates "かんじ" nil)
                :to-equal '("漢字" "感じ" "幹事" "寛治"))))

    (it "preserves entries added to the personal dictionary after it was loaded"
      (liskk-test-with-input
        (let ((coding-system-for-write 'euc-jp))
          (write-region "ついき /追記/\n" nil personal t 'silent))
        (liskk-test-type "Sentaku SPC SPC RET")
        (expect (liskk--dict-candidates "ついき" nil) :to-equal '("追記"))
        (expect (liskk--dict-candidates "せんたく" nil)
                :to-equal '("洗濯" "選択"))))

    (it "updates okuri-specific learning without adding duplicates"
      (liskk-test-with-input
        (liskk-test-type "KaKu SPC RET KaKu RET")
        (expect (buffer-string) :to-equal "書く書く")
        (with-temp-buffer
          (liskk--read-dictionary-file personal)
          (expect (buffer-string) :to-match "かk /書/\\[く/書/\\]/"))))

    (it "offers numbered candidates through TAB"
      (liskk-test-with-input
        (spy-on 'completing-read :and-call-fake
                (lambda (_prompt table &rest _)
                  (expect (all-completions "" table) :to-equal '("1" "2"))
                  (let ((annotate (completion-metadata-get
                                   (completion-metadata "" table nil)
                                   'annotation-function)))
                    (expect (funcall annotate "2") :to-equal "  洗濯"))
                  "2"))
        (liskk-test-type "Sentaku SPC TAB")
        (expect (buffer-string) :to-equal "洗濯")))

    (it "returns to the current candidate when the numbered list is canceled"
      (liskk-test-with-input
        (spy-on 'completing-read :and-call-fake (lambda (&rest _) (signal 'quit nil)))
        (liskk-test-type "Sentaku SPC SPC TAB")
        (expect (buffer-string) :to-equal "")
        (expect (liskk--candidate) :to-equal "洗濯")))

    (it "replaces stale dictionary buffers on reload"
      (liskk-test-with-input
        (let ((old (copy-sequence liskk--dict-buffers)))
          (setq liskk-preface-dict-path-list nil)
          (liskk-prepare-dict)
          (expect (cl-some #'buffer-live-p old) :to-be nil)
          (expect (liskk--dict-candidates "かんじ" nil)
                  :to-equal '("感じ" "幹事" "寛治")))))))

;;; liskk-test.el ends here
