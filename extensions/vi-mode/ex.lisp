(defpackage :lem-vi-mode/ex
  (:use :cl
        :lem
        :lem-vi-mode/core
        :lem-vi-mode/ex-parser)
  (:import-from :lem-vi-mode/visual
                :visual-p
                :vi-visual-end)
  (:import-from :lem-vi-mode/registers
                :*last-ex-command*)
  (:import-from :lem-vi-mode/ex-core
                :ex-command-names)
  (:import-from :lem-vi-mode/options
                :all-options
                :option-name
                :option-aliases
                :option-type
                :option-documentation)
  (:import-from :lem-vi-mode/utils
                :expand-filename-modifiers)
  (:export :vi-ex
           :*ex-keymap*))
(in-package :lem-vi-mode/ex)

(defvar *ex-keymap* (make-keymap :description '*ex-keymap*))

(define-state ex () ()
  (:default-initargs
   :keymaps (list *ex-keymap*)))

(defun make-ex-completion-item (label offset &key detail)
  "Make a completion item that replaces the prompt input from OFFSET to the end of line."
  (with-point ((s (lem/prompt-window::current-prompt-start-point))
               (e (lem/prompt-window::current-prompt-start-point)))
    (lem/completion-mode:make-completion-item
     :label label
     :detail detail
     :start (character-offset s offset)
     :end (line-end e))))

(defun complete-file-argument (str directory buffer-filename)
  (let* ((comp-str (ppcre:regex-replace "^(e|vs|sp|cd)\\s*" str ""))
         (expanded-comp-str (expand-filename-modifiers comp-str (or buffer-filename directory)))
         (prefix-len (- (length str) (length comp-str))))
    (cond
      ((string= comp-str ".")
       (list (format nil "~A/" str)))
      ((equal comp-str expanded-comp-str)
       ;; Almost same as prompt-file-complete in lem-core/completion-file.lisp
       ;; except item's :start offsets which will be used when selecting a completion item.
       (mapcar (lambda (filename)
                 (make-ex-completion-item (enough-namestring filename directory) prefix-len))
               (lem/completion-mode::completion-file
                expanded-comp-str
                directory
                :directory-only (and (ppcre:scan "^cd " str) t))))
      (t
       (list (make-ex-completion-item expanded-comp-str prefix-len))))))

(defun complete-buffer-argument (str)
  (let* ((comp-str (ppcre:regex-replace "^(?:b(?:uffer)?|bd(?:elete)?)\\s+" str ""))
         (prefix-len (- (length str) (length comp-str))))
    (mapcar (lambda (buffer)
              (make-ex-completion-item
               (buffer-name buffer)
               prefix-len
               :detail (let ((filename (buffer-filename buffer)))
                         (when filename
                           (enough-namestring filename (probe-file "./"))))))
            (lem/completion-mode::completion-buffer comp-str))))

(defun option-detail (option)
  (let ((documentation (option-documentation option)))
    (when documentation
      (subseq documentation 0 (position #\Newline documentation)))))

(defun complete-set-argument (str)
  "Complete an option name after :set, including the no/inv prefixes of boolean options."
  (let* ((offset (nth-value 1 (ppcre:scan "^set?\\s+" str)))
         (fragment (subseq str offset))
         (prefix (ppcre:scan-to-strings "^(?:no|inv)" fragment))
         (candidates '()))
    (flet ((add (label option)
             (push (make-ex-completion-item label offset :detail (option-detail option))
                   candidates))
           (matchp (fragment option)
             (some (lambda (name) (alexandria:starts-with-subseq fragment name))
                   (cons (option-name option) (option-aliases option)))))
      (dolist (option (all-options))
        (when (matchp fragment option)
          (add (option-name option) option))
        (when (and prefix
                   (eq (option-type option) 'boolean)
                   (matchp (subseq fragment (length prefix)) option))
          (add (concatenate 'string prefix (option-name option)) option))))
    (nreverse candidates)))

(defun complete-command-name (str)
  "Complete the command word, keeping any range typed before it."
  (let* ((offset (lem-vi-mode/ex-parser:ex-command-start str))
         (fragment (subseq str offset)))
    (when (ppcre:scan "^[A-Za-z]*$" fragment)
      (loop :for (name abbreviation) :in (ex-command-names)
            :when (alexandria:starts-with-subseq fragment name)
              :collect (make-ex-completion-item
                        name
                        offset
                        :detail (when (and abbreviation
                                           (string/= abbreviation name))
                                  (format nil ":~A" abbreviation)))))))

(define-command vi-ex () ()
  (let* ((directory (uiop:getcwd))
         (buffer-filename (lem:buffer-filename))
         (in-visual (visual-p)))
    (with-temporary-state 'ex
      (with-main-window (lem:current-window)
        (execute-ex
         (prompt-for-string
          ":"
          :initial-value (if in-visual "'<,'>" "")
          :completion-function
          (lambda (str)
            (cond
              ((ppcre:scan "^(?:(?:e|vs|sp)[ \\.]|cd )" str)
               (complete-file-argument str directory buffer-filename))
              ((ppcre:scan "^(?:b(?:uffer)?|bd(?:elete)?) " str)
               (complete-buffer-argument str))
              ((ppcre:scan "^set?\\s+" str)
               (complete-set-argument str))
              (t
               (complete-command-name str))))
          :history-symbol 'vi-ex
          :special-keymap *ex-keymap*))))
    (vi-visual-end)))

(defun execute-ex (string)
  (let ((lem-vi-mode/ex-core:*point* (current-point)))
    (prog1 (eval (parse-ex string))
      (setf *last-ex-command* string))))
