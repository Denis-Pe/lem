(defpackage :lem-vi-mode/ex-core
  (:use :cl)
  (:import-from :lem-vi-mode/visual
                :visual-p
                :visual-range)
  (:export :*point*
           :syntax-error
           :search-forward
           :search-backward
           :goto-line
           :current-line
           :last-line
           :marker
           :offset-line
           :goto-current-point
           :range
           :all-lines
           :call-ex-command
           :define-ex-command
           :ex-command-names
           :*command*))
(in-package :lem-vi-mode/ex-core)

(defvar *point*)
(defvar *command-table* '()
  "List of (regex function names) entries. Earlier entries take precedence.")

(defun syntax-error ()
  (lem:editor-error "syntax error"))

(defun search-forward (pattern)
  (lem:search-forward-regexp *point* pattern))

(defun search-backward (pattern)
  (lem:search-backward-regexp *point* pattern))

(defun goto-line (line-number)
  (let* ((nlines (lem:buffer-nlines (lem:point-buffer *point*)))
         (line-number (cond ((< line-number 1) 1)
                            ((< nlines line-number) nlines)
                            (t line-number))))
    (lem:move-point (lem:current-point)
                    (lem:move-to-line (lem:copy-point *point* :temporary)
                                      line-number))))

(defun current-line ()
  *point*)

(defun last-line ()
  (lem:buffer-end *point*))

(defun marker (char)
  (ecase char
    (#\<
     (unless (visual-p)
       (lem:editor-error "Mark not set"))
     (first (visual-range)))
    (#\>
     (unless (visual-p)
       (lem:editor-error "Mark not set"))
     (second (visual-range)))))

(defun offset-line (offset)
  (declare (ignore offset)))

(defun goto-current-point (range)
  (declare (ignore range)))

(defun range (&rest range)
  range)

(defun all-lines ()
  (let ((buffer (lem:point-buffer *point*)))
    (list (lem:copy-point (lem:buffer-start-point buffer) :temporary)
          (lem:copy-point (lem:buffer-end-point buffer) :temporary))))

(defvar *command* nil)
(defun call-ex-command (range *command* argument)
  (let ((function (find-ex-command *command*)))
    (unless function
      (lem:editor-error "unknown command: ~A" *command*))
    (funcall function range argument)))

(defun find-ex-command (command)
  (loop :for (regex function) :in *command-table*
        :do (when (cl-ppcre:scan regex command)
              (return function))))

(defun register-ex-command (regex function names)
  (dolist (name names)
    (unless (cl-ppcre:scan regex name)
      (error "ex command name ~S does not match its regex ~S" name regex)))
  (let ((entry (assoc regex *command-table* :test #'string=)))
    (if entry
        (setf (rest entry) (list function names))
        (push (list regex function names) *command-table*))))

(defmacro define-ex-command (regex-and-options (range argument) &body body)
  "Define an ex command run when the typed command word matches a regex.
REGEX-AND-OPTIONS is either the regex string or (regex &key name), where NAME is
a string or list of strings offered when completing command names in the ex
prompt. Each name must itself match the regex."
  (destructuring-bind (regex &key name) (alexandria:ensure-list regex-and-options)
    `(register-ex-command ,regex
                          (lambda (,range ,argument) ,@body)
                          ',(alexandria:ensure-list name))))

(defun shortest-abbreviation (name function)
  (loop :for end :from 1 :to (length name)
        :for prefix := (subseq name 0 end)
        :when (eq function (find-ex-command prefix))
          :return prefix))

(defun ex-command-names ()
  "Return a list of (name abbreviation) for every named ex command, sorted by name.
ABBREVIATION is the shortest prefix of the name that still runs the same
command, or NIL when the command is shadowed by another definition."
  (sort (remove-duplicates
         (loop :for (nil function names) :in *command-table*
               :append (loop :for name :in names
                             :collect (list name (shortest-abbreviation name function))))
         :key #'first :test #'string= :from-end t)
        #'string< :key #'first))
