;;; process.el --- commands for subprocesses; split out of simple.el

;; Copyright (C) 1985-7, 1993,4, 1997 Free Software Foundation, Inc.
;; Copyright (C) 1995, 2000 Ben Wing.

;; Author: Ben Wing
;; Maintainer: SXEmacs Development Team
;; Keywords: internal, processes, dumped

;; This file is part of SXEmacs.

;; SXEmacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; SXEmacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Synched up with: FSF 19.30.

;;; Authorship:

;; Created 1995 by Ben Wing during Mule work -- some commands split out
;; of simple.el and wrappers of *-internal functions created so they could
;; be redefined in a Mule world.
;; Lisp definition of call-process-internal added Mar. 2000 by Ben Wing.

;;; Commentary:

;; This file is dumped with SXEmacs.

;;; Code:


(defgroup processes nil
  "Process, subshell, compilation, and job control support."
  :group 'external
  :group 'development)

(defgroup processes-basics nil
  "Basic stuff dealing with processes."
  :group 'processes)

(defgroup execute nil
  "Executing external commands."
  :group 'processes)

(defun format-network-address (address &optional omit-port)
  "Format an IPv4 or IPv6 ADDRESS vector, optionally omitting its port.
Four octets or eight 16-bit fields may be followed by a port number."
  (when (and (vectorp address) (memq (length address) '(4 5 8 9)))
    (let* ((ipv6 (>= (length address) 8))
           (size (if ipv6 8 4))
           (port (and (not omit-port) (> (length address) size)
                      (aref address size)))
           (i 0) fields)
      (while (< i size)
        (push (format (if ipv6 "%x" "%d") (aref address i)) fields)
        (incf i))
      (let ((host (mapconcat 'identity (nreverse fields) (if ipv6 ":" "."))))
        (if port (format (if ipv6 "[%s]:%d" "%s:%d") host port)
          host)))))

(defun substitute-env-vars (string)
  "Expand $VAR, ${VAR} and $$ in STRING without file name processing."
  (save-match-data
    (let ((case-fold-search nil) (start 0) parts)
      (while (string-match "\\$\\(\\$\\|[A-Za-z_0-9]+\\|{\\([^}]+\\)}\\)" string start)
        (let ((key (or (match-string 2 string) (match-string 1 string))))
          (push (substring string start (match-beginning 0)) parts)
          (push (if (equal key "$") "$" (or (getenv key) "")) parts)
          (setq start (match-end 0))))
      (push (substring string start) parts)
      (apply #'concat (nreverse parts)))))

(defun setenv (variable &optional value substitute)
  "Set VARIABLE to VALUE in the environment inherited by subprocesses.
A nil VALUE removes VARIABLE.  If SUBSTITUTE is non-nil, expand
environment references in VALUE.  Return the resulting value."
  (interactive (list (read-string "Variable: ")
                     (unless current-prefix-arg (read-string "Value: ")) t))
  (when (string-match-p "[=\000]" variable)
    (error "Invalid environment variable name %S" variable))
  (when (and value (not (stringp value)))
    (signal 'wrong-type-argument (list 'stringp value)))
  (when (and value substitute)
    (setq value (substitute-env-vars value)))
  (when (and value (string-match-p "\000" value))
    (error "Invalid environment variable value"))
  (when (equal variable "TZ") (set-time-zone-rule value))
  ;; The list may be shared with a different buffer.  Rebuild its spine
  ;; without modifying either the old cells or their strings.
  (let ((key (concat "\\`" (regexp-quote variable) "\\(?:=\\|\\'\\)"))
        (case-fold-search nil) rest)
    (dolist (entry process-environment)
      (unless (and (stringp entry) (string-match-p key entry))
        (push entry rest)))
    (setq process-environment (nreverse rest))
    (when value (push (concat variable "=" value) process-environment)))
  value)

(defconst shell-command-buffer-name "*Shell Command Output*"
  "Default output buffer for synchronous shell commands.")

(defconst shell-command-buffer-name-async "*Async Shell Command*"
  "Default output buffer for asynchronous shell commands.")

(defvar shell-command-switch "-c"
  "Switch used to have the shell execute its command line argument.")

(defun start-process-shell-command (name buffer &rest args)
  "Start a program in a subprocess.  Return the process object for it.
Args are NAME BUFFER COMMAND &rest COMMAND-ARGS.
NAME is name for process.  It is modified if necessary to make it unique.
BUFFER is the buffer or (buffer-name) to associate with the process.
 Process output goes at end of that buffer, unless you specify
 an output stream or filter function to handle the output.
 BUFFER may be also nil, meaning that this process is not associated
 with any buffer
Third arg is command name, the name of a shell command.
Remaining arguments are the arguments for the command.
Wildcards and redirection are handled as usual in the shell."
  ;; We used to use `exec' to replace the shell with the command,
  ;; but that failed to handle (...) and semicolon, etc.
  (start-process name buffer shell-file-name shell-command-switch
		 (mapconcat #'identity args " ")))

(defun call-process-internal (program &optional infile buffer display &rest args)
  "Call PROGRAM synchronously in separate process, with coding-system specified.
Arguments are
 (PROGRAM &optional INFILE BUFFER DISPLAY &rest ARGS).
The program's input comes from file INFILE (nil means `/dev/null').
Insert output in BUFFER before point; t means current buffer;
 nil for BUFFER means discard it; 0 means discard and don't wait.
BUFFER can also have the form (REAL-BUFFER STDERR-FILE); in that case,
REAL-BUFFER says what to do with standard output, as above,
while STDERR-FILE says what to do with standard error in the child.
STDERR-FILE may be nil (discard standard error output),
t (mix it with ordinary output), or a file name string.

Fourth arg DISPLAY non-nil means redisplay buffer as output is inserted.
Remaining arguments are strings passed as command arguments to PROGRAM.

If BUFFER is 0, `call-process' returns immediately with value nil.
Otherwise it waits for PROGRAM to terminate and returns a numeric exit status
 or a signal description string.
If you quit, the process is killed with SIGINT, or SIGKILL if you
 quit again."
  ;; #### remove windows-nt check when this is ready for prime time.
  (if (or (noninteractive) t)
      (apply 'old-call-process-internal program infile buffer display args)
    (let (proc inbuf errbuf discard)
      (unwind-protect
	  (progn
	    (when infile
	      (setq infile (expand-file-name infile))
	      (setq inbuf (generate-new-buffer "*call-process*"))
	      (with-current-buffer inbuf
	       ;; Make sure this works with jka-compr
	       (let ((file-name-handler-alist nil))
		 (insert-file-contents-internal infile nil nil nil nil
						'binary))))
	    (let ((stderr (if (consp buffer) (second buffer) t)))
	      (if (consp buffer) (setq buffer (car buffer)))
	      (setq buffer
		    (cond ((null buffer) nil)
			  ((eq buffer t) (current-buffer))
			  ;; use integerp for compatibility with existing
			  ;; call-process rmsism.
			  ((integerp buffer) (setq discard t) nil)
			  (t (get-buffer-create buffer))))
	      (when (and stderr (not (eq t stderr)))
		(setq stderr (expand-file-name stderr))
		(setq errbuf (generate-new-buffer "*call-process*")))
	      ;; We read INFILE using the binary coding-system.
	      ;; We must feed the process using the same coding-system, so
	      ;; that it really receives the contents of INFILE.
	      (let ((coding-system-for-write 'binary))
		(setq proc
		      (apply 'start-process-internal "*call-process*"
			     buffer
			     ;#### not implemented until my new process
			     ;changes go in.
			     ;(if (eq t stderr) buffer (list buffer errbuf))
			     program args)))
	      (if buffer
		  (set-marker (process-mark proc) (point buffer) buffer))
	      (unwind-protect
		  (prog1
		    (catch 'call-process-done
		      (when (not discard)
			(set-process-sentinel
			 proc
			 #'(lambda (proc status)
			     (cond ((eq 'exit (process-status proc))
				    (set-process-sentinel proc nil)
				    (throw 'call-process-done
					   (process-exit-status proc)))
				   ((eq 'signal (process-status proc))
				    (set-process-sentinel proc nil)
				    (throw 'call-process-done status))))))
		      (when inbuf
			(process-send-region proc 1
					     (1+ (buffer-size inbuf)) inbuf))
		      (process-send-eof proc)
		      (when discard
			;; we're trying really really hard to emulate
			;; the old call-process.
			(if errbuf
			    (set-process-sentinel
			     proc
			     `(lambda (proc status)
				(write-region-internal
				 1 (1+ (buffer-size))
				 ,stderr
				 nil 'major-rms-kludge-city nil
				 coding-system-for-write))))
			(setq errbuf nil)
			(setq proc nil)
			(throw 'call-process-done nil))
		      (while t
			(accept-process-output proc)
			(if display (sit-for 0))))
		    (when errbuf
		      (with-current-buffer errbuf
			(write-region-internal 1 (1+ (buffer-size)) stderr
					       nil 'major-rms-kludge-city nil
					       coding-system-for-write))))
		(if proc (set-process-sentinel proc nil)))))
	(if inbuf (kill-buffer inbuf))
	(if errbuf (kill-buffer errbuf))
	(condition-case nil
	    (if (and proc (process-live-p proc)) (kill-process proc))
	  (error nil))))))

(defvar default-process-coding-system nil
  "Default decoding and encoding pair for synchronous programs.")

(defun start-file-process (name buffer program &rest arguments)
  "Start PROGRAM asynchronously, respecting file handlers for default-directory."
  (let ((handler (find-file-name-handler default-directory 'start-file-process)))
    (if handler
        (apply handler 'start-file-process name buffer program arguments)
      (let ((coding-system-for-read (or coding-system-for-read (car default-process-coding-system)))
            (coding-system-for-write (or coding-system-for-write (cdr default-process-coding-system))))
        (apply #'start-process name buffer program arguments)))))

(defun process-file-shell-command (command &optional infile buffer display)
  "Run COMMAND via the shell, using process-file's file handlers and destination."
  (process-file shell-file-name infile buffer display shell-command-switch command))

(defun process-file (program &optional infile destination display &rest args)
  "Run PROGRAM synchronously in default-directory, respecting file handlers."
  (let ((handler (find-file-name-handler default-directory 'process-file)))
    (if handler
        (apply handler 'process-file program infile destination display args)
      (let ((coding-system-for-read (or coding-system-for-read (car default-process-coding-system)))
            (coding-system-for-write (or coding-system-for-write (cdr default-process-coding-system))))
        (apply 'call-process program infile destination display args)))))

(defun call-process (program &optional infile buffer displayp &rest args)
  "Call PROGRAM synchronously in separate process.
The program's input comes from file INFILE (nil means `/dev/null').
Insert output in BUFFER before point; t means current buffer;
 nil for BUFFER means discard it; 0 means discard and don't wait.
BUFFER can also have the form (REAL-BUFFER STDERR-FILE); in that case,
REAL-BUFFER says what to do with standard output, as above,
while STDERR-FILE says what to do with standard error in the child.
STDERR-FILE may be nil (discard standard error output),
t (mix it with ordinary output), or a file name string.

Fourth arg DISPLAYP non-nil means redisplay buffer as output is inserted.
Remaining arguments are strings passed as command arguments to PROGRAM.

If BUFFER is 0, `call-process' returns immediately with value nil.
Otherwise it waits for PROGRAM to terminate and returns a numeric exit status
 or a signal description string.
If you quit, the process is killed with SIGINT, or SIGKILL if you
 quit again."
  (apply 'call-process-internal program infile buffer displayp args))

(defun call-process-region (start end program
			    &optional deletep buffer displayp
			    &rest args)
  "Send text from START to END to a synchronous process running PROGRAM.
Delete the text if fourth arg DELETEP is non-nil.

Insert output in BUFFER before point; t means current buffer;
 nil for BUFFER means discard it; 0 means discard and don't wait.
BUFFER can also have the form (REAL-BUFFER STDERR-FILE); in that case,
REAL-BUFFER says what to do with standard output, as above,
while STDERR-FILE says what to do with standard error in the child.
STDERR-FILE may be nil (discard standard error output),
t (mix it with ordinary output), or a file name string.

Sixth arg DISPLAYP non-nil means redisplay buffer as output is inserted.
Remaining args are passed to PROGRAM at startup as command args.

If BUFFER is 0, returns immediately with value nil.
Otherwise waits for PROGRAM to terminate
and returns a numeric exit status or a signal description string.
If you quit, the process is first killed with SIGINT, then with SIGKILL if
you quit again before the process exits."
  (let ((temp
	 (make-temp-name
	  (concat (file-name-as-directory (temp-directory)) "emacs"))))
    (unwind-protect
	(progn
	  (write-region start end temp nil 'silent)
	  (if deletep (delete-region start end))
	  (apply #'call-process program temp buffer displayp args))
      (ignore-file-errors (delete-file temp)))))


(defun shell-command (command &optional output-buffer)
  "Execute string COMMAND in inferior shell; display output, if any.

If COMMAND ends in ampersand, execute it asynchronously.
The output appears in the buffer `*Async Shell Command*'.
That buffer is in shell mode.

Otherwise, COMMAND is executed synchronously.  The output appears in the
buffer `*Shell Command Output*'.
If the output is one line, it is displayed in the echo area *as well*,
but it is nonetheless available in buffer `*Shell Command Output*',
even though that buffer is not automatically displayed.
If there is no output, or if output is inserted in the current buffer,
then `*Shell Command Output*' is deleted.

The optional second argument OUTPUT-BUFFER, if non-nil,
says to put the output in some other buffer.
If OUTPUT-BUFFER is a buffer or buffer name, put the output there.
If OUTPUT-BUFFER is not a buffer and not nil,
insert output in current buffer.  (This cannot be done asynchronously.)
In either case, the output is inserted after point (leaving mark after it)."
  (interactive (list (read-shell-command "Shell command: ")
		     current-prefix-arg))
  (if (and output-buffer
	   (not (or (bufferp output-buffer)  (stringp output-buffer))))
      (progn (barf-if-buffer-read-only)
	     (push-mark nil (not (interactive-p)))
	     ;; We do not use -f for csh; we will not support broken use of
	     ;; .cshrcs.  Even the BSD csh manual says to use
	     ;; "if ($?prompt) exit" before things which are not useful
	     ;; non-interactively.  Besides, if someone wants their other
	     ;; aliases for shell commands then they can still have them.
	     (call-process shell-file-name nil t nil
			   shell-command-switch command)
	     (exchange-point-and-mark t))
    ;; Preserve the match data in case called from a program.
    (save-match-data
      (if (string-match "[ \t]*&[ \t]*$" command)
	  ;; Command ending with ampersand means asynchronous.
	  (progn
	    (if-fboundp 'background
		(background (substring command 0 (match-beginning 0))
			    output-buffer)
	      (let* ((name (or output-buffer shell-command-buffer-name-async))
		     (proc (start-process-shell-command
			    "Shell" name (substring command 0 (match-beginning 0)))))
		(set-process-sentinel proc #'shell-command-sentinel)
		(display-buffer (process-buffer proc))
		proc)))

	(shell-command-on-region (point) (point) command output-buffer)))))

;; We have a sentinel to prevent insertion of a termination message
;; in the buffer itself.
(defun shell-command-sentinel (process signal)
  (if (memq (process-status process) '(exit signal))
      (message "%s: %s."
	       (car (cdr (cdr (process-command process))))
	       (substring signal 0 -1))))

(defun shell-command-on-region (start end command
				      &optional output-buffer replace)
  "Execute string COMMAND in inferior shell with region as input.
Normally display output (if any) in temp buffer `*Shell Command Output*';
Prefix arg means replace the region with it.

The noninteractive arguments are START, END, COMMAND, OUTPUT-BUFFER, REPLACE.
If REPLACE is non-nil, that means insert the output
in place of text from START to END, putting point and mark around it.

If the output is one line, it is displayed in the echo area,
but it is nonetheless available in buffer `*Shell Command Output*'
even though that buffer is not automatically displayed.
If there is no output, or if output is inserted in the current buffer,
then `*Shell Command Output*' is deleted.

If the optional fourth argument OUTPUT-BUFFER is non-nil,
that says to put the output in some other buffer.
If OUTPUT-BUFFER is a buffer or buffer name, put the output there.
If OUTPUT-BUFFER is not a buffer and not nil,
insert output in the current buffer.
In either case, the output is inserted after point (leaving mark after it)."
  (interactive (let ((string
		      ;; Do this before calling region-beginning
		      ;; and region-end, in case subprocess output
		      ;; relocates them while we are in the minibuffer.
		      (read-shell-command "Shell command on region: ")))
		 ;; call-interactively recognizes region-beginning and
		 ;; region-end specially, leaving them in the history.
		 (list (region-beginning) (region-end)
		       string
		       current-prefix-arg
		       current-prefix-arg)))
  (if (or replace
	  (and output-buffer
	       (not (or (bufferp output-buffer) (stringp output-buffer)))))
      ;; Replace specified region with output from command.
      (let ((swap (and replace (< start end))))
	;; Don't muck with mark unless REPLACE says we should.
	(goto-char start)
	(and replace (push-mark))
	(call-process-region start end shell-file-name t t nil
			     shell-command-switch command)
	(let ((shell-buffer (get-buffer shell-command-buffer-name)))
	  (and shell-buffer (not (eq shell-buffer (current-buffer)))
	       (kill-buffer shell-buffer)))
	;; Don't muck with mark unless REPLACE says we should.
	(and replace swap (exchange-point-and-mark t)))
      ;; No prefix argument: put the output in a temp buffer,
      ;; replacing its entire contents.
    (let ((buffer (get-buffer-create
		   (or output-buffer shell-command-buffer-name)))
	  (success nil)
	  (exit-status nil)
	  (directory default-directory))
      (unwind-protect
	  (if (eq buffer (current-buffer))
	      ;; If the input is the same buffer as the output,
	      ;; delete everything but the specified region,
	      ;; then replace that region with the output.
	      (progn (setq buffer-read-only nil)
		     (delete-region (max start end) (point-max))
		     (delete-region (point-min) (min start end))
		     (setq exit-status
			   (call-process-region (point-min) (point-max)
						shell-file-name t t nil
						shell-command-switch command))
		     (setq success t))
	    ;; Clear the output buffer,
	    ;; then run the command with output there.
	    (save-excursion
	      (set-buffer buffer)
	      (setq buffer-read-only nil)
	      ;; XEmacs change
	      (setq default-directory directory)
	      (erase-buffer))
	    (setq exit-status
		  (call-process-region start end shell-file-name
				       nil buffer nil
				       shell-command-switch command))
	    (setq success t))
	;; Report the amount of output.
	(let ((lines (save-excursion
		       (set-buffer buffer)
		       (if (= (buffer-size) 0)
			   0
			 (count-lines (point-min) (point-max))))))
	  (cond ((= lines 0)
		 (if success
		     (display-message
		      'command
		      (if (eql exit-status 0)
			  "(Shell command succeeded with no output)"
			"(Shell command failed with no output)")))
		 (kill-buffer buffer))
		((and success (= lines 1))
		 (message "%s"
			  (save-excursion
			    (set-buffer buffer)
			    (goto-char (point-min))
			    (buffer-substring (point)
					      (progn (end-of-line)
						     (point))))))
		(t
		 (set-window-start (display-buffer buffer) 1))))))))


(defun process-get (process key)
  "Return the value of KEY on PROCESS, or nil if absent."
  (plist-get (process-plist process) key))

(defun process-put (process key value)
  "Store VALUE under KEY on PROCESS and return the updated property list."
  (let ((properties (process-plist process)))
    ;; GNU plist-put appends new properties.  The SXEmacs primitive
    ;; prepends them, which would detach holders of the original head.
    (set-process-plist process
                       (if (plist-member properties key)
                           (plist-put properties key value)
                         (nconc properties (list key value))))))

(defun process-query-on-exit-flag (process)
  "Return non-nil if a running PROCESS requires confirmation at exit."
  (not (process-kill-without-query-p process)))

(defun set-process-query-on-exit-flag (process flag)
  "Set PROCESS's exit confirmation to FLAG and return FLAG."
  (process-kill-without-query process flag)
  flag)

(defun process--configure (process options)
  ;; Callbacks are installed before returning to the event loop.
  (set-process-query-on-exit-flag process (not (plist-get options :noquery)))
  (let ((filter (plist-get options :filter))
        (sentinel (plist-get options :sentinel)))
    (when filter (set-process-filter process filter))
    (when sentinel (set-process-sentinel process sentinel)))
  process)

(defun process--connection-type (type)
  (cond ((null type) process-connection-type)
        ((eq type 'pipe) nil)
        ((eq type 'pty) t)
        ((consp type)
         (let ((input (process--connection-type (car type)))
               (output (process--connection-type (cdr type))))
           (unless (eq (not input) (not output))
             (error "Mixed pipe and pty connections are unsupported"))
           input))
        (t (error "Unknown connection type %S" type))))

(defun process--make-local (options pipe-only)
  (check-valid-plist options)
  (let* ((name (plist-get options :name))
         (buffer (plist-get options :buffer))
         (command (plist-get options :command))
         (stderr (plist-get options :stderr))
         (coding (plist-get options :coding))
         (coding-system-for-read
          (or (if (consp coding) (car coding) coding) coding-system-for-read))
         (coding-system-for-write
          (or (if (consp coding) (cdr coding) coding) coding-system-for-write))
         (process-connection-type
          (process--connection-type (plist-get options :connection-type))))
    (unless (stringp name) (error "Expected a string for :name"))
    (when (plist-get options :stop)
      (signal 'wrong-type-argument (list 'null (plist-get options :stop))))
    ;; A coding error must not leave a half-created process or open pipe.
    (when (featurep 'file-coding)
      (check-coding-system coding-system-for-read)
      (check-coding-system coding-system-for-write))
    (if pipe-only
        (let ((props (copy-sequence (plist-get options :plist))))
          (unless (listp props) (signal 'wrong-type-argument (list 'listp props)))
          (let ((pipe (make-pipe-process-internal name buffer)))
            (set-process-plist pipe props)
            (process--configure pipe options)))
      (unless (and (consp command) (stringp (car command)) (not (equal (car command) "")))
        (error "Expected a program and arguments for :command"))
      (let (process errpipe)
        (unwind-protect
            (progn
              (when stderr
                (setq errpipe
                      (if (processp stderr) stderr
                        (make-pipe-process :name (concat name " stderr")
                                           :buffer stderr
                                           :noquery (plist-get options :noquery)))))
              (setq process (process--start errpipe name buffer (car command)
                                            (cdr command)))
              ;; Only the child now owns the write side.  This lets EOF
              ;; on stderr wake its own sentinel independent of stdout.
              (when errpipe (process-send-eof errpipe))
              (process--configure process options))
          (when (and errpipe (not process) (not (processp stderr)))
            (delete-process errpipe)))))))

(defun make-pipe-process (&rest options)
  "Create a pipe process with :name, :buffer, :filter and :sentinel.
Additional options include :coding, :plist and :noquery.  The pipe
can receive data from `process-send-string' or a child's :stderr."
  (when options (process--make-local options t)))

(defun make-process (&rest options)
  "Start a subprocess from keyword OPTIONS.
Supply :name and :command, a list of a program name and its arguments.
:buffer receives output unless :filter is supplied.  :sentinel receives
status changes.  :stderr may specify a buffer or writable pipe process.
:noquery disables exit confirmation.  :connection-type accepts pipe,
pty or nil for the default.  :coding accepts a coding system or a
\(decoding . encoding) pair.  A non-nil :file-handler enables dispatch
through `default-directory'."
  (when options
    (let ((handler (and (plist-get options :file-handler)
                        (find-file-name-handler default-directory 'make-process))))
      (if handler (apply handler 'make-process options)
        (process--make-local options nil)))))

(defun process--start (errpipe name buffer program program-args)
  ;; The file-coding build adds automatic coding selection in code-process.
  (if errpipe
      (apply 'start-process-with-stderr-internal errpipe name buffer program program-args)
    (apply 'start-process-internal name buffer program program-args)))

(defun start-process (name buffer program &rest program-args)
  "Start a program in a subprocess.  Return the process object for it.
Args are NAME BUFFER PROGRAM &rest PROGRAM-ARGS
NAME is name for process.  It is modified if necessary to make it unique.
BUFFER is the buffer or (buffer-name) to associate with the process.
 Process output goes at end of that buffer, unless you specify
 an output stream or filter function to handle the output.
 BUFFER may be also nil, meaning that this process is not associated
 with any buffer
Third arg is program file name.  It is searched for as in the shell.
Remaining arguments are strings to give program as arguments."
  (process--start nil name buffer program program-args))

(defun open-network-stream (name buffer host service &optional protocol)
  "Open a TCP connection for a service to a host.
Returns a process object to represent the connection.
Input and output work as for subprocesses; `delete-process' closes it.
Args are NAME BUFFER HOST SERVICE &optional PROTOCOL.
NAME is name for process.  It is modified if necessary to make it unique.
BUFFER is the buffer (or buffer-name) to associate with the process.
 Process output goes at end of that buffer, unless you specify
 an output stream or filter function to handle the output.
 BUFFER may be also nil, meaning that this process is not associated
 with any buffer
Third arg is name of the host to connect to, or its IP address.
Fourth arg SERVICE is name of the service desired, or an integer
 specifying a port number to connect to.
Fifth argument PROTOCOL is a network protocol.  Currently 'tcp
 (Transmission Control Protocol) and 'udp (User Datagram Protocol) are
 supported.  When omitted, 'tcp is assumed.

Output via `process-send-string' and input via buffer or filter (see
`set-process-filter') are stream-oriented.  That means UDP datagrams are
not guaranteed to be sent and received in discrete packets. (But small
datagrams around 500 bytes that are not truncated by `process-send-string'
are usually fine.)  Note further that UDP protocol does not guard against
lost packets."
  (open-network-stream-internal name buffer host service protocol))

(defun open-network-server-stream
  (name buffer host service &optional
	protocol acceptor filter sentinel)
  "Returns a process object to represent the listening connection. When a
new connection request arrives, it is automatically accepted. A
network-stream process is automatically created for that
connection. If needed a new buffer is also created. If given the
acceptor function is called. If defined filter and sentinel are set
for the new connection process .

Input and output work as for subprocesses; `delete-process' closes it.

Args are NAME BUFFER HOST SERVICE &optional PROTOCOL ACCEPTOR .

NAME is name for process.  It is modified if necessary to make it
unique.

BUFFER is the buffer (or buffer-name) to associate with the process.
 Listening Process output goes at end of that buffer, unless you
 specify an output stream or filter function to handle the output. No
 real process output of listening process is expected. However the
 name of this buffer will be used as a base for generating a new
 buffer name for the accepted connections.
 The BUFFER may be also nil, meaning that this process is not
 associated with any buffer. In this case a filter should be specified
 otherwise there will be no way to retrieve the process output.
 BUFFER may also be 'auto in which case a buffer is automatically
 created for the accepted connection.

Third arg HOST (a string) is the name of the IP to bind to, or its
 IP address, If nil or ip_any will bind to all addresses on the
 machine. When HOST is 'localhost listening connection will listen
 to connections from the local machine only.
Fourth arg SERVICE is name of the service desired, or an integer
 specifying a port number to connect to.
Fifth argument PROTOCOL is a network protocol.  Currently 'tcp
 (Transmission Control Protocol) and 'udp (User Datagram Protocol) are
 supported.  When omitted, 'tcp is assumed.
Sixt argument ACCEPTOR is a function which will be called upon connection
 acceptance with the accepted connection process as the single argument.
Seventh argument FILTER is a function which will be set as filter for
 the accepted connections automatically. See `set-process-filter' for
 more details.
Eight argument SENTINEL is a function which will be set as sentinel
 the accepted connections automatically. see `set-process-sentinel'
 for more details.

Output via `process-send-string' and input via buffer or filter (see
`set-process-filter') are stream-oriented.  That means UDP datagrams are
not guaranteed to be sent and received in discrete packets. (But small
datagrams around 500 bytes that are not truncated by `process-send-string'
are usually fine.)  Note further that UDP protocol does not guard against
lost packets.

In the ACCEPTOR you can use `network-process-listener' to get the original
listen process, and `process-buffer' to retrieve the associated
buffers. If sentinels and/or filters are set in the ACCEPTOR they
will override the FILTER and SENTINEL args to this function.
"
  (open-network-server-stream-internal name buffer host service
				       protocol acceptor filter sentinel))

(defun shell-quote-argument (argument)
  "Quote an argument for passing as argument to an inferior shell."
  (if (equal argument "")
      "\"\""
    ;; Quote everything except POSIX filename characters.
    ;; This should be safe enough even for really weird shells.
    (let ((result "") (start 0) end)
      (while (string-match "[^-0-9a-zA-Z_./]" argument start)
	(setq end (match-beginning 0)
	      result (concat result (substring argument start end)
			     "\\" (substring argument end (1+ end)))
	      start (1+ end)))
      (concat result (substring argument start)))))

(defun shell-command-to-string (command)
  "Execute shell command COMMAND and return its output as a string."
  (with-output-to-string
    (with-current-buffer standard-output
      (call-process shell-file-name nil t nil shell-command-switch command))))

(defalias 'exec-to-string 'shell-command-to-string)

;;; process.el ends here
