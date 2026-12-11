;;;; -*- mode:lisp;coding:utf-8 -*-
;;;;**************************************************************************
;;;;FILE:               botihn.lisp
;;;;LANGUAGE:           Common-Lisp
;;;;SYSTEM:             Common-Lisp
;;;;USER-INTERFACE:     IRC
;;;;DESCRIPTION
;;;;
;;;;    Botihn: an IRC bot monitoring Hacker News.
;;;;
;;;;AUTHORS
;;;;    <PJB> Pascal J. Bourguignon <pjb@informatimago.com>
;;;;MODIFICATIONS
;;;;    2019-08-27 <PJB> Added blacklist.
;;;;    2015-07-17 <PJB> Added commands: help uptime version sources; added restarts.
;;;;    2015-04-27 <PJB> Created.
;;;;BUGS
;;;;    We should better validate syntax of blacklist add inputs.
;;;;LEGAL
;;;;    AGPL3
;;;;
;;;;    Copyright Pascal J. Bourguignon 2015 - 2019
;;;;
;;;;    This program is free software: you can redistribute it and/or modify
;;;;    it under the terms of the GNU Affero General Public License as published by
;;;;    the Free Software Foundation, either version 3 of the License, or
;;;;    (at your option) any later version.
;;;;
;;;;    This program is distributed in the hope that it will be useful,
;;;;    but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;;    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;;    GNU Affero General Public License for more details.
;;;;
;;;;    You should have received a copy of the GNU Affero General Public License
;;;;    along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;;;**************************************************************************
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf *readtable* (copy-readtable nil)))
(defpackage "COM.INFORMATIMAGO.SMALL-CL-PGMS.BOTIHN"
  (:use "COMMON-LISP"
        "CL-IRC" "CL-JSON" "DRAKMA"  "SPLIT-SEQUENCE" "CL-PPCRE"
        "COM.INFORMATIMAGO.COMMON-LISP.CESARUM.LIST"
        "COM.INFORMATIMAGO.COMMON-LISP.CESARUM.UTILITY"
        "COM.INFORMATIMAGO.COMMON-LISP.CESARUM.FILE")
  (:import-from "COM.INFORMATIMAGO.COMMON-LISP.INTERACTIVE.INTERACTIVE"
                "DATE" "UPTIME")
  (:export "MAIN")
  (:documentation "
Botihn is a simple IRC bot monitoring Hacker News, and writing to
irc://irc.libera.chat/#hn the title and url of each new news.

It is run with:

   (com.informatimago.small-cl-pgms.botihn:main)

Copyright Pascal J. Bourguignon 2015 - 2021
Licensed under the AGPL3.
"))
(in-package "COM.INFORMATIMAGO.SMALL-CL-PGMS.BOTIHN")

(defparameter *version* "1.2.2")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Configuration:
;;;

(defvar *server*   "irc.libera.chat"
  "The fqdn of the IRC server.")
(defvar *connection-security* :ssl
  "Either :SSL (port 6697) or :NONE (port 6667).

Note: cl-irc 0.9.2 hands the raw octet socket stream to the connection
when :NONE is used, and writing a character to it then fails with
\"#\\: doesn't match array element type\"; only the :SSL path wraps the
stream.  Libera.Chat wants TLS anyway.")
(defvar *port* 6697
  "The port of the IRC server.

Note: do not leave this to cl-irc's :DEFAULT.  cl-irc 0.9.2 has
:SSL 6679 in *DEFAULT-IRC-SERVER-PORT* -- a typo for 6697 -- and the
connection then hangs in SYN_SENT.")
(defvar *nickname* "botihn"
  "The nickname of the botihn user.")
(defvar *channel*  "#hn"
  "The channel were the HackerNews stories are sent to.")
(defvar *sources-url*
  "https://gitlab.com/com-informatimago/com-informatimago/tree/master/small-cl-pgms/botihn/"
  "The URL where the sources of this ircbot can be found.")
(defvar *connection* nil
  "The current IRC server connection.")
(defvar *botpass*  "1234")

(defvar *administrators* '("pjb")
  "The nicks allowed to use the self-registry command.")

(defvar *nickserv-password-file* #P"/usr/local/var/botihn/nickserv-password.txt"
  "Where the NickServ password the bot generated for itself is kept.
See the self-registry command, and the NICKSERV system.")


(defvar *blacklist* '()
  "A list of lists (label :url \"regex\") or (label :title \"regexp\") used to match either the url or the title of the HN news.
Matchedp news are not transmitted on irc.
The LABEL is a unique symbol used to identifythe blacklist entry.")

(defvar *blacklist-file* #P"/usr/local/var/botihn/blacklist.sexp"
        "Path of the file where the *blacklist* is saved.")
(defvar *blacklist-log-file* #P"/usr/local/var/botihn/blacklist.log"
        "Path of thef ile where the changes to the blacklist are logged.")

(defvar *requester-nick* nil
  "Nickname of the user who send the current command.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun load-blacklist ()
  (setf *blacklist* (sexp-file-contents *blacklist-file* :if-does-not-exist '())))

(defun save-blacklist ()
  (setf (sexp-file-contents *blacklist-file*)  *blacklist*))

(defun find-blacklist-entry (label)
  (find label *blacklist* :key (function first) :test (function string=)))

(defun delete-blacklist-entry (label)
  (setf *blacklist* (delete label *blacklist* :key (function first) :test (function string=)))
  (save-blacklist))

(defun add-blacklist-entry (label kind regexp)
  (let ((entry (find-blacklist-entry label)))
    (if entry
        (setf (second entry) kind
              (third entry)  regexp)
        (push (list label kind regexp) *blacklist*))
    (save-blacklist)))

(defun blacklistedp (story)
  (loop
    :for (label kind regexp) :in *blacklist*
    ;; If there is an error, perhaps we should remove the enrty in the *blacklist*
      :thereis (ignore-errors (scan regexp
                                    (ecase kind
                                      (:title (story-title story))
                                      (:url   (story-url   story)))))))

(defun log-blacklist-change (nick operation entry)
  (with-open-file (log *blacklist-log-file*
                       :if-does-not-exist :create
                       :if-exists :append
                       :direction :output)
    (format log "~A ~S ~S ~S~%" (get-universal-time) nick operation entry)))

(defun process-blacklist-command (words)
  ;; blacklist help
  ;; blacklist add label url|title regexp
  ;; blacklist list
  ;; blacklist delete label
  (scase (second words)
         (("help")
          (answer "blacklist list")
          (answer "blacklist add <label> url|title <regexp>")
          (answer "blacklist delete <label>"))
         (("add")
          (let* ((label        (third words))
                 (kind-string  (fourth words))
                 (regexp       (fifth words))
                 (kind         (scase kind-string
                                      (("url") :url)
                                      (("title") :title))))
            (unless (and (stringp label)
                         (member kind '(:url :title))
                         (stringp regexp))
              (answer "Invalid command."))
            (log-blacklist-change *requester-nick* :add (list label kind regexp))
            (add-blacklist-entry label kind regexp)))
         (("delete")
          (let ((label        (third words)))
            (unless (stringp label)
              (answer "Invalid command."))
            (let ((entry (find-blacklist-entry label)))
              (if entry
                  (progn
                    (log-blacklist-change *requester-nick* :delete entry)
                    (delete-blacklist-entry label))
                  (answer "No such entry ~S" label)))))
         (("list")
          (loop :for (label kind regexp) :in *blacklist*
                :do (answer "~12A ~8A ~A~%" label kind regexp)))
         (otherwise
          (answer "Invalid command."))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; cf. https://github.com/HackerNews/API

(defvar *period* 10 #|seconds|#
  "The minimum period for fetching new news from Hacker News.")
(defvar *last-story* nil
  "The id of the last story sent to the IRC channel.")

(declaim (notinline monitor-initialize monitor-hacker-news))

(defun monitor-initialize ()
  "Initialize the Hacker News monitor.
Resets the *LAST-STORY*."
  (unless (find '("application" . "json") *text-content-types*
                :test (function equalp))
    (push '("application" . "json") *text-content-types*))
  (setf *last-story* nil))

(defun compute-deadline (timeout)
  (+ (get-internal-real-time)
     (* timeout internal-time-units-per-second)))

(defun new-stories ()
  "Fetch and return the list of new stories from the HackerNews API
server."
  (multiple-value-bind (value status)
      (http-request "https://hacker-news.firebaseio.com/v0/newstories.json"
                    :connection-timeout 10
                    #+openmcl :deadline #+openmcl (compute-deadline 3))
    (when (= 200 status)
      (decode-json-from-string value))))

(defun story (id)
  "Fetch and return an a-list containing the data of the story
identified by number ID."
  (multiple-value-bind (value status)
      (http-request (format nil "https://hacker-news.firebaseio.com/v0/item/~A.json" id)
                    :connection-timeout 10
                    #+openmcl :deadline #+openmcl (compute-deadline 3))
    (when (= 200 status)
      (decode-json-from-string value))))

(defun get-new-stories ()
  "Return the list of the new stories IDs that haven't been sent to
the IRC server yet, in chronological order."
  (let ((news (new-stories)))
    (if *last-story*
         (reverse (subseq news 0 (or (position *last-story* news) 1)))
        (list (first news)))))

(defun hn-url (story-id)
  "Return the URL to the HackerNews story page for the given STORY-ID."
  (format nil "https://news.ycombinator.com/item?id=~A" story-id))

(defun story-id    (story) (aget story :id))
(defun story-title (story) (aget story :title))
(defun story-url   (story)
  (let ((url (aget story :url)))
    (when url
      (if (zerop (length url))
          (hn-url id)
          url))))

(defun format-story (story)
  "Returns a single line message containing the story title and the story URL,
extracted from the give STORY a-list."
  (let ((title  (story-title story))
        (url    (story-url   story))
        (id     (story-id    story)))
    (when (and title url)
      (format nil "~A <~A>" title url))))

(defun monitor-hacker-news (send)
  "Sends the new news message lines by calling the SEND function.
Updates the *LAST-STORY* ID."
  (dolist (id (get-new-stories))
    (let ((story (story id)))
      (unless (blacklistedp story)
        (let ((message (format-story story)))
          (when message
            (funcall send message)))))
    (setf *last-story* id)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (setf *nickname* "botihn-test" *channel* "#botihn-test")
(defun configure ()
  (setf *server*   (or (uiop:getenv "BOTIHN_SERVER")    *server*)
        *nickname* (or (uiop:getenv "BOTIHN_NICKNAME")  *nickname*)
        *channel*  (or (uiop:getenv "BOTIHN_CHANNEL")   *channel*)
        *botpass*  (or (uiop:getenv "BOTIHN_BOTPASS")   *botpass*)
        *connection-security* (let ((security (uiop:getenv "BOTIHN_SECURITY")))
                                (cond ((null security) *connection-security*)
                                      ((string-equal security "none") :none)
                                      (t :ssl)))
        *port*     (let ((port (uiop:getenv "BOTIHN_PORT")))
                     (if port
                         (parse-integer port :junk-allowed t)
                         (if (eq *connection-security* :ssl) 6697 6667)))
        *administrators* (let ((admins (uiop:getenv "BOTIHN_ADMINISTRATORS")))
                           (if admins
                               (split-sequence #\, admins :remove-empty-subseqs t)
                               *administrators*))
        *nickserv-password-file* (let ((file (uiop:getenv "BOTIHN_NICKSERV_PASSWORD_FILE")))
                                   (if file
                                       (pathname file)
                                       *nickserv-password-file*))))

(defun say (&rest args)
  (format t "~&~{~A~^ ~}~%" args)
  (force-output))

(defun answer (format-control &rest format-arguments)
  (let ((text (apply (function format) nil format-control format-arguments)))
    (say text)
    (privmsg *connection* *requester-nick* text)))

(defun eliza (words)
  (dolist (line (split-sequence #\newline (uiop:run-program "fortune" :output :string)
                                :remove-empty-subseqs t))
    (answer line)))


;;; NickServ ;;;

(defun administrator-p (nick)
  (member nick *administrators* :test (function string-equal)))

(defvar *nickserv-requester* nil
  "(NICK . TIME) of the last self-registry, so that NickServ's verdict
reaches whoever asked instead of only the log.")

(defparameter *nickserv-relay-seconds* 120)

(defun notice-hook (message)
  "Logs the notices of NickServ, and forwards them to whoever just asked
for a self-registry -- that is where NickServ says whether it worked.

Note that hooking this class at all stops cl-irc from reporting notices
as unhandled events, so without the SAY below they would go unrecorded."
  (let ((source (source message))
        (text   (or (second (arguments message)) ""))
        (requester *nickserv-requester*))
    (when (string-equal source nickserv:*nickserv*)
      (say (format nil "<~A> ~A" source text)))
    (when (and (string-equal source nickserv:*nickserv*)
               requester
               (< (- (get-universal-time) (cdr requester)) *nickserv-relay-seconds*)
               (plusp (length (string-trim " " text))))
      (let ((*requester-nick* (car requester)))
        (answer "<~A> ~A" source text))))
  t)

(defun tell-nickserv (text)
  (privmsg *connection* nickserv:*nickserv* text))

(defun nickserv-password ()
  (nickserv:load-password *nickserv-password-file*))

(defun identify-with-nickserv ()
  "Identifies with NickServ, when the bot registered itself earlier."
  (let ((password (nickserv-password)))
    (when password
      (say "Identifying with NickServ.")
      (tell-nickserv (nickserv:identify-message *nickname* password))
      ;; Let the service answer before we join: +r channels need it.
      (sleep 5))))

(defun self-registry (arguments)
  "Registers the bot's own nick with NickServ, on an administrator's order.
See the NICKSERV system for the exchange this is a step of."
  (if (not (administrator-p *requester-nick*))
      (answer "Only my administrators may do that.")
      (multiple-value-bind (action argument) (nickserv:parse-self-registry arguments)
        (case action
          ((:status)
           (answer (if (nickserv:password-present-p *nickserv-password-file*)
                       "I have a NickServ password, in ~A."
                       "I have no NickServ password yet (~A)")
                   *nickserv-password-file*))
          ((:forget)
           (answer (if (nickserv:forget-password *nickserv-password-file*)
                       "Forgotten; you can register me again."
                       "I had no password to forget.")))
          ((:verify)
           (setf *nickserv-requester* (cons *requester-nick* (get-universal-time)))
           (tell-nickserv (nickserv:verify-message *nickname* argument))
           (answer "Sent VERIFY to NickServ; watch its notices."))
          ((:register)
           (if (nickserv:password-present-p *nickserv-password-file*)
               ;; One shot: registering again would only fail, and would
               ;; overwrite the password we need to identify with.
               (answer "I am already registered (password in ~A). ~
                        Remove that file first if you really mean to redo it."
                       *nickserv-password-file*)
               (let ((password (nickserv:generate-password)))
                 ;; Store before sending: a password we sent but lost would
                 ;; leave the nick registered and us unable to identify.  If
                 ;; the service refuses the REGISTER, "self-registry forget"
                 ;; drops the password again.
                 (nickserv:save-password *nickserv-password-file* password)
                 (setf *nickserv-requester* (cons *requester-nick* (get-universal-time)))
                 (tell-nickserv (nickserv:register-message password argument))
                 (answer "Sent REGISTER to NickServ for ~A.  My password is in ~A.  ~
                          Send me: self-registry verify <key>  with the key from the mail."
                         argument *nickserv-password-file*))))
          (otherwise
           (answer "~A" (nickserv:self-registry-usage)))))))

(defun msg-hook (message)
  "Answers to PRIVMSG sent directly to this bot."
  (let ((arguments        (arguments message))
        (*requester-nick* (source message)))
    (say arguments)
    (when (string= *nickname* (first arguments))
      (let ((words (split-sequence #\space (second arguments) :remove-empty-subseqs t)))
        (scase (first words)
               (("help")
                (answer "Available commands: help version uptime sources blacklist self-registry")
                (answer "Type:  blacklist help   for help on blacklist command."))
               (("self-registry")
                (self-registry (rest words)))
               (("version")
                (answer "Version: ~A" *version*))
               (("uptime")
                (answer "~A" (substitute #\space #\newline
                                         (with-output-to-string (*standard-output*)
                                           (date) (uptime)))))
               (("reconnect")
                (if (string= (second words) *botpass*)
                    (progn (answer "Reconnecting…")
                           (reconnect))
                    (answer "I'm not in the mood.")))

               (("blacklist")
                (process-blacklist-command words))
               (("sources")
                (answer "I'm an IRC bot forwarding HackerNews news to ~A; ~
                          under AGPL3 license, my sources are available at <~A>."
                        *channel*
                        *sources-url*))
               (otherwise
                (eliza words))))))
  t)


(defun read-message-or-eof (connection)
  "Reads one IRC message from CONNECTION and dispatches it to the hooks,
like IRC:READ-MESSAGE, but signals END-OF-FILE once the server has
closed the connection.

cl-irc 0.9.2 IRC:READ-MESSAGE returns T at end of file: it only checks
OPEN-STREAM-P, and our end of the socket stays open after the server
hung up, so a loop on it spins at 100% CPU forever (seen when Libera
restarted its servers for a services upgrade)."
  (let ((stream (irc:network-stream connection)))
    (unless (and (streamp stream) (open-stream-p stream))
      (error 'end-of-file :stream stream))
    ;; The socket is blocking: READ-PROTOCOL-LINE returns NIL only at
    ;; end of file (an empty line is read as "").
    (let ((line (irc::read-protocol-line connection)))
      (unless line
        (error 'end-of-file :stream stream))
      (let ((message (handler-case (irc::create-irc-message line)
                       (irc:no-such-reply ()
                         (when irc::*unknown-reply-hook*
                           (funcall irc::*unknown-reply-hook* connection line))
                         nil))))
        (when (typep message 'irc:irc-message)
          (setf (irc:connection message) connection)
          (irc:irc-message-event connection message))
        t))))

(defvar *ignored-messages* 0
  "Consecutive messages READ-MESSAGE-IGNORING-JUNK could not parse.")

(defun read-message-ignoring-junk ()
  "READ-MESSAGE, but one unusable message is not a dead connection.

cl-irc 0.9.2 signals a plain error for every numeric reply it does not
know -- Libera's 900 RPL_LOGGEDIN, sent right after IDENTIFY, is one, as
parse-message.lisp passes 'no-such-reply as a format argument instead of
signalling it -- and letting that reach the retry loop makes the bot
reconnect every few seconds."
  (handler-case (progn (read-message-or-eof *connection*)
                       (setf *ignored-messages* 0))
    ((or stream-error end-of-file) (err) (error err))
    (error (err)
      (say (format nil "ignoring: ~A" err))
      ;; Unless it never stops: then the connection really is bad.
      (when (< 20 (incf *ignored-messages*))
        (error err)))))

(defun call-with-retry (delay thunk)
  "Calls THUNK repeatitively, reporting any error signaled,
and calling the DELAY-ing thunk between each."
  (loop
    (handler-case (funcall thunk)
      (error (err) (format *error-output* "~A~%" err)))
    (funcall delay)))

(defmacro with-retry (delay-expression &body body)
  "Evaluates BODY repeatitively, reporting any error signaled,
and evaluating DELAY-EXPRESSIONS between each iteration."
  `(call-with-retry (lambda () ,delay-expression)
                    (lambda () ,@body)))

(defun exit ()
  "Breaks the main loop and exit."
  (throw :gazongues nil))

(defun reconnect ()
  "Disconnect and reconnect to the IRC server."
  (throw :petites-gazongues nil))

(defparameter *allow-print-backtrace* t)
(defun print-backtrace (&optional (output *error-output*))
  #+ccl (when *allow-print-backtrace*
          (let ((*allow-print-backtrace* nil))
            (format output "~&~80,,,'-<~>~&~{~A~%~}~80,,,'-<~>~&"
                    (ccl::backtrace-as-list)))))

(defun main ()
  "The main program of the botihn IRC bot.
We connect and reconnect to the *SERVER* under the *NICKNAME*,
and join to the *CHANNEL* where HackerNews are published."
  (let ((*package* (load-time-value (find-package "COM.INFORMATIMAGO.SMALL-CL-PGMS.BOTIHN"))))
    (configure)
    (load-blacklist)
    (with-simple-restart (quit "Quit")
      (catch :gazongues
        (with-retry (sleep (+ 10 (random 30)))
          (with-simple-restart (reconnect "Reconnect")
            (catch :petites-gazongues
              (unwind-protect
                   (progn
                     (setf *connection* (connect :nickname *nickname* :server *server*
                                                 :port *port*
                                                 :connection-security *connection-security*))
                     (add-hook *connection* 'irc::irc-privmsg-message 'msg-hook)
                     (add-hook *connection* 'irc::irc-notice-message 'notice-hook)
                     (identify-with-nickserv)
                     (join *connection* *channel*)
                     (monitor-initialize)
                     (loop
                       :with next-time = (+ *period* (get-universal-time))
                       :for time = (get-universal-time)
                       :do (if (<= next-time time)
                               (progn
                                 (handler-bind
                                     ((error (lambda (err)
                                               (print-backtrace)
                                               (format *error-output* "~%~A~%" err))))
                                   (monitor-hacker-news (lambda (message) (privmsg *connection* *channel* message))))
                                 (incf next-time *period*))
                               (read-message-ignoring-junk))))
                (when *connection*
                  ;; The server may already have closed the connection.
                  (ignore-errors (quit *connection*))
                  (setf *connection* nil))))))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;; THE END ;;;;
