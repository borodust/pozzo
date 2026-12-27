(cl:in-package #:pozzo)

(declaim (special *exit-code*))


(defvar *repl-client-port* 9000)


(cffi:define-foreign-library
    (godot :search-path (list
                         (asdf:system-relative-pathname :pozzo "bin/")))
  (:linux "libgodot.so"))


(defprotocallback (level-init-func
                   %gdext:initialize-callback)
    (class-lib-ptr init-level)
  (shout "LibGodot: ~A" init-level)
  (initialize-root-extension-level class-lib-ptr init-level)
  (initialize-extensions init-level)
  (values))


(defprotocallback (level-deinit-func
                   %gdext:deinitialize-callback)
    (class-lib-ptr deinit-level)
  (deinitialize-root-extension-level class-lib-ptr deinit-level)
  (values))


(defun init-godot (class-lib-ptr init-record-ptr)
  (c-with ((godot-version %gdext:godot-version-2))
    (%gdext:get-godot-version2 (godot-version &))
    (format *standard-output* "~&Godot version: ~A.~A.~A"
            (godot-version :major)
            (godot-version :minor)
            (godot-version :patch)))

  (initialize-root-extension class-lib-ptr)

  (c-val ((init-record-ptr %gdext:initialization))
    (setf (init-record-ptr :minimum-initialization-level) :initialization-core
          (init-record-ptr :userdata) class-lib-ptr
          (init-record-ptr :initialize) (get-protocallback 'level-init-func)
          (init-record-ptr :deinitialize) (get-protocallback 'level-deinit-func))))


(defprotocallback (libgodot-init %gdext:initialization-function)
    (get-proc-addr-ptr class-lib-ptr init-record-ptr)
  (bind-gdext-interface get-proc-addr-ptr)
  (bind-godot-constants)
  (init-godot class-lib-ptr init-record-ptr)
  1)


(defun run-with-godot (instance)
  (start-pozzo instance)
  (unwind-protect
       (loop while (iterate-pozzo))
    (stop-pozzo)))


(defun run-with-godot-args (body args)
  (destructuring-bind (&key ((:path project-path))
                         executable
                         ((:main main-loop-class))
                         rendering-method
                         editor
                         ((:godot-arguments godot-args))
                         ((:user-arguments user-args))
                         dump-api
                         headless
                       &allow-other-keys)
      args
    (multiple-value-bind (godot-arg-path
                          godot-arg-main
                          godot-arg-projectless
                          godot-arg-rendering-method
                          godot-rest-args)
        (loop with godot-arg-path = nil
              with godot-arg-main = nil
              with godot-arg-projectless = nil
              with godot-arg-rendering-method = nil
              with rest-args = godot-args
              while rest-args
              for switch = (first rest-args)
              if (string= switch "--main-loop")
                do (setf godot-arg-main (second rest-args)
                         rest-args (cddr rest-args))
              else if (string= switch "--path")
                     do (setf godot-arg-path (second rest-args)
                              rest-args (cddr rest-args))
              else if (string= switch "--rendering-method")
                     do (setf godot-arg-rendering-method (second rest-args)
                              rest-args (cddr rest-args))
              else if (string= switch "--projectless")
                     do (setf godot-arg-projectless t
                              rest-args (cdr rest-args))
              else
                collect switch into godot-rest-args
                and do (setf rest-args (rest rest-args))
              finally (return (values godot-arg-path
                                      godot-arg-main
                                      godot-arg-projectless
                                      godot-arg-rendering-method
                                      godot-rest-args)))
      (let* ((project-path (or (and project-path (namestring project-path))
                               godot-arg-path))
             (main-loop (or (and main-loop-class (get-class-bind-name main-loop-class))
                            godot-arg-main))
             (exec-path (or (and executable
                                 (namestring executable))
                            (and project-path
                                 (namestring
                                  (fad:merge-pathnames-as-file (fad:pathname-as-directory project-path)
                                                               ".pozzo/pozzo.sh")))
                            (namestring (first (uiop:raw-command-line-arguments)))))
             (projectlessp (or (and main-loop (not project-path)) godot-arg-projectless))
             (rendering-method (or rendering-method godot-arg-rendering-method))
             (args (append
                    (list exec-path)
                    (when project-path
                      (list "--path" project-path))
                    (when main-loop
                      (list "--main-loop" main-loop))
                    (when editor
                      (list "-e"))
                    (when dump-api
                      (list "--dump-gdextension-interface" "--dump-gdextension-interface-json" "--dump-extension-api"))
                    (when headless
                      (list "--headless"))
                    (when projectlessp
                      (list "--projectless"))
                    (when rendering-method
                      (list "--rendering-method" rendering-method))
                    godot-rest-args
                    (list "--")
                    user-args))
             (foreign-args
               (loop for arg in args
                     collect (cffi:foreign-string-alloc arg :encoding :utf-8)))
             (argc (length args)))
        (unwind-protect
             (cffi-c-ref:c-with ((argv :pointer :count argc))
               (loop for foreign-arg in foreign-args
                     for i from 0
                     do (setf (argv i) foreign-arg))
               (funcall body argc (argv &)))
          (loop for foreign-arg in foreign-args
                do (cffi:foreign-string-free foreign-arg)))))))


(defmacro with-godot-args ((argc-var argv-var) arg-list &body body)
  `(run-with-godot-args
    (lambda (,argc-var ,argv-var) ,@body)
    ,arg-list))


(defun parse-option-keyword (value)
  (make-keyword (uiop:standard-case-symbol-name value)))


(defparameter *pozzo-command-line-opts*
  (unix-opts:make-options
   (list (list :name :system
               :description "ASDF system to load"
               :long "system"
               :arg-parser #'identity
               :meta-var "SYSTEM")
         (list :name :wait
               :description "Wait for Pozzo to exit"
               :long "wait")
         (list :name :repl-server
               :description "Start SWANK or SLYNK"
               :arg-parser #'parse-option-keyword
               :default :none
               :long "repl-server"))))


(defun run-main (&rest args &key &allow-other-keys)
  (when (pozzo-started-p)
    (error "Pozzo acts"))
  (with-godot-args (argc argv) args
    (let ((instance (with-foreign-signals-masked ()
                      (%libgodot:create-godot-instance argc argv
                                                       (get-protocallback 'libgodot-init)))))

      (unwind-protect
           (cond
             ((and (cffi:null-pointer-p instance)
                   (zerop (%libgodot:godot-exit-code)))
              ;; Godot runs headless subprocesses of itself to perform checks
              (warn "Godot exited successfully without instance"))
             ((cffi:null-pointer-p instance)
              (error "Failed to create Godot instance"))
             (t
              (unwind-protect
                   (run-with-godot instance)
                (stop-pozzo)
                (%libgodot:destroy-godot-instance instance))))
        (setf *exit-code* (%libgodot:godot-exit-code))))))


(defun get-pid ()
  "Return the process ID of the current Lisp process."
  #+sbcl (sb-unix:unix-getpid)
  #+ccl (ccl:getpid)
  #+ecl (ext:getpid)
  #+abcl (system:get-pid)
  #+clasp (si:getpid)
  #+clisp (os:process-id)
  #+allegro (excl:getpid)
  #+lispworks (system::getpid)
  #+scl (unix:unix-getpid)
  #-(or sbcl ccl ecl abcl clasp clisp allegro lispworks scl)
  (error "GET-PID not implemented for this Lisp implementation."))


(defmacro with-repl-client-stream ((stream-var) &body body)
  (a:with-gensyms (sock)
    `(handler-case
         (usocket:with-client-socket (,sock ,stream-var #(127 0 0 1) *repl-client-port*
                                            :timeout 3)
           (let ((*print-case* :downcase))
             ,@body
             (terpri stream))
           (finish-output stream))
       (serious-condition (c) (shout "REPL client request failed: ~A" c)))))


(defun request-repl-server-registration (repl-server-kind port)
  (with-repl-client-stream (stream)
    (prin1 `(:kind :register
             :repl-server ,repl-server-kind
             :port ,port
             :comment ,(format nil "PID ~A" (get-pid)))
           stream)))


(defun request-repl-server-removal (port)
  (with-repl-client-stream (stream)
    (prin1 `(:kind :remove
             :port ,port)
           stream)))


(defmacro with-repl-server ((&key type client-port) &body body)
  (a:with-gensyms (port)
    (a:once-only (type)
      `(let ((*repl-client-port* ,(or client-port 9000))
             (,port (ecase ,type
                      (:swank (swank:create-server :port 0 :dont-close t))
                      (:slynk (slynk:create-server :port 0 :dont-close t))
                      (:none nil))))
         (declare (ignorable ,port))
         (unwind-protect
              (progn
                (case ,type
                  (:swank (request-repl-server-registration :swank ,port))
                  (:slynk (request-repl-server-registration :slynk ,port)))
                ,@body)
           (unless (eq ,type :none)
             (request-repl-server-removal ,port))
           (case ,type
             (:swank (swank:stop-server ,port))
             (:slynk (slynk:stop-server ,port))))))))


(defun parse-command-line-arguments (command-line-arguments)
  (loop with arg-target = :user
        for arg in command-line-arguments
        if (a:starts-with #\+ arg)
          do (a:eswitch (arg :test #'string=)
               ("+user" (setf arg-target :user))
               ("+pozzo" (setf arg-target :pozzo))
               ("+godot" (setf arg-target :godot)))
        else if (eq arg-target :user)
               collect arg into user-args
        else if (eq arg-target :pozzo)
               collect arg into pozzo-args
        else if (eq arg-target :godot)
               collect arg into godot-args
        finally (return (values pozzo-args godot-args user-args))))


(defun enter (&rest args
              &key path editor main (blocking nil) dump-api headless on-exit executable
                (command-line-arguments (uiop:command-line-arguments))
              &allow-other-keys)
  (declare (ignore path editor main dump-api headless executable))
  (when (enteredp *pozzo*)
    (error "Pozzo has entered. Restart the image"))
  (notice-enter *pozzo*)
  (multiple-value-bind (pozzo-args godot-args user-args)
      (parse-command-line-arguments command-line-arguments)
    (let ((pozzo-args (unix-opts:get-opts pozzo-args *pozzo-command-line-opts*)))
      (a:when-let ((system (getf pozzo-args :system)))
        (asdf:load-system system :verbose t))
      (flet ((%main ()
               (shout-errors
                 (float-features:with-float-traps-masked t
                   (let* ((libgodot-desc (or (uiop:getenv "POZZO_LIBGODOT") 'godot))
                          (libgodot (cffi:load-foreign-library libgodot-desc))
                          (*exit-code* 1)
                          (repl-client-port (getf pozzo-args :repl-client-port
                                                  (or (when-let (port
                                                                 (uiop:getenv "POZZO_REPL_CLIENT_PORT"))
                                                        (parse-integer port))
                                                      *repl-client-port*))))
                     (unwind-protect
                          (with-repl-server (:type (getf pozzo-args :repl-server)
                                             :client-port repl-client-port)
                            (apply #'run-main (list* :user-arguments user-args
                                                     :godot-arguments godot-args
                                                     (append args pozzo-args))))
                       (cffi:close-foreign-library libgodot)
                       (warn "Pozzo exited. To reenter you have to restart the lisp image")
                       (when on-exit
                         (funcall on-exit *exit-code*))))))))
        (trivial-main-thread:call-in-main-thread #'%main
                                                 :blocking (or blocking
                                                               (getf pozzo-args :wait))))))
  (values))
