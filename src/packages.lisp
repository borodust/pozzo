(cl:defpackage #:pozzo
  (:use :cl :alexandria)
  (:import-from #:cffi-c-ref
                #:c-val
                #:c-ref)
  (:import-from #:%gdext.util
                #:defprotocallback
                #:get-protocallback
                #:funcall-prototype
                #:defcfunproto)
  (:import-from #:%godot.util
                #:bind-gdext-interface
                #:bind-godot-constants
                #:godot-string-to-lisp
                #:godot-extension-bind-name
                #:godot-extension-instantiable-p
                #:godot-extension-refcounted-p
                #:godot-extension-variant-kind)
  (:local-nicknames (#:a #:alexandria)
                    (#:cref #:cffi-c-ref)
                    (#:backtrace #:trivial-backtrace))
  (:export #:enter

           #:defpextension
           #:defpclass
           #:defpscript
           #:defpsignal
           #:defpmethod
           #:preturn
           #:preturn-with

           #:emit-signal
           #:unwrap

           #:c-with
           #:c-val
           #:c-ref

           #:initialize-variant-from-value
           #:release-variant
           #:symbol-string-name

           #:with-variant
           #:with-variants
           #:initialize-godot-string
           #:release-godot-string
           #:with-godot-string
           #:with-godot-strings
           #:initialize-godot-string-name
           #:release-godot-string-name
           #:with-godot-string-name
           #:with-godot-string-names

           #:memalloc
           #:memfree

           #:construct
           #:destruct
           #:initialize

           #:attach-script
           #:list-scripts
           #:script-name
           #:script-path
           #:script-base-type
           #:notice

           #:register-module
           #:make-module
           #:initialize-module
           #:release-module
           #:iterate-module

           #:class-string-name
           #:method-string-name
           #:symbol-string-name

           #:iterate-test-suite
           #:run-tests))


(cl:defpackage #:%%pozzo
  (:use))
