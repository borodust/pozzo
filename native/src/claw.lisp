(cl:defpackage :pozzo.native
  (:use :cl))
(cl:in-package :pozzo.native)

(claw:defwrapper (:pozzo-native
                  (:system :pozzo/native/wrapper)
                  (:headers "signal.h")
                  (:targets ((:and :x86-64 :linux) "x86_64-pc-linux-gnu")
                            ;; ((:and :aarch64 :android) "aarch64-linux-android")
                            ;; ((:and :x86-64 :windows) "x86_64-w64-mingw32")
                            )
                  (:persistent t
                   :bindings-path "bindings/"
                   :depends-on (:claw-utils))
                  (:include-definitions "^pthread_sigmask"
                                        ;; pthread and signals
                                        "^SIG"
                                        "^sigset_t"
                                        "^sigemptyset"
                                        "^sigaddset"))
  :in-package :%pozzo.native
  :trim-enum-prefix t
  :recognize-bitfields t
  :recognize-strings t
  :override-types ((:string claw-utils:claw-string)
                   (:pointer claw-utils:claw-pointer)))
