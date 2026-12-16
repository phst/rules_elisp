;;; Directory Local Variables            -*- no-byte-compile: t -*-
;;; For more information see (info "(emacs) Directory Variables")

((nil . ((fill-column . 80)))
 (c++-mode . ((page-delimiter . "^///")
              (mode . subword)))
 (c-mode . ((page-delimiter . "^///")
            (mode . subword)))
 (js-json-mode . ((js-indent-level . 2)))
 ("elisp/proto/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../../" "../../bazel-bin/"
                                                                              "../../bazel-bin/external/protobuf+/src/")))))
 ("elisp/runfiles/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../../")))))
 ("examples/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../" "./" "ext/" "../bazel-bin/"
                                                                           "../bazel-bin/external/protobuf+/src/")))))
 ("tests/integration/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../../")))))
 ("tests/integration/pkg/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../../../")))))
 ("tests/proto/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../../" "../../bazel-bin/"
                                                                              "../../bazel-bin/external/protobuf+/src/")))))
 ("tests/runfiles/" . ((emacs-lisp-mode . ((elisp-flymake-byte-compile-load-path "../../"))))))
