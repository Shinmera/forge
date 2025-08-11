(asdf:defsystem forge-module-lisp
  :version "1.0.0"
  :license "zlib"
  :author "Yukari Hafner <shinmera@tymoon.eu>"
  :maintainer "Yukari Hafner <shinmera@tymoon.eu>"
  :description ""
  :homepage "https://shinmera.com/docs/forge"
  :bug-tracker "https://shinmera.com/project/forge/issues"
  :source-control (:git "https://shinmera.com/project/forge.git")
  :serial T
  :components ((:file "package")
               (:file "lisp"))
  :depends-on (:forge
               :stealth-mixin))
