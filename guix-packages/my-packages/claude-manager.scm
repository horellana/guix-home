;;; Paquete Guix para claude-manager (panel de sesiones de Claude Code en Emacs).
;;;
;;; Upstream: https://github.com/horellana/emacs-claude-manager.  No tiene
;;; tags, así que va como snapshot (git-version) de `main'.  Para actualizar:
;;;   1. mira el commit nuevo:
;;;        git ls-remote https://github.com/horellana/emacs-claude-manager HEAD
;;;   2. cambia `commit', sube `revision' en 1.
;;;   3. recalcula el hash:
;;;        git clone https://github.com/horellana/emacs-claude-manager pkg
;;;        cd pkg && git checkout <commit> && guix hash -rx .
;;;   4. revisa `Package-Requires' en claude-manager.el por si cambian las
;;;      dependencias de Emacs.
;;;
;;; Desde b9a01b8 corre las sesiones en su propia terminal sobre eat; ya no
;;; usa claude-code.el.
;;;
;;; El script bin/claude-manager-hook se instala junto a los .el: el paquete
;;; lo busca relativo a su propio directorio.  En runtime usa claude, jq,
;;; timeout y un nc con sockets Unix (-U) del exec-path; jq y netcat-openbsd
;;; van propagados.  Desde cede316 los eventos van por un canal privado y ya
;;; no usa emacsclient, base64 ni el servidor de Emacs.

(define-module (my-packages claude-manager)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix build-system emacs)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu packages web))

(define-public emacs-claude-manager
  (let ((commit "096c9e89aad60f47b5e396d826dcfcbbe47d7676")
        (revision "11"))
    (package
      (name "emacs-claude-manager")
      (version (git-version "0.1.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/horellana/emacs-claude-manager")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0my1cjdw3qqrx3zpxc3762vxgs6j8knllgdnb0vjphii4v7n13bv"))))
      (build-system emacs-build-system)
      (arguments
       (list
        ;; Los tests necesitan ssh, nc y procesos reales: se corren upstream
        ;; con su manifest.scm, no en el build.
        #:tests? #f
        #:include #~(cons "^bin/" %default-include)))
      (propagated-inputs
       (list emacs-eat emacs-transient jq netcat-openbsd))
      (home-page "https://github.com/horellana/emacs-claude-manager")
      (synopsis "Panel de sesiones de Claude Code lanzadas desde Emacs")
      (description
       "@code{claude-manager} lista las sesiones de Claude Code lanzadas desde
Emacs, ordenadas por cuánto necesitan atención (permiso, terminó, trabajando),
y permite crearlas, retomarlas y terminarlas, también en hosts remotos por SSH.")
      ;; Upstream no trae fichero LICENSE ni cabeceras de licencia.
      (license (license:non-copyleft
                "https://github.com/horellana/emacs-claude-manager")))))
