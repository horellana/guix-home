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
;;;   4. si su manifest.scm cambió el commit de claude-code.el, cámbialo
;;;      también en `emacs-claude-code-pinned'.
;;;
;;; Necesita claude-code.el en un commit concreto de stevemolitor: el
;;; `emacs-claude-code' 0.10.1 de Guix empaqueta otro código, sin la API que
;;; usa (claude-code-program-switches, claude-code-event-hook).  Por eso va
;;; `emacs-claude-code-pinned' aquí, copiado del manifest.scm de upstream.
;;;
;;; El script bin/claude-manager-hook se instala junto a los .el: el paquete
;;; lo busca relativo a su propio directorio.  En runtime usa claude, jq,
;;; emacsclient, base64 y timeout del exec-path; jq va propagado.

(define-module (my-packages claude-manager)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix build-system emacs)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu packages web))

(define-public emacs-claude-code-pinned
  (let ((commit "03199df8b3a1e9cd4857f0851f7a912ba524aff3")
        (revision "0"))
    (package
      (name "emacs-claude-code-pinned")
      (version (git-version "0.4.5" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/stevemolitor/claude-code.el")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1yd5h2zb47nc4s9fdx48nv3l346qxidc537af33hj4mqidc6n0p5"))))
      (build-system emacs-build-system)
      (arguments (list #:tests? #f))
      (propagated-inputs (list emacs-transient emacs-eat emacs-inheritenv))
      (home-page "https://github.com/stevemolitor/claude-code.el")
      (synopsis "Integración de Claude Code en Emacs")
      (description "Corre la CLI de Claude Code en un buffer de terminal de Emacs.")
      (license license:asl2.0))))

(define-public emacs-claude-manager
  (let ((commit "b46fe85cef237d984de84ffe2ed93e00af3b3f80")
        (revision "1"))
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
          (base32 "0zdsc33w93il4ng3vk3z70qwnid42rps57lpnwmhwvgfmcsbiqk6"))))
      (build-system emacs-build-system)
      (arguments
       (list
        ;; Los tests necesitan ssh, nc y procesos reales: se corren upstream
        ;; con su manifest.scm, no en el build.
        #:tests? #f
        #:include #~(cons "^bin/" %default-include)))
      (propagated-inputs
       (list emacs-claude-code-pinned emacs-eat emacs-transient jq))
      (home-page "https://github.com/horellana/emacs-claude-manager")
      (synopsis "Panel de sesiones de Claude Code lanzadas desde Emacs")
      (description
       "@code{claude-manager} lista las sesiones de Claude Code lanzadas desde
Emacs, ordenadas por cuánto necesitan atención (permiso, terminó, trabajando),
y permite crearlas, retomarlas y terminarlas, también en hosts remotos por SSH.")
      ;; Upstream no trae fichero LICENSE ni cabeceras de licencia.
      (license (license:non-copyleft
                "https://github.com/horellana/emacs-claude-manager")))))
