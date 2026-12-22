;;; Paquete Guix para Claude Code (binario nativo Bun distribuido en npm).
;;;
;;; Vive en guix-packages/my-packages/ de este mismo repo, que es el directorio
;;; que `home-config.scm` añade con add-to-load-path.  No hay copia en $HOME.
;;;
;;; NOTA: el binario lo compila Bun y `patchelf` lo rompe (segfault), porque al
;;; reescribir el ELF se invalidan offsets que Bun lleva grabados.  Por eso no
;;; se usa patchelf: solo se sobrescriben IN SITU los 27 bytes del PT_INTERP
;;; (/lib64/ld-linux-x86-64.so.2, que en Guix no existe) con
;;; %claude-code-interpreter, una ruta igual de corta o más que home-config.scm
;;; enlaza al ld.so de glibc.  Ningún offset se mueve.
;;;
;;; Por qué no lanzarlo con `ld.so --library-path ... claude`: entonces
;;; /proc/self/exe (process.execPath) es ld.so, y Claude Code genera en el
;;; snapshot de shell funciones grep/find que hacen `exec -a ugrep <ld.so> -G
;;; ...`, que fallan siempre.  Ejecutado directamente, execPath es el binario.
;;;
;;; Para actualizar de versión:
;;;   1. cambia (version ...).
;;;   2. obtén el nuevo hash:
;;;        guix download "https://registry.npmjs.org/@anthropic-ai/claude-code-linux-x64/-/claude-code-linux-x64-<VERSION>.tgz"
;;;   3. pega el base32 que imprime en (sha256 (base32 ...)).

(define-module (my-packages claude-code)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix build-system copy)
  #:use-module ((nonguix licenses) #:prefix license:)
  #:use-module (gnu packages base)     ;glibc
  #:use-module (gnu packages bash)     ;bash-minimal (wrapper)
  #:use-module (gnu packages gnome)    ;libsecret (dlopen: keyring)
  #:use-module (gnu packages linux)    ;alsa-lib (dlopen: libasound)
  #:use-module (gnu packages python)   ;python3 (hooks de plugins, p.ej. governor)
  #:use-module (gnu packages version-control) ;github-cli (gh)
  #:use-module (gnu packages virtualization)  ;bubblewrap (sandbox de Bash)
  #:use-module (gnu packages networking)      ;socat (proxy del sandbox)
  #:use-module (gnu packages node)            ;node/npx (servidores MCP)
  #:use-module (gnu packages build-tools))    ;uv/uvx (servidores MCP)

;; Ruta del intérprete ELF que se graba en el binario.  Tiene que caber en el
;; PT_INTERP original (27 bytes) y existir: home-config.scm crea el enlace
;; ~/.local/ld.so -> glibc/lib/ld-linux-x86-64.so.2.
(define-public %claude-code-interpreter "/home/hector/.local/ld.so")

(define-public claude-code
  (package
    (name "claude-code")
    (version "2.1.355")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://registry.npmjs.org/@anthropic-ai/claude-code-linux-x64/-/"
             "claude-code-linux-x64-" version ".tgz"))
       (sha256
        (base32 "07w35xilf6a4m3mkxn5q18cc1kc5l4yfq9bkz6iwdwkl3cd945xi"))))
    (build-system copy-build-system)
    (arguments
     `(#:install-plan '(("claude" "libexec/claude"))
       #:modules ((guix build copy-build-system)
                  (guix build utils)
                  (rnrs bytevectors)
                  (rnrs io ports))
       ;; Solo se toca el PT_INTERP (ver nota arriba): nada de strip ni de
       ;; validar/parchear RUNPATH; las bibliotecas las da LD_LIBRARY_PATH.
       #:phases
       (modify-phases %standard-phases
         (delete 'strip)
         (delete 'validate-runpath)
         (delete 'make-dynamic-linker-cache)
         (add-after 'install 'set-interpreter
           ;; Sobrescribe el texto del PT_INTERP sin cambiar su tamaño ni
           ;; ningún offset; falla si el binario no trae el intérprete esperado.
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((real (string-append (assoc-ref outputs "out")
                                         "/libexec/claude"))
                    (old  (string->utf8 "/lib64/ld-linux-x86-64.so.2"))
                    (new  (string->utf8 ,%claude-code-interpreter))
                    (port (begin (make-file-writable real)
                                 (open-file real "r+b")))
                    (u16  (lambda (bv i) (bytevector-u16-ref bv i (endianness little))))
                    (u32  (lambda (bv i) (bytevector-u32-ref bv i (endianness little))))
                    (u64  (lambda (bv i) (bytevector-u64-ref bv i (endianness little))))
                    (hdr  (get-bytevector-n port 64))
                    (phoff (u64 hdr #x20))
                    (phent (u16 hdr #x36))
                    (phnum (u16 hdr #x38)))
               (let loop ((i 0))
                 (when (= i phnum)
                   (error "claude: sin PT_INTERP" real))
                 (seek port (+ phoff (* i phent)) SEEK_SET)
                 (let ((ph (get-bytevector-n port phent)))
                   (if (= (u32 ph 0) 3)          ;PT_INTERP
                       (let* ((off  (u64 ph 8))
                              (size (u64 ph 32))
                              (cur  (begin (seek port off SEEK_SET)
                                           (get-bytevector-n port size)))
                              (want (make-bytevector size 0))
                              (pad  (make-bytevector size 0)))
                         (bytevector-copy! old 0 want 0 (bytevector-length old))
                         (unless (bytevector=? cur want)
                           (error "claude: PT_INTERP inesperado" (utf8->string cur)))
                         (unless (< (bytevector-length new) size)
                           (error "claude: intérprete demasiado largo"
                                  ,%claude-code-interpreter))
                         (bytevector-copy! new 0 pad 0 (bytevector-length new))
                         (seek port off SEEK_SET)
                         (put-bytevector port pad))
                       (loop (+ i 1)))))
               (close-port port)
               #t)))
         (add-after 'set-interpreter 'wrap
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let* ((out     (assoc-ref outputs "out"))
                    (real    (string-append out "/libexec/claude"))
                    (bin     (string-append out "/bin/claude"))
                    (bash    (assoc-ref inputs "bash-minimal"))
                    ;; Herramientas que Claude Code lanza por su cuenta, por
                    ;; delante del PATH heredado.
                    (path    (string-join
                              (map (lambda (name)
                                     (string-append (assoc-ref inputs name) "/bin"))
                                   '("python" "github-cli" "bubblewrap"
                                     "socat" "node" "uv"))
                              ":"))
                    (glibc   (assoc-ref inputs "glibc"))
                    (libpath (string-append
                              glibc                            "/lib:"
                              (assoc-ref inputs "libsecret")   "/lib:"
                              (assoc-ref inputs "alsa-lib")    "/lib")))
               (mkdir-p (string-append out "/bin"))
               (call-with-output-file bin
                 (lambda (port)
                   (format port "#!~a/bin/bash
export LD_LIBRARY_PATH=\"~a${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"
export PATH=\"~a${PATH:+:$PATH}\"
exec ~a \"$@\"~%"
                           bash libpath path real)))
               (chmod bin #o555)
               #t))))))
    (inputs
     `(("bash-minimal" ,bash-minimal)
       ("glibc"        ,glibc)
       ("libsecret"    ,libsecret)
       ("alsa-lib"     ,alsa-lib)
       ("python"       ,python)
       ("github-cli"   ,github-cli)
       ("bubblewrap"   ,bubblewrap)
       ("socat"        ,socat)
       ("node"         ,node)
       ("uv"           ,uv)))
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/anthropics/claude-code")
    (synopsis "Anthropic's agentic coding tool (binario nativo)")
    (description
     "Claude Code es la CLI oficial de Anthropic para programación agéntica.
Este paquete instala el binario nativo precompilado (Bun) para Linux x86_64 que
se distribuye en npm.  Solo se reescribe in situ su intérprete ELF (patchelf lo
corrompe) y se lanza con un wrapper que fija LD_LIBRARY_PATH.")
    (license (license:nonfree
              "https://www.anthropic.com/legal/commercial-terms"))))
