;; Los módulos propios ((my-packages ...), (my-scripts ...)) viven en
;; guix-packages/ dentro de este mismo repo, así que la ruta se deriva del
;; fichero: no hay copia que sincronizar en $HOME ni ruta absoluta que romper
;; si el repo se mueve.
(add-to-load-path
 (string-append (dirname (canonicalize-path (current-filename))) "/guix-packages"))

(use-modules
 (srfi srfi-1)

 (gnu home)
 (guix channels)
 (guix download)

 (gnu services)
 (gnu home services)
 (gnu home services ssh)
 (gnu home services guix)
 (gnu home services gnupg)
 (gnu home services shells)
 (gnu home services desktop)
 (gnu home services shepherd)
 
 (gnu packages bash)
 (gnu packages virtualization)
 (gnu packages base)
 (gnu packages emacs)
 (gnu packages emacs-xyz)
 (gnu packages shellutils)
 (gnu packages gnuzilla)
 (gnu packages web-browsers)
 (gnu packages screen)
 (gnu packages terminals)
 (gnu packages vim)
 (gnu packages admin)
 (gnu packages tmux)
 (gnu packages gnome)
 (gnu packages gnome-xyz)
 (gnu packages polkit)
 (gnu packages compression)
 (gnu packages curl)
 (gnu packages version-control)
 (gnu packages ssh)
 (gnu packages image-viewers)
 (gnu packages pulseaudio)
 (gnu packages networking)
 (gnu packages bittorrent)
 (gnu packages rsync)
 (gnu packages video)
 (guix gexp)
 (guix transformations)
 (guix inferior)
 
 (gnu packages window-management)
 (gnu packages xdisorg)      
 (gnu packages fonts)

 (gnu packages image)      
 (gnu packages music)      
 (gnu packages linux)      

 (gnu packages gl)

 (gnu packages qt)
 (gnu packages uml)
 (gnu packages web)
 (gnu packages python)
 (gnu packages file)
 (gnu packages gnupg)
 (gnu packages tree-sitter)
 (gnu packages password-utils)
 (gnu packages rust-apps)
 (gnu packages pdf)

 (gnu packages man)
 (gnu packages glib)
 (gnu packages freedesktop)
 (gnu packages emulators)
 (gnu packages java)
 
 (nongnu packages mozilla)
 (nongnu packages chrome)
 (nongnu packages gradle)

 (my-packages claude-code)
 (my-packages claude-tmux-integrations)
 (my-packages openspec)
 (my-packages kotlin-lsp)
 (my-packages kotlin-ts-mode)
 (my-packages claude-manager)
 (my-packages emacs-pgtk-damage)
 (my-scripts set-wallpaper)

 (guix packages)
 (guix build-system pyproject)
 (guix build-system copy)
 ((guix licenses) #:prefix license:)
 (gnu packages check)
 (gnu packages python-web)
 (gnu packages python-xyz)
 (gnu packages machine-learning)
 (gnu packages python-build)

 (gnu services mcron)
 (gnu home services mcron))

;; Compilación nativa en el build: emacs-build-system compila a .eln si el
;; Emacs con el que construye lo soporta, pero por defecto usa emacs-minimal,
;; que no.  Con emacs-pgtk-damage cada paquete trae sus .eln en
;; lib/emacs/native-site-lisp (EMACSNATIVELOADPATH), así que se generan en el
;; reconfigure, se versionan con el paquete y `guix gc' limpia los viejos.
;; Coste: no hay substitutos de estas variantes, se compilan en local y se
;; recompilan cuando cambia el paquete, emacs-pgtk o su parche.  Lo que no venga
;; del store lo compila al vuelo native-comp-jit-compilation (early-init.el).
;;
;; Tiene que ser el mismo Emacs que se instala abajo: el parche cambia
;; comp-native-version-dir, y los .eln compilados con el emacs-pgtk original no
;; se cargan.  Por eso no sirve `with-input', que busca el paquete por nombre y
;; daría el de Guix, sin parche.
(define emacs-native-comp
  (compose
   ;; Con emacs-pgtk el test preserve-stacktrace de el-mock (dependencia de
   ;; dumb-jump) falla.
   (options->transformation '((without-tests . "emacs-el-mock")))
   (package-input-rewriting/spec
    `(("emacs-minimal" . ,(const emacs-pgtk-damage))))))

(define my-emacs-packages
  (map emacs-native-comp
  (list
   ;; emacs-pgtk con un parche que redibuja solo lo que cambió (menos CPU en
   ;; Wayland).  Qué revisar tras cada Emacs nuevo, qué hacer si el parche se
   ;; rompe y cuándo quitarlo: guix-packages/my-packages/emacs-pgtk-damage.scm.
   emacs-pgtk-damage
   emacs-use-package
   emacs-dumb-jump
   emacs-doom-themes
   emacs-doom-modeline
   emacs-all-the-icons
   emacs-almost-mono-themes
   emacs-tao-theme
   emacs-ef-themes
   emacs-vertico
   emacs-orderless
   emacs-marginalia
   emacs-consult
   emacs-embark
   emacs-corfu
   emacs-org-roam
   emacs-consult-org-roam
   emacs-org-journal
   emacs-magit
   emacs-flymake-flycheck
   emacs-eldoc-box
   emacs-smartparens
   emacs-yasnippet
   emacs-yasnippet-snippets
   emacs-plantuml-mode
   emacs-kotlin-ts-mode
   emacs-jsdoc
   emacs-evil
   emacs-evil-smartparens
   emacs-evil-leader
   emacs-evil-commentary
   emacs-evil-org
   emacs-envrc
   ;; Panel de sesiones de Claude Code (terminal propia sobre eat).
   emacs-claude-manager

   ;; Guix development
   emacs-guix
   emacs-flycheck-guile
   emacs-geiser
   emacs-geiser-guile

   emacs-direnv
   
   ;; Treesitter Grammars
   tree-sitter-yaml
   tree-sitter-python
   tree-sitter-go
   tree-sitter-javascript
   tree-sitter-typescript
   tree-sitter-json
   tree-sitter-bash
   tree-sitter-rust
   ;; master, no el 0.3.8 de Guix: las queries de kotlin-ts-mode no casan
   ;; con el tag y Emacs desactiva el resaltado de cadenas y constantes.
   tree-sitter-kotlin-next)))

(define my-font-packages
  (list font-awesome
	font-dejavu             
	font-google-noto
	font-cica
	font-google-noto-sans-cjk
	font-google-noto-serif-cjk
	font-google-noto-emoji
	;; Iconos de doom-modeline (nerd-icons usa "Symbols Nerd Font Mono").
	font-nerd-symbols))

(define my-dev-packages
  (list gnu-make
	man-pages
	man-pages-posix
	direnv
	claude-code
	openspec
	git

	;; Kotlin: el LSP arranca con su propia JVM, pero openjdk:jdk y gradle
	;; hacen falta para compilar y para que el servidor importe el proyecto.
	kotlin-lsp
	gradle
	(list openjdk "jdk")))

(define my-utils-packages
  (list
   rsync
   modprobed-db
   qemu
   p7zip
   rtorrent
   nautilus
   imv
   ripgrep
   jq
   pavucontrol
   strace
   file
   vim
   tmux
   htop  
   curl
   git
   openssh
   zathura
   zathura-pdf-mupdf
   unzip
   random-wallpaper
   (list transmission "gui")))

(define my-wm-packages
  (list
   sway
   kanshi
   swaylock
   swayidle
   sway-audio-idle-inhibit
   waybar      
   wofi
   wl-clipboard
   foot
   grim
   mako))

(define my-icons-packages
  (list
   hicolor-icon-theme
   adwaita-icon-theme
   flat-remix-icon-theme))

;; Fija los valores por defecto de GSettings (no hay dconf): el hook glib-schemas
;; del perfil compila este .override junto a gsettings-desktop-schemas.
(define gtk-theme-gsettings-override
  (package
    (name "gtk-theme-gsettings-override")
    (version "0.1.0")
    (source (local-file "gtk/99_gtk-theme.gschema.override"))
    (build-system copy-build-system)
    (arguments
     (list #:install-plan
           #~'(("99_gtk-theme.gschema.override" "share/glib-2.0/schemas/"))))
    (home-page #f)
    (synopsis "Tema GTK por defecto en GSettings")
    (description "Override de esquema que fija org.gnome.desktop.interface.")
    (license license:gpl3+)))

(define my-other-packages
  (list
   vlc

   xeyes
   google-chrome-stable

   mesa 
   pipewire
   wireplumber
   
   playerctl     
   brightnessctl 
   
   polkit-gnome
   network-manager-applet
   blueman
   gnome-themes-extra
   flat-remix-gtk-theme
   gtk-theme-gsettings-override
   gsettings-desktop-schemas
   
   gnupg
   password-store
   pinentry-gnome3))

(define my-xdg-packages
  (list dbus
	xdg-desktop-portal
	xdg-desktop-portal-wlr
	xdg-desktop-portal-gtk
	slurp))

(define my-games-packages
  (list bsnes))

(define guix-emacs-config
  (mixed-text-file "guix-config.el"
		   ;; Emacs 30 avisa si falta la cookie de lexical-binding.
		   ";; -*- lexical-binding: t; -*-\n"
		   ";; This file is generated by Guix. Do not edit.\n"
		   
		   ;; Disable 'ensure' because we cannot write to the store
		   "(setq use-package-always-ensure nil)\n"
		   
		   ;; Define the path to PlantUML Jar (Magic happens here!)
		   "(defvar guix-plantuml-jar-path \"" 
		   (file-append plantuml "/share/java/plantuml.jar") 
		   "\")\n"))

;; Carpetas y base de datos de wallpapers. El inbox y los rechazados van al lado
;; de ~/images/wallpapers, no dentro: random-wallpaper la recorre entera.
(define wallpapers-approved-dir
  (string-append (getenv "HOME") "/images/wallpapers/4k"))
(define wallpapers-inbox-dir
  (string-append (getenv "HOME") "/images/wallpapers-inbox"))
(define wallpapers-rejected-dir
  (string-append (getenv "HOME") "/images/wallpapers-rejected"))
(define wallpapers-db
  (string-append (getenv "HOME") "/.local/share/wallpapers/wallpapers.db"))

;; Vectores para el clasificador de preferencias. Archivos temporales de cálculo:
;; borrarlos solo cuesta recalcularlos.
(define wallpapers-embeddings-cache
  (string-append (getenv "HOME") "/.cache/wallpapers/embeddings.npz"))

;; Codificador de imágenes SigLIP 2 (Apache 2.0). La URL lleva el commit: fija la
;; versión. Si cambia, los vectores en caché se descartan y se recalculan solos.
(define wallpapers-model
  (origin
    (method url-fetch)
    (uri (string-append
          "https://huggingface.co/onnx-community/siglip2-base-patch16-224-ONNX"
          "/resolve/dedd1e35000301332db9d8d769b3c0f9d5af72ad"
          "/onnx/vision_model.onnx"))
    (file-name "siglip2-base-patch16-224-vision.onnx")
    (sha256
     (base32 "1bdwcfqn58mydkr8m3kadas37816dfyi4nfcx72aghs084zkwmy0"))))

;; Descargador de wallpapers: la fuente vive en este mismo repo, así que
;; `local-file' evita mantener una copia sincronizada en ~/guix-packages.
;; pyproject-build-system envuelve bin/wallpaper-downloader con GUIX_PYTHONPATH,
;; de modo que arrastra su propio `requests' sin depender del profile.
(define wallpaper-downloader
  (package
    (name "wallpaper-downloader")
    (version "0.1.0")
    (source (local-file "scripts/wallpaper-downloader" #:recursive? #t
                        #:select? (lambda (file stat)
                                    (not (member (basename file)
                                                 '("test_output" ".direnv"
                                                   ".pytest_cache" ".ruff_cache"
                                                   "__pycache__"))))))
    (build-system pyproject-build-system)
    (propagated-inputs (list python-requests
                             ;; solo para wallpaper-classify
                             python-numpy
                             python-pillow
                             python-scikit-learn
                             onnxruntime
                             (list onnxruntime "python")))
    (native-inputs (list python-setuptools python-wheel python-pytest))
    (home-page "https://wallhaven.cc")
    (synopsis "Descarga wallpapers 4K desde la API de Wallhaven")
    (description "Cliente de línea de comandos que descarga wallpapers desde la
API de Wallhaven a un directorio local, omitiendo los que ya existen.")
    (license license:gpl3+)))

;; Línea de comandos de una descarga; OPTIONS dice qué buscar y cuánto.
(define (wallpaper-download-command options)
  #~(string-append
     ;; con Wallhaven caído, los reintentos no deben solaparse con la hora siguiente
     #$(file-append coreutils "/bin/timeout") " 45m "
     #$(file-append wallpaper-downloader "/bin/wallpaper-downloader")
     " " #$options
     ;; una petición por combinación de consulta y color: negro y gris oscuro de la
     ;; paleta de Wallhaven, y otros oscuros (azul, verde, marrón y rojo)
     " --color 000000 --color 424153"
     " --color 333399 --color 336600 --color 663300 --color 660000"
     ;; los mejores del último año; lo ya descargado se omite
     " --sorting toplist --top-range 1y"
     ;; al inbox: pasan a la rotación con un voto o si las aprueba el clasificador
     " --output-path " #$wallpapers-inbox-dir
     ;; la base recuerda lo ya visto para no volver a bajar lo movido o borrado
     " --db " #$wallpapers-db
     " --known-dir " #$wallpapers-approved-dir
     " --known-dir " #$wallpapers-rejected-dir))

;; Atajo de sway: vota "no me gusta" el fondo actual, pone otro y avisa.
(define wallpaper-dislike-script
  (mixed-text-file
   "wallpaper-dislike"
   "if " wallpaper-downloader "/bin/wallpaper-dislike"
   " --inbox " wallpapers-inbox-dir
   " --approved " wallpapers-approved-dir
   " --rejected " wallpapers-rejected-dir
   " --db " wallpapers-db
   " --swaymsg " sway "/bin/swaymsg\n"
   "then\n"
   "  " random-wallpaper-script "\n"
   "  " libnotify "/bin/notify-send 'Fondo descartado'"
   " 'Para recuperarlo: wallpaper-review y Retroceso'\n"
   "else\n"
   "  " libnotify "/bin/notify-send -u critical 'No se pudo descartar el fondo'\n"
   "fi\n"))

(define random-wallpaper-lock
  (program-file
   "random-wallpaper-lock"
   #~(begin
       (use-modules (ice-9 popen)   
                    (ice-9 rdelim)  
                    (ice-9 ftw)     
                    (ice-9 match)
                    (srfi srfi-1)   
                    (srfi srfi-26)) 

       (define swaymsg  #$(file-append sway "/bin/swaymsg"))
       (define swaylock #$(file-append swaylock "/bin/swaylock"))
       (define jq       #$(file-append jq "/bin/jq"))
       (define bash     #$(file-append bash "/bin/bash"))

       (define (get-outputs)
         (let* ((cmd (string-join (list swaymsg "-t get_outputs |" jq "-r '.[].name'") " "))
                (port (open-pipe* OPEN_READ bash "-c" cmd)))
           (let loop ((line (read-line port)) (acc '()))
             (if (eof-object? line)
                 (begin (close-pipe port) (reverse acc))
                 (loop (read-line port) (cons line acc))))))

       (define (get-wallpapers dir)
         (if (file-exists? dir)
             (let ((files (scandir dir (lambda (f) 
                                         ;; Filter out "." and ".." and hidden files
                                         (not (string-prefix? "." f))))))
               (if files
                   (map (lambda (f) (string-append dir "/" f)) files)
                   '()))
             '()))

       (define (pick-random lst)
         (let ((state (random-state-from-platform)))
           (list-ref lst (random (length lst) state))))

       (define (ensure-dir dir)
         (unless (file-exists? dir)
           (mkdir dir #o755)))

       (let* ((home (getenv "HOME"))
              (wall-dir (string-append home "/images/wallpapers/4k"))
              (log-dir (string-append home "/.local/state"))
              (outputs (get-outputs))
              (wallpapers (get-wallpapers wall-dir)))

         (ensure-dir (string-append home "/.local"))
         (ensure-dir log-dir)

         ;; Sesión propia: al reiniciar swayidle, shepherd mata a todo su grupo
         ;; de procesos.  Ahí quedaba el ayudante PAM de swaylock; sin él,
         ;; swaylock muere y sway deja la pantalla roja hasta que otro bloquee.
         ;; setsid falla si ya es líder de grupo: entonces no hace falta.
         (false-if-exception (setsid))

         (with-output-to-port (open-file (string-append log-dir "/random-wallpaper-lock.log") "a")
           (lambda ()
             (display (string-append "Locking at " (strftime "%c" (localtime (current-time))) "\n"))
             
             (cond
              ((null? wallpapers)
               (display "WARNING: No wallpapers found. Using black fallback.\n")
               (force-output)
               (execl swaylock "swaylock" "-f" "-c" "000000"))

              (else
               (let ((args (fold (lambda (output acc)
                                   (let ((wp (pick-random wallpapers)))
                                     (format #t "Output: ~a -> ~a\n" output wp)
                                     (cons* "-i" (string-append output ":" wp) acc)))
                                 '()
                                 outputs)))

                 (force-output)
                 (apply execl swaylock "swaylock" "-f" args))))))))))

(define my-swayidle-service
  (service home-shepherd-service-type
           (home-shepherd-configuration
            (services
             (list (shepherd-service
                    (provision '(swayidle))
                    (requirement '()) 
		    (auto-start? #f)
                    (documentation "Idle manager for Sway")
                    (start #~(make-forkexec-constructor
                              (list #$(file-append bash "/bin/bash") "-c"
                                    (string-join 
                                     (list 
                                      ;; 1. Environment Setup
                                      ;; We find the socket dynamically because Shepherd doesn't know it.
                                      "export SWAYSOCK=$(find /run/user/$(id -u) -name 'sway-ipc.*.sock' -print -quit);"
                                      "export WAYLAND_DISPLAY=${WAYLAND_DISPLAY:-wayland-1};"
                                      
                                      ;; Manual mode (waybar eye click creates the flag):
                                      ;; only lock before sleep, no idle timeouts.
                                      "if [ -e /run/user/$(id -u)/idle-manual ]; then"
                                      (string-append "exec " #$(file-append swayidle "/bin/swayidle")
                                                     " -w before-sleep " #$random-wallpaper-lock ";")
                                      "fi;"

                                      ;; 2. Start swayidle
                                      ;; We use 'exec' so swayidle takes over the bash PID.
                                      (string-append "exec " #$(file-append swayidle "/bin/swayidle") " -w")
                                      
                                      ;; 3. Arguments
                                      ;; timeout 300: Lock Screen
                                      "timeout 300" #$random-wallpaper-lock
                                      
                                      ;; timeout 600: Screen Off
                                      ;; Note: We wrap the command in single quotes '...' so swayidle sees it as one arg.
                                      "timeout 600" (string-append "'" #$(file-append sway "/bin/swaymsg") " \"output * dpms off\"'")
                                      
                                      ;; resume: Screen On
                                      "resume"      (string-append "'" #$(file-append sway "/bin/swaymsg") " \"output * dpms on\"'")
                                      
                                      ;; timeout 900: Suspend
                                      "timeout 900" (string-append "'" #$(file-append elogind "/bin/loginctl") " suspend'")
                                      
                                      ;; before-sleep: Lock Screen
                                      "before-sleep" #$random-wallpaper-lock

                                      ;; after-resume: el "resume" de arriba a veces no llega
                                      ;; tras una suspensión.  En segundo plano, para no
                                      ;; detener a swayidle (-w) mientras reintenta.
                                      "after-resume" "'sh $HOME/.config/sway/wake-outputs &'")
                                     
                                     ;; Join all parts with a space
                                     " "))
                              
                              ;; 4. Log File
                              ;; The parenthesis is now CORRECTLY placed after this argument.
                              #:log-file (string-append (getenv "HOME") "/.local/share/shepherd/swayidle.log")))
                    (stop #~(make-kill-destructor)))
                   ;; Mientras suene audio (un video en Chrome, mpv…) pone un
                   ;; idle inhibitor de Wayland: swayidle no bloquea, no apaga
                   ;; la pantalla ni suspende. Al terminar, el conteo empieza de cero.
                   (shepherd-service
                    (provision '(audio-idle-inhibit))
                    (requirement '(pipewire-pulse))
                    (auto-start? #f)
                    (documentation "Inhibe el idle de sway mientras se reproduce audio.")
                    (start #~(make-forkexec-constructor
                              (list #$(file-append sway-audio-idle-inhibit
                                                   "/bin/sway-audio-idle-inhibit"))
                              #:environment-variables
                              (cons (string-append "WAYLAND_DISPLAY="
                                                   (or (getenv "WAYLAND_DISPLAY") "wayland-1"))
                                    (default-environment-variables))
                              #:log-file (string-append (getenv "HOME") "/.local/share/shepherd/audio-idle-inhibit.log")))
                    (stop #~(make-kill-destructor))))))))

(home-environment
 (packages 
  (append 
   my-dev-packages
   my-wm-packages
   my-utils-packages
   my-font-packages
   my-icons-packages
   my-other-packages
   my-emacs-packages
   my-xdg-packages
   my-games-packages))
 
 (services
  (append
   (list
    my-swayidle-service

    (service home-dbus-service-type)

    (simple-service 'steam-tray-icon
                home-xdg-data-files-service-type
                (list (list "icons/hicolor/48x48/apps/steam_tray_mono.png"
                            (local-file "steam/steam_tray_mono.png"))))
    
    (simple-service 'pipewire-services
		    home-shepherd-service-type
		    (list
		     ;; Start Pipewire
		     (shepherd-service
		      (documentation "Pipewire multimedia server.")
		      (provision '(pipewire))
		      (start #~(make-forkexec-constructor
				(list #$(file-append pipewire "/bin/pipewire"))))
		      (stop #~(make-kill-destructor)))

		     ;; Start Wireplumber (Session Manager)
		     (shepherd-service
		      (documentation "Wireplumber session manager.")
		      (provision '(wireplumber))
		      (requirement '(pipewire))
		      (start #~(make-forkexec-constructor
				(list #$(file-append wireplumber "/bin/wireplumber"))))
		      (stop #~(make-kill-destructor)))

		     ;; Start Pipewire-Pulse
		     (shepherd-service
		      (documentation "Pipewire PulseAudio compatibility daemon.")
		      (provision '(pipewire-pulse))
		      (requirement '(pipewire))
		      (start #~(make-forkexec-constructor
				(list #$(file-append pipewire "/bin/pipewire-pulse"))))
		      (stop #~(make-kill-destructor)))))
    
    (service home-mcron-service-type
	     (home-mcron-configuration
	      (jobs
	       (list
		;; módulos cargados, para recortar el kernel (thinkpad-linux-kernel, tarea 4.2)
		#~(job
		   '(next-minute (range 0 60 10))
		   #$(file-append modprobed-db "/bin/modprobed-db storesilent")
		   "modprobed-db-store")
		#~(job
		   '(next-minute (range 0 60 15))
		   #$random-wallpaper-script
		   "random-wallpaper-job")
		#~(job
		   '(next-hour)
		   ;; etiquetas exactas nature (37) y space (32) de Wallhaven; q=texto
		   ;; es difusa y colaba capturas de juegos
		   #$(wallpaper-download-command
		      "--category GENERAL --query id:37 --query id:32 --pages 8 --limit 10")
		   "wallpaper-downloader-job")
		;; anime (1) va aparte: con su tema, el clasificador le da modelo propio.
		;; Con la categoría GENERAL sola casi no da resultados
		#~(job
		   '(next-minute '(10))
		   #$(wallpaper-download-command
		      "--category GENERAL+ANIME --query id:1 --theme anime --pages 14 --limit 5")
		   "wallpaper-downloader-anime-job")
		;; proceso aparte: aprueba lo que el modelo da por bueno y deja el resto
		;; en el inbox; nunca rechaza
		#~(job
		   '(next-minute '(20))
		   (string-append
		    ;; un solo hilo también en el álgebra de scikit-learn
		    "OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 "
		    #$(file-append coreutils "/bin/nice") " -n 19 "
		    #$(file-append coreutils "/bin/timeout") " 45m "
		    #$(file-append wallpaper-downloader "/bin/wallpaper-classify")
		    " --inbox " #$wallpapers-inbox-dir
		    " --approved " #$wallpapers-approved-dir
		    " --rejected " #$wallpapers-rejected-dir
		    " --db " #$wallpapers-db
		    " --cache " #$wallpapers-embeddings-cache
		    " --model " #$wallpapers-model
		    ;; exigencia: deja pasar la mitad de lo que gusta; más alto = más permisivo
		    " --keep 0.5"
		    ;; del anime gusta 1 de cada 4: más exigente para que no se cuelen
		    " --keep-for anime=0.3")
		   "wallpaper-classify-job")))))

    (service home-bash-service-type
	     (home-bash-configuration
	      (guix-defaults? #t)
	      (aliases
               `(("warp-on"     . "(cd $HOME/Projects/warp; guix shell --substitute-urls='https://ci.guix.gnu.org https://bordeaux.guix.gnu.org' wireguard-tools openresolv -- sudo wg-quick up ./wgcf-profile.conf)")
                 ("warp-off"    . "(cd $HOME/Projects/warp; guix shell --substitute-urls='https://ci.guix.gnu.org https://bordeaux.guix.gnu.org' wireguard-tools openresolv -- sudo wg-quick down ./wgcf-profile.conf)")
                 ("warp-status" . "(cd $HOME/Projects/warp; guix shell --substitute-urls='https://ci.guix.gnu.org https://bordeaux.guix.gnu.org' wireguard-tools openresolv -- sudo wg show)")
		 ;; página local para votar los wallpapers del inbox
		 ("wallpaper-review"
		  . ,#~(string-append #$(file-append wallpaper-downloader "/bin/wallpaper-review")
				      " --inbox " #$wallpapers-inbox-dir
				      " --approved " #$wallpapers-approved-dir
				      " --rejected " #$wallpapers-rejected-dir
				      " --db " #$wallpapers-db))
		 ("audio-output" . "$HOME/.local/bin/audio-output-switch")
		 ("guix-system-update" . "nice -n 20 guix pull && nice -n 20 sudo guix system reconfigure $HOME/.config/guix-system/system-config.scm")
		 ("guix-home-update" . "nice -n 20 guix pull && nice -n 20 guix home reconfigure $HOME/.config/guix-home/home-config.scm")))
	      (bashrc 
	       (list 
		(plain-file "direnv-setup"
                        "eval \"$(direnv hook bash)\"")
		(plain-file "claude-code-setup"
			    (string-append
			     "export DISABLE_AUTOUPDATER=1\n"
			     ;; Claude revisa su ruta nativa ~/.local/bin/claude al
			     ;; arrancar; la apuntamos al wrapper de Guix para callar
			     ;; los avisos del 'doctor' sin que se autogestione.
			     "if [ ! -L \"$HOME/.local/bin/claude\" ]; then\n"
			     "  mkdir -p \"$HOME/.local/bin\"\n"
			     "  ln -sf \"$HOME/.guix-home/profile/bin/claude\" \"$HOME/.local/bin/claude\"\n"
			     "fi\n"))
		(plain-file "gpg-agent-setup" 
			    (string-append
			     "export GPG_TTY=$(tty)\n"
			     "gpg-connect-agent updatestartuptty /bye >/dev/null 2>&1\n"))))))

    (service home-gpg-agent-service-type
	     (home-gpg-agent-configuration
	      (pinentry-program 
	       (file-append pinentry-gnome3 "/bin/pinentry"))
	      
	      (default-cache-ttl 7200)
	      (max-cache-ttl 7200)  
	      
	      (ssh-support? #t)
	      
	      (extra-content "no-grab\n")))

    (service home-openssh-service-type
	     (home-openssh-configuration
	     (hosts
	       (list
		(openssh-host
		 (name "rpi 192.168.100.17")
		 (host-name "192.168.100.17")
		 (user "hector")
		 (identity-file "~/.ssh/id_rpi"))
		(openssh-host
		 (name "mac 192.168.100.173")
		 (host-name "192.168.100.173")
		 (port 2222)
		 (user "hector")
		 (identity-file "~/.ssh/id_mac"))
		;; Sin identity-file: la clave autorizada es la de gpg-agent.
		(openssh-host
		 (name "x260 x260.local")
		 (host-name "x260.local")
		 ;; mDNS puede dar su IPv6 pública, y su firewall solo admite la LAN.
		 (address-family AF_INET)
		 (user "hector")
		 (extra-content "  PreferredAuthentications publickey\n"))))))

    (simple-service 'guix-emacs-config
		    home-files-service-type
		    (list `(".emacs.d/guix-config.el" ,guix-emacs-config)))

    ;; Registra la statusline de Claude Code (límites de 5 h y 7 días con
    ;; cuenta atrás del reset) en ~/.claude/settings.json.
    (simple-service 'claude-statusline
		    home-activation-service-type
		    #~(system*
		       #$(file-append python "/bin/python3")
		       #$(local-file "scripts/claude-statusline-setup.py")
		       (string-append
			"\"" #$(file-append python "/bin/python3") "\" \""
			#$(local-file "scripts/claude-statusline.py") "\"")))

    ;; Registra el marketplace claude-tmux-integrations (plugin
    ;; tmux-window-title) apuntando al store.  Idempotente: se
    ;; re-ejecuta en cada reconfigure para actualizar la ruta del store.
    (simple-service 'claude-tmux-plugin
		    home-activation-service-type
		    #~(system*
		       #$(file-append python "/bin/python3")
		       #$(local-file "scripts/claude-marketplace-setup.py")
		       "claude-tmux-integrations"
		       #$(file-append claude-tmux-integrations
				      "/share/claude-tmux-integrations")
		       "tmux-window-title"))

    (simple-service 'wayland-env-vars-service
		    home-environment-variables-service-type
		    `(;; Sin GTK_THEME: aunque apunte a un tema sin gtk-4.0, rompe
		      ;; libadwaita. GTK3 toma el tema del override de GSettings.
		      ;; Fuerza el modo oscuro de libadwaita sin depender de que el
		      ;; portal de settings sirva color-scheme.
		      ("ADW_DEBUG_COLOR_SCHEME" . "prefer-dark")
		      ;; Los wrappers de Guix (p. ej. xdg-desktop-portal-gtk) anteponen su
		      ;; propio gsettings-desktop-schemas en XDG_DATA_DIRS y no verian el
		      ;; override del tema; GSETTINGS_SCHEMA_DIR tiene prioridad.
		      ("GSETTINGS_SCHEMA_DIR" . "$HOME/.guix-home/profile/share/glib-2.0/schemas")
		      ("GDK_BACKEND" . "wayland")
		      ("MOZ_ENABLE_WAYLAND" . "1")      
		      ("XDG_CURRENT_DESKTOP" . "sway")  
		      ("XDG_SESSION_TYPE" . "wayland")
		      ("LIBVA_DRIVER_NAME" . "radeonsi")
		      ("RADV_PERFTEST" . "aco")
		      ("mesa_glthread" . "true")
		      ("WLR_RENDERER" . "vulkan")
		      ("vblank_mode" . "0")
		      ("MESA_LOADER_DRIVER_OVERRIDE" . "radeonsi")))

    (simple-service 'dotfiles
		    home-files-service-type
		    (list 
		     ;; Intérprete ELF que lleva grabado claude-code (%claude-code-interpreter
		     ;; en guix-packages/my-packages/claude-code.scm): misma glibc que su
		     ;; LD_LIBRARY_PATH.  Si cambias esta ruta, cambia también aquella.
		     `(".local/ld.so" ,(file-append glibc "/lib/ld-linux-x86-64.so.2"))
		     `(".rtorrent.rc" ,(local-file "rtorrent/rtorrent.rc"))
		     `(".local/share/applications/google-chrome.desktop" ,(local-file "chrome/google-chrome-vulkan.desktop"))
		     `(".local/share/applications/steam-guix.desktop" ,(local-file "steam/steam.desktop"))
		     `(".local/share/applications/retroarch.desktop" ,(local-file "retroarch/retroarch.desktop"))
		     `(".local/share/applications/audio-output-switch.desktop" ,(local-file "scripts/audio-output-switch.desktop"))
		     `(".config/zathura/zathurarc" ,(local-file "zathura/zathurarc"))
		     `(".config/xdg-desktop-portal/portals.conf" ,(local-file "xdg/portals.conf"))
		     `(".config/mimeapps.list" ,(local-file "xdg/mimeapps.list"))
		     `(".config/waybar/config" ,(local-file "waybar/config"))
		     `(".config/waybar/style.css" ,(local-file "waybar/style.css"))
		     `(".config/waybar/scripts/weather.sh" ,(local-file "waybar/scripts/weather.sh"))
		     `(".config/waybar/scripts/warp.sh" ,(local-file "waybar/scripts/warp.sh"))
		     `(".config/waybar/scripts/speedtest.sh" ,(local-file "waybar/scripts/speedtest.sh"))
		     `(".config/waybar/scripts/audio-idle.sh" ,(local-file "waybar/scripts/audio-idle.sh"))
		     `(".config/wofi/style.css" ,(local-file "wofi/style.css"))
		     `(".local/bin/audio-output-switch" ,(local-file "scripts/audio-output-switch.sh" #:recursive? #t))
		     `(".tmux.conf" ,(local-file "tmux/tmux.conf"))
		     `(".emacs.d/early-init.el" ,(local-file "emacs/early-init.el"))
		     `(".emacs.d/init.el" ,(local-file "emacs/init.el"))
		     `(".config/foot/foot.ini" ,(local-file "foot/foot.ini"))
		     `(".config/sway/config" ,(local-file "sway/sway.conf"))
		     `(".config/sway/wallpaper-dislike" ,wallpaper-dislike-script)
		     `(".config/sway/clip-to-mac" ,(local-file "sway/clip-to-mac"))
		     `(".config/sway/laptop-output" ,(local-file "sway/laptop-output"))
		     `(".config/sway/wake-outputs" ,(local-file "sway/wake-outputs"))
		     `(".config/mako/config" ,(local-file "mako/config"))
		     `(".config/swaylock/config" ,(local-file "swaylock/config"))
		     `(".config/kanshi/config" ,(local-file "kanshi/config"))
		     `(".gtkrc-2.0" ,(local-file "gtk/gtkrc-2.0"))
		     `(".config/gtk-3.0/settings.ini" ,(local-file "gtk/gtk3.ini"))
		     `(".config/gtk-3.0/gtk.css" ,(local-file "gtk/gtk3.css"))
		     `(".config/gtk-4.0/settings.ini" ,(local-file "gtk/gtk4.ini"))
		     ;; libadwaita no usa temas GTK: solo lee este gtk.css.
		     `(".config/gtk-4.0/gtk.css" ,(local-file "gtk/libadwaita.css"))
		     ;; Copia de Flat-Remix Darkest solo con GTK2/3.  Sin gtk-4.0 a
		     ;; proposito: libadwaita cargaria su CSS (via GTK_THEME o el
		     ;; gtk-theme del portal) y se rompe.  Las apps GTK4 se tinen
		     ;; con ~/.config/gtk-4.0/gtk.css.
		     `(".local/share/themes/Flat-Remix-Darkest-GTK3/index.theme"
		       ,(file-append flat-remix-gtk-theme "/share/themes/Flat-Remix-GTK-Blue-Darkest/index.theme"))
		     `(".local/share/themes/Flat-Remix-Darkest-GTK3/gtk-2.0"
		       ,(file-append flat-remix-gtk-theme "/share/themes/Flat-Remix-GTK-Blue-Darkest/gtk-2.0"))
		     ;; GTK2 (p. ej. pinentry en modo gtk2) no busca temas en
		     ;; XDG_DATA_DIRS, solo en ~/.themes y en su propio prefijo.
		     `(".themes/Flat-Remix-Darkest-GTK3/gtk-2.0"
		       ,(file-append flat-remix-gtk-theme "/share/themes/Flat-Remix-GTK-Blue-Darkest/gtk-2.0"))
		     `(".local/share/themes/Flat-Remix-Darkest-GTK3/gtk-3.0"
		       ,(file-append flat-remix-gtk-theme "/share/themes/Flat-Remix-GTK-Blue-Darkest/gtk-3.0"))))
    
    (service home-channels-service-type
	     (append
	      (list
	       (channel
		     (name 'nonguix)
		     (url "https://gitlab.com/nonguix/nonguix")
		     (introduction
		      (make-channel-introduction
		       "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
		       (openpgp-fingerprint
			"2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
	       (channel
		     (name 'thinkpad-p14s-gen1-amd)
		     (url "https://github.com/horellana/thinkpad-p14s-gen1-amd")
		     (branch "master")
		     (introduction
		      (make-channel-introduction
		       "9c49ca2256e0bed8841ff0986bffc6c119c2dd3c"
		       (openpgp-fingerprint
			"8D21 3830 A8C5 37BD 9C68  3D31 DDD6 A68B 1976 7006")))))
	      %default-channels))))))
