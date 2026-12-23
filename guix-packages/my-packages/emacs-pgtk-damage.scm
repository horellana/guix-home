;;; emacs-pgtk con un parche propio que baja mucho la CPU en Wayland.
;;;
;;; Qué hace el parche: Emacs PGTK invalida el frame entero en cada redibujado.
;;; El parche acumula en `cr_damage' la zona dibujada entre pgtk_begin_cr_clip y
;;; pgtk_end_cr_clip, e invalida solo esa zona.  Toca src/pgtkterm.c y
;;; src/pgtkterm.h.
;;;
;;; Se escribió con un LLM: es solo para uso local.  NO enviarlo a GNU Emacs,
;;; que no acepta código generado por LLM.
;;;
;;; No hay versión, URL ni sha256 a propósito: todo se hereda de `emacs-pgtk', y
;;; así el parche se aplica solo a cada Emacs nuevo que traiga `guix pull'.
;;;
;;; Tras CADA versión nueva de Emacs, aunque el parche aplique y compile:
;;;   - Que aplique no garantiza que siga siendo correcto.  Revisa en
;;;     src/pgtkterm.c que todo lo que dibuja en el frame pase por
;;;     pgtk_begin_cr_clip / pgtk_end_cr_clip.  Un dibujo que no pase por ahí no
;;;     se registra como dañado y puede dejar restos en pantalla.
;;;
;;; Si el parche deja de aplicar o de compilar, el reconfigure falla y sigue
;;; activa la generación actual.  Es lo que se quiere: no añadir un respaldo que
;;; use Emacs sin parche en silencio.  Qué hacer:
;;;   1. Mira si upstream ya lo arregló en `pgtk_frame_up_to_date'
;;;      (src/pgtkterm.c; relacionado: bug#72960), es decir, si ya no llama a
;;;      gtk_widget_queue_draw sobre el widget entero.
;;;   2. Si lo arregló, quita el parche: borra este módulo y el .patch, y vuelve
;;;      a `emacs-pgtk' en home-config.scm.
;;;   3. Si no, adapta patches/emacs-pgtk-damage.patch a la versión nueva.
;;;   Para salir del paso: en home-config.scm, cambia `emacs-pgtk-damage' por
;;;   `emacs-pgtk' en `my-emacs-packages' Y en `emacs-native-comp'.  Los dos a la
;;;   vez: si no coinciden, los .eln de los paquetes no se cargan.
;;;
;;; Para compilarlo suelto, -L con ruta absoluta (con una relativa, `local-file'
;;; puede no encontrar el parche):
;;;   guix build -L $PWD/guix-packages \
;;;     -e '(@ (my-packages emacs-pgtk-damage) emacs-pgtk-damage)'

(define-module (my-packages emacs-pgtk-damage)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (gnu packages emacs))

(define-public emacs-pgtk-damage
  (package
    ;; Mismo nombre y versión que el original.
    (inherit emacs-pgtk)
    (source
     (origin
       (inherit (package-source emacs-pgtk))
       ;; Al final de los parches de Guix, sin descartar ninguno.
       (patches
        (append (origin-patches (package-source emacs-pgtk))
                (list (local-file "patches/emacs-pgtk-damage.patch"))))))))
