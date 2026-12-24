;;; early-init.el --- antes de site-start y del primer frame  -*- lexical-binding: t; -*-

;; Guix carga los autoloads de todos los paquetes (site-start) antes de
;; init.el: sin esto, ese tramo corre con el umbral de GC por defecto
;; (800 KB) y dispara decenas de recolecciones.  Se restaura al final del
;; arranque al valor que fija init.el.
(setq gc-cons-threshold most-positive-fixnum)

;; Durante el arranque no hace falta pasar cada `load' por los
;; manejadores de nombres de fichero (tramp, jka-compr...).
(defvar my--file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold 100000000
                  file-name-handler-alist my--file-name-handler-alist)))

;; Los paquetes vienen solo de Guix (my-emacs-packages en home-config.scm):
;; package.el no los activa desde ~/.emacs.d/elpa, que tapaba a los de Guix.
(setq package-enable-at-startup nil)

;; Los paquetes de Guix traen sus .eln ya compilados (emacs-native-comp en
;; home-config.scm).  Emacs los encuentra por EMACSNATIVELOADPATH, que tiene
;; que estar en su entorno al arrancar: subdirs.el la traduce a la carpeta de
;; cada paquete antes de leer este fichero, así que no se puede añadir aquí.
;; Sin ella, el JIT de abajo compila los paquetes en ~/.emacs.d/eln-cache, y
;; como Guix busca los .eln solo por nombre de fichero, esa copia tapa a las
;; versiones nuevas aunque el paquete cambie.  Si eso pasa: entrar de nuevo en
;; sway y borrar ~/.emacs.d/eln-cache.
;;
;; Compila al vuelo lo que no traiga .eln (lo que no venga del store).  Los
;; avisos del compilador van al buffer *Warnings* sin abrirlo.
(setq native-comp-jit-compilation t
      native-comp-async-report-warnings-errors 'silent)

;; Quitar barras antes de crear el primer frame evita un redibujado.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
