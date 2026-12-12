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

;; Quitar barras antes de crear el primer frame evita un redibujado.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
