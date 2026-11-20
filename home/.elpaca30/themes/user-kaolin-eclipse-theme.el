(deftheme user-kaolin-eclipse
  "Customizations to kaolin eclipse theme")

(custom-theme-set-faces
 'user-kaolin-eclipse
 '(font-lock-string-face ((t :slant italic :foreground "#6bd9db")))
 '(font-lock-type-face ((t :foreground "#e361c3")))
 '(font-lock-regexp-face ((t :foreground "#738FD7")))

 ;; TODO more visible current mode line

 ;; TODO Org/todo theming
 '(eh/org-keyword-todo ((t :background "#35BF88" :foreground "#2B1D2B" :weight bold)))
 )

;; (let ((string-color (face-attribute font-lock-string-face :foreground))
;;       (type-color   (face-attribute font-lock-type-face :foreground)))
;;   (set-face-attribute font-lock-string-face nil :foreground type-color)
;;   (set-face-attribute font-lock-type-face nil :foreground string-color)
;;   )

;; (face-attribute font-lock-string-face :foreground)
;; "#6bd9db"

;; (face-attribute font-lock-type-face :foreground)
;; "#e361c3"

;; (set-face-attribute font-lock-string-face nil :slant 'italic)
;; (set-face-attribute font-lock-comment-face nil :slant 'italic)
