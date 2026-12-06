(deftheme user-ef-light
  "Customizations to ef-light theme")

(modus-themes-with-colors
  (custom-theme-set-faces
   'user-ef-light

   '(mode-line ((t :box nil)))
   '(mode-line-active ((t :box nil)))
   '(mode-line-inactive ((t :box nil)))
   '(mood-line-unimportant ((t :weight unspecified)))

   '(org-headline-todo ((t :inherit nil :weight reset :foreground unspecified)))
   '(org-headline-done ((t :inherit font-lock-comment-face :foreground unspecified :weight reset)))
   '(org-ellipsis ((t :inherit (shadow default))))

   `(org-todo ((t :weight bold :background ,bg-active :foreground ,bg-main)))
   `(eh/org-keyword-todo ((t :inherit org-todo :background ,green)))
   `(eh/org-keyword-idea ((t :inherit org-todo :background ,magenta)))
   `(eh/org-keyword-question ((t :inherit org-todo :background ,blue)))
   ;; `(eh/org-keyword-read ((t :inherit org-todo)))
   `(eh/org-keyword-next ((t :inherit org-todo :background ,yellow)))
   `(eh/org-keyword-halt ((t :inherit org-todo :background ,red)))

   `(org-done ((t :weight reset)))
   ))

(provide-theme 'user-ef-light)
