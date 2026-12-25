(deftheme user-gruvbox-dark
  "Customizations to the gruvbox-dark-medium theme")

 (modus-themes-with-colors

   (custom-theme-set-faces
    'user-gruvbox-dark

    `(org-superstar-leading ((t :foreground ,bg-inactive)))
    `(org-superstar-header-bullet ((t :weight reset)))
    '(org-ellipsis ((t :inherit shadow :slant normal)))

    `(org-headline-todo ((t :foreground reset :weight reset)))
    `(org-headline-done ((t :foreground unspecified :weight reset :inherit font-lock-comment-face)))

    `(org-checkbox-statistics-todo ((t :background ,bg-dim :foreground ,green)))
    `(org-checkbox-statistics-done ((t :background ,bg-dim :foreground ,fg-dim :inherit org-headline-done)))

    `(org-todo ((t :background ,fg-dim :foreground ,bg-main :inherit bold)))
    `(eh/org-keyword-todo ((t :inherit org-todo :background ,green-faint)))
    `(eh/org-keyword-idea ((t :inherit org-todo :background ,magenta-faint)))
    `(eh/org-keyword-question ((t :inherit org-todo :background ,blue-faint)))
    `(eh/org-keyword-read ((t :inherit org-todo :background ,bg-yellow-intense)))
    `(eh/org-keyword-next ((t :inherit org-todo :background ,yellow-intense)))
    `(eh/org-keyword-halt ((t :inherit org-todo :background ,red-intense)))
    `(eh/org-keyword-bury ((t :inherit org-todo :background ,bg-inactive :foreground ,fg4 :weight reset)))

    `(org-done ((t :weight reset :background ,bg-dim :foreground ,fg-dim)))
    `(eh/org-keyword-done ((t :inherit org-done :foreground ,green-faint)))
    `(eh/org-keyword-kill ((t :inherit org-done :foreground ,bg-red-intense)))
    `(eh/org-keyword-answer ((t :inherit org-done :foreground ,blue-faint :background ,bg-blue-subtle)))
    `(eh/org-keyword-yes ((t :inherit org-done :foreground ,green-faint :background ,bg-green-subtle)))
    `(eh/org-keyword-no ((t :inherit org-done :foreground ,red-faint
                            :background ,(apply 'color-rgb-to-hex (color-blend (color-name-to-rgb bg-red-subtle) (color-name-to-rgb bg-red-nuanced))))))
    `(eh/org-keyword-meh ((t :inherit org-done :foreground ,bg4)))
    `(eh/org-keyword-rode ((t :inherit org-done :foreground ,bg-yellow-intense)))

    `(org-tag ((t :foreground ,orange)))
    `(org-verbatim ((t :foreground ,magenta)))
 ;; '(org-ellipsis ((t :foreground unspecified :inherit (shadow default))))
 ;; '(org-superstar-leading ((t :foreground "#3c3836")))
 ;; '(org-superstar-header-bullet ((t :foreground "#bdae93" :weight reset)))
 ;; '(org-code ((t :foreground "#d3869b")))
 ;; '(org-verbatim ((t :foreground "#8ec07c")))
 ;; '(org-link ((t :foreground "#458588")))
 ;; '(org-tag ((t :foreground "#fe8019" :background "#3c3836")))

 ;; '(org-headline-todo ((t :foreground "#fdf4c1" :weight reset)))
 ;; '(org-headline-done ((t :foreground unspecified
 ;;                         :weight reset
 ;;                         :inherit font-lock-comment-face)))



 ;; '(org-todo ((t )))

 ;; '(org-todo ((t :weight bold :background "#928374" :foreground "#282828")))
 ;; '(eh/org-keyword-todo ((t :inherit org-todo :background "#98971a")))
 ;; '(eh/org-keyword-idea ((t :inherit org-todo :background "#b16286")))
 ;; '(eh/org-keyword-question ((t :inherit org-todo :background "#458588")))
 ;; '(eh/org-keyword-read ((t :inherit org-todo)))
 ;; '(eh/org-keyword-next ((t :inherit org-todo :background "#d79921")))
 ;; '(eh/org-keyword-halt ((t :inherit org-todo :background "#cc241d")))
 ;; '(eh/org-keyword-bury ((t :inherit org-todo :background "#3c3836" :foreground "#928374")))

 ;; '(org-done ((t :weight reset :background "#3c3836" :foreground "#a89984")))
 ;; '(eh/org-keyword-done ((t :inherit org-done :foreground "#79740e")))
 ;; '(eh/org-keyword-kill ((t :inherit org-done :foreground "#9d0006")))
 ;; '(eh/org-keyword-answer ((t :inherit org-done :foreground "#458588")))
 ;; '(eh/org-keyword-yes ((t :inherit org-done :foreground "#98971a")))
 ;; '(eh/org-keyword-no ((t :inherit org-done :foreground "#cc241d")))
 ;; '(eh/org-keyword-meh ((t :inherit org-done :foreground "#7c6f64")))
 ;; '(eh/org-keyword-rode ((t :inherit org-done :foreground "#a89984")))
 ))

(provide-theme 'user-gruvbox-dark)
