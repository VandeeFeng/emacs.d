;;; init-themes.el --- Defaults for themes -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; https://github.com/rexim/gruber-darker-theme 很简洁暗色
;; https://github.com/credmp/arjen-grey-theme 灰色
;; https://github.com/mswift42/white-sand-theme 护眼
;; https://github.com/sashimacs/os1-theme 护眼
;; https://github.com/Lokaltog/distinguished-theme 黑色
;; https://github.com/gchp/flatland-emacs 还可以
;; https://github.com/jmdeldin/ir-black-theme.el 黑色
;; https://github.com/thblt/eziam-theme-emacs
;; https://github.com/emacsfodder/emacs-theme-creamsody
;; https://github.com/caffo/monotropic-theme 护眼
;; https://github.com/kunalb/poet 护眼
;; https://github.com/erikbackman/mindre-theme 白色
;; https://github.com/cryon/almost-mono-themes 也还不错
;; https://github.com/motform/stimmung-themes 可定制自由度高
;; https://github.com/mclear-tools/bespoke-themes
;; https://github.com/emacsfodder/emacs-theme-darktooth
;; https://github.com/jordonbiondo/ample-theme
;; https://emacs-china.org/t/topic/18556/11
;; https://emacsthemes.com/popular/index.html
;; https://github.com/mrunhap/nano-theme.el
;; https://github.com/rougier/nano-theme
;; (straight-use-package '(nano-theme :type git :host github
;; :repo "rougier/nano-theme"))


;;==============================
;; theme
;;==============================
(require 'gruber-darker-theme)
(load-theme 'gruber-darker t)

;; (use-package almost-mono-themes
;;   :ensure t
;;   :config
;;   ;; (load-theme 'almost-mono-black t)
;;   (load-theme 'almost-mono-gray t)
;;   ;; (load-theme 'almost-mono-cream t)
;;   ;; (load-theme 'almost-mono-white t)
;;   )

;;(load-theme 'ir-black t)
;;(set-face-background 'default "#252525")
;;(set-face-background 'mode-line 'unspecified)  ;; 禁用 mode-line 背景颜色
;;(set-face-background 'vertical-border "#282828")


;;==============================
;; icon
;;==============================
;; https://github.com/domtronn/all-the-icons.el

;; nerd-icons-completion
;; https://github.com/rainstormstudio/nerd-icons-completion
(require-package 'nerd-icons-corfu)
(with-eval-after-load 'corfu
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;; kind-icon
;; https://github.com/jdtsmith/kind-icon
;; (use-package kind-icon
;;   :ensure t
;;   :config
;;   (add-hook 'my-completion-ui-mode-hook
;;             (lambda ()
;;               (setq completion-in-region-function
;;                     (kind-icon-enhance-completion
;;                      completion-in-region-function)))))

;;==============================
;; modeline
;;==============================
(use-package minions
  :ensure t
  :config (minions-mode 1))

;; moody,modeline 边框的设置在 org 美化里
(use-package moody
  :ensure t
  :config
  (moody-replace-mode-line-front-space)
  (moody-replace-mode-line-buffer-identification)
  (moody-replace-vc-mode)
  )

;; modeline 里的彩虹猫！
;; mac 不知道为什么会造成滚动卡顿 linux 里没问题
(use-package nyan-mode
  :ensure t
  :defer 1
  :config
  (setq nyan-bar-length 16)             ;设定彩虹猫的长度
  (setq nyan-minimum-window-width 12)
  ;;(setq nyan-animate-nyancat t) ; 开启动画 nil 关闭
  (nyan-mode 1))

;; https://github.com/rougier/nano-modeline/blob/master/nano-modeline.el
;;(require 'nano-modeline)
;;(add-hook 'prog-mode-hook            #'nano-modeline-prog-mode)
;;(add-hook 'text-mode-hook            #'nano-modeline-text-mode)
;;(add-hook 'org-mode-hook             #'nano-modeline-org-mode)
;;(setq nano-modeline-position #'nano-modeline-footer)


;;==============================
;; sustom-set-face
;;==============================

;; M-x describe-face 可以查看颜色
;; https://github.com/xenodium/dotsies/blob/main/emacs/features/fe-ui.el

;; 直接在 custom.el 里设置了，不要每次都重复载入
;; (set-fontset-font t 'han (font-spec :family "LXGW WenKai Mono" :height 140)) ;;单独设置Emacsclient的字体不会变

;; 自定义fontset
(create-fontset-from-fontset-spec
 "-*-monospace-normal-r-normal--14-*-*-*-c-*-fontset-myfontset")

(set-fontset-font "fontset-myfontset" 'han (font-spec :family "LXGW WenKai Mono"))

;; Iosevka 字体更窄，可以显示更多代码，作为书面字体和系统字体感觉不太合适，也是因为窄
(set-fontset-font "fontset-myfontset" 'ascii (font-spec :family "Iosevka")) ;; Iosevka , GeistMono Nerd Font

(custom-set-faces
 ;; 设置默认字体和大小
 ;; '(default ((t (:family "GeistMono Nerd Font" :height 140 :weight light :background "#1D1F21" :foreground "#d1d5db"))))
 '(default ((t (:font "fontset-myfontset" :height 140 :background "#1D1F21" :foreground "#d1d5db"))))
 '(cursor ((t (:background "orange"))))
 ;; 设置 mode-line
 '(mode-line ((t (:box nil))))
 '(mode-line-inactive ((t (:box nil))))
 '(org-date ((t (:foreground "#8ac6f2"))))
 '(org-sexp-date ((t (:foreground "#8ac6f2"))))
 '(org-document-info ((t (:inherit shadow))))
 ;; 插件部分 --------------------------------------------------------
 '(diff-hl-change ((t (:background unspecified :foreground "#ffc125"))))
 '(diff-hl-delete ((t (:background unspecified :foreground "#ff3030"))))
 '(diff-hl-insert ((t (:background unspecified :foreground "green1"))))
 '(diredfl-date-time ((t (:foreground unspecified :background unspecified))))
 '(diredfl-deletion ((t (:foreground unspecified :background unspecified))))
 '(diredfl-dir-heading ((t (:foreground "#95a99f"))))
 '(diredfl-dir-name ((t (:foreground "#B0C4DE"))))
 '(diredfl-dir-priv ((t (:foreground unspecified :background unspecified))))
 '(diredfl-exec-priv ((t (:foreground unspecified :background unspecified))))
 '(diredfl-file-name ((t (:foreground unspecified :background unspecified))))
 '(diredfl-file-suffix ((t (:foreground unspecified :background unspecified))))
 '(diredfl-no-priv ((t (:foreground unspecified :background unspecified))))
 '(diredfl-number ((t (:foreground unspecified :background unspecified))))
 '(diredfl-other-priv ((t (:foreground unspecified :background unspecified))))
 '(diredfl-rare-priv ((t (:foreground unspecified :background unspecified))))
 '(diredfl-read-priv ((t (:foreground unspecified :background unspecified))))
 '(diredfl-write-priv ((t (:foreground unspecified :background unspecified))))
 '(which-key-command-description-face ((t (:foreground "#B0C4DE"))))
 '(which-key-group-description-face ((t (:foreground "#B0C4DE" :weight medium))))
 '(orderless-match-face-0 ((t (:foreground "#FFA75D" :weight medium))))
 '(orderless-match-face-1 ((t (:foreground "#8ac6f2" :weight medium))))
 '(orderless-match-face-2 ((t (:foreground "#8ac6f2" :weight medium))))
 '(orderless-match-face-3 ((t (:foreground "#8ac6f2" :weight medium))))
 '(vertico-current ((t (:extend nil :background "gray35" :foreground "gray100"))))
 '(marginalia-key ((t (:foreground "#B0C4DE"))))
 '(corfu-default ((t (:background "gray15" :foreground "gray80"))))
 '(anzu-mode-line ((t (:foreground "#B0C4DE" :weight bold))))
 '(anzu-mode-line-no-match ((t (:foreground "#B0C4DE"))))
 '(company-preview ((t (:background "gray35"))))
 '(lazy-highlight ((t (:background "#5A5F66"))))
 )

(with-eval-after-load 'org
  ;; 启用原生语法高亮
  (setq org-src-fontify-natively t)
  (setq org-src-tab-acts-natively t)
  ;; 设置行内make up，直接显示*粗体*，/斜体/，=高亮=，~代码~
  (setq org-hide-emphasis-markers t)
  (setq org-fontify-quote-and-verse-blocks t) ;;开启之后 quote 的 block 才会有背景色
  )


;; 设置非窗口内的褪色效果
(when (maybe-require-package 'dimmer)
  (setq-default dimmer-fraction 0.15)
  (add-hook 'after-init-hook 'dimmer-mode)
  (with-eval-after-load 'dimmer
    ;; TODO: file upstream as a PR
    (advice-add 'frame-set-background-mode :after (lambda (&rest args) (dimmer-process-all))))
  (with-eval-after-load 'dimmer
    ;; Don't dim in terminal windows. Even with 256 colours it can
    ;; lead to poor contrast.  Better would be to vary dimmer-fraction
    ;; according to frame type.
    (defun sanityinc/display-non-graphic-p ()
      (not (display-graphic-p)))
    (add-to-list 'dimmer-exclusion-predicates 'sanityinc/display-non-graphic-p)))

(provide 'init-themes)
;;; init-themes.el ends here
