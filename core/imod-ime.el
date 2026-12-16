;;; -*- lexical-binding: t -*-

;;  - chinese-py (builtin)
;;  - pyim (pure elisp) : for Emergency Usage
;;  - native fcitx5 + librime + rime-ice

;;; Code:

(defvar im.ime-default "pyim")

(xzz pyim
  :ref ("tumashu/pyim" "redguardtoo/pyim-tsinghua-dict" "tumashu/pyim-greatdict")
  :config
  (when IS-G
    (setq pyim-page-tooltip 'posframe pyim-posframe-border-width 6))
  (if-let* ((dict (cl-find-if (lambda (d) (file-exists-p (locc (car d)))) ime:pyim-extra-dicts))
            (file (locc (car dict))))
      (setq pyim-extra-dicts `((:name ,(file-name-nondirectory file) :file ,file)))
    (message "No extra dicts found, download via `ime/pyim:download-dict' if necessary."))
  (define-key pyim-mode-map "." 'pyim-page-next-page)
  (define-key pyim-mode-map "," 'pyim-page-previous-page))

(defvar ime:pyim-extra-dicts
  `(("pyim/greatdict~80M.dict" . "https://raw.githubusercontent.com/tumashu/pyim-greatdict/refs/heads/master/pyim-greatdict.pyim.gz")
    ("pyim/tsinghua~2M.dict"   . "https://raw.githubusercontent.com/redguardtoo/pyim-tsinghua-dict/refs/heads/master/pyim-tsinghua-dict.pyim")))

(defun ime/pyim:download-dict (&optional dict)
  "Download extra dicts for pyim (only when necessary)."
  (interactive (list (completing-read "Dict to download: " ime:pyim-extra-dicts nil t)))
  (let ((url (alist-get dict ime:pyim-extra-dicts nil nil #'equal))
        (file (locc dict)))
    (unless url
      (user-error "Invalid dict name `%s'" dict))
    (if (file-exists-p file)
        (when (called-interactively-p 'any)
          (message "Dict `%s' already exists." file))
      (pdd-with-progress-reporter url
        (lambda (r)
          (let ((coding-system-for-write 'no-conversion)
                (target (concat file (if (string-suffix-p ".gz" url) ".gz"))))
            (make-directory (file-name-directory target) t)
            (write-region r nil target)
            (when (string-suffix-p ".gz" url)
              (shell-command (format "gzip -d %s" target)))
            (message "Dict `%s' is ready." file)))))))

(setq default-input-method im.ime-default)



(defreference rime
  "https://rime.im/"
  "schema: iDvel/rime-ice"
  "gramma: amzxyz/RIME-LMDG"
  "config: https://github.com/LEOYoon-Tsaw/Rime_collections/blob/master/Rime_description.md")

(defvar ime:fcitx-user-data-dir "~/.config/fcitx5/")

(defvar ime:rime-user-data-dir
  (if IS-WIN
      (expand-file-name "AppData/Roaming/Rime/" (getenv "USERPROFILE"))
    (or (cl-find-if
         (lambda (d) (file-exists-p d))
         (list "~/Library/Rime/"
               "~/.local/share/fcitx5/rime/"))
        "~/.local/share/fcitx5/rime/")))

(cl-defmacro ime:with-file (file content &optional (enable? t))
  (declare (indent 1))
  (pcase-let* ((`(,category ,name) (split-string (format "%s" file) ":"))
               (fn `(defun ,(intern (format "ime/%s" file)) ()
                      (interactive)
                      (let ((dir ,(pcase category
                                    ("fcitx" 'ime:fcitx-user-data-dir)
                                    ("rime" '(im:ensure-dir ime:rime-user-data-dir)))))
                        (with-current-buffer (find-file (expand-file-name ,name dir))
                          (erase-buffer)
                          (insert ,content))))))
    (if (eq enable? t) fn `(when ,enable? ,fn))))

(defun ime/open-rime-user-dir ()
  "Open user data directory of RIME."
  (interactive)
  (unless (file-readable-p ime:rime-user-data-dir)
    (user-error "Dir not exist: %s" ime:rime-user-data-dir))
  (find-file ime:rime-user-data-dir))

(ime:with-file fcitx:profile
  (let ((dir (expand-file-name "conf" ime:fcitx-user-data-dir)))
    (make-directory dir t)
    (with-temp-file (expand-file-name "rime.conf" dir)
      (insert "InputState=Program\n"))
    "[Groups/0]
Name=Default
Default Layout=us
DefaultIM=rime

[Groups/0/Items/0]
Name=rime
Layout=

[GroupOrder]
0=Default")
  IS-NIX)

(ime:with-file fcitx:conf/classicui.conf
  "Vertical Candidate List=False
PerScreenDPI=False
WheelForPaging=True
Font=\"Noto Sans Mono 13\"
Theme=Material-Color-Indigo
DarkTheme=Material-Color-Indigo"
  IS-NIX)

(ime:with-file rime:default.custom.yaml
  "patch:
  schema_list:
    - schema: rime_ice
    - schema: double_pinyin
  menu/page_size: 6
  ascii_composer/switch_key:
    Caps_Lock: clear
    Shift_L: commit_code
    Shift_R: inline_ascii
    Control_L: noop
    Control_R: commit_text
  key_binder/bindings:
    - { when: has_menu, accept: minus,  send: Page_Up }
    - { when: has_menu, accept: equal,  send: Page_Down }
    - { when: paging,   accept: comma,  send: Page_Up }
    - { when: has_menu, accept: period, send: Page_Down }
    - { when: composing, accept: Shift+Tab, send: Shift+Left }
    - { when: composing, accept: Tab, send: Shift+Right }
    - { when: composing, accept: Control+n, send: Down }
    - { when: composing, accept: Control+p, send: Up }
    - { when: composing, accept: Control+f, send: Right }
    - { when: composing, accept: Control+b, send: Left }
    - { when: composing, accept: Control+a, send: Home }
    - { when: composing, accept: Control+e, send: End }
    - { when: composing, accept: Control+d, send: Delete }
    - { when: composing, accept: Control+k, send: Shift+Delete }
    - { when: composing, accept: Control+h, send: BackSpace }
    - { when: composing, accept: Control+g, send: Escape }
    - { when: composing, accept: Control+v, send: Page_Down }
    - { when: composing, accept: Alt+v,     send: Page_Up }
    - { when: has_menu,  accept: Control+m, send: Return }
    - { when: composing, accept: Control+m, send: Return }
    - { when: always, accept: Control+Shift+F9, toggle: full_shape }
  switcher/hotkeys: [Control+Shift+F8]
  \"punctuator/half_shape/`\": \"`\"
  \"punctuator/full_shape/`\": \"`\"
")

(ime:with-file rime:squirrel.custom.yaml
  "patch:
  app_options:
    # macOS bundle IDs. Find one with:
    #   osascript -e 'id of app \"Alacritty\"'
    com.apple.Terminal: { ascii_mode: true }
    org.gnu.Emacs: { ascii_mode: true }
  style/candidate_list_layout: linear
  show_notifications_when: never
" IS-MAC)

(ime:with-file rime:weasel.custom.yaml
  "patch:
  global_ascii: false
  app_options:
    cmd.exe:        { ascii_mode: true }
    pwsh.exe:       { ascii_mode: true }
    powershell.exe: { ascii_mode: true }
    conhost.exe:    { ascii_mode: true }
    bash.exe:       { ascii_mode: true }
    mintty.exe:     { ascii_mode: true }
    windowsterminal.exe: { ascii_mode: true }
    wt.exe:         { ascii_mode: true }
    emacs.exe:      { ascii_mode: true }
  show_notifications: false
  show_notifications_time: 800
  style/display_tray_icon: true # disable sys-im-icon on taskbar
  style/color_scheme: google
" IS-WIN)

(ime:with-file rime:fcitx5.custom.yaml
  "# Keys are fcitx5 program names, not executable names. List them with:
#   dbus-send --print-reply=literal --dest=org.fcitx.Fcitx5 /controller org.fcitx.Fcitx.Controller1.DebugInfo
patch:
  app_options:
    urxvt: { ascii_mode: true }
    alacritty: { ascii_mode: true }
    xfce4-terminal: { ascii_mode: true }
    rofi: { ascii_mode: true }
    emacs: { ascii_mode: true }
" IS-NIX)

(ime:with-file rime:rime_ice.custom.yaml
  (concat "patch:
  switches:
    - name: ascii_mode
      states: [ 中, Ａ ]
      reset: 1
    - name: ascii_punct
      states: [ ¥, $ ]
    - name: traditionalization
      states: [ 简, 繁 ]
    - name: emoji
      states: [ 💀, 😄 ]
      reset: 1
    - name: full_shape
      states: [ 半角, 全角 ]
    - name: search_single_char
      states: [ 正常, 单字 ]
      abbrev: [ 词, 单 ]
  grammar:
    language: wanxiang-lts-zh-hans
    collocation_max_length: 6
    collocation_min_length: 3
    collocation_penalty: -14
    non_collocation_penalty: -6
    weak_collocation_penalty: -100
    rear_penalty: -20
  translator/contextual_suggestions: false # turn it true if grammar disabled
  translator/max_homophones: 8"))

(ime:with-file rime:luna_pinyin.custom.yaml
  "patch:
  switches:
    - name: ascii_mode
      states: [ 中文, 西文 ]
      reset: 1
    - name: simplification
      states: [ 漢字, 汉字 ]
      reset: 1
    - name: full_shape
      states: [ 半角, 全角 ]
      reset: 0")

(defun ime/rime:wanxiang-lmdg.gram ()
  (interactive)
  (let ((file (expand-file-name "wanxiang-lts-zh-hans.gram" ime:rime-user-data-dir)))
    (if (file-exists-p file)
        (message "File `%s' already exists" file)
      (let* ((url (completing-read "Download from: "
                                   (list "https://cnb.cool/amzxyz/rime-wanxiang/-/releases/download/model/wanxiang-lts-zh-hans.gram"
                                         "https://github.com/amzxyz/rime-wanxiang-data/releases/download/LTS/wanxiang-lts-zh-hans.gram")
                                   nil t))
             (pdd-fail (lambda (err)
                         (user-error "Error:\n\n%s\n\nFrom:\t%s\nTarget:\t%s" err url file))))
        (pdd-with-progress-reporter url
          (lambda (r)
            (let ((coding-system-for-write 'no-conversion))
              (write-region r nil file))))))))

(defun ime/guide-rime-installation ()
  (interactive)
  (im:with-current-view-buffer (get-buffer-create "*Input Method Tips*")
    :focus t :keywords '(("#.*" . 'font-lock-comment-face))
    (cond
     (IS-NIX (insert
                (format "Install packages:

  pacman -S fcitx5-im fcitx5-rime rime-ice-git
  pacman -S fcitx5-material-color # skins: yay -Ss fcitx5-skin

  # dnf install fcitx5-rime librime-lua

  # or download rime-ice with git (including skins inside)
  rm -rf %s
  git clone https://github.com/iDvel/rime-ice.git %s --depth 1


Add to ~/.xinitrc or ~/.profile, or /etc/environment:

  export GTK_IM_MODULE=fcitx
  export QT_IM_MODULE=fcitx
  export SDL_IM_MODULE=fcitx
  export XMODIFIERS=@im=fcitx # for wayland, only this. but add others to launch script for wps/wechat, they need them

Execute commands to generate files:

  M-x ime/rime:default.custom.yaml   # Global
  M-x ime/rime:wanxiang-lmdg.gram    # Rime Gramma (Download)
  M-x ime/rime:rime_ice.custom.yaml  # Rime Schema
  M-x ime/rime:fcitx5.custom.yaml    # Rime app options
  M-x ime/fcitx:profile              # Fcitx (also writes conf/rime.conf)
  M-x ime/fcitx:conf/classicui.conf  # Fcitx Theme (Optional)

Others:

  $ fcitx5-configtool
  $ rime_deployer --build
  $ fcitx5-remote -r

Then reboot, all will be OK." ime:rime-user-data-dir ime:rime-user-data-dir)))

     (IS-MAC (insert
              "Install packages:

  brew install --cask squirrel
  rm -rf ~/Library/Rime
  git clone https://github.com/iDvel/rime-ice.git ~/Library/Rime --depth 1

Execute commands to generate files:

  M-x ime/rime:default.custom.yaml   # Global
  M-x ime/rime:squirrel.custom.yaml  # Style & app options
  M-x ime/rime:wanxiang-lmdg.gram    # Gramma (Download)
  M-x ime/rime:rime_ice.custom.yaml  # Schema

Remove default ABC input method:

  # make sure SIP is closed, then remove the line in file
  ~/Library/Preferences/com.apple.HIToolbox.plist
  : Root/AppleEnabledInputSources/Item-with-ABC

That's all."))

     (IS-WIN (insert
              (format "Install packages (powershell):

  rm %s -Recurse -Force
  git clone https://github.com/iDvel/rime-ice.git %s --depth 1
  winget install Weasel -i

Execute commands to generate files:

  M-x ime/rime:default.custom.yaml   # Global
  M-x ime/rime:weasel.custom.yaml    # Style
  M-x ime/rime:wanxiang-lmdg.gram    # Gramma (Download)
  M-x ime/rime:rime_ice.custom.yaml  # Schema
" ime:rime-user-data-dir ime:rime-user-data-dir)))

     (t (insert "NO Tips for current OS.")))))

(defun ime/info ()
  "Show ime process, hotkeys, schema, grammar and loaded state."
  (interactive)
  (let* ((dir ime:rime-user-data-dir)
         (install (expand-file-name "installation.yaml" dir))
         (get (lambda (file key)
                (when (file-readable-p file)
                  (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (when (re-search-forward
                           (format "^[ \t]*%s: *[\"']?\\([^\"' \r\n#]+\\)" key) nil t)
                      (match-string 1))))))
         (schemas (let ((file (expand-file-name "build/default.yaml" dir)))
                    (when (file-readable-p file)
                      (with-temp-buffer
                        (insert-file-contents file)
                        (goto-char (point-min))
                        (let (xs)
                          (while (re-search-forward "^[ \t]*- schema: *[\"']?\\([^\"' \t\r\n#]+\\)" nil t)
                            (push (match-string 1) xs))
                          (nreverse xs))))))
         (schema (or (funcall get (expand-file-name "user.yaml" dir) "previously_selected_schema")
                     (car schemas)))
         (loaded (shell-command-to-string
                  (cond (IS-WIN "findstr /S /I /C:\"loading gram db:\" \"%TEMP%\\rime.weasel\\*.log\" 2>nul")
                        (IS-MAC "grep -h 'loading gram db:' \"${TMPDIR:-/tmp}\"/rime.squirrel/* 2>/dev/null")
                        (t "grep -H '\\.gram' /proc/[0-9]*/maps 2>/dev/null"))))
         (versions (let ((dc (funcall get install "distribution_code_name"))
                         (dv (funcall get install "distribution_version"))
                         (rv (funcall get install "rime_version")))
                     (mapconcat #'identity
                                (delq nil (list (and dv (format "%s %s" (or dc "Rime") dv))
                                                (and rv (format "Rime %s" rv))))
                                " · ")))
         (procs (cl-loop for pid in (list-system-processes)
                         for a = (ignore-errors (process-attributes pid))
                         for c = (cdr (assq 'comm a))
                         when (and c (string-prefix-p
                                      (downcase (if IS-WIN "weaselserver" (if IS-MAC "Squirrel" "fcitx5")))
                                      (downcase (file-name-nondirectory c))))
                         collect (list pid c)))
         (switcher (let ((v (funcall get (expand-file-name "default.custom.yaml" dir) "switcher/hotkeys")))
                     (and v (string-trim v "\\[" "\\]"))))
         (hotkeys (mapconcat #'identity (delq nil (list (and switcher (format "%s schema" switcher)))) "\n           "))
         (tmpbuf "*Rime Info*"))
    (with-output-to-temp-buffer tmpbuf
      (pop-to-buffer tmpbuf)
      (princ (format "Platform   %s\n" (if IS-WIN "Windows · Weasel" (if IS-MAC "macOS · Squirrel" "Linux · fcitx5"))))
      (princ (format "Version    %s\n" versions))
      (princ "\n")
      (when IS-NIX (princ (format "fcitx5     %s\n" ime:fcitx-user-data-dir)))
      (princ (format "rime       %s\n" dir))
      (unless (string= hotkeys "") (princ (format "hotkeys    %s\n" hotkeys)))
      (princ "\n")
      (princ (format "Process    %s\n" (if procs (mapconcat (lambda (p) (format "%s (pid %s)" (cadr p) (car p))) procs "; ") "not running")))
      (princ "\n")
      (princ (format "Schemas    %s\n" (mapconcat (lambda (s) (if (equal s schema) (concat s " ✓") s)) schemas "  ")))
      (let (grammars)
        (dolist (s schemas)
          (let ((file (expand-file-name (format "build/%s.schema.yaml" s) dir)))
            (when (file-readable-p file)
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (when (re-search-forward "^grammar:" nil t)
                  (when (re-search-forward "^[ \t]+language: *[\"']?\\([^\"' \t\r\n#]+\\)" nil t)
                    (let* ((lang (match-string 1))
                           (path (expand-file-name (concat lang ".gram") dir))
                           (loaded? (string-match-p (regexp-quote (file-name-nondirectory path)) loaded)))
                      (push (format "Grammar    %s: %s %s(%s%s)\n           %s\n"
                                    s lang
                                    (if (equal s schema) "✓ " "")
                                    (if loaded? "active" "inactive")
                                    (if (file-exists-p path) "" ", missing")
                                    (abbreviate-file-name path))
                            grammars))))))))
        (if grammars
            (mapc #'princ (nreverse grammars))
          (princ "Grammar    none\n"))))))

(defun ime/display-shuangpin-ziranma ()
  (interactive)
  (im:with-current-view-buffer (get-buffer-create "*ShuangPin/ZiRanMa*")
    :focus t :wc `((display-buffer-below-selected) (window-height . 8))
    :keywords '(("[A-Z]" . 'font-lock-keyword-face) ("^a.*" . 'font-lock-comment-face))
    (insert "
Q(iu) W(ia,ua) E(e) R(uan) T(ue,ve) Y(ing,uai) U(sh,u) I (ch,i) O(o,uo) P(un)\n
  A(a) S(iong,ong) D(iang,uang) F(en) G(eng) H(ang) J(an) K(ao) L(ai)\n
   Z(ei) X(ie) C(iao) V(zh,ui,v) B(ou) N(in) M(ian)\n\n
a aa | ang ah | e ee | eng eg | o oo | ai an ao ei en er ou")))

(when IS-NIX
  (defun ime/rebuild-rime ()
    "Helper to rebuild rime."
    (interactive)
    (pdd-chain t
      (lambda ()
        (pdd-exec [rime_deployer --build]
          ime:rime-user-data-dir
          "/usr/share/rime-data"
          (expand-file-name "build" ime:rime-user-data-dir)))
      (lambda () (pdd-exec [fcitx5 -r -d]))
      (lambda () (message "Rime rebuild and fcitx5 restart done."))
      :fail (lambda (r) (message "> %s" r)))))
