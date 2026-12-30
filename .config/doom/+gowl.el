;;; +gowl.el -*- lexical-binding: t; -*-
;;
;; +gowl.el - Gowl Wayland compositor integration
;; Copyright (C) 2026  Zach Podbielniak
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Configuration for running Emacs as the Gowl Wayland compositor.
;; Loaded only when the running Emacs answers `gowl-running-p'; the
;; gating constant `IS-GOWL' is defined in config.el and must precede
;; the `(load! "+gowl")' call.
;;
;; Sets up:
;;   - Wallpaper, window opacity, tiling gaps, rounded corners.
;;   - Window rules for auto-floating dialogs.
;;   - Dropdown terminal provider.
;;   - Top + bottom Catppuccin status bars (system widgets, IP, podman,
;;     pomodoro), title-coloring on the top bar.
;;   - Frame transparency (alpha-background) without forcing fullscreen.
;;   - Event-driven bar-title sync (window-buffer-change-functions and
;;     window-selection-change-functions) instead of a polling timer.
;;   - Multi-monitor physical layout via `cmacs-gowl-setup-monitors'.
;;     A single Emacs frame is kept regardless of monitor count.
;;   - On mob-zach only, the PCsensor fishing pedal (see below).
;;   - On hb-zach only, the bar's centre widgets sit right of the notch.
;;   - Personal gabbrev matches (`cmacs-gowl-gabbrev-define'), after
;;     `gowl-start' has loaded the module.  A later define replaces
;;     the same trigger.
;;
;; The `(when IS-GOWL ...)' block here no-ops on non-gowl Emacs.
;; `cmacs-gowl-setup-monitors' is defined unconditionally so it can be
;; invoked manually with M-x even outside the gowl session.

;;; Code:

(when IS-GOWL
  ;; Initialize gowl Elisp integration (loads bundled modules)
  (gowl-start)

  ;; Personal gabbrev matches.  `gowl-start' has already loaded
  ;; `cmacs-gowl-gabbrev' and pushed the built-ins; `cmacs-gowl-gabbrev-define'
  ;; stores the match and schedules one push, and a later define of the same
  ;; trigger replaces it.  Triggers fire on the last character, so none of
  ;; these may be a prefix of another.
  (when (fboundp 'cmacs-gowl-gabbrev-define)
    (cmacs-gowl-gabbrev-define
     ";merge"
     "look to merge it into master here. if there is anything where its not up to our standards, feel free to make any changes that are needed as you merge."
     :label "Merge into master"))

  ;; Per-host monitor rotation: otg-zach, pda-zach and nb-zach have their panels
  ;; physically mounted at 270°, so apply transform 3 to compensate.
  (when (member (system-name) '("otg-zach" "pda-zach" "nb-zach"))
    (gowl-set-monitor-transform 3))

  ;; WoW fishing pedal.  PCsensor FootSwitch (3553:b001) shows up as its
  ;; own HID keyboard, so this claims that keyboard only.  Pedal A is one
  ;; middle click at the cursor (the fishing addon binds that to
  ;; cast-or-loot).  Pedal B runs `focus-client' on the window title:
  ;; Battle.net is the same Proton app-id (`steam_app_2555556235'), so an
  ;; app-id match would focus the launcher.  The title glob follows the
  ;; game onto whichever tag it is on.  Other keys from the pedal are
  ;; dropped.  mob-zach only — this file is stowed onto every host.
  (when (equal (system-name) "mob-zach")
    (require 'cmacs-gowl-input-remap)
    (setq cmacs-gowl-input-remap-rules
          '(("wow-pedals"
             :match (:id "3553:b001" :type keyboard)
             :unmatched drop
             :log t
             :map ((KEY_A . (button middle))
                   (KEY_B . (action focus-client "title:World of Warcraft*"))))
            ("tartarus-stick"
             :match (:id "1532:02eb" :type gamepad)
             :grab t
             :map ((dpad-up . (key KEY_W))
                   (dpad-left . (key KEY_Q))
                   (dpad-right . (key KEY_E))
                   (dpad-down . (key KEY_S))))))
    ;; Razer Tartarus V2 Pro thumbstick.  Synapse 4 never stores the stick's
    ;; key binds onboard: the keypad's interface 0 is an xpad "Generic X-Box
    ;; pad" that reports the stick as a hat (ABS_HAT0X/HAT0Y).  libinput
    ;; ignores joysticks, so gowl reads the hat and types W/Q/E/S instead.
    ;; :grab hides the fake pad from games so they do not see both.
    (cmacs-gowl-input-remap-define
     "tartarus-stick"
     :match '(:id "1532:02eb" :type gamepad)
     :grab t
     :map '((dpad-up . (key KEY_W))
            (dpad-left . (key KEY_Q))
            (dpad-right . (key KEY_E))
            (dpad-down . (key KEY_S))))
    (cmacs-gowl-input-remap-define
     "wow-pedals"
     :match '(:id "3553:b001" :type keyboard)
     :unmatched 'drop
     :log t
     :map '((KEY_A . (button middle))
            (KEY_B . (action focus-client "title:World of Warcraft*")))))

  ;; Window opacity — dim unfocused clients
  (gowl-enable-module "alpha")
  (gowl-set-focused-alpha 0.9)
  (gowl-set-unfocused-alpha 0.9)

  ;; Wallpaper (static fallback; the animated screensaver below draws over it)
  (gowl-set-wallpaper "~/Pictures/wallpaper.png")

  ;; Animated screensaver wallpaper — cmacs --gowl ONLY (we are inside the
  ;; IS-GOWL block, so this never runs under standalone GNOME Emacs).  It needs
  ;; --with-cmacs-screensaver + the screensaver `.so' modules on
  ;; CMACS_SCREENSAVER_MODULE_DIR (set by `just gowl').  Deferred on an idle
  ;; timer so the compositor's XWayland server and monitors are up before the
  ;; off-screen libregnum renderer (raylib via XWayland) is brought up.
  ;; (when (require 'cmacs-screensaver nil t)
  ;;   (run-with-idle-timer
  ;;    2 nil
  ;;    (lambda ()
  ;;      (when (and (fboundp 'cmacs-screensaver-supported-p)
  ;;                 (cmacs-screensaver-supported-p))
  ;;        (condition-case err
  ;;            (cmacs-screensaver-set-wallpaper 'blackhole-cool)
  ;;          (error (message "cmacs-screensaver: %s"
  ;;                          (error-message-string err))))))))

  ;; Tiling gaps — outer gaps give the frame breathing room from edges
  (gowl-enable-module "vanitygaps")
  (gowl-set-gaps '(("inner-gap" . "32") ("outer-gap" . "32")))

  ;; Rounded corners -- because it looks cool
  (gowl-enable-module "roundcorners")
  (gowl-set-corner-radius 12)

  ;; Window rules: auto-float popups/dialogs/modals (Zoom, pavucontrol,
  ;; pinentry, KeePassXC unlock, file choosers, ...).  Rules come from
  ;; `cmacs-gowl-float-rules' and are pushed by `cmacs-gowl-mode' below.
  (gowl-enable-module "windowrules")

  ;; TradeSkillMaster (Proton, app-id `steam_app_tsm') lives on tag 9
  ;; (bitmask 256).  Its prefix runs in a Wine virtual desktop, so the
  ;; only window gowl sees is "Wine Desktop"; Electron dropdowns stay
  ;; inside it instead of being floated, resized and closed by gowl.
  ;; Wine's invisible fallback systray window (`explorer.exe', no
  ;; title) is turned off in the prefix (ShowSystray=0) because it
  ;; covered TSM and ate clicks.  See `tsm-app fix-wm'.
  (with-eval-after-load 'cmacs-gowl
    (add-to-list 'cmacs-gowl-float-rules
                 '(:app-id "steam_app_tsm" :tags 256)))

  ;; mpv and gsurf stay fully opaque -- the alpha module's 0.9 makes video look
  ;; washed out.  `cmacs-gowl-float-rules' cannot carry :opacity (its
  ;; applier goes through `gowl-add-rule-full'), and that applier calls
  ;; `gowl-clear-rules' first, so the rule is re-added after every push
  ;; rather than once at load.
  (defvar +gowl-opaque-titles '("librefall - *" "librewow*" "*libregnum editor"
                                "gsurf" "* — gsurf")
    "Title globs whose windows are kept at opacity 1.0.
For clients with no usable app-id, such as librefall, librewow,
lrgeditor (the libregnum editor, titled \"[● ]<file>[ - <project>] -
libregnum editor\") and gsurf in --lrg=3d mode (raylib, titled
\"<page> — gsurf\" or just \"gsurf\").
Matching windows also get no blur, shadow or open/close animation.")
  (defun +gowl--add-opacity-rules (&rest _)
    "Add per-app opacity rules after `cmacs-gowl-float-rules' is pushed."
    (when (gowl-running-p)
      (gowl-add-rule-entry '((app-id . "mpv") (opacity . 1.0)))
      ;; gsurf is a browser: page content should render untouched, so no
      ;; transparency, blur, shadow or open/close animation.
      (gowl-add-rule-entry '((app-id . "gsurf") (opacity . 1.0)
                             (no-blur . t) (no-shadow . t) (no-anim . t)))
      ;; librefall and librewow are games: no transparency, blur, shadow
      ;; or open/close animation.  They map with an empty app-id, so
      ;; match their window titles instead.  librewow titles itself
      ;; "librewow", "librewow - <title>" or "librewow-box-N - <name>".
      (dolist (title +gowl-opaque-titles)
        (gowl-add-rule-entry `((title . ,title) (opacity . 1.0)
                               (no-blur . t) (no-shadow . t) (no-anim . t))))))
  (with-eval-after-load 'cmacs-gowl
    (advice-add 'cmacs-gowl--apply-float-rules :after
                #'+gowl--add-opacity-rules))

  ;; The rule only sets opacity at map: the alpha module re-applies
  ;; focused/unfocused alpha to every client on each focus change (a
  ;; screenshot's region picker is enough), so re-assert it afterwards.
  ;; Deferred one tick so it lands after the alpha module's handler.
  (defvar +gowl-opaque-app-ids '("mpv" "gsurf")
    "App-ids whose windows are kept at opacity 1.0.")
  (defun +gowl--opaque-client-p (info)
    "Return non-nil when client INFO matches an opaque app-id or title."
    (or (member (alist-get 'app-id info) +gowl-opaque-app-ids)
        (let ((title (or (alist-get 'title info) "")))
          (seq-some (lambda (glob)
                      (string-match-p (wildcard-to-regexp glob) title))
                    +gowl-opaque-titles))))
  (defun +gowl--keep-opaque (&rest _)
    "Set every client matching `+gowl--opaque-client-p' back to opacity 1.0."
    (run-at-time
     0 nil
     (lambda ()
       (when (gowl-running-p)
         (dolist (client (gowl-list-clients))
           (when (+gowl--opaque-client-p (gowl-client-info client))
             (gowl-set-client-alpha client 1.0)))))))
  (add-hook 'cmacs-gowl-focus-changed-functions #'+gowl--keep-opaque)
  (add-hook 'gowl-screenshot-done-hook #'+gowl--keep-opaque)

  ;; Dropdown terminals: guake-style drop-from-top windows toggled by
  ;; Super+grave.  Entries come from `cmacs-gowl-dropdowns' and are
  ;; pushed + adopted by `cmacs-gowl-mode' below.  Must be enabled
  ;; before `cmacs-gowl-mode' so its --apply-dropdowns + refresh see
  ;; a loaded provider.
  (gowl-enable-module "dropdown")

  ;; Prevent Doom from fullscreening the frame (gaps need tiled mode)
  (setq default-frame-alist
        (assq-delete-all 'fullscreen default-frame-alist))

  ;; PGTK frame transparency — render background with alpha so the
  ;; wallpaper shows through.  Text and UI elements stay fully opaque.
  (setq default-frame-alist
        (assq-delete-all 'alpha-background default-frame-alist))
  (add-to-list 'default-frame-alist '(alpha-background . 85))

  ;; Status bar.
  ;;
  ;; Widgets live in three regions.  `center-anchor' pins the clock to
  ;; dead centre so it stays put as its neighbours come and go -- a
  ;; centred *group* slides sideways every time the weather widget has
  ;; something to say.  The right region reads outward: the first entry
  ;; ends up furthest right.
  ;;
  ;; Every one of these is a plugin.  `M-x cmacs-gowl-bar-plugins'
  ;; lists what is registered, including anything dropped into
  ;; ~/.config/gowl/bar-plugins/ as a .so or a plain .c file.
  ;; ---------------------------------------------------------------
  ;; Bar configuration removed 2026-09-07 so gowl's SHIPPED defaults
  ;; apply.  A config that names any widget list replaces the shipped
  ;; layout wholesale -- which is why new widgets (display, recorder)
  ;; never appeared here.  The previous contents are in +gowl.el.bak.
  ;;
  ;; cmacs-gowl-mode enables the bar itself, so nothing is needed to
  ;; turn it on.
  ;; ---------------------------------------------------------------

  ;; hb-zach is a MacBook Air with `appledrm.show_notch=1', so the top
  ;; bar runs behind the camera notch and would hide the clock.  Anchor
  ;; a notch-wide spacer at dead centre and pack the shipped centre
  ;; widgets to its right; raise the number to push them further.
  ;; These are the bar's amendment keys, so the shipped layout survives.
  ;; Removing before adding keeps a config reload from duplicating them,
  ;; and adding to the centre drops the anchor, hence setting it again.
  ;; Called from `doom-after-init-hook' below: `cmacs-gowl' is not loaded
  ;; yet at this point, and `cmacs-gowl-mode' amends the bar itself.
  (defun +gowl-bar-clear-notch ()
    "Move the top bar's centre widgets to the right of the camera notch."
    (interactive)
    (let* ((notch "spacer:360")
           (widgets (concat notch " screenshot recorder toggle:caffeine"
                            " clock weather")))
      (cmacs-gowl-bar-configure-top
       `(("widgets-center-remove" . ,widgets)
         ("widgets-center-add"    . ,widgets)
         ("center-anchor"         . ,notch)))))

  ;; Notifications also appear as on-screen cards over the bar, above
  ;; fullscreen windows.  The Org history buffer is still the record;
  ;; this is the part you actually see.  A notification from
  ;; NetworkManager, wireplumber, podman or tailscale becomes clickable
  ;; and opens that widget's dropdown --- see
  ;; `cmacs-gowl-bar-toast-panel-rules'.
  (when (fboundp 'cmacs-gowl-bar-toast-mode)
    (cmacs-gowl-bar-toast-mode 1))

  ;; Open a bar dropdown from the keyboard, without going for the mouse.
  (when (fboundp 'cmacs-gowl-bar-open-panel)
    (map! :leader
          (:prefix ("W" . "gowl bar panel")
           :desc "Open a bar panel" "p" #'cmacs-gowl-bar-open-panel
           :desc "Network"          "n" (cmd! (gowl-bar-panel "network"))
           :desc "Audio"            "a" (cmd! (gowl-bar-panel "audio"))
           :desc "Clock"            "c" (cmd! (gowl-bar-panel "clock"))
           :desc "System"           "s" (cmd! (gowl-bar-panel "cpu"))
           :desc "Power"            "o" (cmd! (gowl-bar-panel "battery"))
           :desc "Containers"       "d" (cmd! (gowl-bar-panel "podman"))
           :desc "Tailscale"        "t" (cmd! (gowl-bar-panel "tailscale"))
           :desc "List plugins"     "l" #'cmacs-gowl-bar-plugins
           :desc "Reload a plugin"  "r" #'cmacs-gowl-bar-plugin-reload)))

  ;; Bar title sync: push the current buffer name to the top bar
  ;; whenever the visible buffer changes.  Previously polled at 5 Hz
  ;; from a repeating timer which kept the whole redisplay / GC /
  ;; pgtk draw cascade alive at idle (perf showed ~29% pixman, driven
  ;; by redisplay invalidations on every timer tick).  Hook-driven now.
  (defvar gowl--bar-last-title nil
    "Last title pushed to the gowl top bar via `gowl-bar-set-title'.")

  (defun gowl--sync-bar-title (&rest _)
    "Push the current buffer name to the gowl top bar if it changed.
Attached to `window-buffer-change-functions' and
`window-selection-change-functions' so it only runs on actual
window-state transitions."
    (ignore-errors
      (let ((title (buffer-name (window-buffer (selected-window)))))
        (unless (equal title gowl--bar-last-title)
          (setq gowl--bar-last-title title)
          (gowl-bar-set-title title)))))

  ;; After Doom finishes frame setup: un-fullscreen, set alpha-background,
  ;; and wire up the bar title sync.
  (add-hook 'doom-after-init-hook
            (lambda ()
              (set-frame-parameter nil 'fullscreen nil)
              (set-frame-parameter nil 'alpha-background 85)
              ;; Event-driven title sync. `window-buffer-change-functions'
              ;; fires once per command loop after a window's displayed
              ;; buffer changes — exactly when we need to update the bar.
              ;; A tiny idle timer handles the case where the first frame
              ;; is still settling when the hooks are installed.
              (add-hook 'window-buffer-change-functions
                        #'gowl--sync-bar-title)
              (add-hook 'window-selection-change-functions
                        #'gowl--sync-bar-title)
              (run-with-idle-timer 0.5 nil #'gowl--sync-bar-title)
              ;; Enable cmacs-gowl-mode so its --start arm pushes
              ;; `cmacs-gowl-float-rules' and `cmacs-gowl-dropdowns'
              ;; into the running gowl config and calls
              ;; `gowl-dropdown-refresh' so Super+grave binds to the
              ;; first entry's :keybind immediately.  Runs after the
              ;; windowrules + dropdown modules are loaded above so
              ;; there's a provider to receive the data.
              (when (fboundp 'cmacs-gowl-mode)
                (cmacs-gowl-mode 1))
              ;; After the mode, which loads `cmacs-gowl' and sets up the bar.
              (when (equal (system-name) "hb-zach")
                (+gowl-bar-clear-notch))
              ;; Multi-monitor: position monitors to match physical layout.
              ;; Only runs when more than one monitor is connected.  A single
              ;; Emacs frame is kept regardless of monitor count.
              ;; (when (> (gowl-monitor-count) 1)
              ;;   (cmacs-gowl-setup-monitors))
              ;; Re-apply the wallpaper once monitors have settled and their
              ;; scene_outputs are linked to the output layout.  The early
              ;; `gowl-set-wallpaper' (run during config load) races with the
              ;; dispatch thread's on_new_output: the per-monitor scene buffer
              ;; is created before the scene_output is positioned, so the node
              ;; never enters it and the wallpaper never renders -- and with
              ;; the monitor geometry already settled, no later layout change
              ;; re-evaluates it.  Re-dispatching here (after init, when all
              ;; scene_outputs are linked) creates the buffer against the
              ;; final positioned scene_outputs.  Idempotent (same-size skip).
              (run-with-idle-timer
               0.5 nil
               (lambda ()
                 (let ((info (gowl-wallpaper-info)))
                   (when info
                     (gowl-set-wallpaper
                      (cdr (assq 'path info))
                      (cdr (assq 'mode info))))))))))

(defun cmacs-gowl-setup-monitors ()
  "Position monitors to match physical layout.
Monitors are identified by name.  The layout below matches the GNOME
config: two LG SDQHD side-by-side on top, laptop centered below.
A single Emacs frame is kept regardless of monitor count."
  (interactive)
  (let ((monitors (gowl-list-monitors))
        (layout nil))
    ;; Build name→monitor lookup
    (dolist (m monitors)
      (push (cons (cdr (assq 'name (gowl-monitor-info m))) m) layout))
    ;; Position monitors (adjust for your physical layout)
    (let ((dp1 (or (cdr (assoc "DP-11" layout))
                   (cdr (assoc "DP-9" layout))
                   (cdr (assoc "DP-13" layout))))
          (dp2 (or (cdr (assoc "DP-12" layout))
                   (cdr (assoc "DP-10" layout))
                   (cdr (assoc "DP-14" layout))))
          (edp (cdr (assoc "eDP-1" layout))))
      (when dp1 (gowl-set-monitor-position 0 0 dp1))
      (when dp2 (gowl-set-monitor-position 2560 0 dp2))
      (when edp (gowl-set-monitor-position 1501 2880 edp)))))

(defun cmacs-gowl-rotate (transform)
  "Rotate the focused monitor to TRANSFORM and redraw the wallpaper.
TRANSFORM is an integer 0-7 as taken by `gowl-set-monitor-transform'
\(0 normal, 1 90°, 2 180°, 3 270°, 4-7 flipped).
From a shell: emacsctl eval '(cmacs-gowl-rotate 1)'

The wallpaper module only re-renders a monitor when its logical size
changes, so a 90°<->270° flip (same size) keeps the stale buffer.  Force
a re-render by drawing once at the swapped orientation first.  The
transform lands asynchronously, so wait for the monitor geometry to
reach the new size before each redraw, or it renders at the old size."
  (interactive
   (let ((choices '(("normal" . 0) ("90" . 1) ("180" . 2) ("270" . 3))))
     (list (cdr (assoc (completing-read "Rotate: " choices nil t)
                       choices)))))
  (let ((info (gowl-wallpaper-info)))
    (cl-flet ((apply-transform (tr)
                (prog1 (gowl-set-monitor-transform tr)
                  (cmacs-gowl--await-transform tr)
                  (when info
                    (gowl-set-wallpaper (cdr (assq 'path info))
                                        (cdr (assq 'mode info)))))))
      ;; Odd transforms are 90/270 (swapped w/h); 0 and 1 differ in size.
      (when info
        (apply-transform (if (cl-oddp transform) 0 1)))
      (and (apply-transform transform) t))))

(defun cmacs-gowl--await-transform (transform &optional timeout)
  "Block until the focused monitor's geometry matches TRANSFORM.
Gives up after TIMEOUT seconds (default 1.0)."
  (let* ((deadline (+ (float-time) (or timeout 1.0)))
         (monitor-info (lambda () (gowl-monitor-info (car (gowl-list-monitors)))))
         (mode (cdr (assq 'current-mode (funcall monitor-info))))
         ;; Logical size: odd transforms swap the panel's native w/h.
         (want (if (cl-oddp transform)
                   (list (nth 1 mode) (nth 0 mode))
                 (list (nth 0 mode) (nth 1 mode)))))
    (while (and (not (equal (last (cdr (assq 'geometry (funcall monitor-info))) 2)
                            want))
                (< (float-time) deadline))
      (sleep-for 0.02))))

;; Doom's persp-mode workspace autosave file
;; (~/.config/emacs/.local/etc/workspaces/autosave) carries a cosmetic
;; file-local `eval: (progn (pp-buffer)(indent-buffer))' footer.  persp visits
;; that file to restore the session; the unsafe eval used to pop a confirmation
;; that interrupted the visit and left a stray buffer lingering, which Doom's
;; focus auto-revert then re-surfaced after unlocking the gowl screen lock
;; (dumping a buffer full of elisp instead of returning you to where you were).
;; Ignore that eval so the file is read silently and never lingers as a buffer:
;; it is persp's internal state, the eval is only for human readability, and
;; `indent-buffer' isn't even defined here (running it just errors).
(add-to-list 'ignored-local-variable-values
             '(eval progn (pp-buffer) (indent-buffer)))

(provide '+gowl)
;;; +gowl.el ends here
