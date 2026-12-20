# buffer-background

[![Emacs 30.1+](https://img.shields.io/badge/GNU%20Emacs-30.1%2B-7F5AB6?logo=gnuemacs&logoColor=white)](https://www.gnu.org/software/emacs/)
[![Zero Dependencies](https://img.shields.io/badge/dependencies-0-2ea44f)](buffer-background.el)
[![License: MITNC-1.0](https://img.shields.io/badge/License-MITNC--1.0-red.svg)](https://github.com/the-shop/mitnc/blob/main/LICENSE)
[![Buy Me a Coffee](https://img.shields.io/badge/Buy%20Me%20a%20Coffee-theesfeld-FFDD00?logo=buymeacoffee&logoColor=111111)](https://buymeacoffee.com/theesfeld)
[![GitHub Sponsors](https://img.shields.io/badge/Sponsor-theesfeld-ea4aaa?logo=githubsponsors&logoColor=white)](https://github.com/sponsors/theesfeld)

per-buffer background colors in GNU Emacs, using built-in face remapping so it doesn't mess with text or overlays.

i wrote this so i could tell different buffers apart at a glance — `*scratch*`, `*Warnings*`, org files, TRAMP remote buffers, whatever — without having to stare at the modeline. zero external dependencies; set rules by buffer name, major mode, file extension, or any custom predicate, and tweak opacity so it blends cleanly with your theme.

## what it does

- solid colors (hex or named colors) blended with your theme via adjustable opacity
- per-buffer settings using native Emacs face remapping (zero dependencies)
- automatic assignment by buffer name/regexp, major mode, file extension, or custom predicate (e.g. `file-remote-p`)
- interactive commands to set, toggle, clear, or tweak opacity on the fly (`customize-group` supported)

## Installation

### Using `use-package` with VC

```elisp
(use-package buffer-background
  :vc (:url "https://github.com/theesfeld/buffer-background")
  :ensure t
  :custom
  ;; Set default opacity
  (buffer-background-opacity 0.3)
  :config
  ;; Configure different backgrounds for different buffer types
  (setq buffer-background-color-alist
        '(;; Simple color assignments
          ("*scratch*" . "#2d2d2d")
          ("*Messages*" . "#1a1a1a")
          
          ;; Color with custom opacity
          ("*Warnings*" . (:color "#3d1a1a" :opacity 0.8))
          
          ;; Major modes with colors
          (org-mode . (:color "#1e1e2e" :opacity 0.9))
          (python-mode . (:color "#002b36" :opacity 0.8))
          
          ;; File extensions
          ((file . "txt") . (:color "#1c1c1c" :opacity 0.7))
          
          ;; Custom predicates for special conditions
          ((lambda (buf)
             (file-remote-p default-directory))
           . (:color "#1a1a3d" :opacity 0.8))))
  
  ;; Enable global mode for automatic buffer assignment
  (buffer-background-global-mode 1)
  
  ;; Optional: Set up keybindings
  :bind (("C-c b c" . buffer-background-set-color)
         ("C-c b t" . buffer-background-toggle)
         ("C-c b x" . buffer-background-clear)
         ("C-c b o" . buffer-background-set-opacity)
         ("C-c b s" . buffer-background-show-color-source)))
```

### Manual Installation

1. Download `buffer-background.el`
2. Place it in your Emacs `load-path`
3. Add to your init file:

```elisp
(require 'buffer-background)
```

## Quick Start

1. **Set color background for current buffer:**
   ```elisp
   M-x buffer-background-set-color RET #2d2d2d
   ```

2. **Toggle background on/off (current buffer only):**
   ```elisp
   M-x buffer-background-toggle
   ```

3. **Set up automatic backgrounds:**
   ```elisp
   ;; Using buffer-background-color-alist
   (setq buffer-background-color-alist
         '(;; Simple assignments
           ("*scratch*" . "#2d2d2d")
           ("*Messages*" . "#1a1a1a")
           
           ;; With custom opacity
           (org-mode . (:color "#1e1e2e" :opacity 0.9))
           (python-mode . (:color "#002b36" :opacity 0.8))))
   (buffer-background-global-mode 1)
   ```

## Commands

### Interactive Commands

| Command | Description |
|---------|-------------|
| `buffer-background-set-color` | Set background color for current buffer |
| `buffer-background-toggle` | Toggle background mode on/off (per-buffer) |
| `buffer-background-clear` | Remove background from current buffer |
| `buffer-background-set-opacity` | Set transparency level interactively |
| `buffer-background-show-color-source` | Show which color would be used for current buffer |

### Convenience Commands

| Command | Description |
|---------|-------------|
| `buffer-background-enable-for-scratch` | Enable background for *scratch* buffer |
| `buffer-background-enable-for-messages` | Enable background for *Messages* buffer |

## Customization Options

Access customization via `M-x customize-group RET buffer-background RET` or set variables directly:

### Core Settings

```elisp
;; Buffer-specific background assignments
(setq buffer-background-color-alist
      '(;; Simple color assignments
        ("*scratch*" . "#2d2d2d")
        ("*Messages*" . "#1a1a1a")
        
        ;; With detailed settings
        ("*Warnings*" . (:color "#3d1a1a" :opacity 0.8))
        (org-mode . (:color "#1e1e2e" :opacity 0.9))
        ((mode . python-mode) . (:color "#002b36" :opacity 0.8))
        ((file . "txt") . (:color "#1c1c1c" :opacity 0.7))
        ((lambda (buf) (file-remote-p default-directory))
         . (:color "#1a1a3d" :opacity 0.8))))

;; Default opacity level (0.0 - 1.0)
(setq buffer-background-opacity 0.3)
```

### Auto-Assignment

```elisp
;; Enable automatic background assignment
(setq buffer-background-auto-enable t)

;; Enable global mode
(buffer-background-global-mode 1)
```

## Buffer Pattern Matching

### For `buffer-background-color-alist`:

- **Exact strings**: `"*scratch*"` matches buffer name exactly
- **Regexp patterns**: `"\\*Help.*\\*"` matches all Help buffers
- **Major mode symbols**: `org-mode` matches all org-mode buffers
- **Mode cons cells**: `(mode . python-mode)` alternative syntax
- **File extension**: `(file . "txt")` matches files ending in .txt
- **Custom predicates**: `(lambda (buf) ...)` for complex matching

### Color Specifications

Colors can be specified as:
- **Hex colors**: `"#ff0000"`, `"#2d2d2d"`
- **Named colors**: `"red"`, `"dark blue"`
- **With opacity**: `(:color "#ff0000" :opacity 0.5)`

## Programmatic Usage

```elisp
;; Apply background to specific buffer
(with-current-buffer "*scratch*"
  (buffer-background-set-color "#2d2d2d")
  (setq-local buffer-background-opacity 0.8)
  (buffer-background-mode 1))

;; Set different backgrounds for different buffer types
(add-hook 'org-mode-hook 
          (lambda ()
            (when (string-match "README" (buffer-name))
              (buffer-background-set-color "#1e1e2e"))))

;; Use with hooks
(add-hook 'buffer-background-after-enable-hook
          (lambda () (message "Background applied to %s" (buffer-name))))
```

## Troubleshooting

### Background Not Showing

1. Check if buffer-background-mode is enabled: `M-x buffer-background-toggle`
2. Verify color is valid: Try a simple hex color like `#ff0000`
3. Check if global mode is enabled: `M-x buffer-background-global-mode`

### Auto-Assignment Not Working

1. Verify `buffer-background-global-mode` is enabled
2. Check `buffer-background-color-alist` patterns match your buffers
3. Ensure `buffer-background-auto-enable` is t
4. Use `buffer-background-show-color-source` to test pattern matching

## Examples

### Basic Setup

```elisp
(use-package buffer-background
  :vc (:url "https://github.com/theesfeld/buffer-background")
  :ensure t
  :custom
  (buffer-background-opacity 0.3)
  :config
  ;; Configure which buffers get backgrounds
  (setq buffer-background-color-alist
        '(("*scratch*" . "#2d2d2d")
          ("*Messages*" . "#1a1a1a")))
  (buffer-background-global-mode 1))
```

### Advanced Configuration

```elisp
(use-package buffer-background
  :vc (:url "https://github.com/theesfeld/buffer-background")
  :ensure t
  :custom
  ;; Set global defaults
  (buffer-background-opacity 0.3)
  (buffer-background-auto-enable t)
  :config
  ;; Comprehensive buffer-to-color mappings
  (setq buffer-background-color-alist
        '(;; === EXACT BUFFER NAME MATCHING ===
          ("*scratch*" . (:color "#2d2d2d" :opacity 0.8))
          ("*Messages*" . "#1a1a1a")
          ("*Warnings*" . (:color "#3d1a1a" :opacity 0.9))
          
          ;; === REGEXP PATTERN MATCHING ===
          ("\\*Help.*\\*" . (:color "#1e1e2e" :opacity 0.85))
          ("\\*Compile.*\\*" . (:color "#2d2d2d" :opacity 0.9))
          ("\\*.*shell.*\\*" . (:color "#1a1a2d" :opacity 0.8))
          
          ;; === MAJOR MODE ASSIGNMENTS ===
          (org-mode . (:color "#002b36" :opacity 0.8))        ; Solarized dark
          (python-mode . (:color "#1a1a2d" :opacity 0.8))     ; Blue tint
          (emacs-lisp-mode . (:color "#2d1a2d" :opacity 0.8)) ; Purple tint
          (c-mode . (:color "#1a1a1a" :opacity 0.85))
          
          ;; === ALTERNATIVE MODE SYNTAX ===
          ((mode . js-mode) . (:color "#2d2d1a" :opacity 0.75))      ; Yellow tint
          ((mode . typescript-mode) . (:color "#1a2d2d" :opacity 0.75)) ; Cyan tint
          ((mode . css-mode) . (:color "#1a2b3c" :opacity 0.75))
          
          ;; === FILE EXTENSION MATCHING ===
          ((file . "md") . (:color "#f8f8f2" :opacity 0.05))  ; Light for readability
          ((file . "txt") . (:color "#1c1c1c" :opacity 0.7))
          ((file . "json") . (:color "#1a1a1a" :opacity 0.7))
          ((file . "yaml") . (:color "#2a2a1a" :opacity 0.7))
          
          ;; === CUSTOM PREDICATE MATCHING ===
          ;; Remote files (TRAMP)
          ((lambda (buf)
             (file-remote-p default-directory))
           . (:color "#1a1a3d" :opacity 0.8))
          
          ;; All programming modes
          ((lambda (buf)
             (with-current-buffer buf
               (derived-mode-p 'prog-mode)))
           . (:color "#1a1a1a" :opacity 0.6))
          
          ;; Test files
          ((lambda (buf)
             (string-match-p "\\(test\\|spec\\)" (buffer-name buf)))
           . (:color "#0a2a0a" :opacity 0.85))   ; Dark green
          
          ;; Dired buffers
          ((lambda (buf)
             (with-current-buffer buf
               (derived-mode-p 'dired-mode)))
           . (:color "#2a2a2a" :opacity 0.7))))
  
  ;; Enable global mode for automatic buffer assignment
  (buffer-background-global-mode 1)
  
  ;; Comprehensive keybindings
  :bind (("C-c b c" . buffer-background-set-color)
         ("C-c b t" . buffer-background-toggle)
         ("C-c b x" . buffer-background-clear)
         ("C-c b o" . buffer-background-set-opacity)
         ("C-c b s" . buffer-background-show-color-source))
  
  ;; Optional hooks
  :hook ((buffer-background-after-enable . (lambda () 
                                             (message "Background applied to %s" (buffer-name))))))
```

## How It Works

The package uses **face remapping** (`face-remap-add-relative`) to change the background color of the `default` face in each buffer. This approach:

- ✅ **Properly integrates** with Emacs' face system
- ✅ **Works reliably** across different themes and configurations  
- ✅ **Respects transparency** through proper color blending
- ✅ **Doesn't interfere** with text display or scrolling

## Requirements

- GNU Emacs 27.1 or later
- Color support (standard in all modern Emacs builds)

## License

`Copyright (c) 2026 TJ Theesfeld <william@theesfeld.net>`

Source-Available under the [MIT + NO CLAUDE License (MITNC-1.0)](LICENSE) (`SPDX-License-Identifier: LicenseRef-MITNC-1.0`, upstream spec: [the-shop/mitnc](https://github.com/the-shop/mitnc)).

## Contributing

Contributions are welcome! Please feel free to submit issues, feature requests, or pull requests.

## Changelog

### Version 2.1.0 (Current)
- **BREAKING**: Removed all image functionality to focus on reliable color backgrounds
- **NEW**: Uses face remapping instead of overlays for proper background integration
- **SIMPLIFIED**: `buffer-background-color-alist` replaces `buffer-background-image-alist`
- **IMPROVED**: Color backgrounds now work reliably and don't interfere with text
- **ENHANCED**: Better opacity handling with proper color blending
- **FIXED**: Toggle function now properly handles per-buffer state and respects user choices
- Verified working implementation with comprehensive tests

### Version 2.0.0
- Enhanced `buffer-background-image-alist` to support per-buffer settings
- Added color background support (now removed in 2.1.0)
- Per-buffer settings for all properties
- Support for detailed plist specifications

### Version 1.0.0
- Initial release with image support