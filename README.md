[![MELPA](https://melpa.org/packages/lazy-ruff-badge.svg)](https://melpa.org/#/lazy-ruff)

<!-- markdown-toc start - Don't edit this section. Run M-x markdown-toc-refresh-toc -->
**Table of Contents**

- [lazy-ruff](#lazy-ruff)
    - [Prerequisites](#prerequisites)
    - [TL;DR Lazy Kickstart](#tldr-lazy-kickstart)
    - [Installation](#installation)
        - [With `use-package` (Recommended)](#with-use-package-recommended)
        - [Manual Install](#manual-install)
    - [Usage](#usage)
        - [Keybindings](#keybindings)
        - [Format/Lint Automatically on Save with the Minor Mode](#formatlint-automatically-on-save-with-the-minor-mode)
        - [Choosing What Ruff Does](#choosing-what-ruff-does)
        - [Formatter and Linter Settings](#formatter-and-linter-settings)
            - [Using ruff.toml or pyproject.toml](#using-rufftoml-or-pyprojecttoml)
            - [Extra Arguments](#extra-arguments)
            - [Custom Ruff Executable](#custom-ruff-executable)
        - [Diagnostics](#diagnostics)
        - [Formatting All Org Source Blocks at Once](#formatting-all-org-source-blocks-at-once)
        - [Multiple Python 'languages' in Org Source Blocks](#multiple-python-languages-in-org-source-blocks)
    - [Upgrading from 0.3.x](#upgrading-from-03x)

<!-- markdown-toc end -->

# lazy-ruff

`Lazy-ruff` is an Emacs integration of the blazingly fast [ruff
formatter/linter](https://docs.astral.sh/ruff). Whether it is marked code
regions, org src blocks or entire python buffers, `lazy-ruff` (hopefully)
offers a simple approach to formatting and linting your Python code with ruff
within Emacs. From my experience `lazy-ruff` operates MUCH faster than any
other formatters/linters currently available (all credits to `ruff` of course),
I am sure you'll agree if you try it out for yourself.

**I hope this package helps speed up your workflow :>**

## Prerequisites
The `ruff` command-line tool must be installed and be available in your
system's PATH, for more information see:
https://docs.astral.sh/ruff/installation/

If you have `pip` or `uv` on your system, a simple call on the shell should
suffice:

``` shell
uv pip install ruff
```

**Emacs 26.1 or later** is required (for `replace-buffer-contents`).

## TL;DR Lazy Kickstart

Add the following to your init.el (or other personalization file):

``` emacs-lisp
(use-package lazy-ruff
  :ensure t
  :bind (("C-c f" . lazy-ruff-lint-format-dwim))
  :config
  (lazy-ruff-global-mode t))
```

That's it! This gives you automatic formatting and linting on save for all
Python buffers, plus `C-c f` as a manual trigger that works in Python buffers,
org source blocks and selected regions.

If you only want the formatter (no linting), add this:

``` emacs-lisp
(use-package lazy-ruff
  :ensure t
  :bind (("C-c f" . lazy-ruff-lint-format-dwim))
  :config
  (setq lazy-ruff-action 'format)
  (lazy-ruff-global-mode t))
```

## Installation
### With `use-package` (Recommended)

If you have [MELPA](https://melpa.org/#/) added to your Emacs config and
[`use-package`](https://github.com/jwiegley/use-package) installed, you can
install `lazy-ruff` with `use-package` and its `:ensure t` directive:

``` emacs-lisp
(use-package lazy-ruff
  :ensure t
  :bind (("C-c f" . lazy-ruff-lint-format-dwim))
  :config
  (lazy-ruff-global-mode t))
```

### Manual Install
Simply install `lazy-ruff` with `M-x package-install RET lazy-ruff RET`

or

You can download the `lazy-ruff.el` elisp file, put it in a place in your
`.emacs.d` directory and load the package by adding the following to your
`init.el` or a personalization file of your choice.
``` emacs-lisp
(add-to-list 'load-path "/path/to/lazy-ruff-directory")
(require 'lazy-ruff)
```

## Usage
### Keybindings

Use the `lazy-ruff-lint-format-dwim` method for your keybinding. This function
will automatically detect the context your cursor/pointer is in and apply
the best fitting `lazy-ruff` method. Here is an example:

``` emacs-lisp
(global-set-key (kbd "C-c f") 'lazy-ruff-lint-format-dwim)
```

Or during the `use-package` call:
``` emacs-lisp
(use-package lazy-ruff
  :ensure t
  :bind (("C-c f" . lazy-ruff-lint-format-dwim)))
```

You can also set up keybindings for each individual method depending on your
use-case, but if you use the `lazy-ruff-lint-format-dwim` method then
`lazy-ruff` will automatically know which method to call depending on the
context your cursor/pointer is in (an `org-babel` code block, a
marked/highlighted region, a Python major mode buffer).

### Format/Lint Automatically on Save with the Minor Mode
`Lazy-ruff` provides a minor mode `lazy-ruff-mode` for automatically using the
formatter/linter *on save* for Python buffers/files. To use this minor mode
globally, add the following line to your Emacs config:

``` emacs-lisp
(lazy-ruff-global-mode t)
```

You can also toggle it on/off in a buffer by calling `M-x lazy-ruff-mode` or do
it globally by calling `M-x lazy-ruff-global-mode`

### Choosing What Ruff Does

The `lazy-ruff-action` variable controls whether `lazy-ruff` runs the linter,
the formatter, or both. It accepts three values:

| Value     | What it does                                    |
|-----------|-------------------------------------------------|
| `'both`   | Run `ruff format` then `ruff check --fix` (default) |
| `'format` | Run only `ruff format`                          |
| `'check`  | Run only `ruff check --fix`                     |

``` emacs-lisp
;; Only use the formatter, skip linting entirely
(setq lazy-ruff-action 'format)

;; Only use the linter, skip formatting
(setq lazy-ruff-action 'check)

;; Use both (this is the default)
(setq lazy-ruff-action 'both)
```

All settings in `lazy-ruff` are `defcustom` variables, so you can also browse
and change them interactively with `M-x customize-group RET lazy-ruff RET`.

### Formatter and Linter Settings

#### Using ruff.toml or pyproject.toml

`lazy-ruff` is designed to respect your project's `ruff.toml` or
`pyproject.toml` configuration. When formatting, ruff receives
`--stdin-filename` pointing to your actual file so it walks up the directory
tree and finds the right config. When linting, the temp file is created in
your project directory for the same reason.

So if you have a `pyproject.toml` like this in your project root, it will
just work:

``` toml
[tool.ruff]
line-length = 79

[tool.ruff.lint]
select = ["E", "F", "I", "UP"]
```

For more on how ruff discovers config files, [have a look
here](https://docs.astral.sh/ruff/configuration/#config-file-discovery).

#### Extra Arguments

You can pass extra arguments to the formatter and linter using
`lazy-ruff-format-args` and `lazy-ruff-check-args`. These are lists of
strings that get appended to the ruff command:

``` emacs-lisp
;; Defaults
(setq lazy-ruff-format-args '("--silent"))
(setq lazy-ruff-check-args '("--fix" "--silent"))
```

For example, to enable unsafe fixes and preview rules for the linter:

``` emacs-lisp
(setq lazy-ruff-check-args
      '("--fix" "--unsafe-fixes" "--preview" "--silent"))
```

Or to set a specific line length for the formatter:

``` emacs-lisp
(setq lazy-ruff-format-args '("--line-length" "79" "--silent"))
```

Note that `--stdin-filename` and the file path are added automatically by
`lazy-ruff`, so you don't need to include those yourself.

#### Custom Ruff Executable

If `ruff` isn't on your PATH or you want to use a specific version, you can
point `lazy-ruff` to it:

``` emacs-lisp
(setq lazy-ruff-executable "/path/to/ruff")
```

### Diagnostics

When `lazy-ruff-action` includes linting (`'check` or `'both`), `lazy-ruff`
can show remaining lint violations in a `*lazy-ruff*` buffer after
formatting. This is controlled by `lazy-ruff-show-diagnostics`:

| Value           | Behavior                                          |
|-----------------|---------------------------------------------------|
| `'interactive`  | Show diagnostics only for manual commands (default) |
| `t`             | Always show, including on save                    |
| `nil`           | Never show diagnostics                            |

``` emacs-lisp
;; Always show diagnostics (including on save)
(setq lazy-ruff-show-diagnostics t)

;; Never show diagnostics
(setq lazy-ruff-show-diagnostics nil)
```

The diagnostics window appears below your current window and sizes itself to
fit the content (up to a third of the window height). Press `q` to dismiss
it. When all violations are resolved, the window closes automatically on
your next DWIM call.

The echo area also tells you what happened:
- **"lazy-ruff: applied"** means ruff made changes to your code.
- **"lazy-ruff: clean"** means no changes were needed and no violations remain.
- **"lazy-ruff: no auto-fixes applied, but lint violations remain"** means ruff
  couldn't fix anything automatically, but there are still issues you need to
  address manually. Check the `*lazy-ruff*` buffer for details.

### Formatting All Org Source Blocks at Once

If you have an org file with multiple Python source blocks you can format
them all in one go with:

``` emacs-lisp
M-x lazy-ruff-lint-format-all-blocks
```

This processes all eligible blocks from bottom to top (so that reformatting
one block doesn't mess up the positions of the others). Diagnostics from all
blocks are collected and shown together at the end.

You can of course also bind this to a key:

``` emacs-lisp
(global-set-key (kbd "C-c F") 'lazy-ruff-lint-format-all-blocks)
```

### Multiple Python 'languages' in Org Source Blocks

By default lazy-ruff only checks for the "python" language in org src blocks,
but you may want to include other python types, e.g. jupyter-python, to be
considered for formatting/linting. You can do this by adding the desired
language to the `lazy-ruff-org-src-languages` list of languages. Here are some
examples with "jupyter-python":
``` emacs-lisp
(add-to-list 'lazy-ruff-org-src-languages "jupyter-python")
```
Or you may want to add it directly during the use-package call.
``` emacs-lisp
(use-package lazy-ruff
  :config
  (add-to-list 'lazy-ruff-org-src-languages "jupyter-python"))
```

## Upgrading from 0.3.x

Version 0.4.0 is a significant rewrite. If you're upgrading from 0.3.x, here
is what changed:

**The six `only-format` / `only-check` toggles are gone.** They've been
replaced by a single `lazy-ruff-action` variable. If you had this:

``` emacs-lisp
;; Old 0.3.x way
(setq lazy-ruff-only-format-block t)
(setq lazy-ruff-only-format-region t)
(setq lazy-ruff-only-format-buffer t)
```

Replace it with:

``` emacs-lisp
;; New 0.4.0 way
(setq lazy-ruff-action 'format)
```

**The command string variables are gone.** `lazy-ruff-check-command` and
`lazy-ruff-format-command` have been replaced by `lazy-ruff-check-args` and
`lazy-ruff-format-args` (lists of argument strings). If you had this:

``` emacs-lisp
;; Old 0.3.x way
(setq lazy-ruff-check-command
  (concat "ruff check --fix --unsafe-fixes -s "
          "--preview "
          "--line-length=79 "
          "--select ALL "
          "--ignore E266,E402"))
```

Replace it with:

``` emacs-lisp
;; New 0.4.0 way
(setq lazy-ruff-check-args
      '("--fix" "--unsafe-fixes"
        "--preview"
        "--line-length" "79"
        "--select" "ALL"
        "--ignore" "E266,E402"))
```

The old variables will produce deprecation warnings if they're still in your
config, so you'll know what to update.

**Other improvements you get for free:** proper project config discovery
(pyproject.toml / ruff.toml), `replace-buffer-contents` for preserving
markers and undo history, error reporting with exit codes and stderr,
`unwind-protect` for temp file cleanup, and lazy-loaded org dependencies.

## Buy Me a Coffee
If you like what I do, you can buy me a coffee to keep me going <3

[![PayPal](https://img.shields.io/badge/PayPal-00457C?style=for-the-badge&logo=paypal&logoColor=white)](https://www.paypal.com/donate/?hosted_button_id=48LL4MH9YQ3PE)
[![BuyMeACoffee](https://img.shields.io/badge/Buy%20Me%20a%20Coffee-ffdd00?style=for-the-badge&logo=buy-me-a-coffee&logoColor=black)](https://buymeacoffee.com/christophermadsen)
