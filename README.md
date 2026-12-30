# git-islands

English | [简体中文](README.zh-CN.md)

![The Commit tool window, a side-by-side diff and the Git log with its graph, branches and details panes](docs/hero.png)

IntelliJ-style Git tool windows for Emacs, drawn in Emacs and driven by
[Magit](https://magit.vc).

- **Commit tool window**: changed files grouped by changelist and folder.
  A file's checkbox is the index, so checking a file stages it. The
  commit message sits below, with Amend and Commit and Push.
- **Git log**: commits with their graph, filters by branch, user, date,
  path and text, a branches pane and a details pane. Above the history,
  select Unstaged, Staged, Untracked or Conflicts to see the files in that
  group. Open a file with Enter or a double-click. A partially staged file
  appears in both Unstaged and Staged, each showing its own diff. Press
  `g` in the log to refresh local changes and history. Select several
  commits with Shift and Cmd-click to cherry-pick, revert or compare them.
- **Branches popup**: checkout, new branch, update, push, merge and rebase.
- **Diffs and merges**: side-by-side and unified diffs, with stage and
  revert per change from the gutter and F7 stepping on through a list's
  files, and a three-pane merge for conflicts.
- **Annotate**: blame in the margin, linked to the log.

Magit loads only when a tool window first opens or a command changes a
repository.

## Without an Emacs configuration

The title image above uses a personal Emacs configuration. Here is Git Islands
in `emacs -Q`, loading only the package and its dependencies, with default
fonts, faces and toolbar. [Reproduce this demo](docs/screenshots.md).

![Git Islands in emacs -Q: Commit panel, side-by-side diff and Git log](docs/emacs-q.png)

## Requirements

- Emacs 29.1 or later, with SVG support for the graph, checkboxes and pills
- Magit 4.7 or later
- [expui-icons](https://github.com/wwulfric/expui-icons) 0.2.2 or later (includes the required 14px checkbox resources)
- [tool-islands](https://github.com/wwulfric/tool-islands) 0.1.0 or later, which draws the tool windows' rows, headers and buttons; the faces and sizes below are its own

## Install

With `package-vc` (Emacs 29). expui-icons and tool-islands are in no package
archive, so install them first:

```elisp
(package-vc-install "https://github.com/wwulfric/expui-icons")
(package-vc-install "https://github.com/wwulfric/tool-islands")
(package-vc-install "https://github.com/wwulfric/git-islands")
```

Or from a checkout:

```elisp
(add-to-list 'load-path "/path/to/git-islands")
(require 'git-islands)
```

Nothing is bound by default. Bind the commands you want, or the whole
map under a prefix:

```elisp
(keymap-global-set "C-c g" git-islands-command-map)
;; Or as in IntelliJ:
(keymap-global-set "s-0" #'git-islands-commit-toggle)
(keymap-global-set "s-9" #'git-islands-log-toggle)
(keymap-global-set "C-~" #'git-islands-branches-popup)
```

| Key in the map | Command |
|---|---|
| `c` | `git-islands-commit-toggle`: the Commit tool window |
| `k` | `git-islands-message-focus`: write the commit message |
| `l` | `git-islands-log-toggle`: the Git log |
| `f` | `git-islands-log-file`: the history of the current file |
| `b` | `git-islands-branches-popup`: the branches popup |
| `a` | `git-islands-annotate`: annotate the current file |
| `m` | `git-islands-conflicts`: resolve merge conflicts |

## Fitting it into a configuration

The package supplies usable defaults. Git operations do not require a personal
configuration: editor integration goes through the variables below, and styling
uses package faces. Nothing changes the global theme, font or mode line.

### Start with the defaults

After installing the dependencies, a checkout can be used with:

```elisp
(add-to-list 'load-path "/path/to/git-islands")
(require 'git-islands)
(keymap-global-set "C-c g" git-islands-command-map)
```

Visit a file in a Git repository, then use `C-c g c` for Commit or `C-c g l`
for Log. Under `emacs -Q`, installed packages are not activated automatically:
run `(require 'package)` and `(package-initialize)` first, or supply the
explicit dependency load paths in [the bare demo](docs/screenshots.md).

### Width, row height and fonts

Put settings after `(require 'git-islands)`. UI and diff modules load lazily,
so defer their settings until those modules have defined their faces:

```elisp
(setq git-islands-side-window-width 44
      git-islands-message-window-height 8)
(with-eval-after-load 'tool-islands
  (setq tool-islands-row-height 1.5
        tool-islands-header-height 1.8)
  ;; Use the editor's default font in tool panes only.
  (custom-set-faces '(tool-islands-font ((t (:inherit default))))))
```

The message pane starts at 8 total lines (including header and mode line),
and can be resized manually. Reopening an already visible pane preserves its
height. Set `git-islands-message-window-height` to `0.3` for the previous
fractional height; new windows use the setting.

Width is in columns; row height is in frame character units and header height
is in font units. The default UI font inherits `variable-pitch`. Use
`tool-islands-title` for headings and `tool-islands-text` for list text.

### Log pane widths

The default branches pane uses 15% of the frame width (180–400 pixels),
and details use 22% (240–600 pixels), leaving more room for commit subjects
and authors. The table shows author and date at 720 pixels or wider, date
only at 460–719 pixels, and neither below that. Narrow frames may still hide
the author; details wrap their text to the available width.

You can drag pane dividers or set explicit widths before opening Log. Each
value is `(FRACTION MIN . MAX)`, in frame-relative fraction and pixels.
Existing custom values keep their meaning and take precedence over the new
defaults. For example, to restore the previous allocation:

```elisp
(with-eval-after-load 'git-islands-log
  (setq git-islands-log-refs-width '(0.15 180 . 400)
        git-islands-log-details-width '(0.28 280 . 720)))
```

### Mode lines

New tool buffers show a short label such as `Git Log · project`, without internal
buffer names or paths. Narrow windows omit the repository name; extremely
narrow windows shorten the title with an ellipsis. Hover over the label for
the full repository directory. This affects only the `default` format. The Commit file list always hides its mode line to join
the message pane; the message pane uses this setting. Diff source buffers keep
their own mode lines.

```elisp
(setq git-islands-mode-line-format 'default) ; Short package default.
;; Alternatives; choose one:
;; (setq git-islands-mode-line-format 'none) ; Hide it.
;; (setq git-islands-mode-line-format nil)   ; Keep the inherited mode line.
;; (setq git-islands-mode-line-format '(" " mode-name)) ; Your own format.
```

Existing custom formats, including `(:eval ...)`, are used unchanged. `nil`
retains its previous meaning. After changing the option, run
`M-: (git-islands-set-mode-line)` in each existing tool buffer, or recreate the
buffers. `nil` leaves the current format untouched; recreate the buffer to
restore its mode's inherited format.

### Diff line numbers

Both diff buffers show absolute source line numbers by default. Alignment
filler rows do not change the source line numbers or file contents. Existing
line number styles (including relative or visual) are preserved; closing Diff
restores settings it changed on the working file buffer. This is buffer-local,
so another window showing the same file also sees the temporary numbers.
Global line number settings, fonts and faces are unchanged.

To keep the previous behavior and use only your own line number settings:

```elisp
(with-eval-after-load 'git-islands-diff
  (setq git-islands-diff-line-numbers nil))
```

Set this before opening Diff. The standard `line-number` and
`line-number-current-line` faces control the appearance.

### Diff viewers

As in IntelliJ, the gutter between the two sides holds each change's
actions: the arrow on the left side reverts it, and the checkbox on the
right side stages it, or unstages it when the index has it already.
`C-c C-r` and `C-c C-s` do the same at point. `C-c C-u` switches to the
unified viewer, which shows old lines above new ones and numbers both
sides in the margin; the choice is kept in `git-islands-diff-viewer` for
the next diffs:

```elisp
(with-eval-after-load 'git-islands-diff
  (setq git-islands-diff-viewer 'unified))
```

A diff opened from the Commit panel or a commit's details steps to the
list's next or previous file with `C-c C-f` and `C-c C-b`, or with F7
pressed again past the last change.

Use `C-c C-k` or graphical Escape to restore the original layout. Read-only
panes also accept `q`. After switching buffers, `M-x git-islands-diff-quit`
still closes the current frame's comparison. Close other views of the same
working file in other frames before opening an editable comparison.

Stage and unstage require a complete hunk matching the index. A changed
HEAD, overlapping staged edits, custom content filters or lossy encoding
prevent the operation. Revert edits the working buffer without saving it.
Your editor's auto-save settings still apply. A trailing `∅` marks a missing
final newline.

Comparisons can still display revisions with mixed line endings or a
different encoding. When decoding the base requires a fallback, both
hunk actions are disabled. If the index entry alone is missing, HEAD
comparisons still allow revert. A failed split in a narrow window leaves
the unified view open.

### Optional change previews

Install diff-hl and posframe separately. To enable previews for local Git
files in graphical Emacs, load Git Islands and enable the marker bindings.

```elisp
(require 'git-islands)
(git-islands-hunk-mode 1)
(global-diff-hl-mode 1)
(global-diff-hl-show-hunk-mouse-mode 1)
```

Click a marker to highlight the change and see the original beside the
clicked row. A pure addition shows only the toolbar. Pale orange marks
whitespace changes within a working hunk. Actions still apply to that
whole hunk. Long lines can extend over the sidebar. Use the arrow keys,
Page Up / Page Down, the wheel or the horizontal scroll bar to explore
the original without scrolling the editor.

The preview and both diff views match words across the whole change, so
wrapping a call can leave its unchanged arguments unmarked. Blue marks
replacements, green insertions and gray deletions. A thin bar marks the
corresponding gap for inline edits. The preview ignores one final newline
when both versions have it. Copy and revert preserve the original text.

In a two-pane or unified diff, open the gear menu or press `C-c C-h`.
Settings apply to the current comparison and survive switching views.

| Highlight | What changes |
|---|---|
| Words (default) | Highlight words across lines and navigate by Git hunk. |
| Split changes | Keep word colors and stop at each visible block with `F7` / `S-F7`. |
| Characters | Highlight individual edits within identifiers, numbers and strings. |
| Lines | Show line backgrounds without inline colors. |

Whitespace is visible by default. Ignore leading and trailing spaces,
all horizontal spaces and tabs, or those plus blank lines. Filtering
affects colors and navigation. **Stage and revert always apply to the
whole Git hunk**, including ignored changes. The text, line numbers and
gutter actions stay in place. Inline previews retain their own word view.

Within each hunk the viewer and whitespace markers match informative
lines before repeated braces and blank lines. On refresh, Git supplies
new ranges and the viewer reuses matching text pairs, prioritizing the
current change and visible lines. Expensive changes keep line colors.
Try **Refine current change** to retry one hunk within the same size
and time limits. Comparison runs in Emacs Lisp with no IDE dependency.

In a full unified diff, a long unchanged section keeps three lines at
each edge and folds the middle if at least five lines can be hidden.
Click the summary to expand it. Use `TAB` within a section to toggle it,
`S-TAB` to expand all or `C-c TAB` to collapse all. Search can reveal a
hidden match. The comparison remembers local choices across redraws and
viewer switches while the base range is unchanged. Set
`git-islands-diff-context-lines` to nil to disable folding. Range previews
and both side-by-side panes keep all lines visible.

When scrolling with a precision wheel, the two panes align near one
third of the viewport and account for wrapped rows and differing line
heights. In supported source files, unique single-line calls can anchor
a comparison. For example, replacing `read(x)` with `read(y)` followed by
`log(x)` keeps the argument edit separate from the new call. When final
newlines or trailing blank lines differ, the viewer can also pair a run
of calls to the same function in order. Nested and incomplete calls use
the normal cross-line matching.

If a redraw fails and the viewer reports an incomplete display, it blocks
hunk actions. Close the comparison with `C-c C-k` and reopen it.

Use `p` / `n` to navigate, `c` to copy the original text and `q` to dismiss.
Press `e` for Diff for Range, with one surrounding line on each side and
the original line numbers. Reverting there closes the comparison.
The viewer prefers two panes at 94 columns or more. Use `C-c C-u` to
switch views. Reference changes and ambiguous locations are read-only.
On working changes, `r` asks before reverting a single change in the editor.
With staged changes hidden and no explicit revision, `S` in the preview
stages that change against the index. Terminal sessions and custom
renderers keep their own behavior.

Choose **Commit this change** or press `C`, enter a message in the
minibuffer and confirm the file and line. The file must be saved, tracked
and unstaged. The command commits just this working hunk through Magit
with a private index, preserving other staged files. If a hook changes
the committed tree or a concurrent writer changes the file's index entry,
inspect `git diff --cached` before proceeding. The commit may already
exist and the real index may need reconciliation.

For integrations, capture a file buffer with
`(git-islands-snapshot-capture (current-buffer) "HEAD")` and pass it to
`git-islands-diff-show-snapshot` with `:line` or `:hunk`. Add `:range t`
to limit the view to a unique change. Snapshots are
read-only by default. Run `make test-hunk` with both optional packages
under `DEPS` to test the integration.

### Selection and diff colors

Load your theme before these snippets. `custom-set-faces` records user face
specs, which take precedence over theme faces. Use both light and dark clauses
if you switch themes. These examples require no personal faces or functions:

```elisp
(with-eval-after-load 'tool-islands
  (custom-set-faces
   '(tool-islands-hl-line
     ((((background dark)) (:background "#30476A"))
      (t (:background "#DCE8FA"))))
   '(tool-islands-hl-line-inactive
     ((((background dark)) (:background "#383B40"))
      (t (:background "#ECEEF2"))))))

(with-eval-after-load 'git-islands-diff
  (custom-set-faces
   '(git-islands-diff-added
     ((((background dark)) (:background "#243D2B" :extend t))
      (t (:background "#E3F3E6" :extend t))))
   '(git-islands-diff-deleted
     ((((background dark)) (:background "#492D32" :extend t))
      (t (:background "#F8E4E7" :extend t))))))
```

File status colors (`git-islands-modified`, `git-islands-added`,
`git-islands-deleted`, `git-islands-untracked`, `git-islands-conflict`) live in
`git-islands-faces.el`. Diff colors live separately in `git-islands-diff.el`,
including `git-islands-diff-modified`, `git-islands-diff-word`,
`git-islands-diff-filler` and the paler filler tints
`git-islands-diff-filler-added` and `git-islands-diff-filler-modified`.

Defaults inherit the editor font and selection faces, with square selections
and text action buttons. Commit and Log omit refresh and hide icons; use `g`
and `q`. Log's `C` still clears filters.

For rounded selections, set `tool-islands-hl-radius` and
`tool-islands-hl-margin` after loading `tool-islands`. Keep
`tool-islands-row-inset` at least their sum. For rounded buttons, set
`tool-islands-button-render-function` to `tool-islands-button-rounded` after
loading `tool-islands`; customize `tool-islands-button-radius` (nil means
pill-shaped), `tool-islands-button-padding`, and the button faces.
A custom renderer takes `(label primary)` and returns a display string;
Git Islands adds click handling, hover and help text. The default renderer is
`tool-islands-button-text`. See the example below for an opt-in styled setup.

Header backgrounds and typography use `tool-islands-header` across all panes.
The header uses a one-pixel inset `:box` at its actual edges; customize its
color or set it to nil to hide it. Height is measured from the header font,
with room for icons and rounded buttons. `tool-islands-header-padding` controls
the minimum padding above and below content. `tool-islands-header-ascent` defaults to nil for automatic
vertical centering; explicit percentages remain supported.
For exact alignment with another editor component, set
`tool-islands-header-space-function` to a function taking WIDTH and returning
a spacer display spec. Nil retains the automatic default measurements.
Keep `tool-islands-font` limited to font attributes: inheriting `default`
on inline text also imports its background, covering the header beneath it.

The commit message body keeps at least four frame text lines after layout
changes; customize `git-islands-message-min-body-lines` (zero disables this).
Diff wraps long lines to the width of each pane and
restores each buffer’s prior wrapping settings on exit. Highlight overlays and
filler lines preserve the buffer’s default line-height and line-spacing. Narrow Diff headers
shorten paths (full text in the tooltip) and retain essential navigation.

[examples/style.el](examples/style.el) combines these settings into an optional,
standalone file. Load it after your theme with
`(load "/path/to/git-islands/examples/style.el")`. It illustrates package styling;
the title image also uses editor-wide personal styling.

Apply styling before opening panes. Existing text faces can update immediately,
but SVG images, header remappings and row geometry may need rebuilding. Save
any commit message, kill the affected tool buffers and reopen the panes to apply
all changes; toggling visibility alone reuses buffers. This release does not
promise live restyling of every open pane.

### Editor integration callbacks

| Variable | Contract and default |
|---|---|
| `tool-islands-header-function` | Receives a header mode line format; returns a mode line format. Defaults to `identity`. Runs in the tool buffer during redisplay; the selected window may differ. Keep it cheap and free of side effects. |
| `tool-islands-background-function` | No arguments; returns an Emacs color string or `nil`. Runs in the tool buffer during drawing/setup. Default `nil` uses the default face background. Recreate buffers to update header remappings. |
| `git-islands-with-anchor-function` | Receives `ANCHOR` and `READ`, both zero-argument functions. `ANCHOR` returns frame pixel position `(X Y 0)`, or `nil` if no log window exists; evaluate it when positioning. Call `READ` synchronously in the invoking filter's context, return its result and preserve quit/errors. Default just calls `READ`. |
| `git-islands-fallback-directory-function` | No arguments; returns a directory string or `nil`, in the invoking command's buffer when no repository was found. Default `nil` supplies no fallback. |
| `git-islands-side-window-width` | Positive column count, or a zero-argument function returning one. Default 40. Called during opening/resizing; do not assume a tool buffer is current. Set before opening the pane. |
| `git-islands-side-window-hook` | Zero-argument hook, before displaying Commit windows, after creating their buffers. Runs in the invoking buffer; return values are ignored. Default empty. Can make room by hiding another sidebar. |
| `tool-islands-line-end-inset` | Pixels reserved at the right of headers, or a zero-argument function returning them while drawing. Default 0; useful when your editor draws rounded corners. |

Callbacks are optional. For example, these complete implementations preserve
ordinary headers and minibuffer behavior:

```elisp
(setq tool-islands-header-function (lambda (format) format)
      tool-islands-background-function (lambda () nil)
      git-islands-with-anchor-function
      (lambda (_anchor read) (funcall read)))
```

Header wrappers must preserve the supplied format and its button properties.
Popup adapters should preserve the invoking buffer/window context. These
callbacks are consulted on subsequent calls; they do not rebuild existing
rendered content automatically. See each variable's docstring for details.

`git-islands-status-functions` is a separate functional integration hook, called
with a repository root when its status changes. `git-islands-status` returns the
latest snapshot for a file tree or status bar. Styling does not require this hook.

Git views depend directly on `tool-islands`; use its functions, variables and
faces when customizing shared UI pieces.

## Development

```sh
make compile   # byte-compile, warnings as errors
make test      # run the ERT suite
```

The Makefile looks for dependencies under `DEPS`, one directory each:
by default beside this checkout, as when it is a submodule next to
Magit, expui-icons and tool-islands.  Point it elsewhere with, say,
`make test DEPS=~/.emacs.d/elpa`.

## License

Apache License 2.0; see [LICENSE](LICENSE).
