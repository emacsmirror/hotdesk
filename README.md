# hotdesk

hotdesk is a global Emacs minor mode that keeps separate buffer lists for
work, personal tasks, or projects. Switch lists in one frame or keep
different lists in different frames. Save each project as its own desktop,
then load just the projects you need, with their buffers and window layouts.

## Quickstart

**Requires Emacs 29.3 or newer.** With [MELPA](https://melpa.org/#/hotdesk)
configured, run `M-x package-install RET hotdesk RET`. To install from this
repository, run `git clone https://github.com/j-hotlink/hotdesk.git`, then use
`M-x package-install-file RET` and select the checkout's `hotdesk.el`.
Integration with Projectile and Ivy is untested.

A frame's label selects the buffer list you navigate. New buffers opened within
the frame are given the same label. You switch lists by simply changing the frame
label. Try it with two labels you haven't used yet and a few Org files.

1. **Start a work list.**

   - Enable the mode with `M-x hotdesk-mode`.
   - To label your current Emacs frame, press `C-c C-d !`, enter `work`,
     and press `RET`.
   - Press `C-c C-d ?` to show the frame's current label is `work`.
   - Open `brief.org` and `notes.org` with `C-x C-f`, or choose two files
     that aren't already open.
   - Show the work buffer list with `C-x C-b`. Here's an abbreviated view:

     ```text
     *Buffer List: work*
     Buffer       Mode
     notes.org    Org
     brief.org    Org
     *scratch*    Lisp Interaction
     *Messages*   Messages
     ```

2. **Start a personal list.**

   - Change the frame's label to `personal` with `C-c C-d !`. The open
     buffer list redraws for `personal`. `notes.org` keeps its `work`
     label even if it remains on screen. The `personal` list starts with
     just the default entries:

     ```text
     *Buffer List: personal*
     Buffer       Mode
     *scratch*    Lisp Interaction
     *Messages*   Messages
     ```

   - Visit a file you don't already have open, say `family.org`. Its buffer
     picks up the `personal` label. If the list isn't visible, show it with
     `C-x C-b`:

     ```text
     *Buffer List: personal*
     Buffer       Mode
     family.org   Org
     *scratch*    Lisp Interaction
     *Messages*   Messages
     ```

3. **Switch back to work.**

   - Set the frame's label back to `work`. The work list returns, and
     `family.org` keeps its `personal` label:

     ```text
     *Buffer List: work*
     Buffer       Mode
     notes.org    Org
     brief.org    Org
     *scratch*    Lisp Interaction
     *Messages*   Messages
     ```

To switch buffers using the current list, press `C-x b`.

To enable hotdesk globally at startup, add `(hotdesk-mode 1)` to your init
file. If you prefer to load hotdesk straight from a checkout, add the
checkout directory to `load-path` and call `(require 'hotdesk)` first.

## General Use

### 1. Labelling frames (managing buffer lists)

Once `hotdesk-mode` is enabled, labelling a frame is the only setup needed.

A frame labelled `work` uses the `work` buffer list, and its buffer-switch
prompt offers buffers from that list. Changing from one label to another
switches the frame to a different list and redraws the buffer list when visible.
Clearing the label returns the frame to Emacs's standard buffer list and
unfiltered buffer switching.

Setting, changing, or clearing a frame's label leaves buffer labels intact,
and does not change the frame's window layout.

Each frame can have at most one label. Give two frames different labels to
keep their lists separate, or give them the same label to use the same list
in both. The frame title is for display: changing it does not affect the
frame's label or buffer list.

### 2. Labelling buffers (sharing buffers between lists)

A buffer can have several labels, one for each list it belongs to. For
example, `notes.org` can appear in both `work` and `personal`. A newly
opened buffer automatically gets the current frame's label (with some
exceptions for special buffers or [label rules](#2-restricting-labels)).
Lists grow as you work without manual labelling.

When you visit an already-open buffer, it keeps its existing labels: the
frame's label is not added to it, even if visited from a different frame.
Adding an already-open buffer to a list is an opt-in.

You can visit any buffer from any frame. If its name doesn't appear in the
current list's switch completions, type the full name or use
`M-x switch-to-buffer` directly.

To manage a buffer's labels directly without an editor:

  - `C-c C-d =` show the current buffer's labels
  - `C-c C-d +` add the frame's label to the buffer to include it in this frame's list
  - `C-c C-d -` remove this frame's label and hide the buffer; do not close the buffer

Alternatively, use the list editor to edit a single buffer's labels, or the grid editor
to manage label assignments across the session.

#### List Editor (edit one buffer's labels)

The list editor is opened with `C-c C-d l`, and provides a UI to quickly modify
the current buffer's labels, and so assign or remove it from multiple lists.

Suppose you want `notes.org` in `personal` as well as `work`:

1. Visit `notes.org` with `M-x switch-to-buffer`.
2. Open the list editor from `notes.org` with `C-c C-d l`. The `work` label
   is checked and `personal` is unchecked:
   ```text
   notes.org  Label
   [ ]        personal
   [x]        work
   ```
3. To add `notes.org` to the `personal` list, place point on the `personal`
   checkbox and press `SPC`:

   ```text
   notes.org  Label
   [x]        personal
   [x]        work
   ```

Both lists now offer `notes.org`; either way you reach it, you're editing
the same buffer. To leave the editor, press `q`.

#### Grid Editor (edit all buffer labels)

Open the grid with `C-c C-d g`. Each row is a buffer and each column is a
label. Each cell indicates membership, which you can edit directly where
the rules allow it. This excerpt shows the grid after sharing `notes.org`
and applying the [label rules](#2-restricting-labels). Those rules block
`family.org` from `work` and `brief.org` from `personal`:

```text
*Buffer*       [0]personal   [1]work
*Messages*      *             *
brief.org                    [x]
family.org     [x]
notes.org      [x]           [x]
```

Legend:

- `[x]` An assigned label
- `[ ]` An assignable label
- `  *  ` A whitelisted buffer present in the list, without an assigned label.
  Explicit assignment overwrites this and shows `[x]`.
- `   ` A blacklisted (blank cell) means a rule blocks the assignment.
  `family.org` has a blank under `work` and a check under `personal`.
- `[1]` The number in a column header counts frames using that label. Here the
  frame is assigned `work`; `personal` still has buffers even with no frame. As
  you add labels for other projects, each gets a column of its own.

To toggle cells, place point on a cell and press `SPC`.

To visit a buffer from the grid without changing its labels, press `RET`
on its row. To show major modes, press `m`. To leave the grid, press `q`.

## Common Patterns

### 1. Multiple frames in one session

With one frame, change its label whenever you want to switch lists. To keep
`work` and `personal` available side by side, give each its own frame. To
open a second view of `work`, for example to use on another monitor, use
`M-x hotdesk-frame-duplicate` (`C-c C-d *`). It copies the frame's label,
title, and window layout and displays the same live buffers, which you can
then relabel as required.

In Emacs client/server, separate lists let the two frames feel like separate
Emacs instances while sharing session features such as one Org clock. If
the server already has hotdesk enabled, you can set the label when you open
a client frame. Supply a name as well if you want the frame identified in
its title bar:

```sh
emacsclient -n -c -F '((hotdesk-tag . work) (name . "work"))'
```

For a named server, add `-s NAME`.

### 2. Swapping out projects and curated sessions

Export one desktop file per project. Then you can assemble a session by
importing whichever projects you want open together, or swap one project
out without disturbing the others.

1. **Save the projects separately.** If you’re continuing from the quickstart
   and want to save a window layout for `personal` too, give it a frame of
   its own before exporting. Save your files, then use
   `M-x hotdesk-export` (`C-c C-d >`) on `work` and `personal` in turn.
   This writes `work.desktop` and `personal.desktop` to
   `hotdesk-desktop-directory` (`hotdesk/` under `user-emacs-directory` by
   default).
2. **Load the projects you need.** From a new or running session, use
   `M-x hotdesk-import` (`C-c C-d <`) once for each project you want. Import
   `work` and then `personal` to have both open. Missing buffers reopen;
   live buffers keep their unsaved edits, modes, and previous labels. To
   restore saved layouts, including tab-bar tabs, import reuses compatible
   frames with the destination label or creates frames as needed. Frames
   it doesn't reuse stay open. If a saved buffer is unavailable, its
   window shows `*scratch*`.
3. **Swap a project out.** To put `work` aside, export it again (`C-c C-d >`)
   if you want to keep changes to its workspace, then run `M-x hotdesk-kill`
   (`C-c C-d k`) on `work`. It closes the frames and buffers that belong
   only to `work`, offering to save modified files first. `work` is
   removed from your current session. `personal` and shared buffers like
   `notes.org` stay open. Import another project now, or bring `work` back
   from its file (`C-c C-d <`) whenever you need it.

Export follows Emacs's `desktop-save` rules for which buffers to include.
A desktop file records buffer details such as names, modes, and
mode-specific state. It does not store file contents, so remember to save
your files. Import can restore non-file buffers with desktop support, such
as Dired and `M-x shell` buffers, but it cannot restore unsaved edits from
a desktop file.

Saving and restoring frames and window layouts requires
`desktop-restore-frames`, which is enabled by default. Frames marked
`desktop-dont-save` are excluded from export and skipped when import looks
for frames to reuse. Import leaves session globals and the active desktop
in place.

By default, the filename determines the label on import. To import a desktop
file under a different label name you can rename `work.desktop` to
`review.desktop`, or use `(hotdesk-import 'work 'review)` from Lisp to import
the desktop file under a `review` label without renaming the file. Import
ignores the labels stored in the desktop file and instead adds the chosen label
to imported buffers where your label rules allow it. Desktop filenames use
lowercase ASCII letters, digits, hyphens, and underscores; `nil` and Windows
device names on Windows are reserved.

### 3. Merge two saved workspaces

To combine `review.desktop` with `work.desktop`:

1. Open both workspaces with `M-x hotdesk-import` (`C-c C-d <`).
2. To merge their live labels, run `M-x hotdesk-rename` (`C-c C-d r`).
3. Choose `review` as the source and the existing label `work` as the
   destination, then confirm the merge.

Both sets of frames now use `work`, and their buffers share one list. If a
rule blocks the destination label, the affected buffer stays open and loses
only its source label. Generated frame names and titles follow the rename;
custom titles stay as they are.

The merge happens in the running session. Export `work` to replace
`work.desktop` with the combined desktop, or rename the label before
exporting to keep both original files.

### 4. Saving full session desktops

Use Emacs's `desktop-save` and `desktop-read` with `hotdesk-mode` enabled to
save and restore a whole session in a single desktop file. No extra hotdesk
configuration is needed to preserve labels on the frames and buffers Emacs
saves.

If something you expected is missing, check these desktop settings:

- _For Buffers_: `desktop-files-not-to-save`, `desktop-buffers-not-to-save`,
  `desktop-modes-not-to-save`, `desktop-save-buffer`,
  `desktop-buffers-not-to-save-function`

- _For Frames and layouts_: `desktop-restore-frames`, the `desktop-dont-save`
  frame parameter, and `frameset-filter-alist`

- _For Variables_: `desktop-globals-to-save`, `desktop-locals-to-save`

Since `hotdesk-export` produces a native desktop file, filtered for one label,
it's possible (but not recommended) to open exported files as the active desktop
in a fresh session. Enable hotdesk and evaluate:

```elisp
(setq desktop-base-file-name "work.desktop"
      desktop-base-lock-name "work.desktop.lock")
(desktop-read hotdesk-desktop-directory)
```

This restores the label stored at export time, and makes the file active, so that
desktop reuses it for saves. A subsequent `desktop-save` call overwrites the file,
converting it to a full desktop file containing the current session state allowed
by those settings. Prefer `hotdesk-import` when you want to merge a saved desktop
file into the running session instead.

#### Emacs desktop customisations

With `hotdesk-mode` enabled, `desktop-save` and `hotdesk-export` save the
names and working directories of eligible `M-x shell` buffers. To include
a shell in a label's export, assign it a label with `C-c C-d +`.
On `desktop-read` or `hotdesk-import`, existing shells are reused. A missing
shell is started fresh if its saved directory is available. The desktop
file doesn't contain the shell transcript or running process state.

hotdesk also preserves the names of frames included in the desktop.

See [upgrade notes](#upgrade-notes-110) for obsolete legacy code.

### 5. Important distinctions

Emacs `delete-frame` vs `hotdesk-label-kill`

- Closing a frame (eg. `C-x 5 0`) leaves hotdesk's buffer labels unchanged.
  You can still switch back to the label as long as a live buffer or another
  frame uses it. To close the label's unshared buffers and all frames assigned
  to it, use `M-x hotdesk-kill` (`C-c C-d k`). Shared buffers stay open and
  lose only that label.

Emacs `desktop-read` vs `hotdesk-import`

- `hotdesk-export` produces standard Emacs desktop files, filtered by a given label.
  These can be loaded back with `desktop-read`, which makes the file the
  active desktop and can reuse or replace frames depending on settings. `hotdesk-import`
  leaves the active desktop and unrelated frames alone, while restoring layouts on eligible
  destination frames, allowing you to non-destructively extend your session.

## Advanced configuration

### 1. Whitelisting buffers

A whitelisted buffer appears in every list regardless of its labels. The
default names in `hotdesk-buffer-whitelist` are `*scratch*` and `*Messages*`.
To add `*Help*` to all lists whenever it's open, put this in your init file:

```elisp
(with-eval-after-load 'hotdesk
  (add-to-list 'hotdesk-buffer-whitelist "*Help*"))
```

### 2. Restricting labels

Use `hotdesk-buffer-deny-label-predicates` to control which buffers can pick
up a label, whether automatically or through an editor or command. This is
useful when, for example, Org Agenda automatically opens files but you don't
want them added to a frame's list. Each predicate is called with the
buffer and the proposed label. If any predicate returns non-nil, the assignment
is skipped. Rules prevent new assignments; existing labels stay as they are.

This example keeps selected work and personal buffers out of each other's
lists by name. It also limits files under `~/projects/prototype/` to the
`prototype` label, and other Elixir buffers to `elixir`. The first matching
rule in this predicate takes precedence, so an Elixir file under that
directory follows the directory rule:

```elisp
(with-eval-after-load 'hotdesk
  (add-to-list
   'hotdesk-buffer-deny-label-predicates
   (lambda (buffer label)
     (let ((name (buffer-name buffer))
           (mode (buffer-local-value 'major-mode buffer))
           (file (buffer-file-name buffer)))
       (cond
        ((and file (file-in-directory-p file "~/projects/prototype/"))
         (not (eq label 'prototype)))
        ((eq mode 'elixir-mode) (not (eq label 'elixir)))
        ((eq label 'work) (member name '("family.org" "holidays.org")))
        ((eq label 'personal) (member name '("brief.org" "projects.org"))))))))
```

The hotdesk list and grid editors show blocked assignments as blank cells.
You can still open and visit `family.org` in a `work` frame via Org Agenda
or `C-x C-f`. However without a `work` label assigned, `family.org` remains
out of the work list and switch completions, and drifts naturally out of scope
as you work.

If `family.org` is presented by Org Agenda, but not of interest now, you can
dismiss it immediately with `C-c C-d -`, which still leaves the buffer open.

If you add or change a rule later, remove any unwanted existing labels yourself.

## Key reference

### 1. Frame commands

| Key | Action |
| --- | --- |
| `C-c C-d !` | Set the frame's label. Existing buffer labels stay the same. |
| `C-c C-d ?` / `C-c C-d $` | Show or clear the frame's label. An unlabelled frame uses the global buffer list. |
| `C-c C-d @` | Set the frame title. The default comes from `hotdesk-frame-title-format`. |

### 2. Buffer commands

| Key | Action |
| --- | --- |
| `C-c C-d =` | Show the current buffer's labels. |
| `C-c C-d +` / `C-c C-d -` | Add the frame's label, or remove it and hide the buffer without killing it. |
| `C-c C-d b` | Switch buffers for the current label (`M-x hotdesk-buffer-switch`). |
| `C-c C-d C-b` | Show `*Buffer List: <label>*` (`M-x hotdesk-listing-show`). |
| `C-c C-d l` / `C-c C-d g` | Open the current buffer's list editor or the global grid editor. |

By default `C-x b` and `C-x C-b` run hotdesk's switch and list commands, as
in the quickstart. To keep the usual Emacs bindings, customize
`hotdesk-overload-default-keys` to `nil` before enabling the mode:

```elisp
(setq hotdesk-overload-default-keys nil)
```

The `C-c C-d b` and `C-c C-d C-b` bindings still give you scoped navigation.
The standard commands are available by name from any frame: use
`M-x list-buffers` for the global `*Buffer List*` and `M-x switch-to-buffer`
for unfiltered buffer switching.

## 1.1.0

### Changes

- **Per-label desktops:** Export one workspace as a native desktop file and
  import selected projects into a session, optionally under different labels.
- **Workspace commands:** Close a project with `hotdesk-kill` and bring it
  back from its file. Use `hotdesk-rename` to rename or merge live projects.
  Duplicate a frame to get another view of the same workspace.
- **Shell persistence:** Desktop saves include `shell-mode` buffer names
  and working directories without an extra handler in your init file.
- **Predictable membership:** Visiting an already-open buffer or changing
  a frame's label preserves existing buffer labels. The grid stays in sync
  as buffers open, close, or change names, marks whitelisted entries, and
  counts frames per label.
- **Command names:** Related commands now use names such as
  `hotdesk-frame-set-label` and `hotdesk-buffer-switch`. The 1.0.0 command
  names remain available as aliases.
- **Frame name persistence** The mode now saves the frame name into desktop
  files by default.

<a name="upgrade-notes-110"></a>
### Upgrade notes

hotdesk now supplies the shell handler while the mode is enabled. If you used
the shell snippet from an older README, you can remove it. Custom handlers
and per-buffer save settings are still honored.

Similarly, the mode now saves frame names into desktop files by default,
and legacy code for this can also be removed.

**_Obsolete Legacy code_**

```elisp
;;
;;  save frame names
;;
(push '(name . nil) frameset-filter-alist)

(require 'desktop)

;;
;;  save shell buffers
;;
(defun hotdesk-desktop-save-shell-buffer ( _dirname )
  "Determine necessary data to save the current shell buffer."
  `(:dir ,default-directory))

(defun hotdesk-desktop-shell-mode-hook ()
  "Setup saving of shell buffers."
  (setq-local desktop-save-buffer 'hotdesk-desktop-save-shell-buffer))

(add-hook 'shell-mode-hook 'hotdesk-desktop-shell-mode-hook)

;;
;;  restore shell buffers
;;
(defun hotdesk-desktop-restore-shell-buffer (_buffer-filename buffer-name buffer-misc)
  "Restore a shell buffer using the provided buffer name and misc data."
  (let ((default-directory (plist-get buffer-misc :dir)))
    (shell buffer-name)))

(add-to-list 'desktop-buffer-mode-handlers
             '(shell-mode . hotdesk-desktop-restore-shell-buffer))

```
