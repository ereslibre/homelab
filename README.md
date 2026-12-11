# Personal homelab

## Bootstrap a machine

```
# sudo nixos-install --flake "github:ereslibre/homelab#<hostname>"
```

## Update a machine

```
# sudo nixos-rebuild --flake "github:ereslibre/homelab#$(hostname)" switch
```

## Specific node tailscale configuration

### nuc-1

```
# sudo tailscale up --accept-dns=false --accept-routes --advertise-routes=10.0.1.0/24,10.0.2.0/24,10.0.3.0/24,10.0.4.0/24
```

### nuc-2

```
# sudo tailscale up --accept-dns=false
```

### nuc-3

```
# sudo tailscale up --accept-dns=false
```

## cpi-1 … cpi-7 (headless PoE Pi fleet)

Seven rack-mounted PoE-powered Pi 4 Bs. Each host is fully described
by its integer index via `mkCpi` in `flake.nix`; see
[`common/headless-pi/README.md`](common/headless-pi/README.md) for the
bring-up procedure.


## Reviewing a worktree from Emacs

An agent works in a git worktree; the review happens in magit, and the
comments go back to the agent through a scratch org file. The code is
in [`dotfiles/programs.nix`](dotfiles/programs.nix) and
[`dotfiles/assets/emacs/agent-review.el`](dotfiles/assets/emacs/agent-review.el).

### Opening a worktree

| Key             | What it does                                                                |
| --------------- | --------------------------------------------------------------------------- |
| `C-c m w r`     | Pick a worktree and open it in its own tab: status, and diff against target |
| `C-u C-c m w r` | The same, with the tests in the diff collapsed (see below)                  |
| `C-c m w d`     | Diff of the current worktree against its target (`C-u`: pick the worktree)  |
| `C-c m w l`     | Commits the current worktree has on top of its target (`C-u`: pick it)      |
| `C-c m w v`     | Status of another worktree (`magit-worktree-status`)                        |
| `C-c m w w`     | Create, move or delete worktrees (`magit-worktree`)                         |

The target is the branch the worktree's branch sits on: the remote's
default branch, or the branch of another worktree if it is stacked on
one.

Tabs are hidden; switch with `C-x t o` or `C-x t RET`. `C-x p k` closes
the worktree's buffers, which also stops its language server.

### Reading the change

| Key               | Where        | What it does                                         |
| ----------------- | ------------ | ---------------------------------------------------- |
| `RET`             | diff         | Visit the file as of that revision (a blob, to read) |
| `C-RET` / `C-j`   | diff or blob | Visit the worktree file (with direnv and lsp)        |
| `C-c m w h`       | any magit    | Collapse the tests, or show them again               |

To read what the change does before how it is tested, collapse the
tests: open the worktree with `C-u C-c m w r`, or press `C-c m w h` in
any magit buffer (` -tests` shows in the mode line while it is on).
Collapsed, they still show their heading, and `TAB` opens one; it stays
open across refreshes. Collapsed are:

- test files, by path: `tests/`, `__tests__/`, `*_test.go`,
  `test_*.py`, `*.test.ts`, `*.spec.js`, ... (the list is
  `ereslibre/review-test-file-regexps`);
- hunks that only add or remove lines inside tests that live next to the
  code. Rust's `#[cfg(test)]` modules and `#[test]`, `#[tokio::test]`,
  ... functions are found with tree-sitter on both sides of the diff;
  blank lines don't count. Other languages can be added to
  `ereslibre/review-test-ranges-functions`;
- files whose hunks are all like that.

`C-c m w h` lays the files and hunks out again, so ones opened or closed
by hand go back to how they start.

### Commenting

`C-c m w n` writes a comment. It opens a small org buffer: `C-c C-c`
saves it, `C-c C-k` discards it. While it is open, what the comment is
about stays highlighted in the buffer it was taken from, and is named in
the header of the comment buffer. What that is depends on where point
is:

| Where                               | The comment is about                 |
| ----------------------------------- | ------------------------------------ |
| magit, on a diff line               | that line                            |
| magit, with a region inside a hunk  | those lines                          |
| magit, on a hunk heading            | the hunk                             |
| magit, on a file heading            | the file                             |
| magit, anywhere else                | the change as a whole                |
| file or blob buffer                 | the current line, or the region      |
| file or blob buffer, with `C-u`     | the file                             |
| dired                               | the file at point                    |

To comment on a whole file rather than on lines of it:

- in magit, `C-c m w n` on the file's heading (the `modified   <file>`
  line), or `C-u C-c m w n` from anywhere inside its hunks;
- in the file itself, or in a blob of it, `C-u C-c m w n`;
- in dired, `C-c m w n` on the file.

The entry is then titled with the file alone (`* TODO <file>`), with no
line numbers and no excerpt, and the agent takes the comment as being
about the file as a whole.

| Key         | What it does                                                      |
| ----------- | ----------------------------------------------------------------- |
| `C-c m w n` | Comment on what point is on (see above)                           |
| `C-c m w o` | Open the worktree's review file, at the comment point is on       |
| `C-c m w x` | Delete the comment point is on                                    |
| `C-c m w k` | Discard the worktree's review file                                |
| `C-c m w ]` | Move to the next comment shown in the buffer                      |
| `C-c m w [` | Move to the previous one                                          |
| `C-c m w t` | Hide the comments shown in buffers, or show them again            |

### Seeing what was commented

Open comments are shown where they belong. In magit diffs (the status
buffer included) and in file and blob buffers, the lines a comment is
about are highlighted and the comment sits in a box right below them,
with its state, what it is about and the revision it was taken on. A
comment on a whole file is under the file's heading in a diff, and at
the top of the file itself. In graphical frames the lines are marked in
the fringe as well.

A comment is placed by its excerpt, like the agent does, and by its line
numbers when the excerpt is not there: one taken on `main...HEAD` also
shows in the diff of the unstaged changes and in the file, as long as
the lines exist there. Collapsing a hunk or a file hides its comments.

The status buffer lists all of them under "Review comments", comments on
the change as a whole included, which have no lines to be shown on:

| Key   | Where           | What it does                                     |
| ----- | --------------- | ------------------------------------------------ |
| `TAB` | a comment       | Unfold the whole comment                         |
| `RET` | a comment       | Visit the code it is about                       |
| `k`   | a comment       | Delete it                                        |
| `RET` | section heading | Open the review file                             |
| `k`   | section heading | Discard the review file                          |

All of it follows the review file: comments go away as the agent
resolves them, and come back as `QUESTION` with its reply in the box.

### Handing over to the agent

Run `/address-review` in the agent (`$address-review` in Codex). It
resolves the `TODO` entries, deleting each one as it goes and the file
itself once none are left. An entry it could not settle comes back as
`QUESTION` with its reply under `** Agent`: answer in the file
(`C-c m w o`), set it back to `TODO` and run the skill again.

The file lives in `~/.cache/agent-review/`, outside the worktree, so
there is nothing to ignore or to commit by mistake. `agent-review-file`
prints its path for the current worktree. Files of worktrees that no
longer exist are pruned whenever a comment is saved.
