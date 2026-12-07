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

| Key         | What it does                                                                |
| ----------- | --------------------------------------------------------------------------- |
| `C-c m w r` | Pick a worktree and open it in its own tab: status, and diff against target |
| `C-c m w d` | Diff of the current worktree against its target (`C-u`: pick the worktree)  |
| `C-c m w l` | Commits the current worktree has on top of its target (`C-u`: pick it)      |
| `C-c m w v` | Status of another worktree (`magit-worktree-status`)                        |
| `C-c m w w` | Create, move or delete worktrees (`magit-worktree`)                         |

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

### Commenting

`C-c m w n` writes a comment. It opens a small org buffer: `C-c C-c`
saves it, `C-c C-k` discards it. What the comment is about depends on
where point is:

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
| `C-c m w o` | Open the worktree's review file                                   |
| `C-c m w k` | Discard the worktree's review file                                |

Open comments are listed in the status buffer under "Review comments";
`RET` on that section opens the file and `k` discards it.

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
