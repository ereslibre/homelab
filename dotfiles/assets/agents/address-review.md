---
name: address-review
description: Work through the review comments I left on this worktree from Emacs
---

Run `agent-review-file` from the current working directory. It prints the path of this worktree's review file: an org-mode scratch file that lives outside the repository, so it never shows up in git. If the file does not exist or has no `* TODO` entries, say there is nothing to address and stop.

Each entry is a top-level heading: `* TODO <file>:<lines>`, `* TODO <file>` for a comment on a whole file, or `* TODO General` for one on the change as a whole. Under it:

- a property drawer with `:FILE:` (relative to the worktree root), `:LINES:` and `:REVISION:`, which says what I was looking at: a diff range such as `main...HEAD`, a commit, staged or unstaged changes, or the working tree;
- optionally a `#+begin_src` block with the code or diff lines the comment is about (lines org would misread are escaped with a leading comma);
- my comment.

Line numbers may be stale: locate the spot by the excerpt, not the numbers.

For each `TODO` entry, in order:

1. Address it in the code. Follow the repository's own rules (CLAUDE.md/AGENTS.md) as for any other change.
2. Delete the whole entry from the review file once it is resolved.
3. If you disagree, the comment is ambiguous, or it needs a decision from me, do not guess: change its `TODO` to `QUESTION`, keep everything else, and add your reply at the end of the entry under a `** Agent` subheading.

Entries already marked `QUESTION` are waiting for me; leave them alone. When I have answered one I set it back to `TODO`, so read the whole entry, earlier replies included.

When no entries are left, delete the review file itself. Do not commit your changes unless I ask.

Finish with a short summary: which entries you resolved, and which you turned into questions and why.

Additional instructions, if any: $ARGUMENTS
