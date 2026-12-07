# Prints where the review comments of the git worktree around the current
# directory live. Emacs writes that file and the agents read it, so both ask
# this one script rather than each deriving the path on its own.
#
# The file sits outside the worktree on purpose: nothing to gitignore, nothing
# that can be committed by accident, and nothing left behind in the checkout.
{pkgs}:
pkgs.writeShellApplication {
  name = "agent-review-file";
  runtimeInputs = [pkgs.coreutils pkgs.git];
  text = ''
    top=$(git rev-parse --show-toplevel)
    printf '%s/agent-review/%s-%s.org\n' \
      "''${XDG_CACHE_HOME:-$HOME/.cache}" \
      "$(basename "$top")" \
      "$(printf '%s' "$top" | sha256sum | cut -c1-12)"
  '';
}
