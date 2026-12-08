{pkgs, ...}: let
  sshKeys.ereslibre = import ./ssh-keys.nix;
in {
  users = {
    mutableUsers = false;
    defaultUserShell = pkgs.zsh;
    users.ereslibre = {
      isNormalUser = true;
      extraGroups = ["dialout" "wheel"];
      uid = 1000;
      openssh.authorizedKeys.keys = sshKeys.ereslibre;
    };
    users.root = {openssh.authorizedKeys.keys = sshKeys.ereslibre;};
  };
}
