{ pkgs, ... }:
let
  toggle-dunst = pkgs.writeScriptBin "toggle-dunst" (builtins.readFile ../linux/toggle-dunst.sh);
  mpv-yt = pkgs.writeScriptBin "mpv-yt" (builtins.readFile ../linux/mpv-yt.sh);
  change-audio = pkgs.writeScriptBin "change-audio" (builtins.readFile ../linux/rofi-change-audio.sh);
  kolide-vm = pkgs.writeScriptBin "kolide-vm" (builtins.readFile ../linux/kolide.sh);
  provision-nix = pkgs.writeScriptBin "provision-nix" (builtins.readFile ../linux/provision-nix.sh);
  share-rodir = pkgs.writeScriptBin "share-rodir" (builtins.readFile ../linux/share-rodir.sh);
in
{
  environment.systemPackages = [
    toggle-dunst
    mpv-yt
    change-audio
    kolide-vm
    provision-nix
    share-rodir
  ];
}
