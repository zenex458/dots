{
  lib,
  pkgs,
  config,
  inputs,
  ...
}:

let
  cfg = config.programs.nirisetup;
in
{
  imports = [ inputs.niri.nixosModules.niri ];
  options.programs.nirisetup = {
    enable = lib.mkEnableOption "nirisetup";
  };
  config = lib.mkIf cfg.enable {
    systemd.user.services.niri-flake-polkit.enable = false;
    niri-flake.cache.enable = false;
    programs.niri = {
      enable = true;
      package = pkgs.niri;
    };
  };
}
