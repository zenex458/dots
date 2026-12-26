{
  lib,
  config,
  inputs,
  ...
}:

let
  cfg = config.boot.lanzabootesetup;
in
{
  imports = [ inputs.lanzaboote.nixosModules.lanzaboote ];
  options.boot.lanzabootesetup = {
    enable = lib.mkEnableOption "lanzabootesetup";
  };
  config = lib.mkIf cfg.enable {
    boot = {
      loader.systemd-boot.enable = lib.mkForce false;
      lanzaboote = {
        enable = true;
        pkiBundle = "/etc/secureboot";
      };
    };
  };
}
