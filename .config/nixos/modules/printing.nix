{
  lib,
  pkgs,
  config,
  ...
}:

let
  cfg = config.services.printingsetup;
in
{
  options.services.printingsetup = {
    enable = lib.mkEnableOption "printingsetup";
  };
  config = lib.mkIf cfg.enable {
    services = {
      printing = {
        enable = true;
        drivers = [
          # pkgs.gutenprint
          pkgs.gutenprintBin
          pkgs.epson-escpr
          pkgs.epson-escpr2
          # pkgs.foomatic-db-ppds-withNonfreeDb
          #      pkgs.foomatic-db-nonfree
        ];
      };
      avahi = {
        enable = true;
        nssmdns4 = true;
        openFirewall = true;
      };
    };
  };
}
