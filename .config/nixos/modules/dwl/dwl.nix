{
  lib,
  pkgs,
  config,
  ...
}:

let
  cfg = config.programs.dwlpatches;
in
{
  options.programs.dwlpatches = {
    enable = lib.mkEnableOption "dwlpatches";
  };
  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !config.programs.niri.enable;
        message = "`programs.niri' and `programs.dwlpatches' cannot both be enabled";
      }
    ];

    programs.dwl = {
      enable = true;
      package = (pkgs.dwl.override { configH = ./dwl-config.h; }).overrideAttrs (oldAttrs: {
        patches = oldAttrs.patches or [ ] ++ [
          ./pertag.patch
          ./autostart-0.8.patch
          ./focusonurgent.patch
          ./warpcursor.patch
          ./accessnthmon.patch
        ];
      });
    };

    xdg.portal.enable = true;
    xdg.portal.config = {
      common = {
        default = [ "gtk" ];
        "org.freedesktop.impl.portal.ScreenCast" = [ "wlr" ];
        "org.freedesktop.impl.portal.Screenshot" = [ "wlr" ];
        "org.freedesktop.impl.portal.Secret" = [ "gnome-keyring" ];
      };
    };
    xdg.portal.extraPortals = [
      pkgs.xdg-desktop-portal-wlr
      pkgs.xdg-desktop-portal-gtk
    ];

    xdg.portal.wlr.enable = true;
    xdg.portal.wlr.settings = {
      screencast = {
        output_name = "HDMI-A-1";
        max_fps = 30;
        chooser_type = "simple";
        chooser_cmd = "${pkgs.slurp}/bin/slurp -f 'Monitor: %o' -or";
      };
    };
  };
}
