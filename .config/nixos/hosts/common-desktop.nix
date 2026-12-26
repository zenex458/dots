{ pkgs, ... }: {

  imports = [ ../modules/default.nix ];
  boot = {
    # supportedFilesystems = ["ntfs"];
    kernelPackages = pkgs.linuxPackages_latest;
  };
  programs.nirisetup.enable = true;

  services = {
    seatd.enable = true;
    gnome.gnome-keyring.enable = true;
    journald.settings.Journal = {
      # SystemMaxUse = "250M";
      MaxRetentionSec = "1month";
    };
    dbus.enable = true;
    libinput.enable = true;
    opensnitch.enable = false;
  };

  security = {
    polkit.enable = true;
    pam = {
      services.swaylock = { };
      u2f = {
        enable = true;
        settings = {
          authfile = "/var/keys/u2f_keys";
          cue = true;
        };
      };
    };
    chromiumSuidSandbox.enable = true;
  };

  # powerManagement.powertop.enable = true;
  fonts = {
    enableDefaultPackages = true;
    packages = with pkgs; [
      iosevka
      vista-fonts
      noto-fonts
      noto-fonts-cjk-sans
      noto-fonts-color-emoji
      # aileron
      # uw-ttyp0
      # fira-code
    ];
    fontconfig = {
      defaultFonts = {
        monospace = [ "Iosevka" ];
        sansSerif = [ "Iosevka" ];
        serif = [ "Iosevka" ];
      };
      hinting.style = "slight";
      subpixel.rgba = "rgb";
    };
  };

  environment = {
    sessionVariables = {
      NIXOS_OZONE_WL = "1";
      FREETYPE_PROPERTIES = "cff:no-stem-darkening=0 autofitter:no-stem-darkening=0";
    };

    pathsToLink = [
      "/share/bash-completion"
      "/share/xdg-desktop-portal"
      "/share/applications"
      "/share/zsh"
      "/share/fish"
    ];
  };

  services = {
    upower.enable = true;
    pipewire = {
      enable = true;
      alsa.enable = true;
      alsa.support32Bit = true;
      pulse.enable = true;
      wireplumber.enable = true;
      package = pkgs.pipewire.override { bluezSupport = false; };
    };

    locate = {
      enable = true;
      package = pkgs.plocate;
      output = "/var/cache/locate/locatedb";
      interval = "hourly";
      pruneBindMounts = true;
      pruneNames = [
        ".bzr"
        ".cache"
        ".git"
        ".hg"
        ".svn"
        ".ccls-cache"
        "env"
        "Steam"
        "Music"
        ".local/share/Steam"
        ".steam"
        "target"
        "build"
        ".cargo"
        ".mypy_cache"
        "undo-fu-session"
        "elfeed"
        "eln-cache"
        "chromium"
        "discord"
        "firefox"
      ];
    };
  };
  programs = {
    fuse.userAllowOther = true;
    gamescope.enable = false;
    steam = {
      enable = false;
      remotePlay.openFirewall = false;
    };
    ghidra = {
      enable = true;
      package = pkgs.ghidra;
    };
    wireshark = {
      enable = true;
      package = pkgs.wireshark;
    };
    command-not-found.enable = false;
    nix-index = {
      enable = true;
      enableBashIntegration = true;
      enableFishIntegration = true;
      enableZshIntegration = true;
    };
    obs-studio.enable = true;
    virt-manager.enable = true;
    localsend.enable = true;
    gnupg.agent = {
      enable = true;
      pinentryPackage = pkgs.pinentry-gnome3;
    };
    dconf.enable = true;
    fish.enable = true;
    zsh.enable = true;
    bash.promptInit = ''
      if [ "$LOGNAME" = root ] || [ "$(id -u)" -eq 0 ]; then
      	PS1="\[\e[01;31m\]\[\u@\h:\w\n# \]\\[\e[00m\]"
      else
      	PS1="[\w]\n$ "
      fi
    '';
  };
}
