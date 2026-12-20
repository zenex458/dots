{
  config,
  pkgs,
  lib,
  ...
}:
{
  manual.manpages.enable = true;
  programs = {
    kitty = {
      enable = true;
      shellIntegration.mode = "no-cursor";
      settings = {
        enable_audio_bell = "no";
        cursor_shape = "block";
        cursor_blink_interval = 0.5;
        disable_ligatures = "all always";
        term = "xterm-256color";
        input_delay = 0;
        sync_to_monitor = "no";
        wayland_enable_ime = "no";
        shell = "${pkgs.fish}/bin/fish";
      };
      font = {
        name = "Iosevka";
        size = 12;
      };
      extraConfig = ''
        foreground #bdae93
        background #060606
        selection_foreground #060606
        selection_background #bdae93
        cursor #bdae93
        color0 #444444
        color1 #B33929
        color2 #75B329
        color3 #c0c000
        color4 #2874B2
        color5 #802caa
        color6 #6cb2eb
        color7 #a08a64
        color8 #666666
        color9 #f62b5a
        color10 #47b413
        color11 #e3c401
        color12 #24acd4
        color13 #f2affd
        color14 #13c299
        color15 #bdae93
        url_color #6cb2eb
        url_style single
      '';
    };
    htop = {
      enable = true;
      settings = {
        show_cpu_frequency = 1;
        show_cpu_temperature = 1;
        color_scheme = 6;
        highlight_threads = 1;
        delay = 10;
        fields = with config.lib.htop.fields; [
          PID
          USER
          # PRIORITY
          # NICE
          # M_SIZE
          # M_RESIDENT
          # M_SHARE
          OOM
          STATE
          PERCENT_CPU
          PERCENT_MEM
          # TIME
          ELAPSED
          COMM
          # IO_RATE
        ];
      }
      // (
        with config.lib.htop;
        leftMeters [
          (bar "CPU")
          (bar "GPU")
          (text "Memory")
          (text "Swap")
        ]
      )
      // (
        with config.lib.htop;
        rightMeters [
          (text "Tasks")
          (text "Uptime")
          (text "PressureStallCPUSome")
          (text "PressureStallIOFull")
          (text "DiskIO")
          (text "NetworkIO")
        ]
      );
    };

    nix-index.enable = true;
    bat = {
      enable = true;
      config.theme = "ansi";
    };
    man = {
      enable = true;
      generateCaches = true;
    };
    nh = {
      enable = true;
      clean.enable = false;
      flake = "${config.home.homeDirectory}/Dev/dots/.config/nixos";
    };
    foot = {
      enable = true;
      server.enable = true;
      settings = {
        main = {
          term = "xterm-256color";
          font = "Iosevka:size=12";
          shell = "${lib.getExe pkgs.tmux}";
        };
        tweak = {
          font-monospace-warn = "no";
        };
        mouse.hide-when-typing = "yes";
        cursor = {
          style = "block";
          blink = "yes";
        };
        colors-dark = {
          background = "060606";
          foreground = "bdae93";
          regular0 = "444444"; # black
          regular1 = "B33929"; # red
          regular2 = "75B329"; # green
          regular3 = "c0c000"; # yellow
          regular4 = "2874B2"; # blue
          regular5 = "802caa"; # magenta
          regular6 = "6cb2eb"; # cyan
          regular7 = "a08a64"; # white

          bright0 = "666666"; # black
          bright1 = "f62b5a"; # red
          bright2 = "47b413"; # green
          bright3 = "e3c401"; # yellow
          bright4 = "24acd4"; # blue
          bright5 = "f2affd"; # magenta
          bright6 = "13c299"; # cyan
          bright7 = "bdae93"; # white
        };
      };
    };
    tmux = {
      enable = true;
      shell = "${pkgs.zsh}/bin/zsh";
      aggressiveResize = true;
      prefix = "C-q";
      baseIndex = 0;
      escapeTime = 0;
      historyLimit = 100000;
      keyMode = "emacs";
      mouse = true;
      terminal = "xterm-256color";
      extraConfig = ''
        set-option -g status off
        # only show status bar when there are two or more sessions in a window
        set-hook -g session-window-changed \
        "%if '#{>=:#{session_windows},2}'
        set status
        %else
        set status
        %endif"
        set -g set-titles on
        set -s set-clipboard external
        set -g status-style "nounderscore,fg=#bdae93,bg=#060606"
        set -g pane-active-border-style "fg=#bdae93"
        set -g pane-border-style "fg=#060606"
        set-option -g allow-passthrough on
        setw -g monitor-activity on
        set -g visual-activity on
        set -g status-right ""
        set -g status-left "#{session_group}"
        #if zoomed then show (z), if not, then show the name of the window
        set -g window-status-current-format "#[nounderscore]#{?window_zoomed_flag,#W#(echo \"(Z)\"),#W}"
        set -g window-status-last-style "fg=#a08a64 bg=#060606"
        bind-key c new-window -c "#{pane_current_path}"
        bind-key -n M-v split-window -v -c "#{pane_current_path}"
        bind-key -n M-V split-window -h -c "#{pane_current_path}"
        bind-key -n M-h select-pane -L
        bind-key -n M-j select-pane -D
        bind-key -n M-k select-pane -U
        bind-key -n M-l select-pane -R
        bind-key -n M-H swap-pane -U
        bind-key -n M-J swap-pane -D
        bind-key -n M-K swap-pane -U
        bind-key -n M-L swap-pane -D
        bind-key -n M-C-h resize-pane -L
        bind-key -n M-C-j resize-pane -D
        bind-key -n M-C-k resize-pane -U
        bind-key -n M-C-l resize-pane -R
      '';
    };

    ncmpcpp = {
      enable = true;
      mpdMusicDir = "${config.home.homeDirectory}/Music/Alt";
      settings = {
        enable_window_title = "no";
        ncmpcpp_directory = "${config.home.homeDirectory}/.config/ncmpcpp";
        mpd_crossfade_time = 1;
        header_visibility = "yes";
        lyrics_directory = "";
        current_item_prefix = "$(white)$r";
        current_item_inactive_column_prefix = "$(white)$r";
        browser_sort_mode = "name";
        browser_sort_format = "{%a - }{%t}{%b}|{%f} {%l}";
        song_columns_list_format = "(20)[]{a} (6f)[white]{NE} (50)[white]{t|f:Title} (20)[white]{b} (7f)[white]{l}";
        playlist_show_remaining_time = "yes";
        playlist_shorten_total_times = "yes";
        playlist_display_mode = "columns";
        browser_display_mode = "columns";
        search_engine_display_mode = "columns";
        playlist_editor_display_mode = "columns";
        autocenter_mode = "yes";
        centered_cursor = "yes";
        progressbar_look = "->";
        allow_for_physical_item_deletion = "no";
        clock_display_seconds = "yes";
        external_editor = "vim";
        use_console_editor = "yes";
        header_window_color = "default";
        state_line_color = "black";
        state_flags_color = "default:b";
        main_window_color = "white";
        color1 = "red";
        color2 = "red";
        progressbar_color = "black:b";
        progressbar_elapsed_color = "green:b";
        statusbar_color = "default";
        statusbar_time_color = "default:b";
        player_state_color = "default:b";
        message_delay_time = 1;
        default_find_mode = "wrapped";
        display_bitrate = "yes";
        now_playing_prefix = "\" > \"";
      };
      bindings = [ ];
    };
    fd = {
      enable = true;
      hidden = true;
      ignores = [
        ".git/"
        ".ccls-cache/"
        "*env*"
      ];
    };
    vim = {
      enable = true;
      extraConfig = ''
        set clipboard=unnamedplus
      '';
    };
    git = {
      enable = true;
      settings = {
        alias = {
          l = "-c diff.external='difft --display inline' log --ext-diff";
          d = "-c diff.external='difft --display inline' diff";
          s = "-c diff.external='difft --display inline' show --ext-diff";
        };
        core = {
          compression = 9;
          # this does mean that hooks in `.git/hooks` will not work
          hookPath = "${config.home.homeDirectory}/.config/git/hooks";
        };
        init.defaultBranch = "main";
        status.showUntrackedFiles = "all";
        merge.conflictStyle = "zdiff3";
        diff = {
          algorithm = "histogram";
          # interHunkContext = 10;
          colorMoved = "plain";
        };
        # commit = {
        #   verbose = "true"; #enable this if you don't use emacs
        # };
        url."git@github.com:".insteadOf = "gh:";
        column.ui = "auto";
        branch = {
          sort = "committerdate";
          autoSetupRemote = "current";
        };
        push.autoSetupRemote = true;
        help.autocorrect = "prompt";
      };
    };
  };
}
