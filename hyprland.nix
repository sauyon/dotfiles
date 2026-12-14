{
  pkgs,
  config,
  edgeGap,
  edgeGapOutput,
  laptopScale,
  hyprDpmsPhysical,
  hostname,
  ...
}:
let
  lib = pkgs.lib;
  inherit (lib.generators) mkLuaInline;

  # Hyprland's $variable mechanism is a Hyprlang-parser feature; the Lua config
  # backend has no equivalent, so resolve these in Nix and inline the values.
  mainMod = "SUPER";
  terminal = "ghostty";
  menu = "walker";

  # Bind helpers. In the Lua config every `bind` is `hl.bind(keys, dispatcher,
  # opts?)`, keys joined with " + ". Two ways to render the dispatcher via
  # mkLuaInline:
  #   exec  - run a shell command; `hl.dsp.exec_cmd` is Hyprlang `exec`.
  #           (`hl.dsp.exec_raw`/Hyprlang `execr` runs a *program* without a
  #           shell. Neither is a dispatcher; those go through `hl.dsp.*` below.)
  #   dsp   - a structured dispatcher, e.g. hl.dsp.focus({ direction = "left" }),
  #           hl.dsp.window.close(), hl.dsp.window.move({ workspace = 1 }).
  # [=[ ... ]=] long brackets let shell commands keep their quotes and `]]`.
  exec = keys: cmd: {
    _args = [
      keys
      (mkLuaInline "hl.dsp.exec_cmd([=[${cmd}]=])")
    ];
  };
  execOpts = keys: cmd: opts: {
    _args = [
      keys
      (mkLuaInline "hl.dsp.exec_cmd([=[${cmd}]=])")
      opts
    ];
  };
  dsp = keys: luaExpr: {
    _args = [
      keys
      (mkLuaInline luaExpr)
    ];
  };
  # Structured dispatcher with bind options (mouse drag/resize need
  # { mouse = true }).
  dspOpts = keys: luaExpr: opts: {
    _args = [
      keys
      (mkLuaInline luaExpr)
      opts
    ];
  };

  wsKeys = [
    "1"
    "2"
    "3"
    "4"
    "5"
    "6"
    "7"
    "8"
    "9"
    "0"
  ];
  workspaceBinds = lib.imap1 (
    i: k: dsp "${mainMod} + ${k}" "hl.dsp.focus({ workspace = ${toString i} })"
  ) wsKeys;
  moveToWorkspaceBinds = lib.imap1 (
    i: k: dsp "${mainMod} + SHIFT + ${k}" "hl.dsp.window.move({ workspace = ${toString i} })"
  ) wsKeys;

  # Keyboards typed in Colemak (non-programmable built-in and USB keyboards;
  # programmable ones handle Colemak in firmware). The window.active hook below
  # re-issues hl.device for each of these, so the static `device` list and the
  # hook must agree on names and options -- hence one definition.
  colemakKeyboards = [
    "framework-laptop-16-keyboard-module---ansi-keyboard"
    "at-translated-set-2-keyboard"
    "by-tech-usb-gaming-keyboard"
  ];
  kbOptions = "ctrl:nocaps,ctrl:swapcaps";

  # Windows that get plain US QWERTY while focused. Steam app ids as Xwayland
  # WM_CLASS (Proton):
  #   - steam_app_230410: Warframe
  #   - steam_app_2694490: Path of Exile 2
  qwertyClasses = [
    "steam_app_230410"
    "steam_app_2694490"
  ];
in
{
  enable = true;
  package = pkgs.hyprland;
  configType = "lua";
  settings = {
    config = {
      general = {
        gaps_in = 0;
        gaps_out = 0;
        border_size = 1;
      };

      input = {
        repeat_delay = 200;
        repeat_rate = 60;
        resolve_binds_by_sym = true;
      };

      animations.enabled = false;

      decoration = {
        shadow.enabled = false;
        blur.enabled = false;
      };

      # Let XWayland clients render at the output's real scale instead of at 1x
      # and being bitmap-upscaled. Matters wherever a monitor runs scaled (see
      # laptopScale in home.nix); a genuine no-op where every monitor is scale 1,
      # since Hyprland takes the XWayland scale from the largest monitor scale.
      #
      # Trade carries two known costs, neither app-local:
      #
      #   1. Xft.dpi is one value for the whole X server (see ~/.Xresources,
      #      xftDpi in home.nix): a shiori window on the laptop panel and the
      #      same window dragged to the 4K 32" external both read 192 dpi. On the
      #      multi-monitor host (fujiwara) this is the chosen DPI
      #      everywhere, which sits ~30-40 % high against the externals' actual
      #      ~140 dpi -- text scales larger than the panel's natural size, but
      #      not harshly so. Better than either dropping Xft.dpi (which puts
      #      steam-native XWayland apps back at 96 on the laptop panel) or
      #      ground-truth synthesis per `wl_output` (multi-monitor has no
      #      canonical answer; Mutter ships per-DPI from g-s-d, no wlroots
      #      compositor does the same).
      #   2. Steam's CEF ignores Xft.dpi and reads only
      #      STEAM_FORCE_DESKTOPUI_SCALING; the env-var override at home.nix
      #      handles it. Without that override Steam sizes by raw surface
      #      (2880x1920) into a 96-dpi layout and the whole of XWayland's font
      #      scaling story is moot for that one client.
      #
      # The X11 cursor goes the same way -- XCURSOR_SIZE is home.pointerCursor.size, which
      # also feeds HYPRCURSOR_SIZE, so it cannot be raised for X11 alone.
      xwayland.force_zero_scaling = true;

      misc = {
        disable_hyprland_logo = true;
        disable_splash_rendering = true;
        focus_on_activate = true;
        # Let a fresh hyprlock take over the lock if the original client dies
        # (e.g. hms restarting hypridle.service SIGTERMs the cgroup).
        allow_session_lock_restore = true;
      }
      # Always-on VRR on laptop hosts so static/low-fps desktop content drops
      # below 120/165Hz. Set via misc.vrr rather than per-monitor hl.monitor
      # because Hyprland 0.57.2's Lua hl.monitor vrr field leaves eDP-1 at
      # vrr: false; gated on laptopScale != 1 so fujiwara's HDMI-A-1 stays off.
      // lib.optionalAttrs (laptopScale != 1) {
        vrr = 1;
      };
    };

    monitor = [
      {
        output = "HDMI-A-1";
        mode = "3840x2160@120";
        position = "0x0";
        scale = 1;
        bitdepth = 10;
        cm = "srgb";
      }
      {
        # Desk 32" 4K, sits to the left of the laptop panel. Matched by
        # description rather than DP-N: the connector number moves around
        # depending on which dock port it lands on.
        output = "desc:Dell Inc. DELL U3225QE";
        # Pinned, not "preferred": the EDID preferred mode is 60Hz.
        mode = "3840x2160@120";
        position = "auto-left";
        # ~140dpi at 32": 1.5x gives a 2560x1440 logical desktop. Not 2x,
        # which is too big, and which makes the pointer ~2.7x faster here than
        # on utsuho's panel -- Hyprland moves the cursor in logical pixels.
        scale = 1.5;
      }
    ]
    # The internal panel, only on hosts whose own panel wants scaling. This file
    # is imported for every gui host, and their panels differ (see the kanshi
    # output blocks in home.nix), so the scale is decided there, not here.
    # Identical to the catch-all below apart from the scale.
    ++ lib.optional (laptopScale != 1) {
      output = "eDP-1";
      mode = "preferred";
      position = "auto";
      scale = laptopScale;
    }
    # utsuho's catch-all mirrors instead of extending. Its only ad-hoc external
    # output is the Framework HDMI expansion card (a DP-alt-mode converter that
    # passes the monitor's own EDID through, so the description is whatever TV
    # or projector is plugged in and can't be matched ahead of time). Named
    # rules above still win: MonitorRuleManager tries them first, the catch-all
    # only applies to outputs nothing else matched. eDP-1 exists on every host
    # that sets laptopScale != 1, and utsuho is one of those.
    ++ [
      {
        output = "";
        mode = "preferred";
        position = "auto";
        scale = 1;
      }
    ]
    ++ lib.optional (hostname == "utsuho") {
      # utsuho's catch-all mirrors instead of extending. Its only ad-hoc
      # external output is the Framework HDMI expansion card (a DP-alt-mode
      # converter that passes the monitor's own EDID through, so the
      # description is whatever TV or projector is plugged in and can't be
      # matched ahead of time). Named rules above still win:
      # MonitorRuleManager tries them first; the catch-all only applies to
      # outputs nothing else matched.
      output = "";
      mode = "preferred";
      position = "auto";
      scale = 1;
      mirror = "eDP-1";
    };

    # OLED burn-in edge gap for the Samsung S90F TV only (matched by EDID
    # description so other monitors on HDMI-A-1 or any other port stay at 0).
    # Hyprland's Lua HL.CssGap takes a named table, not a positional array
    # (a list like [0 20 20 20] silently parses as [0, 0, 0, 0]).
    workspace_rule = {
      workspace = "m[desc:${edgeGapOutput}]";
      gaps_out = {
        top = 0;
        right = edgeGap;
        bottom = edgeGap;
        left = edgeGap;
      };
    };

    device = map (name: {
      inherit name;
      kb_layout = "us";
      kb_variant = "colemak";
      kb_options = kbOptions;
    }) colemakKeyboards;

    # exec-once equivalents. The module already emits a hyprland.start hook for
    # the systemd/D-Bus activation env, so we only add our own programs. The
    # xrdb -merge ahead of mako/elephant/everything-else is load-bearing: the X
    # server's resource database only exists across the lifetime of its
    # Xwayland instance, so anything `xrdb`-loaded before Hyprland starts pushes
    # values into a DB the compositor's Xwayland never reads. Loading it from
    # hyprland.start makes it the first thing to touch X for this session.
    on = [
      {
        _args = [
          "hyprland.start"
          (mkLuaInline ''
            function()
              hl.exec_cmd("${pkgs.xrdb}/bin/xrdb -merge ${config.home.homeDirectory}/.Xresources")
              hl.exec_cmd("mako")
              hl.exec_cmd("hypr-fullscreen-inhibit")
              hl.exec_cmd("elephant")
            end'')
        ];
      }

      # Pin Vesktop to workspace 8. Vesktop is the user's Discord client and
      # should live on ws8 regardless of where it was launched from. Under
      # XWayland, WM_CLASS is "Vesktop" (capital V, matching StartupWMClass in
      # vesktop.desktop); under native Wayland (Electron 45's default), the
      # xdg-toplevel app_id is "vesktop" (lowercase). Match both so a platform
      # switch never strands it on the active workspace. Static windowrulev2
      # would also work; using a window.open handler keeps the per-window
      # behaviour colocated with the rest of this file's hooks.
      {
        _args = [
          "window.open"
          (mkLuaInline ''
            function(w)
              if w.class ~= "Vesktop" and w.class ~= "vesktop" then return end
              hl.dispatch(hl.dsp.window.move({ workspace = 8, window = w }))
            end'')
        ];
      }

      # Float Zen's extension popups (Bitwarden's is the one that prompted this).
      #
      # This cannot be a window_rule. `float` is a *static* effect: Hyprland
      # evaluates it once at map time against initialTitle/initialClass and never
      # again. Gecko maps the popup as an ordinary browser window and only then
      # renames it to "Extension: (...)", so there is no moment at which a title
      # matcher and the static pass coincide. Upstream closed the request to make
      # `float` dynamic as not planned (hyprwm/Hyprland#3835; #602 is the same
      # bug against Tree Style Tabs), and the wiki's own answer is to dispatch
      # from an event listener -- which is this.
      #
      # Guards, both load-bearing: `class` because any window may put
      # "Extension: " in its title, and `address` because window.title is a
      # global event, not a per-window one. Covered by tests/hyprland-zen-popup.sh.
      #
      # zenPopupSubs keys the live subscriptions by address so the window.close
      # hook below can drop one that never fired. Deliberately a global: each
      # `on` renders as its own top-level hl.on call, so the two hooks share no
      # local scope.
      {
        _args = [
          "window.open"
          (mkLuaInline ''
            function(w)
              if w.class ~= "zen-beta" then return end
              zenPopupSubs = zenPopupSubs or {}
              local subs = zenPopupSubs
              if subs[w.address] then subs[w.address]:remove() end
              local sub
              sub = hl.on("window.title", function(tw)
                if tw.address ~= w.address then return end
                if not tw.title:match("^Extension: ") then return end
                sub:remove()
                subs[w.address] = nil
                hl.dispatch(hl.dsp.window.float({ action = "enable", window = tw }))
              end)
              subs[w.address] = sub
            end'')
        ];
      }

      # Per-window keyboard layout: QWERTY while a qwertyClasses window has
      # focus, Colemak everywhere else. Hyprland has no per-window layout and
      # the Lua API no switchxkblayout, so this re-issues hl.device with the
      # variant swapped -- a full keymap change rather than a group switch.
      #
      # Known and accepted: resolve_binds_by_sym matches binds by the letter
      # the active keymap produces, so while QWERTY is live every letter bind
      # moves physical key. Colemak Super+Shift+F (move right) lands on
      # Super+Shift+E -- hyprland-graceful-exit. Don't use WM letter binds in
      # the game.
      #
      # kbVariantApplied skips the keymap recompile on the common
      # Colemak-to-Colemak focus change. It is a global, but a reload rebuilds
      # the Lua state (measured: globals read nil after `hyprctl reload`), and
      # the reload re-applies the static `device` list too, so the cache never
      # outlives the keymap it describes. hl.device on an absent keyboard is a
      # silent no-op, so listing the Framework 16 module on a 13 is harmless.
      {
        _args = [
          "window.active"
          (mkLuaInline ''
            function(w)
              local qwerty = { ${lib.concatMapStringsSep ", " (c: ''["${c}"] = true'') qwertyClasses} }
              local variant = (w and qwerty[w.class]) and "" or "colemak"
              if variant == kbVariantApplied then return end
              for _, name in ipairs({ ${lib.concatMapStringsSep ", " (n: ''"${n}"'') colemakKeyboards} }) do
                hl.device({ name = name, kb_layout = "us", kb_variant = variant, kb_options = "${kbOptions}" })
              end
              -- After the loop: a failed hl.device must not mark the
              -- variant applied, or the next focus change skips the retry.
              kbVariantApplied = variant
            end'')
        ];
      }

      # A Zen window that never turns out to be a popup would otherwise keep its
      # window.title subscription for the compositor's lifetime. Hyprland
      # addresses are recycled heap pointers, so a stale subscription does not
      # just leak -- it fires for whichever window inherits the address next.
      {
        _args = [
          "window.close"
          (mkLuaInline ''
            function(w)
              local subs = zenPopupSubs
              if not subs then return end
              local sub = subs[w.address]
              if sub then
                sub:remove()
                subs[w.address] = nil
              end
            end'')
        ];
      }

      # The 2026-10-28 utsuho incident: a compositor that dies *abnormally*
      # leaves the WAYLAND_DISPLAY/HYPRLAND_INSTANCE_SIGNATURE it imported at
      # startup sitting in the systemd/D-Bus activation environment, and
      # nothing retracts them -- the shutdown path that would (below, and the
      # module's own) does not run on a crash or a kill. The next session gets
      # a differently-numbered socket, so the corpse value is never
      # overwritten either; it sits there until some unit restarts under it
      # (elephant on 16:24:06) and every launch it makes dies on a stale
      # socket. Hyprland 0.56's own startCompositor imports at startup
      # (Compositor.cpp:788) but its death paths never unset, and uwsm is
      # host-packaged here, outside this flake's reach.
      #
      # This handler runs on *graceful* exits only -- hyprland.shutdown does
      # not fire on a crash, which is exactly the case that left the poison
      # behind. It still earns its two lines: the graceful path currently
      # *compounds* the problem (the module's stop of hyprland-session.target
      # restarts elephant under the about-to-die env, re-caching it), and a
      # clean unset before that makes graceful exits actually clean. The
      # crash case has no in-compositor hook to catch it -- that half is the
      # upstream bug (Hyprland imports env it never retracts on abnormal
      # death), not something this file can patch from inside the dying
      # process.
      {
        _args = [
          "hyprland.shutdown"
          (mkLuaInline ''
            function()
              os.execute(
                "${pkgs.systemd}/bin/systemctl --user unset-environment WAYLAND_DISPLAY HYPRLAND_INSTANCE_SIGNATURE DISPLAY XDG_CURRENT_DESKTOP XDG_SESSION_TYPE"
              )
            end'')
        ];
      }
    ];

    bind =
      [
        (exec "${mainMod} + return" terminal)
        (dsp "${mainMod} + SHIFT + W" "hl.dsp.window.close()")
        (exec "${mainMod} + SHIFT + E" "hyprland-graceful-exit")
        (dsp "${mainMod} + SHIFT + semicolon" ''hl.dsp.window.float({ action = "toggle" })'')
        # Jump focus to the other layer (floating <-> tiled). Needs a runtime
        # check, so it shells out; under the Lua backend the IPC dispatch must be
        # a Lua expr (`focuswindow X` -> hl.dsp.focus({ window = X })).
        (exec "${mainMod} + semicolon" ''if [[ $(hyprctl activewindow -j | jq .floating) == true ]]; then t=tiled; else t=floating; fi; hyprctl dispatch "hl.dsp.focus({ window = \"$t\" })"'')
        (exec "${mainMod} + space" menu)
        (exec "ALT + space" menu)
        # Guard with `pidof hyprlock ||` (same as hypridle's lock_cmd): a second
        # hyprlock fights the first over the Goodix fingerprint device ("Device
        # already claimed"), breaking fingerprint AND password auth on the lock
        # you're typing into. Never stack a duplicate.
        (exec "${mainMod} + SHIFT + Q" "pidof hyprlock || ${config.programs.hyprlock.package}/bin/hyprlock")
        (exec "${mainMod} + SHIFT + S" "${pkgs.hyprshot}/bin/hyprshot -m region")
        (exec "${mainMod} + E" "emacsclient -c")

        (exec "${mainMod} + O" "makoctl dismiss --all")
        # Invoke the newest notification's default action, and let the app
        # raise itself: hyprctl mints an xdg-activation token, makoctl forwards
        # it, the app spends it on whichever of its own surfaces the
        # notification belongs to. See the two patches/ files for why the token
        # beats focusing by pid or class from out here.
        #
        # The shape check is not paranoia: an hyprctl that predates
        # patches/hyprland-activation-token-over-ipc.patch answers "unknown
        # request" on *stdout* with exit 0, so an unguarded pipe would forward
        # that as the token and suppress mako's own fallback mint. printf is a
        # shell builtin, so the token never reaches any argv.
        (exec "${mainMod} + SHIFT + O" ''t=$(hyprctl activationtoken 2>/dev/null); case $t in ????????-????-????-????-????????????) printf %s "$t" | makoctl invoke --token-stdin ;; *) makoctl invoke ;; esac'')

        # Force the physical outputs back on. After a VT switch away and back
        # (e.g. to a text console on tty1 and back via Ctrl+Alt+F3) panels can
        # stay DPMS-off even though Hyprland is foreground; this relights them.
        # Only works while Hyprland is the active VT.
        (exec "${mainMod} + SHIFT + D" "${hyprDpmsPhysical} on")

        (dsp "${mainMod} + B" ''hl.dsp.focus({ direction = "left" })'')
        (dsp "${mainMod} + F" ''hl.dsp.focus({ direction = "right" })'')
        (dsp "${mainMod} + P" ''hl.dsp.focus({ direction = "up" })'')
        (dsp "${mainMod} + N" ''hl.dsp.focus({ direction = "down" })'')
        (dsp "${mainMod} + SHIFT + B" ''hl.dsp.window.move({ direction = "left" })'')
        (dsp "${mainMod} + SHIFT + F" ''hl.dsp.window.move({ direction = "right" })'')
        (dsp "${mainMod} + SHIFT + P" ''hl.dsp.window.move({ direction = "up" })'')
        (dsp "${mainMod} + SHIFT + N" ''hl.dsp.window.move({ direction = "down" })'')

        (dsp "${mainMod} + SHIFT + left" ''hl.dsp.workspace.move({ monitor = "l" })'')
        (dsp "${mainMod} + SHIFT + right" ''hl.dsp.workspace.move({ monitor = "r" })'')
        (dsp "${mainMod} + SHIFT + up" ''hl.dsp.workspace.move({ monitor = "u" })'')
        (dsp "${mainMod} + SHIFT + down" ''hl.dsp.workspace.move({ monitor = "d" })'')

        (dsp "${mainMod} + M" "hl.dsp.window.fullscreen()")
      ]
      ++ workspaceBinds
      ++ moveToWorkspaceBinds
      ++ [
        (dsp "${mainMod} + mouse_down" ''hl.dsp.focus({ workspace = "e-1" })'')
        (dsp "${mainMod} + mouse_up" ''hl.dsp.focus({ workspace = "e+1" })'')

        # Mouse drag/resize (Hyprlang bindm).
        (dspOpts "${mainMod} + mouse:272" "hl.dsp.window.drag()" { mouse = true; })
        (dspOpts "${mainMod} + mouse:273" "hl.dsp.window.resize()" { mouse = true; })

        # Volume/brightness: repeat while held and work on the lock screen
        # (Hyprlang bindel).
        (execOpts "XF86AudioRaiseVolume" "wpctl set-volume -l 1 @DEFAULT_AUDIO_SINK@ 5%+" {
          locked = true;
          repeating = true;
        })
        (execOpts "XF86AudioLowerVolume" "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-" {
          locked = true;
          repeating = true;
        })
        (execOpts "XF86AudioMute" "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle" {
          locked = true;
          repeating = true;
        })
        (execOpts "XF86AudioMicMute" "wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle" {
          locked = true;
          repeating = true;
        })
        (execOpts "XF86MonBrightnessUp" "${pkgs.brightnessctl}/bin/brightnessctl -e4 -n2 set 5%+" {
          locked = true;
          repeating = true;
        })
        (execOpts "XF86MonBrightnessDown" "${pkgs.brightnessctl}/bin/brightnessctl -e4 -n2 set 5%-" {
          locked = true;
          repeating = true;
        })

        # Media and lid switch: work on the lock screen (Hyprlang bindl).
        (execOpts "XF86AudioNext" "${pkgs.playerctl}/bin/playerctl next" { locked = true; })
        (execOpts "XF86AudioPause" "${pkgs.playerctl}/bin/playerctl play-pause" { locked = true; })
        (execOpts "XF86AudioPlay" "${pkgs.playerctl}/bin/playerctl play-pause" { locked = true; })
        (execOpts "XF86AudioPrev" "${pkgs.playerctl}/bin/playerctl previous" { locked = true; })

        (execOpts "switch:on:Lid Switch"
          # Lua IPC dispatch: `dispatch exec X` -> hl.dsp.exec_cmd("X").
          # `pidof hyprlock ||` so a lid-close on top of an existing lock (or one
          # firing from suspend) can't stack a second instance that fights over
          # the fingerprint device. DPMS-off always runs regardless.
          "${hyprDpmsPhysical} off && ( pidof hyprlock || hyprctl dispatch 'hl.dsp.exec_cmd(\"${config.programs.hyprlock.package}/bin/hyprlock\")' )"
          { locked = true; }
        )
        (execOpts "switch:off:Lid Switch" "${hyprDpmsPhysical} on" { locked = true; })
      ];
  };
}
