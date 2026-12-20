{
  config,
  lib,
  pkgs,
  ...
}: let
  rcloneConfig = "${config.xdg.configHome}/rclone/rclone.conf";
  filterFile = "${config.xdg.configHome}/rclone/org-bisync.filter";
  boxFilterFile = "${config.xdg.configHome}/rclone/box-bisync.filter";
  workDir = "${config.xdg.stateHome}/rclone/bisync";
  boxWorkDir = "${config.xdg.stateHome}/rclone/box-bisync";
  # Opt-in belongs to this baseline. Retire the old opt-in before arming the
  # new one, so rolling back cannot resume from stale cache listings.
  readyConditions = [
    rcloneConfig
    "${workDir}/org-bisync-ready"
    "!${config.xdg.stateHome}/rclone/org-bisync-ready"
  ];
  boxReadyConditions = [
    rcloneConfig
    "${boxWorkDir}/box-bisync-ready"
    "%h/box"
  ];
  changeWatcher = import ../lib/python/mkScript.nix {inherit pkgs;} {
    name = "rclone-box-org-watch";
    source = ./watch_org.py;
  };
  watcherCommand = lib.concatStringsSep " " [
    (lib.getExe changeWatcher)
    "watch"
    (lib.escapeShellArg "${config.home.homeDirectory}/org")
    (lib.escapeShellArg "${pkgs.inotify-tools}/bin/inotifywait")
    (lib.escapeShellArg "${pkgs.systemd}/bin/systemd-run")
    (lib.escapeShellArg "${pkgs.systemd}/bin/systemctl")
  ];
  boxBisyncHelper = pkgs.writeShellApplication {
    name = "box-bisync";
    runtimeInputs = [pkgs.rclone];
    # Shared by the systemd unit and manual bootstrap (`box-bisync --resync ...`).
    text = ''
      exec rclone bisync \
        ${lib.escapeShellArg "${config.home.homeDirectory}/box"} \
        box: \
        --config ${lib.escapeShellArg rcloneConfig} \
        --filters-file ${lib.escapeShellArg boxFilterFile} \
        --workdir ${lib.escapeShellArg boxWorkDir} \
        --check-access \
        --check-filename RCLONE_TEST \
        --compare size,modtime,checksum \
        --slow-hash-sync-only \
        --conflict-resolve newer \
        --conflict-loser num \
        --tpslimit 8 \
        --tpslimit-burst 4 \
        --checkers 4 \
        --transfers 4 \
        --create-empty-src-dirs \
        --resilient \
        --recover \
        --max-delete 50 \
        --max-lock 2h \
        "$@"
    '';
  };
in {
  xdg.configFile."rclone/org-bisync.filter".source = ./org-bisync.filter;
  xdg.configFile."rclone/box-bisync.filter".source = ./box-bisync.filter;

  home.packages = [
    pkgs.rclone
    boxBisyncHelper
  ];

  # Full-account Box bisync excluding /org/, so ~/org -> ~/box/org keeps its
  # fast 15-minute + inotify cadence without overlapping bisync state.
  systemd.user.services.rclone-box-bisync = {
    Unit = {
      Description = "Synchronize Box files (excluding /org/) with ~/box";
      ConditionPathExists = boxReadyConditions;
    };

    Service = {
      Type = "oneshot";
      TimeoutStartSec = "infinity";
      ExecStart = "${lib.getExe boxBisyncHelper} --log-level INFO";
      Nice = 10;
      IOSchedulingClass = "idle";
    };
  };

  systemd.user.services.rclone-box-org-bisync = {
    Unit = {
      Description = "Synchronize Org files with Box";
      ConditionPathExists = readyConditions;
    };

    Service = {
      Type = "oneshot";
      ExecStart = lib.concatStringsSep " " [
        "${lib.getExe pkgs.rclone}"
        "bisync"
        (lib.escapeShellArg "${config.home.homeDirectory}/org")
        "box:org"
        "--config"
        (lib.escapeShellArg rcloneConfig)
        # Unlike --filter-from, --filters-file records the filter's MD5 on
        # resync and aborts later runs when it changes: files a new rule
        # hides would otherwise look deleted and be deleted on the far side.
        "--filters-file"
        (lib.escapeShellArg filterFile)
        "--workdir"
        (lib.escapeShellArg workDir)
        "--check-access"
        "--check-filename"
        "RCLONE_TEST"
        "--compare"
        "size,modtime,checksum"
        "--slow-hash-sync-only"
        "--create-empty-src-dirs"
        "--resilient"
        "--recover"
        "--max-delete"
        "50"
        "--max-lock"
        "30m"
        "--log-level"
        "INFO"
      ];
      Nice = 10;
      IOSchedulingClass = "idle";
    };
  };

  systemd.user.services.rclone-box-org-watch = {
    Unit = {
      Description = "Schedule Box synchronization after local Org changes";
      ConditionPathExists = readyConditions ++ ["%h/org"];
    };
    Service = {
      ExecStart = watcherCommand;
      Restart = "always";
      RestartSec = "5s";
    };
    Install.WantedBy = ["default.target"];
  };

  # systemd checks the watcher's conditions only at start, so this starts it
  # once ~/org exists. Repeat its readiness conditions: a skipped service
  # makes a path unit retrigger until it fails with trigger-limit-hit.
  systemd.user.paths.rclone-box-org-watch = {
    Unit = {
      Description = "Start the Org change watcher once ~/org exists";
      ConditionPathExists = readyConditions;
    };
    Path.PathExists = "%h/org";
    Install.WantedBy = ["default.target"];
  };

  # Use OnCalendar rather than OnUnitActiveSec so skipped pre-opt-in runs do
  # not stall the timer.
  systemd.user.timers.rclone-box-bisync = {
    Unit.Description = "Synchronize Box files (excluding /org/) every hour";
    Timer = {
      OnCalendar = "hourly";
      RandomizedDelaySec = "5m";
      Persistent = true;
      Unit = "rclone-box-bisync.service";
    };
    Install.WantedBy = ["timers.target"];
  };

  systemd.user.timers.rclone-box-org-bisync = {
    Unit.Description = "Synchronize Org files with Box every 15 minutes";
    Timer = {
      OnBootSec = "5m";
      OnUnitActiveSec = "15m";
      RandomizedDelaySec = "2m";
      Unit = "rclone-box-org-bisync.service";
    };
    Install.WantedBy = ["timers.target"];
  };
}
