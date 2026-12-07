{
  config,
  lib,
  pd,
  pkgs,
  ...
}:
{
  home.packages = [
    pkgs.unstable.git-lfs
    pkgs.unstable.git-trim
  ];

  programs.git = {
    enable = true;
    package = pkgs.unstable.git;

    settings = {
      user = {
        name = "Kyle Hargraves";
        email = "pd@krh.me";
      };

      alias = {
        append = "commit --amend -C HEAD";
        b = "branch";
        bv = "branch -v";
        co = "checkout";
        ci = "commit";
        cp = "cherry-pick";
        d = "diff";
        ds = "diff --staged";
        l = "log";
        m = "merge";
        pp = "pull --prune";
        rb = "rebase";
        rup = "remote update --prune";
        sh = "show";
        st = "status";
        tfo = "restore --staged";
        wt = "worktree";
      };

      diff.algorithm = "patience";
      init.defaultBranch = "main";
      push.default = "upstream";
      rerere.enabled = true;
      status.relativePaths = false;

      trim = {
        bases = "master,main";
        confirm = false;
      };

      url."git@github.com:".insteadOf = "https://github.com/";
      url."git@github.com:pd/".insteadOf = "pd:";

      # can't set signingKey to >1 key, and i've got multiple yubis i might
      # sign with. so need a dumb script to find what's currently available
      # (if anything), and return one of them.
      gpg.ssh.defaultKeyCommand =
        let
          ssh-add = lib.getExe' config.services.ssh-agent.package "ssh-add";
          yubis = lib.attrValues pd.keys.yubis.ssh;
          grep = lib.getExe' pkgs.gnugrep "grep";
          signing-key = pkgs.writeShellScript "git-signing-key" ''
            agent="$(${ssh-add} -L)" || exit 1
            for k in ${lib.escapeShellArgs yubis}; do
              if echo "$agent" | ${grep} -qF -- "$k"; then
                echo "key::$k"
                exit 0
              fi
            done

            echo "no yubikey signing key available" >&2
            exit 1
          '';
        in
        "${signing-key}";
    };

    ignores = [
      ".DS_Store"
      "*.swp"
      ".#*"
      "#*#"
      "*~"

      ".zig-cache/"
      "zig-out/"
    ];

    signing = {
      format = "ssh";
      key = null;
      signByDefault = true;
    };
  };
}
