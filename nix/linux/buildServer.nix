{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit
    (lib)
    filter
    hasSuffix
    listToAttrs
    mkIf
    mkOption
    nameValuePair
    types
    ;
  cfg = config.services.buildServer;
  hostSystem = pkgs.stdenv.hostPlatform.system;
in {
  options.services.buildServer = {
    enable = mkOption {
      description = "Run GitHub Actions workers and act as a Nix builder";
      type = types.bool;
      default = false;
    };
    githubRunners = {
      repos = mkOption {
        description = "GitHub repositories to run Actions workers for";
        type = types.listOf (types.submodule {
          options = {
            owner = mkOption {
              description = "Repository owner (user or organization)";
              type = types.str;
            };
            repo = mkOption {
              description = "Repository name";
              type = types.str;
            };
          };
        });
        default = [];
        example = [
          {
            owner = "NixOS";
            repo = "nixpkgs";
          }
        ];
      };
      tokenFile = mkOption {
        description = ''
          Path to a file containing a personal access token (or registration
          token) permitted to register runners for every listed repository.
          Required when `repos` is non-empty.
        '';
        type = types.nullOr types.path;
        default = null;
      };
      user = mkOption {
        description = "User the runners run as";
        type = types.str;
        default = "github-runner";
      };
      group = mkOption {
        description = "Group the runners run as";
        type = types.str;
        default = "github-runner";
      };
      extraPackages = mkOption {
        description = "Packages made available to runner jobs";
        type = types.listOf types.package;
        default = with pkgs; [
          bash
          coreutils
          git
          git-lfs
          gnutar
          gzip
          nix
          openssh
        ];
      };
    };
    nix = {
      emulatedSystems = mkOption {
        description = ''
          Systems to build for via binfmt emulation.
          Defaults to every Linux system Nixpkgs knows about other than the host's.
        '';
        type = types.listOf types.str;
        default = filter (s: hasSuffix "-linux" s && s != hostSystem) [
          "aarch64-linux"
          "armv6l-linux"
          "armv7l-linux"
          "loongarch64-linux"
          "riscv64-linux"
        ];
      };
      sshAuthorizedKeys = mkOption {
        description = "SSH public keys allowed to use this host as a remote Nix builder";
        type = types.listOf types.str;
        default = [];
      };
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.githubRunners.repos == [] || cfg.githubRunners.tokenFile != null;
        message = "services.buildServer.githubRunners.tokenFile must be set when repos is non-empty";
      }
    ];

    users.users.${cfg.githubRunners.user} = {
      isSystemUser = true;
      inherit (cfg.githubRunners) group;
    };
    users.groups.${cfg.githubRunners.group} = {};

    services.github-runners = listToAttrs (map ({
      owner,
      repo,
    }:
      nameValuePair "${owner}-${repo}" {
        enable = true;
        name = "${config.networking.hostName}-${owner}-${repo}";
        url = "https://github.com/${owner}/${repo}";
        inherit (cfg.githubRunners) extraPackages group user;
        tokenFile = cfg.githubRunners.tokenFile;
        replace = true;
      })
    cfg.githubRunners.repos);

    boot.binfmt.emulatedSystems = cfg.nix.emulatedSystems;
    nix.settings = {
      max-jobs = "auto";
      extra-platforms = cfg.nix.emulatedSystems;
      system-features = ["nixos-test" "benchmark" "big-parallel" "kvm"];
      trusted-users = [cfg.githubRunners.user];
    };

    nix.sshServe = mkIf (cfg.nix.sshAuthorizedKeys != []) {
      enable = true;
      write = true;
      keys = cfg.nix.sshAuthorizedKeys;
    };
  };
}
