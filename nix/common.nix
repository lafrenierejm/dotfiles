{
  inputs,
  config,
  lib,
  pkgs,
  personal,
  system,
  userName,
  ...
}: let
  s3CacheBucket = "avn-nix-cache-235279000341";
  s3Cache = {
    url = "s3://${s3CacheBucket}?region=us-east-1";
    publicKey = "${s3CacheBucket}:LYipB08HgcgUcAi1wUtuH9mlmioYJOYKmPGiG8AaVSU=";
  };
in {
  age.secrets.cachix-auth = {
    file = ./secrets/cachix-auth.age;
    mode = "440";
    owner = "root";
    group = "nixbld";
  };
  age.secrets.s3-binary-cache = lib.mkIf (!personal) {
    file = ./linux/uavionix/s3-binary-cache.age;
    mode = "440";
    owner = "root";
    group = "nixbld";
  };
  age.secrets.s3-aws-credentials = lib.mkIf (!personal) {
    file = ./linux/uavionix/s3-aws-credentials.age;
    mode = "440";
    owner = "root";
    group = "nixbld";
  };
  nix = {
    enable = true;

    # Add registry entries for nixpkgs and nur.
    # This allows for commands like `nix run -- nur#package`.
    registry = {
      nixpkgs.flake = inputs.nixpkgs;
      nur.flake = inputs.nur;
    };
    # Add the registry keys to system's legacy channels to make legacy `nix-*` commands consistent.
    nixPath = lib.mapAttrsToList (key: value: "${key}=${value.to.path}") config.nix.registry;

    package = pkgs.nixVersions.stable;
    settings =
      {
        auto-optimise-store = true; # detect and replace identical files in store with hard links
        experimental-features = ["nix-command" "flakes"];
        substituters =
          [
            "https://nix-community.cachix.org"
            "https://lafrenierejm.cachix.org"
          ]
          ++ lib.optionals (!personal) [
            s3Cache.url
          ];
        trusted-public-keys =
          [
            "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
            "lafrenierejm.cachix.org-1:I0CTtIze4k7s1kvHtnP04rMfnmT0qSToc0zMqJ80eNg="
          ]
          ++ lib.optionals (!personal) [
            s3Cache.publicKey
          ];
        trusted-users = [userName];
      }
      // lib.attrsets.optionalAttrs personal {
        post-build-hook = lib.getExe (pkgs.writeShellApplication {
          name = "cachix-push";
          runtimeInputs = with pkgs; [cachix];
          runtimeEnv = {
            CACHIX_AUTH_TOKEN_FILE = config.age.secrets.cachix-auth.path;
          };
          text = builtins.readFile ./cachix-push.sh;
        });
      }
      // lib.attrsets.optionalAttrs (!personal) {
        post-build-hook = lib.getExe (pkgs.writeShellApplication {
          name = "s3-push";
          runtimeInputs = [config.nix.package];
          runtimeEnv = {
            S3_CACHE_URL = s3Cache.url;
            AWS_SHARED_CREDENTIALS_FILE = config.age.secrets.s3-aws-credentials.path;
            S3_SECRET_KEY_FILE = config.age.secrets.s3-binary-cache.path;
          };
          text = builtins.readFile ./s3-push.sh;
        });
      };

    gc =
      {
        automatic = true;
        options = "--delete-older-than 30d";
      }
      // (lib.attrsets.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
        randomizedDelaySec = "14m";
      });
  };
  nixpkgs.config.allowUnfree = true;

  environment.systemPackages = lib.lists.flatten [
    inputs.agenix.packages."${system}".default
    (with pkgs; [
      atool
      bc # GNU software calculator
      btop
      coreutils
      curl
      exiftool
      fd
      file
      findutils # find, xargs, etc.
      fuc # cpz and rmz
      git
      gnupg
      ripgrep
      unzip
      zsh
    ])
  ];
  environment.pathsToLink = [
    "/share/xdg-desktop-portal"
    "/share/applications"
  ];

  programs = {
    zsh.enable = true;
  };

  security.pki.caCertificateBlacklist = [
    # https://emudhra.we-have-a-problem.com/
    "Comodo AAA Services root"
  ];
  security.sudo = lib.attrsets.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
    extraRules = [
      {
        users = [userName];
        commands =
          [
            {
              command = "/run/current-system/sw/bin/nixos-rebuild";
              options = ["NOPASSWD"];
            }
            {
              command = "/run/current-system/sw/bin/systemctl daemon-reload";
              options = ["NOPASSWD"];
            }
          ]
          ++ (map (subcommand: {
              command = "/run/current-system/sw/bin/systemctl ${subcommand} *";
              options = ["NOPASSWD"];
            }) [
              "disable"
              "enable"
              "reload"
              "reload-or-restart"
              "restart"
              "start"
              "status"
              "stop"
            ]);
      }
    ];
  };
}
