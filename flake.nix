{
  description = "Joseph LaFreniere (lafrenierejm)'s dotfiles";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixos-26.11/nixexprs.tar.zst";
    nixpkgs-trunk.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
    agenix.url = "github:ryantm/agenix";
    bun-overlay = {
      url = "github:alleneubank/bun-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    claude-code-nix = {
      url = "github:sadjow/claude-code-nix";
      inputs.nixpkgs.follows = "nixpkgs-trunk";
    };
    cramt-nixconf = {
      url = "github:cramt/nixconf";
      flake = false;
    };
    cosmic-comp = {
      url = "github:lafrenierejm/cosmic-comp/feature";
      flake = false;
    };
    # Fork whose `Shortcuts` serialization is sorted, for stable config diffs.
    cosmic-settings-daemon = {
      url = "github:lafrenierejm/cosmic-settings-daemon/sorted-shortcuts-serialization";
      flake = false;
    };
    darwin = {
      url = "github:lnl7/nix-darwin/nix-darwin-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    desktoppr = {
      url = "github:lafrenierejm/desktoppr/all-desktops";
      inputs.nixpkgs.follows = "nixpkgs-trunk";
      inputs.flake-parts.follows = "flake-parts";
      inputs.git-hooks.follows = "git-hooks";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-icons = {
      url = "github:lafrenierejm/emacs-liquid-glass-icon/svg";
      flake = false;
    };
    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-plus = {
      url = "github:d12frosted/homebrew-emacs-plus";
      flake = false;
    };
    emacsPkg-agent-shell-ediff = {
      url = "github:lafrenierejm/agent-shell-ediff/diffs-keyword";
      flake = false;
    };
    emacsPkg-browse-at-remote = {
      url = "github:lafrenierejm/browse-at-remote/default-directory";
      flake = false;
    };
    flake-parts.url = "github:hercules-ci/flake-parts";
    flake-root.url = "github:srid/flake-root";
    ghq = {
      url = "github:lafrenierejm/ghq/replace-tilde";
      inputs.flake-parts.follows = "flake-parts";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    gitignore-collection = {
      url = "github:github/gitignore";
      flake = false;
    };
    gron = {
      url = "github:lafrenierejm/gron";
      inputs.flake-parts.follows = "flake-parts";
      inputs.git-hooks.follows = "git-hooks";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };
    brew-src = {
      url = "github:homebrew/brew";
      flake = false;
    };
    homebrew-core = {
      url = "github:homebrew/homebrew-core";
      flake = false;
    };
    homebrew-cask = {
      url = "github:homebrew/homebrew-cask";
      flake = false;
    };
    homebrew-hashicorp = {
      url = "github:hashicorp/homebrew-tap";
      flake = false;
    };
    home-manager = {
      url = "github:lafrenierejm/home-manager/lieer_26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    lieer = {
      url = "github:lafrenierejm/lieer/nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-parts.follows = "flake-parts";
      inputs.git-hooks.follows = "git-hooks";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };
    mac-app-util = {
      url = "github:lafrenierejm/mac-app-util/codesign";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };
    nix-homebrew = {
      url = "github:zhaofengli/nix-homebrew";
      inputs.brew-src.follows = "brew-src";
    };
    nixos-generators = {
      url = "github:nix-community/nixos-generators";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nur = {
      url = "github:nix-community/NUR";
      inputs.flake-parts.follows = "flake-parts";
    };
    ripgrep-all = {
      url = "github:lafrenierejm/ripgrep-all/gron-adapters";
      inputs.flake-parts.follows = "flake-parts";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };
    senbreak = {
      url = "github:lafrenierejm/senbreak";
      inputs.flake-parts.follows = "flake-parts";
      inputs.flake-root.follows = "flake-root";
      inputs.git-hooks.follows = "git-hooks";
      inputs.nixpkgs.follows = "nixpkgs-trunk";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs-trunk";
    };
    yabai = {
      url = "github:lafrenierejm/yabai/macos-27";
      flake = false;
    };
  };

  outputs = inputs:
    inputs.flake-parts.lib.mkFlake {inherit inputs;} {
      imports = [
        inputs.flake-root.flakeModule
        inputs.git-hooks.flakeModule
        inputs.treefmt-nix.flakeModule
      ];
      systems = ["x86_64-linux" "aarch64-darwin"];
      perSystem = {
        config,
        pkgs,
        ...
      }: {
        # Per-system attributes can be defined here. The self' and inputs'
        # module parameters provide easy access to attributes of the same
        # system.
        packages = {
          default = pkgs.hello;
        };

        # Auto formatters. This also adds a flake check to ensure that the
        # source tree was auto formatted.
        treefmt.config = {
          projectRootFile = ".git/config";
          package = pkgs.treefmt;
          flakeCheck = false; # use pre-commit's check instead
          programs = {
            alejandra.enable = true; # nix
            prettier.enable = true;
            ruff.enable = true;
            shellcheck.enable = true;
            shfmt = {
              enable = true;
              indent_size = null;
            };
            taplo.enable = true;
          };
          settings.formatter = {
            prettier.excludes = ["karabiner/karabiner.json"];
          };
        };

        pre-commit = {
          check.enable = true;
          settings.package = pkgs.prek;
          settings.hooks = let
            cosmicConfigFiles = ["cosmic/*"];
            nonplaintext = [
              ".*\\.age"
              ".*\\.crypt"
              ".*\\.gpg"
            ];
          in {
            deadnix = {
              enable = true;
              settings.noUnderscore = true;
            };
            editorconfig-checker = {
              enable = true;
              excludes = cosmicConfigFiles ++ nonplaintext;
            };
            end-of-file-fixer = {
              enable = true;
              excludes = pkgs.lib.lists.flatten [
                cosmicConfigFiles
                nonplaintext
                "mutt/signature/*"
              ];
            };
            ripsecrets = {
              enable = true;
              excludes = nonplaintext;
            };
            ruff.enable = true;
            statix.enable = true;
            taplo.enable = true;
            trim-trailing-whitespace = {
              enable = true;
              excludes = nonplaintext;
            };
            treefmt.enable = true;
            typos = {
              enable = true;
              excludes = nonplaintext;
            };
          };
        };

        devShells.default = pkgs.mkShell {
          # Inherit all of the pre-commit hooks.
          inputsFrom = [config.pre-commit.devShell config.treefmt.build.devShell];
          packages = config.pre-commit.settings.enabledPackages ++ [pkgs.just];
        };
      };

      flake = let
        realName = "Joseph LaFreniere";
        unfreePackageFilter = pkg:
          builtins.elem (inputs.nixpkgs.lib.getName pkg) [
            "claude-code"
            "firefox"
            "firefox-bin"
            "firefox-bin-unwrapped"
            "packer"
            "slack"
            "steam"
            "steam-unwrapped"
            "zoom"
          ];
        overlays = [
          inputs.claude-code-nix.overlays.default
          inputs.emacs-overlay.overlays.default
          inputs.nur.overlays.default
          # Take all COSMIC packages from trunk.
          (_final: prev: let
            trunk = inputs.nixpkgs-trunk.legacyPackages.${prev.stdenv.hostPlatform.system};
            inherit (inputs.nixpkgs.lib) genAttrs hasPrefix;
            cosmicNames = builtins.filter (hasPrefix "cosmic-") (builtins.attrNames trunk);
          in
            genAttrs cosmicNames (name: trunk.${name})
            // {
              inherit (trunk) xdg-desktop-portal-cosmic;
            })
          # Serialize COSMIC shortcuts in a stable order. Every package that
          # depends on `cosmic-settings-config` from `cosmic-settings-daemon`
          # gets that crate's `shortcuts/mod.rs` replaced in its vendored
          # sources, which leaves `Cargo.lock` and `cargoHash` untouched.
          (_final: prev: let
            shortcuts = "${inputs.cosmic-settings-daemon}/config/src/shortcuts/mod.rs";
            vendored = [
              "cosmic-app-library"
              "cosmic-applets"
              "cosmic-comp"
              "cosmic-edit"
              "cosmic-files"
              "cosmic-greeter"
              "cosmic-idle"
              "cosmic-initial-setup"
              "cosmic-launcher"
              "cosmic-monitor"
              "cosmic-notifications"
              "cosmic-osd"
              "cosmic-osk"
              "cosmic-player"
              "cosmic-settings"
              "cosmic-store"
              "cosmic-term"
              "cosmic-viewer"
              "cosmic-workspaces-epoch"
            ];
            patchVendored = pkg:
              pkg.overrideAttrs (old: {
                postPatch = ''
                  ${old.postPatch or ""}

                  found=0
                  for crate in "$cargoDepsCopy"/source-git-*/cosmic-settings-config-*; do
                    install -m644 ${shortcuts} "$crate/src/shortcuts/mod.rs"
                    found=1
                  done
                  if [ "$found" = 0 ]; then
                    echo "no vendored cosmic-settings-config to patch" >&2
                    exit 1
                  fi
                '';
              });
          in
            inputs.nixpkgs.lib.genAttrs vendored (name: patchVendored prev.${name})
            // {
              # The daemon contains the crate in-tree.
              cosmic-settings-daemon = prev.cosmic-settings-daemon.overrideAttrs (old: {
                postPatch = ''
                  ${old.postPatch or ""}
                  install -m644 ${shortcuts} config/src/shortcuts/mod.rs
                '';
              });
            })
          (_final: prev: {
            actionlint = prev.callPackage ./nix/pkgs/actionlint.nix {};
            claude-agent-acp = prev.callPackage ./nix/pkgs/claude-agent-acp.nix {};
            cosmic-comp = prev.cosmic-comp.overrideAttrs (old: {
              src = inputs.cosmic-comp;
              cargoHash = "sha256-qhZkQj2CV/BP/C5Ca6aOgk+DJ2fbP8m2lZ64jPvG6d8=";
              patches = (old.patches or []) ++ ["${inputs.cramt-nixconf}/patches/no_ssd.patch"];
              postPatch = ''
                ${old.postPatch or ""}

                # Set all animations to 1ms.
                find src/shell -type f -name "*.rs" -exec sed -i 's/Duration::from_millis([0-9]\+)/Duration::from_millis(1)/g' {} \;

                # Keep the active-window hint square when the window corner radius is 0.
                substituteInPlace src/backend/render/mod.rs \
                  --replace-fail 'inner_radius.map(|r| r + thickness)' \
                                 'inner_radius.map(|r| if r == 0 { 0 } else { r + thickness })'
              '';
            });
            skhd = prev.callPackage ./nix/pkgs/skhd-zig/package.nix {};
            # Build yabai from the `macos-27` branch of a personal fork: upstream
            # master plus the scripting-addition changes from
            # https://github.com/thienel/yabai/commit/e30b45e (space focus
            # silently no-ops on macOS 27 without them). Drop once upstream
            # releases a fix. Update with `nix flake update yabai`. `version` is left alone since the branch still
            # reports 7.1.25 (needed by versionCheckHook).
            yabai = prev.yabai.overrideAttrs (_old: {
              src = inputs.yabai;
            });
            whitesur-combined = prev.callPackage ./nix/pkgs/whitesur-combined.nix {
              inherit (inputs) emacs-icons;
            };
          })
        ];
      in {
        # The usual flake attributes can be defined here, including system-
        # agnostic ones like nixosModule and system-enumerating ones, although
        # those are more easily expressed in perSystem.
        darwinConfigurations = let
          pkgs = import inputs.nixpkgs {
            inherit overlays system;
            config.allowUnfreePredicate = unfreePackageFilter;
          };
          pkgsTrunk = import inputs.nixpkgs-trunk {
            inherit overlays system;
            config.allowUnfreePredicate = unfreePackageFilter;
          };
          system = "aarch64-darwin";
          hosts = {
            airborn = {
              personal = true;
              hostname = "airborn";
              userName = "lafrenierejm";
              gitEmail = "git@lafreniere.xyz";
              extraModules = [{services.restic-backup.enable = true;}];
            };
            JLAFRENI0523-MB = rec {
              domain = "renaissance.com";
              hostname = "JLAFRENI0523-MB";
              personal = false;
              userName = "joseph.lafreniere";
              gitEmail = "${userName}@${domain}";
              extraModules = [];
            };
          };
        in
          builtins.mapAttrs
          (_host: values: (inputs.darwin.lib.darwinSystem {
            inherit system;
            modules = pkgs.lib.lists.flatten [
              inputs.agenix.darwinModules.default
              inputs.home-manager.darwinModules.home-manager
              inputs.mac-app-util.darwinModules.default
              inputs.nix-homebrew.darwinModules.nix-homebrew
              ./nix/common.nix
              ./nix/darwin.nix
              ./nix/darwin/restic-backup.nix
              values.extraModules
              {
                nixpkgs = {
                  inherit overlays;
                  config.allowUnfreePredicate = unfreePackageFilter;
                };
                home-manager.extraSpecialArgs = {
                  inherit inputs pkgsTrunk realName;
                  inherit (values) gitEmail personal userName;
                  gitUseGpg = true;
                };
                home-manager.sharedModules = [
                  inputs.agenix.homeManagerModules.age
                  inputs.mac-app-util.homeManagerModules.default
                ];
                home-manager.useGlobalPkgs = true;
                home-manager.useUserPackages = true;
                home-manager.users."${values.userName}" = ./nix/home.nix;
                users.users."${values.userName}".home = "/Users/${values.userName}";
              }
            ];
            specialArgs = {
              inherit inputs system pkgs pkgsTrunk realName;
              inherit (values) personal userName hostname;
            };
          }))
          hosts;

        nixosConfigurations = let
          system = "x86_64-linux";
          pkgs = import inputs.nixpkgs {
            inherit overlays system;
            config.allowUnfreePredicate = unfreePackageFilter;
          };
          pkgsTrunk = import inputs.nixpkgs-trunk {
            inherit overlays system;
            config.allowUnfreePredicate = unfreePackageFilter;
          };
          hosts = {
            earthbound = {
              personal = true;
              hostname = "earthbound";
              userName = "lafrenierejm";
              gitEmail = "git@lafreniere.xyz";
              extraModules = [./nix/earthbound/configuration.nix];
            };
            darkstar = rec {
              hostname = "darkstar";
              personal = true;
              userName = "lafrenierejm";
              gitEmail = "git@lafreniere.xyz";
              extraModules = [
                ./nix/linux/darkstar/configuration.nix
                ./nix/linux/darkstar/hardware-configuration.nix
              ];
            };
            uavionix = rec {
              hostname = "uavionix";
              personal = false;
              userName = "lafrenierejm";
              gitEmail = "joseph.lafreniere@uavionix.com";
              extraModules = [
                ./nix/linux/uavionix/configuration.nix
                ./nix/linux/uavionix/disko.nix
                ./nix/linux/uavionix/hardware-configuration.nix
              ];
            };
          };
        in
          builtins.mapAttrs
          (_host: values: (inputs.nixpkgs.lib.nixosSystem {
            inherit system;
            modules = pkgs.lib.lists.flatten [
              inputs.agenix.nixosModules.default
              inputs.disko.nixosModules.disko
              inputs.home-manager.nixosModules.home-manager
              ./nix/common.nix
              ./nix/linux.nix
              values.extraModules
              {
                nixpkgs.overlays = overlays;
                home-manager.sharedModules = [inputs.agenix.homeManagerModules.age];
                home-manager.backupFileExtension = "bak";
                home-manager.extraSpecialArgs = {
                  inherit inputs pkgsTrunk realName;
                  inherit (values) gitEmail personal userName;
                  gitUseGpg = true;
                };
                home-manager.useGlobalPkgs = true;
                home-manager.useUserPackages = true;
                home-manager.users."${values.userName}" = {
                  imports = [
                    ./nix/home.nix
                    ./nix/home/udiskie.nix
                  ];
                };
                users.users =
                  {
                    "${values.userName}" = {
                      home = "/home/${values.userName}";
                      isNormalUser = true;
                      description = "Joseph LaFreniere";
                      openssh.authorizedKeys.keys = [
                        (builtins.readFile ./ssh/airborn.pub)
                        (builtins.readFile ./ssh/JLAFRENI0523-MB.renaissance.com.pub)
                      ];
                      extraGroups = [
                        "inputs"
                        "networkmanager"
                        "media"
                        "podman"
                        "wheel"
                      ];
                      shell = pkgs.zsh;
                    };
                  }
                  // pkgs.lib.attrsets.optionalAttrs values.personal {
                    rbralley = {
                      isNormalUser = true;
                      description = "Ratannya Bralley";
                      openssh.authorizedKeys.keys = [
                        (builtins.readFile ./ssh/rbralley/imac.pub)
                      ];
                    };
                  };
              }
            ];
            specialArgs = {
              inherit inputs pkgsTrunk realName system;
              inherit (values) personal userName hostname;
            };
          }))
          hosts;
      };
    };
}
