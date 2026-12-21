{
  config,
  osConfig,
  lib,
  pkgs,
  inputs,
  pkgsTrunk,
  userName,
  gitEmail,
  gitUseGpg,
  personal,
  realName,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  homeDirectory =
    if pkgs.stdenv.hostPlatform.isDarwin
    then "/Users/${userName}"
    else "/home/${userName}";
  # Backgrounds of Ghostty's "Apple System Colors" themes.
  solidBackgroundColor = {
    light = "feffff";
    dark = "1e1e1e";
  };
  pinentryPkg =
    if pkgs.stdenv.hostPlatform.isDarwin
    then pkgs.pinentry_mac
    else pkgs.pinentry-gnome3;
  pinentryBin =
    if pkgs.stdenv.hostPlatform.isDarwin
    then "${pinentryPkg}/Applications/pinentry-mac.app/Contents/MacOS/pinentry-mac"
    else "${pinentryPkg}/bin/pinentry";
  # Expose a pinned bun release as `bun-<minor>` so multiple versions can coexist on `PATH`.
  bunPkg = version:
    (import (inputs.bun-overlay + "/default.nix") {
      inherit pkgs system;
      bunVersion = version;
    }).bun;
  mkVersionedBun = minor: version: let
    pkg = bunPkg version;
  in
    pkgs.runCommand "bun-${version}" {meta.mainProgram = "bun-${minor}";} ''
      mkdir -p $out/bin
      ln -s ${pkg}/bin/bun $out/bin/bun-${minor}
    '';
  vcIgnores = let
    parseGitignore = file:
      lib.filter
      (line:
        (line != "") && !(lib.hasPrefix "#" line) && !(lib.hasPrefix "/server" line))
      (lib.splitString "\n" (lib.readFile (inputs.gitignore-collection + file)));
  in
    lib.lists.flatten [
      (parseGitignore "/Global/Archives.gitignore")
      (parseGitignore "/Global/Backup.gitignore")
      (parseGitignore "/Global/Diff.gitignore")
      (parseGitignore "/Global/Emacs.gitignore")
      (parseGitignore "/Global/Linux.gitignore")
      (parseGitignore "/Global/Windows.gitignore")
      (parseGitignore "/Global/macOS.gitignore")
      [
        ".agent-shell/"
        ".cache/"
        ".direnv/"
        "/.claude/settings.local.json"
      ]
    ];
in {
  home = {
    stateVersion = "23.05"; # back-compat with this version of Home Manager

    # Clear all `nix profile` entries on activation to prevent conflicts between imperatively and declaratively managed packages.
    # This hook runs immediately before `writeBoundary`.
    # `writeBoundary` is the activation step that writes files and symlinks to the home directory.
    activation.clearNixProfile = inputs.home-manager.lib.hm.dag.entryBefore ["writeBoundary"] ''
      profile_names=$(nix profile list --json 2>/dev/null | ${lib.getExe pkgs.jaq} -r '.elements | keys[]')
      if [ -n "$profile_names" ]; then
        run nix profile remove $profile_names
      fi
    '';

    # Disable delta compression during Nix's tarball unpacking.
    # Source: https://discourse.nixos.org/t/snappier-tarball-fetches-with-nix/79994
    # Upstream PR: https://github.com/libgit2/libgit2/pull/7367
    activation.configureTarballCacheGitConfig = inputs.home-manager.lib.hm.dag.entryAfter ["writeBoundary"] ''
      mkdir -p "${config.xdg.cacheHome}/nix/tarball-cache-v2"
      if [[ ! -f "${config.xdg.cacheHome}/nix/tarball-cache-v2/HEAD" ]]; then
        ${pkgs.git}/bin/git init --bare "${config.xdg.cacheHome}/nix/tarball-cache-v2"
      fi
      ${pkgs.git}/bin/git -C "${config.xdg.cacheHome}/nix/tarball-cache-v2" config pack.deltaCacheSize 1
    '';

    file =
      {
        ".claude/CLAUDE.md".source = ../claude/CLAUDE.md;
        ".gnupg/gpg-agent.conf".text =
          lib.concatStringsSep "\n"
          (lib.attrsets.mapAttrsToList (name: value: name + " " + toString value) {
            pinentry-program = pinentryBin;
            default-cache-ttl = 7200;
            default-cache-ttl-ssh = 7200;
          });
      }
      // lib.attrsets.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
        "Library/Application Support/vale/.vale.ini".source = ../vale/.vale.ini;
      };
    packages = lib.lists.flatten [
      pinentryPkg
      [
        inputs.gron.packages."${system}".gron
        inputs.ghq.packages."${system}".ghq
        inputs.senbreak.packages."${system}".default
      ]
      (with pkgs; [
        (aspellWithDicts (aspellDicts: (with aspellDicts; [en])))
        atool
        aws-sso-creds
        awscli2
        babashka
        bfg-repo-cleaner
        cachix
        clang-tools
        clojure
        curl
        dogedns
        doggo
        dos2unix
        exiftool
        eza
        fd
        findutils # GNU `find` and `xargs`
        gh
        git-crypt
        git-filter-repo
        gitstatus
        gnupg
        gnused
        hyperfine
        id3v2
        ispell
        isync
        jaq
        jotdown
        mosh
        opentofu
        pre-commit
        python3
        restic
        ripgrep
        rsync
        shellcheck
        shfmt
        subversion
        tflint
        tokei
        typos
        unzip
        uutils-coreutils-noprefix
        xxd
        yt-dlp
      ])
      (with pkgsTrunk; [
        actionlint
        bash-language-server
        claude-agent-acp
        dockerfmt
        editorconfig-checker
        efm-langserver
        graphql-language-service-cli
        nixd
        pinact # pin external GitHub Actions
        pnpm
        prettier
        qsv
        rust-analyzer
        terraform-docs
        terraform-ls
        terraform-mcp-server
        ty
        typescript-language-server
        uv
        vale
        vale-ls
        vscode-json-languageserver
        yaml-language-server
        yq
        zls_0_16 # Zig Language Server
      ])
      (lib.lists.optionals personal [
        pkgs.imagemagick
        (lib.lists.optionals pkgs.stdenv.hostPlatform.isLinux (with pkgs; [
          feishin
          ffmpeg-headless
          inkscape
          nicotine-plus
          picard
          signal-desktop
          transmission_4-gtk
        ]))
        (lib.lists.optionals pkgs.stdenv.hostPlatform.isDarwin (with pkgs; [
          skhd
        ]))
      ])
      (lib.lists.optionals pkgs.stdenv.hostPlatform.isLinux (with pkgs; [
        dconf2nix
        mpv
        pavucontrol
      ]))
      (pkgs.lib.lists.optionals (!personal) [
        (mkVersionedBun "1.3" "1.3.14") # bun-1.3
        (mkVersionedBun "1.4" "1.4.4") # bun-1.4
        (bunPkg "1.4.4") # bun
        pkgsTrunk.kubectl
        pkgsTrunk.packer
        pkgsTrunk.pulumi-bin
        pkgsTrunk.slack
        pkgsTrunk.ssm-session-manager-plugin
        pkgsTrunk.terragrunt
        pkgsTrunk.zoom-us
      ])
    ];
    sessionPath = [
      "$HOME/.local/bin"
    ];
    sessionVariables = let
      caCerts = osConfig.nix.settings.ssl-cert-file or "";
    in
      {
        DIRENV_LOG_FORMAT = "";
        NIX_PATH = "nixpkgs=${inputs.nixpkgs}";
      }
      // lib.optionalAttrs (caCerts != "") {
        AWS_CA_BUNDLE = caCerts;
        CURL_CA_BUNDLE = caCerts;
        NODE_EXTRA_CA_CERTS = caCerts;
        REQUESTS_CA_BUNDLE = caCerts;
        SSL_CERT_FILE = caCerts;
      };
    shell.enableShellIntegration = true;
    shellAliases = lib.attrsets.mergeAttrsList [
      {
        aws-ecr-login = ''
          aws ecr get-login-password --region us-east-1 | docker login --username AWS --password-stdin "$(aws sts get-caller-identity | jq -r '.Account').dkr.ecr.us-east-1.amazonaws.com"'';
        extract = "atool --extract --explain --subdir";
        jq = "jaq";
        la = "eza --long --git --group --time-style=long-iso --all";
        ll = "eza --long --git --group --time-style=long-iso";
      }
      (lib.attrsets.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
        emacs = "${config.programs.emacs.package}/Applications/Emacs.app/Contents/MacOS/Emacs";
      })
    ];
    username = userName;
  };

  accounts.email = {
    maildirBasePath = "Mail";
    accounts = let
      signature = {
        showSignature = true;
        text = pkgs.lib.concatStringsSep "\n" [
          "-- "
          realName
        ];
      };
    in
      lib.attrsets.optionalAttrs personal {
        "xyz.lafreniere" = let
          domain = "fastmail.com";
          userName = "lafrenierejm@${domain}";
        in {
          inherit signature realName userName;
          address = "git@lafreniere.xyz";
          flavor = "fastmail.com";
          mujmap = {
            enable = true;
            notmuchSetupWarning = true;
            settings = {
              auto_create_new_mailboxes = true;
              session_url = "https://api.${domain}/jmap/session";
            };
          };
          passwordCommand = [
            "rbw"
            "get"
            "--field"
            "api_mujmap"
            "${domain}/${userName}"
          ];
          notmuch.enable = true;
          primary = true;
        };
        "com.gmail+lafrenierejm" = let
          address = "lafrenierejm@gmail.com";
        in {
          inherit address signature realName;
          userName = address;
          flavor = "gmail.com";
          lieer = {
            enable = true;
            notmuchSetupWarning = true;
            sync.enable = true;
            settings.credential_store = "keyring";
          };
          passwordCommand = [
            "rbw"
            "get"
            "--field"
            "api_gmail"
            "cloud.google.com/${address}/lieer"
          ];
          notmuch.enable = true;
        };
      }
      // lib.attrsets.optionalAttrs (!personal) {
        "com.uavionix" = let
          address = "joseph.lafreniere@uavionix.com";
        in {
          inherit address signature realName;
          primary = true;
          userName = address;
          flavor = "gmail.com";
          lieer = {
            enable = true;
            notmuchSetupWarning = true;
            sync.enable = true;
            settings = {
              credential_store = "keyring";
            };
          };
          notmuch.enable = true;
        };
      };
  };

  programs = {
    bash = {
      enable = true;
      enableCompletion = true;
      enableVteIntegration = true;
      historyControl = [
        # From https://github.com/CeleritasCelery/emacs-native-shell-complete#bash:
        # > If the HISTCONTROL environment variable is not set to ignorespace or
        # > ignoreboth you will get a lot of garbage in your shell history.
        "erasedups"
        "ignorespace"
      ];
      initExtra = lib.concatStringsSep "\n" [
        # From https://github.com/CeleritasCelery/emacs-native-shell-complete#bash:
        # > We [...] need to disable bracketed-paste.
        "set enable-bracketed-paste off"
        # Enable extended globbing patterns.
        "shopt -s extglob"
      ];
    };

    claude-code = let
      # Home-anchored credential files/directories only. Recursive
      # `**/*.key`-style patterns are deliberately excluded: with
      # `sandbox.enabled = true`, Claude Code merges `permissions.deny`
      # Read/Edit paths into the same bwrap deny-read config as
      # `sandbox.filesystem.denyRead` below, and expanding a bare `**/...`
      # pattern against the whole home tree walks into nix-direnv's
      # churning flake-input mirrors under `.direnv`, crashing `bwrap` at
      # sandbox setup -- the same failure `denyRead`'s `**/.direnv/**`
      # exclusion works around for `~/**`. A literal anchored path doesn't
      # need that expansion, so it's safe here.
      #
      # This does NOT cover project-relative secrets (`*.key`, `*.pem`,
      # `*.p12`, `*.pfx`, `*.tfstate`, `.env*`, a per-project `.npmrc`)
      # anywhere in a repo -- a tree-wide glob for those hits the same
      # crash, so they still rely on `.gitignore`/pre-commit discipline.
      credentialPaths = lib.lists.flatten [
        "~/.aws/credentials"
        "~/.azure"
        "~/.config/gcloud"
        "~/.config/op"
        "~/.docker/config.json"
        "~/.git-credentials"
        "~/.kube/config"
        "~/.netrc"
        "~/.npmrc"
        "~/.ssh"
        "~/.terraformrc"
        "~/.vault-token"
        [
          # Only the secret-key material is denied, not all of `~/.gnupg`:
          # `gpg` needs the public keyring, trustdb, and config to sign commits.
          # Private keys stay inside `gpg-agent`, which is reached via its socket (see `gnupgPaths`).
          "~/.gnupg/openpgp-revocs.d"
          "~/.gnupg/private-keys-v1.d"
          "~/.gnupg/secring.gpg"
        ]
      ];
      sourceDirectories =
        lib.lists.flatten
        [
          "${config.xdg.configHome}/"
          (map (dir: "~/Documents/${dir}/") [
            "codeberg.org"
            "git.sr.ht"
            "github.com"
            "gitlab.com"
          ])
        ];
      # Many tools ignore XDG on macOS in favor of `~/Library/Caches`.
      platformCache = darwinName: xdgName:
        if pkgs.stdenv.hostPlatform.isDarwin
        then "~/Library/Caches/${darwinName}"
        else "${config.xdg.cacheHome}/${xdgName}";
      cachePaths = lib.lists.flatten [
        "${config.xdg.cacheHome}/nix"
        "${config.xdg.cacheHome}/prek"
        (platformCache "treefmt" "treefmt")
        # Rust
        [
          "~/.cargo/.global-cache"
          "~/.cargo/.package-cache"
          "~/.cargo/.package-cache-mutate"
          "~/.cargo/git"
          "~/.cargo/registry"
          (platformCache "Mozilla.sccache" "sccache")
        ]
        # Go
        [
          "~/go/pkg/mod"
          (platformCache "go-build" "go-build")
        ]
        # Python
        [
          (platformCache "pip" "pip")
          (platformCache "pypoetry" "pypoetry")
          "${config.xdg.cacheHome}/pre-commit"
          "${config.xdg.cacheHome}/uv"
        ]
        # JavaScript/TypeScript
        [
          "~/.bun/install/cache"
          "~/.npm/_cacache"
          "~/.yarn/berry/cache"
          (platformCache "Yarn" "yarn")
          (platformCache "pnpm" "pnpm")
          (
            if pkgs.stdenv.hostPlatform.isDarwin
            then "~/Library/pnpm/store"
            else "${config.xdg.dataHome}/pnpm/store"
          )
        ]
        # JVM/Clojure
        [
          "~/.clojure/.cpcache"
          "~/.gitlibs"
          "~/.gradle/caches"
          "~/.gradle/wrapper"
          "~/.m2/repository"
          (platformCache "Coursier" "coursier")
        ]
        # Haskell
        [
          "${config.xdg.cacheHome}/cabal"
          "~/.cabal/packages"
          "~/.stack"
        ]
        # Ruby
        [
          "~/.bundle/cache"
          "~/.gem/ruby"
        ]
        # Elixir
        [
          "~/.hex/packages"
          "~/.mix"
        ]
        # Zig
        "${config.xdg.cacheHome}/zig"
      ];
      # Let sandboxed `git commit` sign with GPG. `gpg` reads the public keyring
      # and config and writes lock files and the trustdb under `~/.gnupg`, and
      # asks `gpg-agent` (over its socket) to do the actual signing.
      # `~/.gnupg/gpg-agent.conf` and `gpg.conf` are write-protected below since
      # e.g. `pinentry-program` would execute outside the sandbox.
      gpgHome = "~/.gnupg";
      gpgSocket = "${gpgHome}/S.gpg-agent";
      # Paths readable both by the `Read` tool and by sandboxed commands.
      readablePaths =
        sourceDirectories
        ++ cachePaths
        ++ ["/nix/store/" "~/.aws/config" "~/.nix-defexpr/" "${gpgHome}/"]
        ++ lib.lists.optionals pkgs.stdenv.hostPlatform.isDarwin [
          "~/Library/Application Support/com.apple.wallpaper/" # wallpaper store
          "~/Library/LaunchAgents/" # generated plists for launchd agent
          "~/Library/Logs/" # launchd agents write logs here
        ];
    in {
      enable = true;
      package = pkgsTrunk.claude-code;
      settings.permissions.allow =
        lib.lists.flatten
        [
          (map (dir: "Read(${dir}**)") readablePaths)
          (map
            (cmd: "Bash(${cmd}:*)")
            (lib.lists.flatten [
              # shell built-ins
              [
                "["
                "compgen"
                "echo"
                "false"
                "help"
                "printf"
                "pwd"
                "test"
                "true"
                "type"
              ]
              # coreutils
              [
                "basename"
                "cat"
                "comm"
                "date"
                "dirname"
                "env"
                "expand"
                "fold"
                "head"
                "join"
                "ls"
                "md5sum"
                "nl"
                "od"
                "paste"
                "printenv"
                "readlink"
                "realpath"
                "seq"
                "sha256sum"
                "shuf"
                "sort"
                "stat"
                "tac"
                "tail"
                "tee"
                "tr"
                "uname"
                "unexpand"
                "uniq"
                "wc"
                "yes"
              ]
              # other
              [
                "actionlint"
                "diff" # diffutils
                "dig"
                "doggo"
                "eza"
                "find" # findutils
                "grep"
                "jaq"
                "rg"
                "shellcheck"
                "tokei"
                "typos"
                "vale"
                "which"
                "xxd"
              ]
              # Read-only launchd/plist inspection.
              # Mutating subcommands (`kickstart`, `bootout`, ...) are deliberately omitted.
              (lib.lists.optionals pkgs.stdenv.hostPlatform.isDarwin [
                "launchctl list"
                "launchctl print"
                # The unified log is unscoped otherwise, so pin to launchd's subsystem.
                # The predicate must come first, as rules match on a command prefix.
                "log show --predicate 'subsystem == \"com.apple.xpc.launchd\"'"
                "plutil -convert xml1 -o -"
                "plutil -lint"
                "plutil -p"
              ])
              (map (sub: "aws ${sub}") [
                "acm describe-certificate"
                "acm list-certificates"
                "autoscaling describe-auto-scaling-groups"
                "cloudformation describe-stack-events"
                "cloudformation describe-stacks"
                "cloudformation get-template"
                "cloudformation list-stacks"
                "cloudtrail describe-trails"
                "cloudtrail lookup-events"
                "configure list"
                "configure list-profiles"
                "ec2 describe-availability-zones"
                "ec2 describe-images"
                "ec2 describe-instances"
                "ec2 describe-key-pairs"
                "ec2 describe-regions"
                "ec2 describe-security-groups"
                "ec2 describe-snapshots"
                "ec2 describe-subnets"
                "ec2 describe-tags"
                "ec2 describe-volumes"
                "ec2 describe-vpcs"
                "ecr describe-images"
                "ecr describe-repositories"
                "ecr get-login-password"
                "ecr list-images"
                "ecs describe-clusters"
                "ecs describe-services"
                "ecs describe-tasks"
                "ecs list-clusters"
                "ecs list-services"
                "ecs list-tasks"
                "eks describe-cluster"
                "eks list-clusters"
                "elbv2 describe-load-balancers"
                "elbv2 describe-target-groups"
                "iam get-account-summary"
                "iam get-policy"
                "iam get-role"
                "iam get-user"
                "iam list-account-aliases"
                "iam list-attached-role-policies"
                "iam list-attached-user-policies"
                "iam list-groups"
                "iam list-policies"
                "iam list-roles"
                "iam list-users"
                "lambda get-function"
                "lambda get-function-configuration"
                "lambda list-functions"
                "logs describe-log-groups"
                "logs describe-log-streams"
                "logs filter-log-events"
                "logs get-log-events"
                "organizations describe-account"
                "organizations describe-organization"
                "organizations list-accounts"
                "organizations list-accounts-for-parent"
                "organizations list-organizational-units-for-parent"
                "organizations list-roots"
                "organizations list-tags-for-resource"
                "rds describe-db-clusters"
                "rds describe-db-instances"
                "route53 list-hosted-zones"
                "route53 list-resource-record-sets"
                "s3 ls"
                "s3api get-bucket-location"
                "s3api head-bucket"
                "s3api head-object"
                "s3api list-buckets"
                "s3api list-objects-v2"
                "sns list-subscriptions"
                "sns list-topics"
                "sqs get-queue-attributes"
                "sqs list-queues"
                "sso list-account-roles"
                "sso list-accounts"
                "sts get-caller-identity"
              ])
              (map (sub: "bun ${sub}") [
                "--revision" # print the Bun git revision
                "--version" # print the Bun version
                "audit" # query the registry for known vulnerabilities; read-only
                "build" # bundle entrypoints to the output directory; does not execute the bundled code
                "info" # show registry metadata for a package; read-only
                "outdated" # compare installed versions against the registry; read-only
                "pm bin" # print the bin directory path
                "pm cache" # print the cache directory path
                "pm ls" # list installed dependencies
                "pm view" # show registry metadata for a package; read-only
                "pm why" # explain why a package is installed
                "test" # run the project's tests, like the allowed `uv run pytest`
                "why" # explain why a package is installed
              ])
              (map (sub: "gh ${sub}") [
                "auth status"
                "gist list"
                "gist view"
                "issue list"
                "issue status"
                "issue view"
                "label list"
                "pr checks"
                "pr diff"
                "pr list"
                "pr status"
                "pr view"
                "release list"
                "release view"
                "repo list"
                "repo view"
                "run list"
                "run view"
                "search commits"
                "search issues"
                "search prs"
                "search repos"
                "status"
                "workflow list"
                "workflow view"
              ])
              (map (sub: "git ${sub}") [
                "blame"
                "describe"
                "diff"
                "grep"
                "log"
                "ls-files"
                "ls-remote"
                "ls-tree"
                "rev-list"
                "rev-parse"
                "shortlog"
                "show"
                "show-branch"
                "show-ref"
                "status"
              ])
              (map (sub: "nix ${sub}") [
                "build" # build a derivation and its dependencies
                "config show" # dump effective config
                "eval" # pure expression evaluation, no store writes
                "flake check --no-build" # evaluate flake checks without building
                "flake metadata" # show flake inputs/revision info
                "flake show" # list flake outputs
                "hash" # compute hashes
                "log" # show build logs
                "path-info" # inspect store path metadata
                "registry list" # list flake registry entries
                "search" # query nixpkgs/flakes
                "store ls" # list contents of a store path
                "why-depends" # explain a dependency edge
              ])
              (map (sub: "pnpm ${sub}") [
                "--version" # print version
                "audit" # query registry for known vulnerabilities; read-only
                "bin" # print bin directory path
                "build" # run project's `build` script
                "config get" # print single config value
                "config list" # print effective config
                "licenses list" # list licenses of installed packages; read-only
                "list" # list installed dependencies
                "ls" # alias of `list`
                "outdated" # compare installed versions against registry; read-only
                "root" # print node_modules directory path
                "store path" # print content-addressable store path
                "store status" # check store packages for modifications; read-only
                "test" # run project's `test` script
                "view" # show registry metadata for a package; read-only
                "why" # explain why a package is installed
              ])
              (map (sub: "pulumi ${sub}") [
                "about" # print CLI, runtime, and environment info
                "logs" # read cloud resource logs; read-only
                "org get-default" # print the default organization
                "plugin ls" # list installed plugins
                "policy ls" # list policy packs; read-only
                "preview" # show planned changes without applying
                "stack history" # show stack update history; read-only
                "stack ls" # list stacks
                "stack --show-name" # print current stack name
                "version" # print Pulumi version
                "whoami" # print logged-in user
              ])
              (map (sub: "uv ${sub}") (
                let
                  tools = ["mypy" "pre-commit" "prek" "pytest" "ruff" "ty"];
                in
                  lib.lists.flatten [
                    "export"
                    "init"
                    "lock"
                    "sync"
                    (map (tool: "-- ${tool}") tools)
                    (map (tool: "${tool}") tools)
                  ]
              ))
            ]))
        ];
      settings.permissions.deny =
        # `Write`/`NotebookEdit` path rules are accepted but never consulted by Claude Code;
        # only `Read`/`Edit` are checked, and a `Read` deny also blocks `Write` on the same path.
        lib.lists.flatten (map (op: map (p: "${op}(${p})") credentialPaths) ["Read" "Edit"]);
      # Blocks sandboxed Bash subprocesses from reading these paths directly.
      # `permissions.deny` above only gates the Read/Edit *tools*; a
      # sandboxed shell command reading the same file goes through the
      # sandbox's filesystem layer instead, which `sandbox.credentials.files`
      # is the purpose-built mechanism for (unlike `denyRead`, it doesn't
      # need glob expansion, so it's not subject to the `bwrap` crash above).
      settings.sandbox.credentials.files =
        map (path: {
          inherit path;
          mode = "deny";
        })
        credentialPaths;
      settings.sandbox.enabled = true;
      settings.sandbox.allowUnsandboxedCommands = false;
      # On Linux the sandbox filters sockets with seccomp, which cannot match
      # paths, so `allowUnixSockets` is ignored and creating any Unix socket
      # (e.g. `nix eval`) fails unless `allowAllUnixSockets` is set.
      settings.sandbox.network.allowAllUnixSockets = pkgs.stdenv.hostPlatform.isLinux;
      # Allow sandboxed commands to connect to the Nix daemon and (on macOS,
      # where the socket lives in `~/.gnupg`) to `gpg-agent` for commit signing.
      settings.sandbox.network.allowUnixSockets =
        ["/nix/var/nix/daemon-socket/socket"]
        ++ lib.lists.optional pkgs.stdenv.hostPlatform.isDarwin gpgSocket;
      # On macOS, Go-based CLIs otherwise fail TLS verification under Seatbelt with `x509: OSStatus -26276`.
      settings.sandbox.enableWeakerNetworkIsolation = pkgs.stdenv.hostPlatform.isDarwin;
      # Each domain is allowed along with all of its subdomains.
      settings.sandbox.network.allowedDomains =
        lib.lists.concatMap
        (domain: [domain "*.${domain}"])
        [
          "amazonaws.com" # AWS API endpoints
          "apache.org"
          "clojars.org"
          "crates.io"
          "github.com"
          "githubusercontent.com"
          "golang.org"
          "hex.pm" # Elixir
          "maven.org"
          "nixos.org"
          "npmjs.org"
          "pypi.org"
          "pythonhosted.org"
          "rubygems.org"
          "ziglang.org"
        ];
      settings.sandbox.filesystem.allowRead = readablePaths;
      settings.sandbox.filesystem.allowWrite = sourceDirectories ++ cachePaths ++ [gpgHome];
      settings.sandbox.filesystem.denyWrite = [
        "${gpgHome}/gpg-agent.conf"
        "${gpgHome}/gpg.conf"
      ];
      settings.sandbox.filesystem.denyRead = [
        "~/**"
        # `nix-direnv`'s flake-input mirrors churn as `flake.lock` changes, so
        # letting `**/.npmrc`/`**/*.key` (etc.) deny globs expand against them
        # produces stale literal paths that crash `bwrap` at sandbox setup.
        # NB: needs the `/**` suffix (not a bare trailing slash) to actually
        # exclude the directory's *contents* from that glob expansion.
        "**/.direnv/**"
      ];
      settings.attribution.commit = "";
      settings.attribution.pr = "";
      settings.feedbackSurveyRate = 0;
      settings.prefersReducedMotion = true;
      settings.spinnerTipsEnabled = false;
      settings.env = {
        CLAUDE_CODE_DISABLE_FEEDBACK_SURVEY = "1";
        CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC = "1";
        DISABLE_AUTOUPDATER = "1";
        DISABLE_BUG_COMMAND = "1";
        DISABLE_ERROR_REPORTING = "1";
        DISABLE_FEEDBACK_COMMAND = "1";
        DISABLE_INSTALLATION_CHECKS = "1";
        DISABLE_INSTALL_GITHUB_APP_COMMAND = "1";
        DISABLE_TELEMETRY = "1";
        DISABLE_UPDATES = "1";
        DISABLE_UPGRADE_COMMAND = "1";
        DO_NOT_TRACK = "1";
      };
      # Entries prefix-match model IDs, so "claude-sonnet-5" allows Sonnet 5.x.
      settings.availableModels = [
        "claude-fable"
        "claude-haiku"
        "claude-opus-5-5"
        "claude-sonnet-5-5"
      ];
      # Constrain the default model selection to `availableModels` as well.
      settings.enforceAvailableModels = true;
      settings.model = "sonnet"; # alias for latest Sonnet
    };

    chromium = {
      enable = pkgs.stdenv.hostPlatform.isLinux;
      package = pkgsTrunk.ungoogled-chromium;
      commandLineArgs = ["--ozone-platform=wayland"];
      dictionaries = [pkgs.hunspellDictsChromium.en_US];
      extensions = [
        {id = "cjpalhdlnbpafiamejdnhcphjbkeiagm";} # ublock origin
        {id = "nngceckbapebfimnlniiiahkandclblb";} # Bitwarden
      ];
    };

    difftastic.enable = true;

    direnv = {
      enable = true;
      enableBashIntegration = true;
      enableZshIntegration = true;
      nix-direnv.enable = true;
      silent = true;
    };

    emacs = {
      enable = true;
      package = pkgsTrunk.emacs-pgtk.overrideAttrs (old: {
        withTreeSitter = true;
        withNativeCompilation = true;
        passthru = old.passthru // {treeSitter = true;};
        patches =
          (builtins.filter
            (p:
              !(lib.hasSuffix "fix-off-by-one-mistake-80851-CVE-2026-6861.patch"
                (builtins.baseNameOf p)))
            (old.patches or []))
          ++ (lib.lists.optionals pkgs.stdenv.hostPlatform.isDarwin (
            map
            (patchFilename: inputs.emacs-plus + "/patches/${patchFilename}")
            ["emacs-31/system-appearance.patch"]
          ))
          ++ (lib.lists.optionals pkgs.stdenv.hostPlatform.isLinux [
            ./patches/emacs-pgtk-named-cursors.patch
          ]);
        # Put the custom icon in the Emacs that actually runs.  The
        # with-packages wrapper execs this package's own Emacs.app, so an icon
        # applied only to a copy of the wrapper app (see
        # targets.darwin.mac-app-util.icons) is not what the Dock and app
        # switchers show for the running process.
        postInstall =
          (old.postInstall or "")
          + lib.optionalString pkgs.stdenv.hostPlatform.isDarwin ''
            resources="$out/Applications/Emacs.app/Contents/Resources"
            install -m644 ${inputs.emacs-icons}/Resources/Emacs.icns "$resources/Emacs.icns"
            install -m644 ${inputs.emacs-icons}/Resources/Assets.car "$resources/Assets.car"
            substituteInPlace "$out/Applications/Emacs.app/Contents/Info.plist" \
              --replace-fail '<string>Emacs.icns</string>' \
              '<string>Emacs.icns</string><key>CFBundleIconName</key><string>Emacs</string>'
          '';
      });
      extraPackages = epkgs: (with epkgs; [
        adoc-mode
        agent-shell
        agent-shell-ediff
        aggressive-indent
        ahk-mode
        ansible
        apples-mode
        auctex
        browse-at-remote
        buffer-name-relative
        caps-lock
        cascading-dir-locals
        cider
        cider-hydra
        clj-refactor
        clojure-mode
        company
        company-native-complete
        company-posframe
        company-restclient
        compdef
        counsel
        counsel-notmuch
        counsel-projectile
        counsel-tramp
        counsel-web
        csv-mode
        deadgrep
        desktop-environment
        diff-hl
        difftastic
        dired-collapse
        dired-narrow
        dired-subtree
        dockerfile-mode
        dtrt-indent
        dwim-shell-command
        editorconfig
        eglot
        elfeed
        elfeed-org
        envrc
        evil
        evil-cleverparens
        evil-collection
        evil-ghostel
        evil-indent-plus
        evil-matchit
        evil-org
        evil-surround
        evil-tex
        evil-textobj-tree-sitter
        exec-path-from-shell
        f
        feature-mode
        fennel-mode
        file-info
        flx
        forge
        form-feed
        frames-only-mode
        geiser-guile
        general
        ghostel
        ghq
        go-eldoc
        go-mode
        gorepl-mode
        graphql-ts-mode
        groovy-mode
        guix
        haskell-mode
        hcl-mode
        helpful
        hy-mode
        indent-bars
        inf-ruby
        ivy
        ivy-hydra
        ivy-pass
        ivy-rich
        jinja2-mode
        journalctl-mode
        json5-ts-mode
        just-ts-mode
        lua-mode
        magit
        markdown-mode
        mermaid-ts-mode
        minions
        modus-themes
        monky
        nix-mode
        nix-ts-mode
        no-littering
        nodejs-repl
        notmuch
        nov
        nushell-ts-mode
        origami
        package-lint
        password-store
        pdf-tools
        poly-ansible
        poly-markdown
        poly-org
        polymode
        prisma-ts-mode
        projectile
        pytest
        python
        racket-mode
        rainbow-delimiters
        rainbow-identifiers
        rbenv
        reformatter
        restclient
        ron-mode
        rust-mode
        seeing-is-believing
        shadowenv
        shell-maker
        shfmt
        slime
        smart-dash
        smartparens
        sqlite3
        sqlup-mode
        standard-dirs
        swift-mode
        terraform-mode
        toml-mode
        treesit-fold
        treesit-grammars.with-all-grammars
        vimscript-ts-mode
        webpaste
        which-key
        ws-butler
        wucuo
        x509-mode
        xonsh-mode
        yaml-mode
        youtube-dl
        zig-mode
      ]);
      overrides = self: _super: {
        agent-shell = self.melpaPackages.agent-shell;
        agent-shell-ediff = self.trivialBuild {
          pname = "agent-shell-ediff";
          version = "0.0.1";
          src = inputs.emacsPkg-agent-shell-ediff;
          packageRequires = [self.agent-shell];
        };
        browse-at-remote = self.melpaPackages.browse-at-remote.overrideAttrs {
          src = inputs.emacsPkg-browse-at-remote;
        };
        counsel-projectile = self.melpaPackages.counsel-projectile;
        evil-collection = self.melpaPackages.evil-collection;
        evil-ghostel = (pkgsTrunk.emacsPackagesFor pkgs.emacs-git-pgtk).evil-ghostel.overrideAttrs {
          src = self.ghostel.src;
        };
        inherit (pkgsTrunk.emacsPackagesFor pkgs.emacs-git-pgtk) ghostel;
        magit = self.melpaPackages.magit;
        projectile = self.melpaPackages.projectile;
        shell-maker = self.melpaPackages.shell-maker;
        swift-mode = self.melpaPackages.swift-mode;
      };
    };

    firefox = {
      enable = pkgs.stdenv.hostPlatform.isLinux;
      package = pkgsTrunk.firefox-bin;
      profiles."personal.default" = {
        id = 0;
        name = "personal";
        isDefault = true;
        userChrome = pkgs.lib.readFile ../firefox/chrome/userChrome.css;
        search = {
          default = "ddg";
          force = true;
        };
        settings = {
          "toolkit.legacyUserProfileCustomizations.stylesheets" = true;
        };
      };
      configPath = "${config.xdg.configHome}/mozilla/firefox";
    };

    fzf = {
      enable = true;
      enableZshIntegration = true;
    };

    ghostty = {
      enable = pkgs.stdenv.hostPlatform.isLinux;
      enableBashIntegration = true;
      enableFishIntegration = true;
      enableZshIntegration = true;
      settings = {
        font-size = 10;
        theme =
          lib.concatStringsSep
          ","
          (lib.mapAttrsToList (k: v: "${k}:${v}") {
            dark = "Apple System Colors";
            light = "Apple System Colors Light";
          });
        window-decoration = false;
        gtk-titlebar = false;
      };
    };

    git = {
      enable = true;
      package = pkgs.gitFull;
      settings = {
        aliases = {
          aban = "checkout --";
          abanp = "checkout -p --";
          "abort" = "rebase --abort";
          alias = "! git config --get-regexp '^alias.' | sed -e 's/^alias.//' -e 's/ / = /'";
          amend = "commit --amend";
          cloner = "clone --recursive";
          cont = "rebase --continue";
          delete = ''!git branch -d "$1" ; git push "$2" --delete "$1" #'';
          dif = "diff --word-diff=color";
          fixup = "commit --amend -C HEAD";
          head = "log -1 HEAD";
          pop = "stash pop";
          pure = "pull --rebase";
          review = "diff --word-diff=color --staged";
          st = "status -sb";
          unstage = "reset HEAD --";
        };
        init.defaultBranch = "main";
        fetch = {
          prune = true;
          pruneTags = true;
        };
        ghq.root = "${homeDirectory}/Documents";
        github.user = "lafrenierejm";
        gitlab.user = "lafrenierejm";
        merge.conflictStyle = "zdiff3";
        pull = {
          autostash = true;
          ff = "only";
          prune = true;
          pruneTags = true;
          tags = true;
        };
        push = {
          default = "current"; # push `feature` to `<remote>/feature` regardless of upstream
          gpgSign =
            if gitUseGpg
            then "if-asked"
            else "false";
        };
        rebase.autoStash = true;
        remote.pushDefault = "origin"; # resolve `@{push}` without per-branch `branch.<name>.pushRemote`.
        sendemail = {
          from = "Joseph LaFreniere <${gitEmail}>";
          smtpuser = "";
          smtpserver = "${pkgs.msmtp}/bin/msmtp";
          smtpencryption = "tls";
          chainreplyto = false;
          confirm = "auto";
        };
        url = {
          "git@codeberg.org:" = {
            insteadOf = "https://codeberg.org/";
          };
          "git@github.com:" = {
            insteadOf = "https://github.com/";
          };
          "git@gitlab.com:" = {
            insteadOf = "https://gitlab.com/";
          };
          "git@git.sr.ht:" = {
            insteadOf = "https://git.sr.ht/";
          };
        };
        user.email = gitEmail;
        user.name = realName;
      };
      ignores = vcIgnores;
      lfs.enable = true;
      signing =
        if gitUseGpg
        then {
          key = "0375DD9AEDD168A3ADA39EBAEE236AA0141EFCA3"; # pragma: allowlist secret
          signByDefault = true;
        }
        else null;
    };

    home-manager.enable = true;

    htop = {
      enable = true;
      settings.show_program_path = true;
    };

    lieer = {
      enable = true;
      package = inputs.lieer.packages.${system}.lieer;
    };

    man.generateCaches = true;

    mercurial = {
      enable = true;
      ignores = vcIgnores;
      userEmail = "hg@lafreniere.xyz";
      userName = realName;
    };

    notmuch.enable = personal;

    nushell = {
      enable = true;
      loadSessionVariables = true;
      settings = {
        completions.external = {
          enable = true;
          max_results = 200;
        };
        show_banner = false;
      };
    };

    pandoc.enable = true;

    rbenv = {
      enable = true;
      enableZshIntegration = true;
    };

    rbw = {
      enable = true;
      package = pkgsTrunk.rbw;
      settings = {
        base_url = "https://vault.bitwarden.com";
        identity_url = "https://identity.bitwarden.com";
        notifications_url = "https://notifications.bitwarden.com";
        lock_timeout = 7200;
        sync_interval = 3600;
        email = "bitwarden.com@lafreniere.xyz";
        pinentry = pinentryPkg;
      };
    };

    ripgrep = {
      enable = true;
      arguments = [
        "--hidden"
        "--glob=!.git/*" # exclude .git directories
      ];
    };

    ripgrep-all = {
      enable = true;
      package = inputs.ripgrep-all.packages."${system}".rga;
    };

    ssh = {
      enable = true;
      enableDefaultConfig = false;
      settings = {
        "*" = {
          Compression = true;
          ControlMaster = true;
          ControlPath = "~/.ssh/cm-%r@%h:%p";
          ControlPersist = "10m";
          IdentitiesOnly = true;
          IdentityFile = "~/.ssh/id_ed25519";
          StrictHostKeyChecking = "accept-new";
        };
        "github.com" = {
          HostName = "github.com";
          User = "lafrenierejm";
        };
        "gitlab.com" = {
          HostName = "gitlab.com";
          User = "lafrenierejm";
        };
        "git.sr.ht" = {
          HostName = "git.sr.ht";
          user = "lafrenierejm";
        };
        "earthbound" = {
          HostName = "earthbound.fin-alioth.ts.net";
          User = "lafrenierejm";
        };
        "i-*" = {
          ProxyCommand = ''sh -c "aws ec2-instance-connect send-ssh-public-key --instance-id %h --instance-os-user %r --ssh-public-key \"$(cat ~/.ssh/id_ed25519.pub)\" >/dev/null && aws ssm start-session --target %h --document-name AWS-StartSSHSession --parameters portNumber=%p"'';
          User = "ec2-user";
          WarnWeakCrypto = "no";
        };
      };
    };

    zsh = {
      enable = true;
      autocd = true;
      autosuggestion.enable = true;
      enableVteIntegration = true;
      defaultKeymap = "emacs";
      initContent = lib.concatStringsSep "\n" (lib.lists.flatten [
        ''eval "$(${pkgs.zsh-patina}/bin/zsh-patina activate)"''
        ''. "$HOME/.config/zsh/prompt.zsh"''
      ]);
      profileExtra = lib.concatStringsSep "\n" [
        ''export PATH="$PATH:$HOME/.config/bin"''
      ];
    };
  };

  services = {
    lieer.enable = pkgs.stdenv.hostPlatform.isLinux;
    emacs = {
      enable = pkgs.stdenv.hostPlatform.isLinux;
      client.enable = true;
      client.arguments = ["--create-frame"];
      defaultEditor = true;
    };
  };

  systemd.user = let
    tarballCacheName = "nix-tarball-cache-repack";
    solidBackground = "cosmic-solid-background";
    cosmicDir = "${config.xdg.configHome}/cosmic";
  in {
    # Keep the COSMIC desktop background a solid color, following light/dark mode.
    # COSMIC keeps a background config per mode (`CosmicBackground.{Dark,Light}`), so the script writes both;
    # `cosmic-bg` applies changes as soon as they are written.
    paths.${solidBackground} = {
      Unit.Description = "Watch COSMIC's light/dark mode";
      Path.PathChanged = "${cosmicDir}/com.system76.CosmicTheme.Mode/v1/is_dark";
      Install.WantedBy = ["default.target"];
    };
    services.${solidBackground} = {
      Unit.Description = "Set COSMIC's background to a solid color";
      Service = {
        Type = "oneshot";
        ExecStart = lib.getExe (pkgs.writeShellApplication {
          name = solidBackground;
          runtimeInputs = with pkgs; [coreutils gawk gnused];
          text = lib.readFile ./linux/cosmic-solid-background.sh;
        });
        Environment = [
          "COLOR_DARK=${solidBackgroundColor.dark}"
          "COLOR_LIGHT=${solidBackgroundColor.light}"
          "COSMIC_DIR=${cosmicDir}"
        ];
      };
      Install.WantedBy = ["default.target"];
    };
    services.emacs = {
      Install.WantedBy = lib.mkForce ["graphical-session.target"];
      # pgtk build crashes on frame creation if forced onto GDK_BACKEND=x11.  The
      # blurry mouse pointer at 200% scale under this backend was root-caused to
      # Emacs itself (src/pgtkfns.c hardcodes cursors via the deprecated,
      # non-scale-aware `gdk_cursor_new_for_display()`/`GdkCursorType` enum API
      # rather than the HiDPI-aware `gdk_cursor_new_from_name())`.
      Service.Environment = ["GDK_BACKEND=wayland"];
      Unit.After = ["graphical-session.target"];
    };

    # Periodically repack the tarball cache.
    # Use a multi-pack-file index for more locality for file lookups.
    # Source: https://discourse.nixos.org/t/snappier-tarball-fetches-with-nix/79994
    # Upstream PR: https://github.com/NixOS/nix/pull/16427
    timers.${tarballCacheName} = {
      Install.WantedBy = ["timers.target"];
      Timer = {
        OnCalendar = "daily";
        Unit = "${tarballCacheName}.service";
      };
    };
    services.${tarballCacheName} = {
      Unit.Description = "Repack nix's tarball cache";
      Service = {
        Type = "oneshot";
        ExecStart = pkgs.writeShellScript tarballCacheName ''
          set -eu
          cd ${config.xdg.cacheHome}/nix/tarball-cache-v2
          ${pkgs.git}/bin/git multi-pack-index write
          ${pkgs.git}/bin/git multi-pack-index repack --batch-size 1024m
          ${pkgs.git}/bin/git multi-pack-index expire
        '';
      };
    };
  };

  launchd.agents = let
    nixTarballCacheRepack = "nix-tarball-cache-repack";
    solidWallpaper = "solid-wallpaper";
    # `desktoppr color` only sets the fill behind the current image and never replaces it,
    # so use a 1x1 image of the color scaled to fill.
    wallpaperImage = name: color:
      pkgs.runCommand "wallpaper-${name}.png" {nativeBuildInputs = [pkgs.imagemagick];}
      "magick -size 1x1 xc:'#${color}' $out";
  in
    {
      ${solidWallpaper} = {
        # Set a solid desktop color that follows the system appearance.
        # The appearance lives in the global preferences plist, so launchd re-runs
        # this whenever that file changes (covering both manual and automatic switches).
        enable = pkgs.stdenv.hostPlatform.isDarwin;
        config = {
          ProgramArguments = [
            (lib.getExe (pkgs.writeShellApplication {
              name = solidWallpaper;
              runtimeInputs = [
                pkgs.coreutils
                inputs.desktoppr.packages."${system}".desktoppr
              ];
              text = lib.readFile ./home/darwin/solid-wallpaper.sh;
            }))
          ];
          EnvironmentVariables = {
            IMAGE_DARK = "${wallpaperImage "dark" solidBackgroundColor.dark}";
            IMAGE_LIGHT = "${wallpaperImage "light" solidBackgroundColor.light}";
          };
          RunAtLoad = true;
          WatchPaths = ["${homeDirectory}/Library/Preferences/.GlobalPreferences.plist"];
          # Fallback: a scheduled appearance change while the laptop sleeps can be
          # missed by `WatchPaths`.  Interval jobs fire shortly after wake, and the
          # script is a no-op when the wallpaper is already correct.
          StartInterval = 120;
          StandardOutPath = "${homeDirectory}/Library/Logs/${solidWallpaper}.log";
          StandardErrorPath = "${homeDirectory}/Library/Logs/${solidWallpaper}.log";
        };
      };
      ${nixTarballCacheRepack} = {
        # Periodically repack the tarball cache.
        # Use a multi-pack-file index for more locality for file lookups.
        # Source: https://discourse.nixos.org/t/snappier-tarball-fetches-with-nix/79994
        # Upstream PR: https://github.com/NixOS/nix/pull/16427
        enable = true;
        config = {
          ProgramArguments = [
            (toString (pkgs.writeShellScript nixTarballCacheRepack ''
              set -eu
              cd ${config.xdg.cacheHome}/nix/tarball-cache-v2
              ${pkgs.git}/bin/git multi-pack-index write
              ${pkgs.git}/bin/git multi-pack-index repack --batch-size 1024m
              ${pkgs.git}/bin/git multi-pack-index expire
            ''))
          ];
          StartCalendarInterval = [
            {
              Hour = 0;
              Minute = 0;
            } # daily at midnight
          ];
          RunAtLoad = false;
          StandardOutPath = "${homeDirectory}/Library/Logs/${nixTarballCacheRepack}.log";
          StandardErrorPath = "${homeDirectory}/Library/Logs/${nixTarballCacheRepack}.log";
        };
      };
    }
    // (
      # One agent per mail account that syncs via lieer.
      # Requires a one-time interactive `gmi auth` in each account's maildir.
      # A run that fails while offline is simply retried at the next interval.
      lib.attrsets.mapAttrs'
      (accountName: account:
        lib.attrsets.nameValuePair "lieer-sync-${accountName}" {
          enable = true;
          config = {
            ProgramArguments = [
              "${config.programs.lieer.package}/bin/gmi"
              "sync"
            ];
            WorkingDirectory = account.maildir.absPath;
            ProcessType = "Background";
            StartInterval = 300;
            StandardOutPath = "${homeDirectory}/Library/Logs/lieer-sync/${accountName}.log";
            StandardErrorPath = "${homeDirectory}/Library/Logs/lieer-sync/${accountName}.log";
          };
        })
      (lib.attrsets.filterAttrs
        (_: account: account.lieer.enable && account.lieer.sync.enable)
        config.accounts.email.accounts)
    );
}
