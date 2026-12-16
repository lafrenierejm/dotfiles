# Apply the configuration for this host (NixOS or nix-darwin).
# Extra arguments are passed through to `nixos-rebuild`/`darwin-rebuild`.
nix-switch *args:
    {{ justfile_directory() }}/bin/nix-switch {{ args }}
