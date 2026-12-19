{
  lib,
  stdenvNoCC,
  fetchFromGitHub,
  gtk3,
  hicolor-icon-theme,
  jdupes,
  # Source of the Emacs icon that replaces WhiteSur's own.
  emacs-icons,
}:
stdenvNoCC.mkDerivation {
  pname = "whitesur-combined";
  version = "0.0.0";
  srcs = [
    (fetchFromGitHub {
      name = "cursors";
      owner = "vinceliuice";
      repo = "WhiteSur-cursors";
      rev = "e190baf618ed95ee217d2fd45589bd309b37672b";
      hash = "sha256-hFtfq8F6KeqUEBlypPCr/EKq6rif/g868vJd8c06c1I=";
    })
    (fetchFromGitHub {
      name = "icons";
      owner = "vinceliuice";
      repo = "WhiteSur-icon-theme";
      tag = "2025-08-02";
      hash = "sha256-oBKDvCVHEjN6JT0r0G+VndzijEWU9L8AvDhHQTmw2E4=";
    })
  ];
  sourceRoot = ".";
  nativeBuildInputs = [
    gtk3
    jdupes
  ];
  buildInputs = [
    hicolor-icon-theme
  ];

  dontPatchELF = true;
  dontRewriteSymlinks = true;
  dontDropIconThemeCache = true;

  postPatch = ''
    patchShebangs ./icons/install.sh
  '';

  installPhase = ''
    runHook preInstall

    install -dm 755 "$out/share/icons/WhiteSur"

    ./icons/install.sh --dest "$out/share/icons" \
      --name WhiteSur \
      --theme default

    # Replace WhiteSur's Emacs icon.  WhiteSur-light and WhiteSur-dark symlink
    # their `apps/scalable` to WhiteSur's, so give WhiteSur-dark its own
    # directory of symlinks before swapping in the dark variant.
    icons="$out/share/icons"
    install -m644 "${emacs-icons}/assets/Default.svg" "$icons/WhiteSur/apps/scalable/emacs.svg.new"
    mv -f "$icons/WhiteSur/apps/scalable/emacs.svg.new" "$icons/WhiteSur/apps/scalable/emacs.svg"
    dark="$icons/WhiteSur-dark/apps/scalable"
    if [ -L "$dark" ]; then
      target="$(readlink -f "$dark")"
      rm "$dark"
      mkdir "$dark"
      cp -rs "$target"/. "$dark"/
    fi
    rm -f "$dark/emacs.svg" "$dark/org.gnu.emacs.svg"
    install -m644 "${emacs-icons}/assets/Dark.svg" "$dark/emacs.svg"
    ln -s emacs.svg "$dark/org.gnu.emacs.svg"

    cp -r cursors/dist/cursors "$out/share/icons/WhiteSur/cursors"
    cp -r cursors/dist/cursors_scalable "$out/share/icons/WhiteSur/cursors_scalable"
    jdupes --link-soft --recurse "$out/share"

    runHook postInstall
  '';

  meta = {
    description = "Combined WhiteSur package";
    homepage = "https://github.com/vinceliuice/WhiteSur-cursors";
    license = lib.licenses.gpl3Only;
    maintainers = with lib.maintainers; [lafrenierejm];
    platforms = lib.platforms.linux;
  };
}
