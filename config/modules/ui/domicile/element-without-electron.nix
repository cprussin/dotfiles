# Like domicile's `withoutElectron`, for nixpkgs' Element, which has no Electron
# of its own to strip: its wrapper runs nixpkgs' shared Electron on
# share/element/app.asar.  The copy's wrapper runs a script that says so
# instead, and nothing else in it names that Electron.
pkgs: package:
pkgs.runCommand package.name {
  disallowedReferences = [package];
  passthru.original = package;
} ''
  cp -a ${package} $out
  chmod -R u+w $out
  wrapper=$out/bin/element-desktop
  electron=$(grep -oE '/nix/store/[^/" ]+-electron-[^/" ]+/bin/electron' "$wrapper" | head -n 1)
  if [ -z "$electron" ]; then
    echo "$wrapper runs no Electron of its own" >&2
    exit 1
  fi
  mkdir -p $out/libexec
  cat >$out/libexec/no-electron <<'EOF'
  #!/bin/sh
  echo "${package.name} has no Electron here: it runs on Domicile's engine (electron.apps in the desk config)" >&2
  exit 1
  EOF
  chmod +x $out/libexec/no-electron
  sed -i "s|$electron|$out/libexec/no-electron|g" "$wrapper"
  # Same-length paths, so a binary's strings are rewritten in place.
  grep -rlF ${package} $out | while IFS= read -r file; do
    sed -i "s|${package}|$out|g" "$file"
  done
  find $out -type l | while IFS= read -r link; do
    target=$(readlink "$link")
    case "$target" in
      ${package}*) ln -sfn "$out''${target#${package}}" "$link" ;;
    esac
  done
  electronDir=''${electron%/bin/electron}
  if grep -rqF "$electronDir" $out; then
    echo "the copy still names $electronDir" >&2
    exit 1
  fi
''
