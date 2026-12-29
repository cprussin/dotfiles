#!/usr/bin/env bash
# Open lyra's Claude desktop on lyra's domicile, on a desktop with no screen,
# and fail unless its window appears and stays.
#
#   .github/scripts/open-claude-desktop.sh
#
# A release can build and still not open on domicile's engine
# (cprussin/domicile#4327, cprussin/domicile#4398).  The profile is a new one,
# which is where a release that needs a restart of the desktop shows it.
#
# Not as root: the engine's sandbox refuses it.
set -euo pipefail

APP=com.anthropic.Claude
LYRA=".#colmenaHive.nodes.lyra"

build() {
  nix build --no-link --print-out-paths "$1" | head -n 1
}
claude="$(build "$LYRA.pkgs.claude-desktop")"
domicile="$(build "$LYRA.config.home-manager.users.cprussin.programs.domicile.package")"
portal="$(build "$LYRA.pkgs.xdg-desktop-portal^out")"
dbus="$(build "$LYRA.pkgs.dbus^out")"

work="$(mktemp -d)"
# The app's leftovers can still be writing there.
trap 'rm -rf "$work" || true' EXIT
mkdir -m 700 "$work/run"
mkdir -p "$work/home" "$work/config/domicile"
# As ui/domicile sets it.
printf '{"electron":{"apps":["%s.desktop"]}}' "$APP" >"$work/config/domicile/domicile.json"

unset DISPLAY WAYLAND_DISPLAY
export HOME="$work/home" XDG_RUNTIME_DIR="$work/run"
export XDG_CONFIG_HOME="$work/config" XDG_STATE_HOME="$work/state"
export XDG_CACHE_HOME="$work/cache" XDG_DATA_HOME="$work/data"
export OZONE=headless XDG_CURRENT_DESKTOP=domicile
# The app's host doesn't start without a desktop portal.
export XDG_DATA_DIRS="$domicile/share:$portal/share:$claude/share"
export XDG_DESKTOP_PORTAL_DIR="$domicile/share/xdg-desktop-portal/portals"
export PATH="$domicile/bin:$claude/bin:$dbus/bin:$PATH"
export APP LOG="$work/log"

session() {
  # Whether Claude's window is on the desktop.
  open() {
    timeout 5 domicile window list --json | jq -e --arg app "$APP" 'any(.[]; .app == $app)' >/dev/null
  }
  # Waits up to $1 seconds for the rest to succeed.
  within() {
    local left="$1"
    shift
    until "$@" >/dev/null 2>&1; do
      [ "$((left -= 1))" -gt 0 ] || return 1
      sleep 1
    done
  }

  domicile >"$LOG" 2>&1 &
  trap 'kill %1; wait' EXIT
  within 60 timeout 5 domicile desktop status || { echo "domicile didn't start" >&2; return 1; }
  domicile exec claude-desktop
  within 60 open || { echo "Claude desktop opened no window" >&2; return 1; }
  sleep 10
  open || { echo "Claude desktop's window went away" >&2; return 1; }
}
export -f session

if ! dbus-run-session --config-file="$dbus/share/dbus-1/session.conf" -- \
  bash -euo pipefail -c session; then
  echo "domicile's log:" >&2
  cat "$LOG" >&2
  exit 1
fi
echo "${claude##*/claude-desktop-} opens on $(domicile --version | head -n 1)"
