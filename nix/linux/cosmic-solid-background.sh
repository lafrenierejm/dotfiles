#!/usr/bin/env bash

set -euo pipefail

# Set COSMIC's background to a solid color for both light and dark mode.
# Expects COSMIC_DIR to be COSMIC's config directory.
# Expects COLOR_LIGHT/COLOR_DARK to be RRGGBB hex colors.
cosmic=${COSMIC_DIR:?}

# COSMIC keeps a separate background config per mode
# (`com.system76.CosmicBackground.{Dark,Light}`) and `cosmic-bg` follows
# whichever matches the current mode, so set both.
set_solid() {
	local name=$1 hex=$2 dir color
	dir="$cosmic/com.system76.CosmicBackground.$name/v1"
	echo "Setting solid background for $name mode: $hex"
	mkdir -p "$dir"
	# COSMIC takes each channel as a 0-1 float.
	color=$(awk -v hex="$hex" 'BEGIN {
		for (i = 0; i < 3; i++)
			c[i] = strtonum("0x" substr(hex, 2 * i + 1, 2)) / 255
		printf "%.8g, %.8g, %.8g", c[0], c[1], c[2]
	}')

	# Write in place (no rename) so `cosmic-bg`'s watcher sees the change.
	write_output() {
		cat >"$dir/$2" <<EOF
(
	output: "$1",
	source: Color(Single(($color))),
	filter_by_theme: false,
	rotation_frequency: 900,
	transition_duration: 500,
	filter_method: Lanczos,
	scaling_mode: Zoom,
	sampling_method: Alphanumeric,
)
EOF
	}

	# Per-output entries take effect when `same-on-all` is false, so keep
	# them in sync too.
	if [ -f "$dir/backgrounds" ]; then
		while read -r output; do
			write_output "$output" "output.$output"
		done < <(sed -n 's/^ *"\(.*\)",\? *$/\1/p' "$dir/backgrounds")
	fi
	write_output all all
	printf true >"$dir/same-on-all"
}

set_solid Dark "${COLOR_DARK:?}"
set_solid Light "${COLOR_LIGHT:?}"

# Do not kill `cosmic-bg` to force a reload;
# it watches its config and applies changes live.
# `cosmic-session` respawns it with exponential backoff (2^n ms, never reset),
# so after a couple dozen kills it stays down for days.
