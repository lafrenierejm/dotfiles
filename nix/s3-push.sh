#!/usr/bin/env bash
set -uf # disable globbing
if [[ -z ${OUT_PATHS:-} ]]; then
	echo 'OUT_PATHS is empty' >&2
	exit
fi

export IFS=' '
# shellcheck disable=SC2086 # we want OUT_PATHS to be split
nix copy --to "${S3_CACHE_URL}&secret-key=${S3_SECRET_KEY_FILE}&compression=zstd&parallel-compression=true" $OUT_PATHS
