#!/usr/bin/env bash
# DO NOT LAND: a one-run probe on the existing PR producer, not a gate.
set -euo pipefail

if [[ -e swl.toml || -L swl.toml ]]; then
  echo 'SL547 probe requires the locked, unstacked checkout' >&2
  exit 1
fi

runner_info() {
  local scope dir quota period limit=unavailable limit_scope=unavailable
  local load1 mem_available allowed
  local best_quota=0 best_period=1
  scope=$(awk -F: '$1 == "0" && $2 == "" {print $3}' /proc/self/cgroup)
  if [[ $scope == /* && -d /sys/fs/cgroup$scope ]]; then
    dir=${scope%/}
    # The leaf can have cpu.max=max even when its service/slice is capped.
    while :; do
      if [[ -r /sys/fs/cgroup$dir/cpu.max ]]; then
        read -r quota period </sys/fs/cgroup"$dir"/cpu.max
        if [[ $limit == unavailable ]]; then
          limit="$quota/$period"
          limit_scope=${dir:-/}
        fi
        if [[ $quota != max ]] && (( best_quota == 0 || quota * best_period < best_quota * period )); then
          best_quota=$quota best_period=$period
          limit="$quota/$period"
          limit_scope=${dir:-/}
        fi
      fi
      [[ -n $dir ]] || break
      dir=${dir%/*}
    done
    if [[ $limit == unavailable && -e /sys/fs/cgroup/cgroup.controllers ]]; then
      limit=max
      limit_scope=/
    fi
  fi
  read -r load1 _ </proc/loadavg
  mem_available=$(awk '$1 == "MemAvailable:" {print $2}' /proc/meminfo)
  allowed=$(awk '$1 == "Cpus_allowed_list:" {print $2}' /proc/self/status)
  printf 'SL547 runner phase=%s host=%s nproc=%s allowed=%s scope=%s cpu_quota_us=%s quota_scope=%s load1=%s host_mem_available_kib=%s\n' \
    "$1" "$(uname -n)" "$(nproc)" "${allowed:-unavailable}" "${scope:-unavailable}" \
    "$limit" "$limit_scope" "$load1" "$mem_available"
}

runner_info start
commit=$(git rev-parse HEAD)
tmp=$(mktemp -d "${RUNNER_TEMP:?}/paired-pr-eval.XXXXXX")
trap 'rm -rf -- "$tmp"' EXIT
locked=(--no-update-lock-file --no-write-lock-file)
export NIX_REMOTE=daemon CI_GCROOT_EVAL_CACHE=off LC_ALL=C

bootstrap() {
  local client stock_version version common
  client=$(type -P determinate-nix)
  stock_version=$(nix --version)
  version=$("$client" --version)
  printf 'SL547 clients stock=%s; alternate=%s\n' "$stock_version" "$version"
  if [[ $stock_version != 'nix (Nix) '* || $version != 'nix (Determinate Nix 3.25.0) 2.35.6' ]]; then
    echo 'SL547 unexpected eval runner clients' >&2
    exit 1
  fi
  [[ $client = /* ]] || client="$PWD/$client"
  mkdir "$tmp/alternate"
  ln -s -- "$client" "$tmp/alternate/nix"
  nix build "${locked[@]}" --out-link "$tmp/ci-gcroot" .#ci-gcroot
  nix build "${locked[@]}" --out-link "$tmp/time" --inputs-from . nixpkgs#time
  common=$(nix flake metadata "${locked[@]}" --json --inputs-from . common | jq -er .path)
  projection=$(<"$common/tools/ci-matrix-gate/default-outputs.nix")
  [[ -n $projection ]]
}
TIMEFORMAT='SL547 timing tag=bootstrap wall_s=%3R user_s=%3U sys_s=%3S'
time bootstrap

gcroot="$tmp/ci-gcroot/bin/ci-gcroot"
timed() {
  local tag=$1 seconds=$2
  shift 2
  echo "SL547 begin tag=$tag timeout_s=$seconds" >&2
  "$tmp/time/bin/time" -f "SL547 timing tag=$tag wall_s=%e user_s=%U sys_s=%S max_rss_kib=%M exit=%x" \
    timeout --kill-after=5s "$seconds" "$@"
}

check() {
  local tag=$1 cores=$2
  local -a client=() options=()
  if [[ $cores != stock ]]; then
    client=(env "PATH=$tmp/alternate:$PATH")
    options=(--option eval-cores "$cores")
  fi
  timed "$tag" 180 "${client[@]}" "$gcroot" nix --name flake-check -- \
    flake check "${locked[@]}" "${options[@]}"
}

# Use the same normal, unsharded view and projection as the shared PR
# fixture gate. Leave store hit validation and source-leak checks to the gate.
apply="view: {
  inherit (view) sourcePath dirtyRev;
  version = 1;
  system = \"x86_64-linux\";
  commit = \"$commit\";
  entries = builtins.mapAttrs (_: ($projection)) view.matrix;
}"
reference=
manifest() {
  local tag=$1 cores=$2 count digest
  timed "$tag" 300 env "PATH=$tmp/alternate:$PATH" "$gcroot" nix --name ci-matrix-manifest -- \
    eval --store daemon --json "${locked[@]}" --option eval-cores "$cores" \
    .#ciMatrixGateView.x86_64-linux --apply "$apply" >"$tmp/manifest.json"
  jq -ces --arg commit "$commit" '
    if length == 1 and (.[0] | .version == 1 and .commit == $commit
      and .system == "x86_64-linux" and (.sourcePath | startswith("/nix/store/"))
      and (.entries | type == "object" and length > 0 and all(.[];
        (.drvPath | startswith("/nix/store/") and endswith(".drv"))
        and (.outputs | type == "object" and length > 0 and all(.[]; startswith("/nix/store/"))))))
    then .[0] else error("invalid manifest projection") end
  ' "$tmp/manifest.json" >"$tmp/canonical.json"
  count=$(jq -er '.entries | length' "$tmp/canonical.json")
  digest=$(sha256sum "$tmp/canonical.json")
  digest=${digest%% *}
  printf 'SL547 manifest tag=%s count=%s sha256=%s\n' "$tag" "$count" "$digest"
  if [[ -n $reference && $reference != "$count:$digest" ]]; then
    echo 'SL547 manifest mismatch' >&2
    exit 1
  fi
  reference="$count:$digest"
}

check warmup-stock stock
runner_info round1
check r1-check-stock stock
check r1-check-det4 4
check r1-check-det8 8
manifest r1-manifest-det4 4
manifest r1-manifest-det8 8
runner_info round2
manifest r2-manifest-det8 8
manifest r2-manifest-det4 4
check r2-check-det8 8
check r2-check-det4 4
check r2-check-stock stock
runner_info end
echo 'SL547 probe complete; continuing through the normal PR gate'
