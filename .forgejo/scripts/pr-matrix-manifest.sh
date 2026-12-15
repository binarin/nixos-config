#!/usr/bin/env bash
set -euo pipefail

# One-off PR diagnostic. The manifest never supplies an installable to CI.
store_path_filter='def store_path: type == "string" and test("^/nix/store/[0-9abcdfghijklmnpqrsvwxyz]{32}-[A-Za-z0-9+._?=-]+\\z");'

manifest_entry() {
  local work=$1 name=$2 rc=0 start elapsed_ms
  start=${EPOCHREALTIME//[!0-9]/}
  # Use nix on PATH (including swl's PR overrides) with normal IFD enabled.
  timeout --kill-after=5s 120s nix eval --json --no-write-lock-file \
    ".#ciMatrix.x86_64-linux.$name" --apply '
      d: let
        names = if d ? outputSpecified && d.outputSpecified then [ d.outputName ]
                else d.meta.outputsToInstall or d.outputs or [ d.outputName ];
        output = n: let path = d.${n}.outPath or null;
                        p = builtins.tryEval (builtins.deepSeq path path);
                    in { name = n; value = if p.success then p.value else null; };
      in { inherit (d) drvPath; outputs = builtins.listToAttrs (map output names); }
    ' > "$work/$name.raw" 2>/dev/null || rc=$?
  elapsed_ms=$(( (${EPOCHREALTIME//[!0-9]/} - start) / 1000 ))

  jq -cn --arg name "$name" --argjson elapsed_ms "$elapsed_ms" --argjson exit_code "$rc" \
    --rawfile raw "$work/$name.raw" "$store_path_filter"'
      {event: "entry", $name, $elapsed_ms, $exit_code, bytes: ($raw | utf8bytelength)} +
      (if $exit_code != 0 then
         {status: (if $exit_code == 124 or $exit_code == 137 then "timed_out_or_killed" else "eval_failed" end)}
       else
         ($raw | try fromjson catch null) as $result |
         if ($result | type) != "object" then {status: "invalid_result"}
         elif ($result.drvPath | store_path and endswith(".drv") | not) or
              ($result.outputs | type) != "object" then {status: "invalid_result"}
         else
           ($result.outputs | with_entries(select(.value | store_path))) as $known |
           ($result.outputs | length) as $selected_outputs |
           ($known | length) as $known_outputs |
           {status: (if $selected_outputs > 0 and $known_outputs == $selected_outputs
                     then "ok" else "unknown_outputs" end),
            drvPath: $result.drvPath, outputs: $known, $selected_outputs, $known_outputs}
         end
       end)' > "$work/$name.json"
}

make_manifest() (
  destination=$1 start=${EPOCHREALTIME//[!0-9]/}
  # Accept the baseline matrix, not a second enumeration of the flake.
  names=$(jq -er '
    map(.name) |
    if length > 0 and length == (unique | length) and
       all(.[]; type == "string" and test("^[A-Za-z0-9_-]+\\z"))
    then .[] else error("unexpected CI matrix names") end')
  work=$(mktemp -d)
  trap 'rm -rf -- "$work"' EXIT
  xargs -P 4 -n 1 bash "$0" entry "$work" <<< "$names"
  jq -cs '{version: 1, entries: .}' "$work"/*.json > "$destination"
  bytes=$(wc -c < "$destination")
  elapsed_ms=$(( (${EPOCHREALTIME//[!0-9]/} - start) / 1000 ))
  jq -cr --argjson bytes "$bytes" --argjson elapsed_ms "$elapsed_ms" '
    (.entries[] | del(.drvPath, .outputs)),
    {event: "manifest", $elapsed_ms, $bytes, entries: (.entries | length),
     ok: ([.entries[] | select(.status == "ok")] | length),
     unknown_outputs: ([.entries[] | select(.status == "unknown_outputs")] | length),
     failed: ([.entries[] | select(.status != "ok" and .status != "unknown_outputs")] | length)} |
    "CI_MANIFEST_DIAG " + tojson' "$destination"
)

probe_manifest() {
  local manifest=$1 name=$2 start=${EPOCHREALTIME//[!0-9]/} entry selected paths invalid path
  local status=unavailable valid=null
  # Only query known store paths from this job's own entry. No flake eval,
  # fetching, realisation or rooting is needed for this metadata check.
  entry=$(jq -ce --arg name "$name" 'first(.entries[] | select(.name == $name)) // {}' "$manifest")
  selected=$(jq -c '.selected_outputs // 0' <<< "$entry")
  paths=$(jq -cr "$store_path_filter"'(.outputs // {})[] | select(store_path)' <<< "$entry")
  local -a known=()
  if [[ -n "$paths" ]]; then
    mapfile -t known <<< "$paths"
    if invalid=$(timeout --kill-after=1s 5s nix-store --check-validity --print-invalid "${known[@]}" 2>/dev/null); then
      valid=0
      for path in "${known[@]}"; do
        if [[ $'\n'$invalid$'\n' != *$'\n'"$path"$'\n'* ]]; then valid=$((valid + 1)); fi
      done
      status=ok
    else
      status=query_failed
    fi
  fi
  jq -cnr --arg name "$name" --arg status "$status" --argjson valid "$valid" \
    --argjson selected_outputs "$selected" --argjson known_outputs "${#known[@]}" \
    --argjson elapsed_ms "$(( (${EPOCHREALTIME//[!0-9]/} - start) / 1000 ))" '
      "CI_MANIFEST_DIAG " + ({event: "probe", $name, $status, $elapsed_ms,
                             $selected_outputs, $known_outputs, valid_outputs: $valid} | tojson)'
}

case $1 in
  generate) make_manifest "$2" ;;
  entry) manifest_entry "$2" "$3" ;;
  probe) probe_manifest "$2" "$3" ;;
esac
