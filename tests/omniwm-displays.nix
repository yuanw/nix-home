{
  pkgs,
  lib,
}:

pkgs.runCommand "omniwm-displays-tests"
  {
    nativeBuildInputs = [
      pkgs.jq
      pkgs.yq-go
    ];
    meta = {
      description = "Regression tests for BetterDisplay identifier parsing and OmniWM display UUID syncing";
    };
  }
  ''
    set -euo pipefail
    yq() { ${lib.getExe pkgs.yq-go} "$@"; }

    echo "[omniwm-displays-tests] parse comma-separated BetterDisplay get -identifiers JSON"
    raw_bd='{
      "UUID" : "4CDD5A40-BABC-4FB8-9177-F6BA59EAF875",
      "deviceType" : "Display",
      "name" : "LG HDR 4K",
      "originalName" : "LG HDR 4K",
      "productName" : "LG HDR 4K"
    },{
      "UUID" : "E79DC7CE-58C8-402D-B752-57C328C777AA",
      "deviceType" : "Display",
      "name" : "BenQ RD280U",
      "originalName" : "BenQ RD280U",
      "productName" : "BenQ RD280U"
    },{
      "deviceType" : "DisplayGroup",
      "name" : "Default Group"
    }'

    bd_map="$(printf '[%s]\n' "$raw_bd" | jq -c '
      [ .[]
        | select((.deviceType == "Display" or .deviceType == "VirtualScreen") and (.UUID // "") != "")
        | .UUID as $u
        | [ .name, .originalName, .productName ]
        | map(select(. != null and . != "") | { (.): $u })
        | add // {}
      ] | add // {}
    ')"
    jq -e '."BenQ RD280U" == "E79DC7CE-58C8-402D-B752-57C328C777AA" and ."LG HDR 4K" == "4CDD5A40-BABC-4FB8-9177-F6BA59EAF875" and (."Default Group" == null)' <<<"$bd_map" >/dev/null

    echo "[omniwm-displays-tests] patch real OmniWM settings.toml preserving floats and unseen displays"
    work="$(mktemp -d)"
    cp "${../modules/wm/omniwm/settings.toml}" "$work/settings.toml"
    chmod u+w "$work/settings.toml"
    printf '%s\n' "$bd_map" > "$work/map.json"

    MAP_FILE="$work/map.json" yq -i -p toml -o toml -P '
      load(strenv(MAP_FILE)) as $m |
      with(.workspaces[] | select(.monitorAssignment.type == "specificDisplay") | .monitorAssignment.output;
        with(select($m[.name] != null); .displayUUID = $m[.name])
      ) |
      with(.routing.arrangements[]?.monitors[]?;
        with(select($m[.monitorName] != null); .monitorDisplayUUID = $m[.monitorName])
      )
    ' "$work/settings.toml"

    # Floats OmniWM decodes as Swift Doubles must stay floats.
    grep -q '^width = 4.0$' "$work/settings.toml"

    dump="$work/dump.json"
    yq -p toml -o json '.' "$work/settings.toml" > "$dump"

    # Connected displays rewritten in both workspaces and routing arrangements.
    jq -e '
      (.workspaces | length) == 9
      and .workspaces[0].monitorAssignment.output.displayUUID == "E79DC7CE-58C8-402D-B752-57C328C777AA"
      and .workspaces[3].monitorAssignment.output.displayUUID == "4CDD5A40-BABC-4FB8-9177-F6BA59EAF875"
      and .workspaces[6].monitorAssignment.output.displayUUID == "37D8832A-2D66-02CA-B9F7-8F30A301B230"
      and .workspaces[7].monitorAssignment.type == "tertiary"
      and (.routing.arrangements[0].monitors | map(select(.monitorName == "BenQ RD280U"))[0].monitorDisplayUUID) == "E79DC7CE-58C8-402D-B752-57C328C777AA"
      and (.routing.arrangements[0].monitors | map(select(.monitorName == "LG HDR 4K"))[0].monitorDisplayUUID) == "4CDD5A40-BABC-4FB8-9177-F6BA59EAF875"
      and (.routing.arrangements[0].monitors | map(select(.monitorName == "Built-in Retina Display"))[0].monitorDisplayUUID) == "37D8832A-2D66-02CA-B9F7-8F30A301B230"
    ' < "$dump" >/dev/null

    touch "$out"
  ''
