#!/bin/bash
# Terrestrial lidar: {{n_rows}} scan(s) selected on the James Lab data portal.
ROOT="/lab/data"                # ← folder the paths in the portal are relative to
DEST="{{dest_dir}}"
MISSING="$DEST/missing_files.txt"
mkdir -p "$DEST"; : > "$MISSING"

copy() { if [ -e "$1" ]; then rsync -a "$1" "$2/"; else echo "$1" >> "$MISSING"; fi; }

{{#by_components}}
# {{value}}: {{n_rows}} item(s)
mkdir -p "$DEST/{{value}}"
{{#rows}}
{{#_more}}# {{datapoint_name}}{{/_more}}{{^_more}}copy "$ROOT/{{source}}" "$DEST/{{value}}"{{/_more}}
{{/rows}}

{{/by_components}}
echo "Done. Paths that were not found are listed in $MISSING"