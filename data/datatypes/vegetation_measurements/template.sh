#!/bin/bash
# Vegetation data: {{n_rows}} plot measurement(s) selected on the James Lab data portal.
SRC="/lab/veg_data"             # ← server folder with one subfolder per component
DEST="{{dest_dir}}"
MISSING="$DEST/missing_files.txt"
mkdir -p "$DEST"; : > "$MISSING"

copy() { if [ -f "$1" ]; then cp "$1" "$2/"; else echo "$1" >> "$MISSING"; fi; }

{{#by_components}}
# {{value}}: {{n_rows}} plot(s)
mkdir -p "$DEST/{{value}}"
{{#rows}}
{{#_more}}# {{datapoint_name}}{{/_more}}{{^_more}}copy "$SRC/{{value}}/{{datapoint_name}}_{{value}}.csv" "$DEST/{{value}}"{{/_more}}
{{/rows}}

{{/by_components}}
echo "Done. Files that were not found are listed in $MISSING"