#!/usr/bin/env bash
set -euo pipefail

REPO=/Users/jg/Documents/research/name_changes
OUT=/tmp/overleaf_name_changes
ZIP=$REPO/overleaf_name_changes.zip

rm -rf "$OUT" "$ZIP"
mkdir -p "$OUT/figures" "$OUT/tables"

# --- tex/style/bib files (go in root) ---
cp "$REPO/current/text/main.tex"            "$OUT/"
cp "$REPO/current/text/supplementary.tex"   "$OUT/"
cp "$REPO/current/text/table1.tex"          "$OUT/"
cp "$REPO/current/text/name_change.bib"     "$OUT/"
cp "$REPO/current/text/pnas-new.cls"        "$OUT/"
cp "$REPO/current/text/pnas-new.bst"        "$OUT/"
cp "$REPO/current/text/pnasresearcharticle.sty" "$OUT/"
cp "$REPO/current/text/jabbrv.sty"          "$OUT/"
cp "$REPO/current/text/jabbrv-ltwa-all.ldf" "$OUT/"
cp "$REPO/current/text/jabbrv-ltwa-en.ldf"  "$OUT/"

# --- figures referenced in main.tex / supplementary.tex ---
cp "$REPO/current/figures/many_countries_bar.pdf"         "$OUT/figures/"
cp "$REPO/current/figures/usa_map_of_english_changing.pdf" "$OUT/figures/"
cp "$REPO/current/figures/fig_bunmd_regression_v2.pdf"    "$OUT/figures/"
cp "$REPO/current/figures/example_ss5_devorkin.jpg"       "$OUT/figures/"

# --- tables referenced in supplementary.tex ---
for t in tab_bunmd_counts tab_zip_missing_changers tab_ross \
          tab_classification_methods tab_validation tab_misclass_examples \
          tab_bunmd_regression tab_bunmd_by_origin \
          tab_robustness_multiplier tab_robustness_threshold; do
  cp "$REPO/current/tables/${t}.tex" "$OUT/tables/"
done

# --- fix relative paths in the copies ---
# main.tex and supplementary.tex use ../figures/ and ../tables/
# in the Overleaf zip root, those become figures/ and tables/
sed -i '' 's|\.\./figures/|figures/|g' "$OUT/main.tex" "$OUT/supplementary.tex"
sed -i '' 's|\.\./tables/|tables/|g'   "$OUT/supplementary.tex"

cd /tmp
zip -r "$ZIP" overleaf_name_changes/

echo "Created: $ZIP"
echo "Upload this to Overleaf → New Project → Upload Project"
