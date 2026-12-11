#!/usr/bin/env bash
## One global model (all PSPs) for each study area, climate response, one run at a time. Usage (project root, tmux):
##   bash runs/studyAreas_global.sh
## The models are the same data for every area, so the 2nd and 3rd areas reuse the cached fit; only the
## landscape and predictions differ. R segfaults at exit (139) after writing outputs: success = gmcsJensen.csv.
set -u
export PSP=all
status=logs/studyAreas_global.status
## script | output folder (run name)
runs=("FraserBasin_climateResponse|Fraser_Basin_CNRM-ESM2-1_SSP370_pspAll_climateResponse"
      "Wabasca_climateResponse|Wabasca_CNRM-ESM2-1_SSP370_pspAll_climateResponse"
      "SouthernLaurentians_climateResponse_global|Southern_Laurentians_CNRM-ESM2-1_SSP370_pspAll_climateResponse")
for r in "${runs[@]}"; do
  script=${r%%|*}; out=${r##*|}
  log="logs/${script}_pspAll.log"
  echo "$(date) start ${script} (psp = all)" >> "$status"
  /usr/bin/time -v Rscript "runs/${script}.R" > "$log" 2>&1
  echo "EXIT=$?" >> "$log"
  jensen="outputs/${out}/rep01/gmcsJensen.csv"
  [ -f "$jensen" ] && ok="written" || ok="MISSING"
  echo "$(date) end ${script}: $(tail -1 "$log"), gmcsJensen.csv ${ok}" >> "$status"
  [ "$ok" = "written" ] || exit 1
done
