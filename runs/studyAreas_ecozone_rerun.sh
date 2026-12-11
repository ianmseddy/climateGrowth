#!/usr/bin/env bash
## Ecozone-PSP climate-response runs for the three study areas, one at a time. Usage (project root, in tmux):
##   bash runs/studyAreas_ecozone_rerun.sh
## R segfaults at exit after writing its outputs (exit 139), so success is judged by gmcsJensen.csv.
## Stops at the first run without it.
set -u
export PSP=ecozone
status=logs/studyAreas_ecozone_rerun.status
## script | output folder
runs=("FraserBasin_climateResponse|Fraser_Basin_CNRM-ESM2-1_SSP370_pspEcozone_climateResponse"
      "Wabasca_climateResponse|Wabasca_CNRM-ESM2-1_SSP370_pspEcozone_climateResponse"
      "SouthernLaurentians_climateResponse_window|Southern_Laurentians_CNRM-ESM2-1_SSP370_pspEcozone_climateResponse_window")
for r in "${runs[@]}"; do
  script=${r%%|*}; out=${r##*|}
  log="logs/${script}_pspEcozone_rerun.log"
  echo "$(date) start ${script}" >> "$status"
  /usr/bin/time -v Rscript "runs/${script}.R" > "$log" 2>&1
  echo "EXIT=$?" >> "$log"
  jensen="outputs/${out}/rep01/gmcsJensen.csv"
  [ -f "$jensen" ] && ok="written" || ok="MISSING"
  echo "$(date) end ${script}: $(tail -1 "$log"), gmcsJensen.csv ${ok}" >> "$status"
  [ "$ok" = "written" ] || exit 1
done
