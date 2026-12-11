#!/usr/bin/env bash
## Climate-response runs, one at a time. Usage (from the project root, in tmux):
##   bash runs/studyAreas_climateResponse.sh
## R has been segfaulting at exit after writing its outputs, so success is judged by gmcsJensen.csv
## existing, not by the exit code. Stops at the first run without it.
set -u
runs=("FraserBasin ecozone" "FraserBasin climate" "Wabasca ecozone" "Wabasca climate")
status=logs/studyAreas_climateResponse.status
for r in "${runs[@]}"; do
  set -- $r
  area=$1; export PSP=$2
  log="logs/${area}_climateResponse_psp${PSP^}.log"
  echo "$(date) start ${area} ${PSP}" >> "$status"
  /usr/bin/time -v Rscript "runs/${area}_climateResponse.R" > "$log" 2>&1
  echo "EXIT=$?" >> "$log"
  jensen=$(ls outputs/${area/FraserBasin/Fraser_Basin}_*_psp${PSP^}_climateResponse/rep01/gmcsJensen.csv 2>/dev/null)
  echo "$(date) end ${area} ${PSP}: $(tail -1 "$log"), gmcsJensen.csv ${jensen:-MISSING}" >> "$status"
  [ -n "$jensen" ] || exit 1
done
