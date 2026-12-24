#!/bin/bash
# Runs the cleaning, then the four analyses. The printed results go to outputs/.
set -e
cd "$(dirname "$0")"
mkdir -p outputs/figures
for script in R/0*.R; do
  name=$(basename "$script" .R)
  echo "Running $name"
  Rscript "$script" > "outputs/$name.txt" 2>&1
done
