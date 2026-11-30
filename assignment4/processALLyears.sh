#!/bin/bash

# Loop through all CSV files in the data directory
for filename in data/*.csv
do
    Rscript process311.R "$filename"
done
