# MTPASA Reliability Analysis

This repository contains R scripts for parsing and analysing AEMO
Medium Term PASA (MTPASA) public reports.

The analysis focuses on:
- expected unserved energy (USE)
- reliability standard comparisons
- NSW reliability outlook across PASA runs

I have focused in my usage on runs just prior to August 2025 through to February 
2026.
This demonstrates substantial shortfalls in energy, including severe unserved 
energy ocurrences in NSW following the scheduled closure of Eraring power
station in August 2027.  The phenomenon only appears in the tail end of the 2 
year period for simulations from Septebmer 2025.  It disappears entirely after 
the announced extension of Eraring to 2029 in the run on 20 Jan 2026. 

## Data sources

Current reports:
https://nemweb.com.au/Reports/Current/Medium_Term_PASA_Reports/

Archive reports:
https://nemweb.com.au/Reports/Archive/Medium_Term_PASA_Reports/

Download `PUBLIC_MTPASA` zip files and extract CSV files locally.

Data files are not included in this repository.

## Reproducibility

This project uses `renv`.

Restore the environment with:

```r
renv::restore()
