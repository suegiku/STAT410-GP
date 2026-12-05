readme... hi
# STAT 410 Term Project 3: Proportional Allocation vs. Post-Stratification

**Group members:** Cheryl Hu, Carl Kejser, Tania Pocrnjic

We estimated the mean Wi-Fi download speed (Mbps) across rooms at SFU Burnaby. The population consisted of N = 548 classrooms, lecture halls, admin areas and study areas on the main campus (residences, the sports complex, auxiliary buildings, washrooms, janitorial spaces and offices excluded), taken from SFU Room Finder.

We drew a sample of n = 50 rooms using a stratified design with proportional allocation, with seven geographic strata made by grouping neighbouring buildings. We then post-stratified the same sample by room type (administrative, student area, other), using the room counts from SFU Room Finder. We compared the SRS, stratified and post-stratified estimates and their standard errors.

Final Results: 
| Method | Mean (Mbps) | SE (Mbps) |
|---|---|---|
| SRS | 114.30 | 4.88 |
| Stratified (proportional) | 114.01 | 4.70 |
| Post-stratified (room type) | 113.68 | 4.92 |

The estimates are nearly identical because speeds differ little between strata, and post-stratification was hurt by very small post-strata. See the report for the full discussion.

## Contents
- code: `SamplingComparison - w summary stats.R`, `SamplingComparison.R`, 
- slides: `STAT 410 - Proportional vs. Post Stratification.pptx`
- report: `410 report.docx`
- data:  `sfu_burnaby_rooms.xlsx`, `sampled_rooms_propalloc.csv`, `sampled_rooms_propalloc_COMPLETE.csv`
  The data has no personal information.

## How to run

1. Install R and the required packages: tidyverse, readxl.
2. Download all code and data files. Make sure data files are in the same folder as code files.
3. Run the scripts in code in order (see the comments at the top of each file).
4. Enjoy!





