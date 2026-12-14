# Defense Contractor PAC Contributions and House Support for Defense Legislation

Hannah Christopher and Riley Nelson
SURV727 Final Project, Fall 2026

## Research question

Are U.S. House members who receive a greater share of their campaign funding from defense contractor PACs more likely to vote for defense authorization (NDAA) and foreign military aid legislation? We study the 117th and 118th Congresses (2021–2024).

## Repository structure

```
collect_data.R          Step 1: downloads raw data from the FEC, Congress.gov, House Clerk and congress-legislators
build_dataset.R         Step 2: cleans, links and combines the raw data into one analysis dataset
analysis.Rmd            Step 3: correlations, regression, k-means clustering and all figures
                        (knits to analysis.pdf, with code)
paper.Rmd               Step 4: the final paper (knits to paper.pdf, no code). It reruns
                        the code in analysis.Rmd, so every number and figure comes from the data

data/
  raw/       Data downloaded by collect_data.R
  manual/    Hand-coded files (see below)
  clean/     analysis_data.csv (858 member-Congress observations) and flowchart_counts.csv
output/      Figures produced by analysis.Rmd (visual1-5.png) and the
             interactive version of Figure 2 (visual2_interactive.html)
```

## How to reproduce

1. **API keys.** `collect_data.R` needs two free API keys, stored in your `~/.Renviron` file (never in the scripts or this repository):
   ```
   FEC_API_KEY=your_key_here
   CONGRESS_API_KEY=your_key_here
   ```
   Keys are available from https://api.open.fec.gov/developers/ and https://api.congress.gov/sign-up/. Restart R after adding them.

2. **Install packages.**
   ```r
   install.packages(c("httr", "jsonlite", "xml2", "yaml", "tidyverse", "scales",
                      "sandwich", "cluster", "plotly", "htmlwidgets", "rmarkdown", "knitr"))
   ```

3. **Run the scripts in order** from the project folder (open the folder as an RStudio project, or `setwd()` to it):
   ```r
   source("collect_data.R")        # about 15 minutes; FEC limits requests to 1,000 per hour
   source("build_dataset.R")
   rmarkdown::render("analysis.Rmd")
   rmarkdown::render("paper.Rmd")
   ```
   Steps 3 and 4 only need the files in `data/clean/`, so the analysis and paper can be reproduced without API keys.

## Data sources

| Source | Used for |
|---|---|
| [OpenFEC API](https://api.open.fec.gov) | Defense contractor PAC contributions (Schedule B) and members' total campaign receipts |
| [House Clerk roll calls](https://clerk.house.gov) | Votes, 117th Congress |
| [Congress.gov API](https://api.congress.gov) | Votes, 118th Congress |
| [congress-legislators](https://github.com/unitedstates/congress-legislators) | Linking Bioguide IDs to FEC candidate IDs; term dates |
| House Armed Services Committee activity reports (H. Rept. 117-666, 118-125, 118-529) | Committee membership (hand-coded) |

**Defense contractor PACs:** Lockheed Martin, RTX, Boeing, Northrop Grumman, General Dynamics, L3Harris, HII and Leidos.

**Key votes:** four NDAAs (FY2022–FY2025) and four foreign military aid bills (2022 Ukraine supplemental; April 2024 Ukraine, Israel and Indo-Pacific supplementals).

## Manual files (`data/manual/`)

- `hasc_members.csv`: House Armed Services Committee membership, hand-coded from the committee's activity reports. A member is coded 1 if they served on the committee at any point during the Congress.
- `committee_links_manual.csv`: one campaign committee the FEC does not link to its member.
- `receipts_manual.csv`: one member's total receipts entered from the FEC website because the API did not return them.

## Notes

- Each Congress is paired with the preceding election cycle (2020 for the 117th, 2022 for the 118th).
- Only direct contributions to members' own campaign committees are counted, net of refunds. Leadership PACs and joint fundraising committees are excluded.
- Members who joined through special elections, and one member whose FEC totals were unavailable, are excluded (see `data/clean/flowchart_counts.csv`).
