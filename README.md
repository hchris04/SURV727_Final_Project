# Defense Contractor PAC Contributions and House Support for Defense Legislation

Hannah Christopher and Riley Nelson
SURV727 Final Project, Fall 2026

## Research question

Are U.S. House members who receive a greater share of their campaign funding from defense contractor PACs more likely to vote for defense authorization (NDAA) and foreign military aid legislation? We study the 117th and 118th Congresses (2021–2024).

This study examines defense authorization (NDAA) and foreign military aid legislation across the 117th and 118th Congresses (2021–2024).

### Research Aims

1. Examine the association between defense PAC funding share and subsequent legislative support, accounting for party, House Armed Services Committee (HASC) membership, and Congress.
2. Use k-means clustering to describe groups of members based on their defense PAC funding and legislative voting patterns.

## Repository Structure

```
collect_data.R    Collects raw data from external web sources.
build_dataset.R   Cleans, links, and combines the raw and manual data.
analysis.Rmd      Conducts statistical analyses and generates Figures 2–5,
                  supplementary visualizations, and the interactive plot.
paper.Rmd         Executes the analytical code and generates the final
                  report, including Figure 1 and both tables.
paper.pdf         Final knitted research report.
README.md         Project documentation and reproduction instructions.

data/
  raw/            Data collected from external sources.
  manual/         Hand-coded committee membership and data corrections.
  clean/          Final analytical dataset and sample selection counts.

output/
  figure1.png
  figure2.png
  figure3.png
  figure4.png
  figure5.png
  supplementary_hasc.png
  figure2_interactive.html
```

## How to Reproduce

Download as a zip file or clone this repository and set the working directory in RStudio to the repository's root folder.


1. **API keys.** `collect_data.R` needs two free API keys, stored in your `~/.Renviron` file (never in the scripts or this repository):
   ```
   FEC_API_KEY=your_key_here
   CONGRESS_API_KEY=your_key_here
   ```
   Keys are available from https://api.open.fec.gov/developers/ and https://api.congress.gov/sign-up/. Restart R after adding them.

1. **Install packages.**
```r
install.packages(c(
  "httr", "jsonlite", "xml2", "yaml",
  "tidyverse", "scales", "sandwich",
  "cluster", "plotly", "htmlwidgets",
  "rmarkdown", "knitr"
))
```

Pandoc and LaTeX, such as MiKTeX or TinyTeX, are required to render the PDF report. Pandoc is included with RStudio.

3. **Reproduce the Report Using Saved Data** 

The cleaned analytical dataset and sample selection counts are included in `data/clean/` (open the folder as an RStudio project, or `setwd()` to it). No API keys or new data collection are required.

```r
rmarkdown::render(
  "paper.Rmd",
  output_file = "paper.pdf",
  envir = new.env()
)
```

The report executes the statistical code in `analysis.Rmd` and regenerates the findings, figures, tables, and interactive visualization.

## Rebuild the Analytical Dataset

The original raw and manually coded datasets are included in the repository. To reconstruct the analytical dataset before reproducing the report, run:

```r
source("build_dataset.R")

rmarkdown::render(
  "paper.Rmd",
  output_file = "paper.pdf",
  envir = new.env()
)
```

This does not require API keys.

## Recollect the Web Data (optional)

Full web data collection requires two free API keys. Store these in your local `~/.Renviron` file, not in the scripts or repository:

```
FEC_API_KEY=your_key_here
CONGRESS_API_KEY=your_key_here
```

API keys are available from: 

| Source | Used for |
|---|---|
| [OpenFEC API](https://api.open.fec.gov) | Defense contractor PAC contributions (Schedule B) and members' total campaign receipts |
| [House Clerk roll calls](https://clerk.house.gov) | Votes, 117th Congress |
| [Congress.gov API](https://api.congress.gov) | Votes, 118th Congress |
| [congress-legislators](https://github.com/unitedstates/congress-legislators) | Linking Bioguide IDs to FEC candidate IDs; term dates |
| House Armed Services Committee activity reports (H. Rept. 117-666, 118-125, 118-529) | Committee membership (hand-coded) |

**Defense contractor PACs:** Lockheed Martin, RTX, Boeing, Northrop Grumman, General Dynamics, L3Harris, HII and Leidos.

**Key votes:** four NDAAs (FY2022–FY2025) and four foreign military aid bills (2022 Ukraine supplemental; April 2024 Ukraine, Israel and Indo-Pacific supplementals).

Restart R after adding the keys.

Run the following in order: 

```r
source("collect_data.R") # about 15 minutes; FEC limits requests to 1,000 per hour
source("build_dataset.R")

rmarkdown::render(
  "paper.Rmd",
  output_file = "paper.pdf",
  envir = new.env()
)
```
Note: External data sources may change over time, so newly collected records may differ from the original saved data. The saved raw datasets are provided to facilitate reproduction of the reported findings.


## Interactive Visualization

An [interactive version of Figure 2](output/figure2_interactive.html) is included in the `output/` folder.

The visualization allows users to explore individual member-Congress observations, including representative names, political party, committee membership, campaign receipts, defense PAC contributions, and legislative voting rates.

Download `figure2_interactive.html` and open it in a web browser.

Or, open the visualization directly from R using:
```r
browseURL(
  normalizePath("output/figure2_interactive.html")
)
```

## Manual files (`data/manual/`)

- `hasc_members.csv`: House Armed Services Committee membership, hand-coded from the committee's activity reports. A member is coded 1 if they served on the committee at any point during the Congress.
- `committee_links_manual.csv`: one campaign committee the FEC does not link to its member.
- `receipts_manual.csv`: one member's total receipts entered from the FEC website because the API did not return them.


## Analytical Sample and Variable Notes

- The unit of analysis is the member-Congress observation.
- Each Congress is paired with the preceding election cycle (2019–2020 for the 117th and 2021–2022 for the 118th).
- Only direct contributions from the selected defense PACs to members' own campaign committees are counted, net of refunds. Leadership PACs, joint fundraising committees, and memo entries are excluded.
- Defense PAC funding share is calculated as net selected defense PAC contributions divided by total campaign receipts, expressed as a percentage.
- Legislative support is calculated as the percentage of selected yes or no votes cast that were yes. Present and Not Voting responses are excluded.
- Members entering through special elections after the beginning of a Congress and one member without usable campaign receipts are excluded. A representative seated late following a contested regular election is retained.
- The final analytical and regression sample contains 858 member-Congress observations representing 512 unique House members.
- The clustering sample contains 837 observations with complete measurements for the four clustering variables.
- Sample selection counts are documented in `data/clean/flowchart_counts.csv`.
