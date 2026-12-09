# **Queensland Fisheries: Non-Target Animal Deaths in the Shark Control Program**

**Techniques in Marine Science 1 (MB5370)** · James Cook University

Code, data and outputs from my R analysis of non-target animal deaths in the Queensland Shark Control Program (1996 to 2025): turning raw QFISH catch records into clean tables, clear figures and a written report.

---

## **Contents**

1. [About this repository](#about-this-repository)
2. [Repository structure](#repository-structure)
3. [Portfolio and project links](#portfolio-and-project-links)
4. [The Shark Control Program analysis](#the-shark-control-program-analysis)
5. [Figures](#figures)
6. [Get in touch](#get-in-touch)

---

## **About this repository**

This repository collects my Queensland fisheries work for **Techniques in Marine Science 1 (MB5370)** at James Cook University, as part of my Master of Marine Biology. The analysis is done in **R** using the tidyverse, with a Quarto report that brings the code, figures and written interpretation together.

Every cleaning and analysis step is written as code, so the raw data are never edited by hand and the whole analysis can be rerun and checked.

---

## **Repository structure**

```text
Queensland_Fisheries/
├── code/
│   └── Fisheries_rawscript.R                 # Data import, cleaning, analysis and plotting
├── data/
│   ├── Biological_information.csv            # Biological records for caught animals
│   └── Number_caught.csv                     # Shark Control Program catch records (QFISH)
├── output/
│   ├── Figures/                              # Figures produced by the analysis
│   ├── Shark Control Program Report_files/   # Supporting files for the rendered report
│   ├── Shark Control Program Report.html     # Rendered report
│   └── Shark Control Program Report.qmd      # Report source (Quarto)
├── .gitignore
├── Queensland_Fisheries.Rproj                # RStudio project file
└── README.md
```

| **Path** | **What it is** |
|---|---|
| [`code/`](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/code) | R script for the analysis |
| [`data/`](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/data) | Raw input datasets (never edited by hand) |
| [`output/Figures/`](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/output/Figures) | Figures produced by the analysis |
| [`output/`](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/output) | Quarto report (source and rendered HTML) |

---

## **Portfolio and project links**

| **Where** | **Link** |
|---|---|
| **Shark Control Program page (ePortfolio)** | [sites.google.com/view/hariharansantosh/data-wrangling-in-r/queensland-shark-control-program](https://sites.google.com/view/hariharansantosh/data-wrangling-in-r/queensland-shark-control-program) |
| **ePortfolio home** | [sites.google.com/view/hariharansantosh/home](https://sites.google.com/view/hariharansantosh/home) |
| **Rendered report** | [Shark Control Program Report.html](https://hariharan-santosh1.github.io/Queensland_Fisheries/output/Shark%20Control%20Program%20Report.html) |
| **Source code** | [`code/Fisheries_rawscript.R`](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/code/Fisheries_rawscript.R) |

The report holds the written interpretation. This repository holds the code, data and outputs behind it, so every figure and number can be traced back to the script that made it.

---

## **The Shark Control Program analysis**

### **Question**

How many non-target animals (animals other than sharks) die in the Queensland Shark Control Program, which species groups are affected most, which gear is responsible, and where are the deaths concentrated?

### **Data**

Catch records from the Queensland Government's [QFISH portal](https://qfish.fisheries.qld.gov.au/), Shark Control Program section, covering 1996 to 2025. The data were accessed on 5 October 2026 and saved as `Number_caught.csv` (23,118 rows, 16 columns). Records from 2026 are excluded because the year is incomplete.

| **File** | **Contents** |
|---|---|
| `Number_caught.csv` | Catch records by year, month, area, beach, gear (net or drumline), species group, common and scientific name, alive or deceased status, fate and number caught |
| `Biological_information.csv` | Biological records for caught animals. Not used in the workflow below. |

### **Workflow**

1. Load the tidyverse, `janitor` and related packages, then import `Number_caught.csv`.
2. Clean the column names with `clean_names()`.
3. Build the `Non_Target` table: keep non-shark species caught in nets or on drumlines before 2026, standardise species names and rename "Drum" to "Drumline".
4. Group non-target species into three categories: marine mammals, marine turtles, and rays, fish and other species.
5. Summarise deaths by species group and gear, by year (filling empty years with zero using `complete()`), and by area.
6. Calculate the share of all deaths that were not sharks, by year and gear.
7. Estimate the years each area was netted and calculate average deaths per year, keeping only areas netted for 10 or more years.
8. Plot the results in `ggplot2` and save the figures at 400 dpi.
9. Render the findings in a Quarto report.

### **Key findings**

| **Finding** | **Result** |
|---|---|
| **Total non-target deaths** | 2,206 animals died between 1996 and 2025. Rays, fish and other species made up 1,641 (74.4%), marine mammals 382 (17.3%) and marine turtles 183 (8.3%). |
| **Gear** | Nets caused far more non-target deaths than drumlines: a median of 61 animals a year against 12. Non-target animals made up a median of 31% of net deaths, compared with 3% on drumlines. |
| **Marine mammals** | Almost all deaths were in nets (377 of 382). |
| **Marine turtles** | Deaths were split more evenly between nets (110) and drumlines (73). |
| **Trends over time** | No group shows a steady long-term rise or fall. Deaths vary a lot from year to year, with occasional spikes. |
| **Where deaths are concentrated** | The Gold Coast recorded the most net deaths (570, about 19 a year), followed by Sunshine Coast North (435, 14.5 a year). Together they account for about 57% of deaths across the six areas analysed. |

### **Limitations**

- The "rays, fish and other species" group covers every non-target animal that is not a mammal or a turtle, so the results cannot show which species make up that total.
- Animals released alive are not counted, so the figures show recorded deaths only.
- Years netted is estimated from each area's first and last recorded year, and areas netted for fewer than 10 years are excluded from the area comparison.
- The analysis is descriptive and no formal statistical tests were run.

---

## **Figures**

### **Figure 1: Total non-target deaths by gear and species group**

[![Total non-target animal deaths by gear type and species group, 1996 to 2025](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/raw/master/output/Figures/Total_Non_Target_Deaths.png)](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/output/Figures/Total_Non_Target_Deaths.png)

### **Figure 2: Yearly deaths by gear and species group**

[![Yearly non-target animal deaths for nets and drumlines, 1996 to 2025](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/raw/master/output/Figures/Year_to_Year_death_for_gear_types.png)](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/output/Figures/Year_to_Year_death_for_gear_types.png)

### **Figure 3: Which gear is responsible**

[![Non-target deaths per year and share of deaths that were not sharks, nets compared with drumlines](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/raw/master/output/Figures/Percentage_of_gear_based_death.png)](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/output/Figures/Percentage_of_gear_based_death.png)

### **Figure 4: Where deaths are concentrated**

[![Total non-target animal deaths in shark nets by area, 1996 to 2025](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/raw/master/output/Figures/Area_Concentrated.png)](https://github.com/Hariharan-Santosh1/Queensland_Fisheries/blob/master/output/Figures/Area_Concentrated.png)

---

## **Get in touch**

| **Platform** | **Link** |
|---|---|
| **LinkedIn** | [Hariharan Santosh](https://www.linkedin.com/in/hariharan-santosh-0b350328a/) |
| **Email** | [hariharansantosh2025@gmail.com](mailto:hariharansantosh2025@gmail.com) |
| **GitHub** | [Hariharan-Santosh1](https://github.com/Hariharan-Santosh1) |

**Hari Haran** · Master of Marine Biology, James Cook University
