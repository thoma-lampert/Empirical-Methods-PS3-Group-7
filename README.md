# Empirical-Methods-PS3-Group-7

Code and data to reproduce the tables and figures of our PS3 replication report, and the PS4 website about the paper.

## Data source

`main_fame.dta` is taken from the authors' replication package:
Draca, Machin & Van Reenen (2011), https://doi.org/10.3886/E113772V1

## Folder structure

```
├── README.md
├── PS3_Group7.Rproj           RStudio project (sets the working directory)
├── replication_group_7.R      master script, runs the whole analysis
├── Data/
│   ├── LICENSE.txt            license of the authors' data (CC BY 4.0)
│   └── AEJ/
│       └── main_fame.dta      firm panel (FAME) from the authors' replication package
├── Tables/                    created by replication_group_7.R
├── Figures/                   created by replication_group_7.R
├── website/
│   └── build_data.R           computes every number shown on the website -> docs/data.js
└── docs/                      the PS4 website (served by GitHub Pages)
    ├── index.html
    ├── style.css
    ├── app.js                 charts and interactions (plain JavaScript, no libraries)
    └── data.js                created by website/build_data.R
```

## How to run

1. Open `PS3_Group7.Rproj` in RStudio (R 4.6.2; packages haven 2.5.5, fixest 0.14.2, ggplot2 4.0.4).
2. Run `replication_group_7.R` from top to bottom. It installs the packages `haven`, `fixest` and `ggplot2` and writes all tables (`Tables/`) and figures (`Figures/`) of the report.

## PS4 website

An interactive one-page site for a general audience: what the paper asks, how pay and profits moved, how the result changes with the low-wage cutoff (with the placebo and our mean-reversion correction), and three exam-style questions.

- Rebuild the numbers: run `website/build_data.R` from the repository root (needs `jsonlite` in addition to the packages above). It reuses the samples and specification of `replication_group_7.R`.
- View locally: open `docs/index.html` in a browser.
- Hosting: GitHub Pages, branch `main`, folder `/docs`.
