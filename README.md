# Empirical-Methods-PS3-Group-7

Code and data to reproduce the tables and figures of our PS3 replication report.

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
└── Figures/                   created by replication_group_7.R
```

## How to run

1. Open `PS3_Group7.Rproj` in RStudio (R 4.6.2; packages haven 2.5.5, fixest 0.14.2, ggplot2 4.0.4).
2. Run `replication_group_7.R` from top to bottom. It installs the packages `haven`, `fixest` and `ggplot2` and writes all tables (`Tables/`) and figures (`Figures/`) of the report.
