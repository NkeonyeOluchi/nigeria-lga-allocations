# Fiscal Transfers in Nigeria: Trends and Distribution of FAAC Allocations across the 774 Local Government Areas, 1999–2026
## Project Overview

Fiscal transfers are an important source of revenue for local governments in Nigeria. Statutory allocations from the Federation Account provide resources for local governments to finance public services, infrastructure and other development priorities.

This project examines the trends and distribution of Federation Account Allocation Committee (FAAC) allocations across Nigeria's 774 Local Government Areas (LGAs) between May 1999 and March 2026. It analyses how allocations have evolved over time and examines differences in their distribution across geopolitical zones, states and individual local governments.

Using monthly allocation data, the analysis explores national allocation trends, annual growth patterns, geographical disparities and variations in allocations among local governments. It also examines the distribution of cumulative allocations and differences in average annual allocations across LGAs.

The project uses descriptive statistical analysis and data visualisation to provide an empirical account of how statutory transfers have been distributed across Nigeria's local government system over the study period.
## Research Objectives

The project has five main objectives:

1. Examine the trends in monthly and annual FAAC allocations to Nigeria's 774 LGAs between May 1999 and March 2026.
2. Analyse the distribution of allocations across Nigeria's six geopolitical zones.
3. Examine differences in cumulative and average allocations across states and the Federal Capital Territory.
4. Identify variations in cumulative allocations and allocation patterns among individual LGAs.
5. Assess annual trends and growth patterns in LGA allocations between 2000 and 2025.
## Data Source and Coverage

The analysis uses monthly statutory allocation data for Nigeria's 774 Local Government Areas, covering May 1999 to March 2026.

The data was obtained from Agora Policy's Local Government Allocation Portal, which provides access to local government allocation records.

*Data source:* [Agora Policy Local Government Allocation Portal](https://lgaportal.org/)

The dataset contains monthly allocation values for individual LGAs, alongside geographical identifiers used to organise the analysis by state and geopolitical zone.

The underlying dataset is not redistributed in this repository. Researchers seeking to reproduce the analysis should obtain the relevant data directly from the official portal.
## Methodology

The analysis uses descriptive statistical techniques to examine the temporal and geographical distribution of FAAC allocations across Nigeria's local governments.

The monthly allocation data is organised into a long-format dataset, with observations structured by LGA and month. Each observation records the relevant local government, state, geopolitical zone, allocation amount and year.

The analysis is conducted at four geographical levels:

*National level:* Monthly and annual allocation totals are calculated to examine changes in statutory transfers over time. Year-on-year percentage changes are used to assess annual growth patterns.

*Geopolitical zone level:* Allocations are aggregated across Nigeria's six geopolitical zones to examine differences in total and average allocations, as well as changes over time.

*State level:* Allocation statistics are calculated for states and the Federal Capital Territory. States are compared using cumulative allocations and average allocations per LGA. Annual allocation patterns are also examined.

*Local government level:* The analysis examines allocation profiles across the 774 LGAs, ranks local governments by cumulative allocations, assesses the distribution of allocation values and identifies outliers. Annual mean and median allocations, alongside year-on-year growth rates, are used to examine longer-term trends.

Data visualisation is used throughout the analysis to communicate allocation patterns and geographical differences. The outputs include time-series charts, distribution plots, rankings, a heatmap and a choropleth map.
## Visualisations

The project produces 14 visualisations to examine the temporal and geographical distribution of FAAC allocations.

### National Allocation Trends
- Annual FAAC allocations, 2000–2025.
- Annual FAAC allocation growth, 2001–2025.

### Geopolitical Zone Analysis
- FAAC allocations by geopolitical zone.
- Annual FAAC trends by geopolitical zone.
- Average FAAC allocation per LGA by geopolitical zone.

### State-Level Analysis
- Bottom 10 states by average FAAC allocation.
- Top 10 states by average FAAC allocation.
- State annual FAAC allocation heatmap.
- Nigeria FAAC allocation choropleth map.

### Local Government Analysis
- Distribution of LGA allocations (histogram).
- Distribution of LGA allocations (boxplot).
- Top 10 LGAs by cumulative FAAC allocation.
- Bottom 10 LGAs by cumulative FAAC allocation.
- Annual LGA allocation growth trends.

The visualisations are available in the `FIGURES` folder.
## Limitations

This analysis has some limitations.

1. **Nominal values:** FAAC allocations are analysed in nominal naira. The figures have not been adjusted for inflation, so changes over time do not necessarily represent changes in the real purchasing power of local governments.

2. **Partial-year observations:** The dataset begins in May 1999 and ends in March 2026. Consequently, 1999 and 2026 do not contain complete annual observations. Annual comparisons therefore focus on 2000–2025.

3. **Descriptive analysis:** The project examines allocation patterns and differences across geographical areas. It does not establish the causes of these differences or assess the impact of allocations on local government development outcomes.

4. **Data access:** The underlying allocation dataset is not included in this repository. Researchers seeking to reproduce the analysis must obtain the data from Agora Policy's Local Government Allocation Portal.
## Repository Structure

The repository is organised into the following folders:

```text
nigeria-lga-allocations/
│
├── DATA/
│   ├── README.md
│   └── nigeria_states_boundaries.rds
│
├── FIGURES/
│   ├── annual_faac_allocations_2000_2025.png
│   ├── annual_faac_trends_by_geopolitical_zone.png
│   └── [Other visualisations]
│
├── SCRIPTS/
│   ├── 01_data_preparation.R
│   └── 02_exploratory_data_analysis.R
│
├── .gitignore
├── nigeria_lga_allocations.Rproj
└── README.md