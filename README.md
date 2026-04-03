# Sugar Intake Differences Across Income Levels in the United States

## Project Overview

This research examines whether household income is associated with sugar consumption among U.S. adults. Using nationally representative data from the **What We Eat in America (WWEIA)** survey (2021–2023), this study tests whether heightened economic pressures and rising food costs create meaningful differences in sugar intake across income groups.

**Key Finding**: Using nonparametric statistical tests, the analysis reveals **no statistically significant differences** in sugar intake by income, challenging the assumption that price-driven substitution alone explains observed dietary patterns.

---

## Research Question & Hypothesis

**Research Question**: Does sugar consumption differ by income?

**Hypothesis**: If cost and high prices are what drives sugar intake, higher-income households—which can afford healthier alternatives—should consume less sugar.

**Motivation**: Recent years have seen sharp increases in food prices, particularly for healthy foods. Nearly half of Americans cite the high cost of healthy food as the primary barrier to maintaining a nutritious diet. This study investigates whether economic constraints translate into measurable differences in sugar consumption across income groups.

---

## Data Source

- **Dataset**: What We Eat in America (WWEIA) / National Health and Nutrition Examination Survey (NHANES)
- **Time Period**: August 2021 – August 2023
- **Data Collectors**: CDC & USDA
- **Population**: U.S. adults aged 20 years and older
- **Sample Size**: 4,795 individuals
- **Assessment Method**: Telephone-administered 24-hour dietary recalls using the USDA's 5-Step Automated Multiple-Pass Method (AMPM)

### Data Files
- `DEMO_L.xpt`: Demographic data
- `DR1IFF_L.xpt`: Food intake data
- `DR1TOT_L.xpt`: Total nutrient data
- `drxfcd_L.xpt`: Food classification data

---

## Methodology

### Key Variables
- **Outcome**: Total daily sugar intake (grams)
- **Predictor**: Family income-to-poverty ratio
- **Sample Restrictions**: Adults ≥20 years old; pregnant women excluded

### Statistical Methods
1. **Kruskal–Wallis Test**: Nonparametric test for differences in sugar intake across income groups
2. **Bootstrap Confidence Intervals**: 95% confidence intervals for income-group comparisons

### Data Processing
- Merging of dietary and demographic data
- Aggregation of nutrient intake to individual level
- Application of NHANES survey weights (WTDRD1) for national representativeness

---

## Project Structure

```
├── README.md                          # This file
├── code/                              # R analysis scripts
│   ├── 01_cleaning_USfoodsurv.R      # Data cleaning and merging
│   ├── 01_cleaning_USfoodsurv_part2.R # Additional cleaning steps
│   ├── 02_explore_USfoodsurv.R       # Exploratory analysis
│   ├── 03_EDA.R                      # Exploratory Data Analysis
│   ├── 04_presentation_figures.R     # Visualization code
│   └── 05_results.R                  # Statistical analysis & results
├── raw_data/                          # Original SAS transport files (.xpt)
├── proc_data/                         # Processed/cleaned datasets
├── output/                            # Analysis outputs and figures
├── docs/                              # Documentation
│   ├── brainstorm.txt                # Project notes and brainstorming
│   ├── intro_draft.txt               # Introduction draft
│   ├── lit_review.txt                # Literature review notes
│   └── references.bib                # Bibliography
├── latex_outcome/                     # LaTeX files for manuscript
│   ├── 01_article.tex                # Manuscript
│   ├── 02_Slides.tex                 # Presentation slides
│   ├── references.bib                # References
│   └── openwork.sty                  # Custom LaTeX styles
└── paper/                             # Final paper output
```

---

## How to Use

### Prerequisites
- **R** (≥4.0) with the following packages:
  - `dplyr`, `tidyverse` (data manipulation)
  - `haven` (reading .xpt files)
  - `arrow` (Parquet file export)
  - Additional packages listed in individual scripts

### Running the Analysis

Execute the R scripts in order:

1. **01_cleaning_USfoodsurv.R** – Load raw data and perform initial data cleaning
2. **01_cleaning_USfoodsurv_part2.R** – Additional cleaning and variable creation
3. **02_explore_USfoodsurv.R** – Exploratory analysis and data visualization
4. **03_EDA.R** – Detailed exploratory data analysis
5. **04_presentation_figures.R** – Generate publication-quality figures
6. **05_results.R** – Conduct statistical analysis and generate results

### Output
- Processed datasets (saved in `proc_data/`)
- Figures and visualizations (saved in `output/`)
- Statistical results and summary tables

---

## Key Findings

- **Average daily sugar intake across all income groups**: ~93 grams (compared to USDA recommendation of 50 grams)
- **Statistical significance**: No significant difference in sugar consumption across income-to-poverty ratio categories
- **Implication**: Price-driven substitution alone may not explain sugar intake patterns; behavioral, cultural, and structural factors likely play important roles

---

## Limitations

1. **Self-reported data**: 24-hour dietary recall subject to recall bias and misreporting
2. **Limited temporal scope**: Single or two days of intake may not reflect habitual dietary patterns
3. **Temporal mismatch**: Average 21-day gap between dietary recall and family questionnaire
4. **Contextual factors**: Data reflect 2021–2023 post-pandemic period with high inflation
5. **Population specificity**: Results limited to U.S. adults ≥20 years old
6. **Missing contextual information**: Nutrient totals do not account for meal timing or food preparation methods

---

## Policy Implications

The findings suggest that reducing sugar consumption requires a multifaceted approach beyond demographic targeting and food pricing policies:
- **Nutritional education** programs
- **Clearer labeling** and consumer information
- **Geographic and structural factors** (regional access to healthy food options)
- **Behavioral interventions** across socioeconomic groups

---

## References

See `docs/references.bib` and `latex_outcome/references.bib` for a complete list of citations.

### Key References
- Drewnowski (2003): Income gradients in diet quality across countries
- Lewis et al. (2023): Association of food prices with dietary intakes
- Pancrazi, Van Rens, & Vukotić (2022): Substitution toward sugar-rich alternatives
- U.S. Department of Agriculture & CDC: NHANES methodology and data documentation

---

## Contact & Author Information

For questions or additional information, please contact the project author.

---

## License

[Add license information if applicable]

---

**Last Updated**: April 2026
