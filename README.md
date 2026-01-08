# Interactive Statistics Teaching Tool

An R Shiny app for visualizing and understanding fundamental statistical concepts through interactive exploration.

## Features

### T-Test Module
- Compare two groups with independent, one-sample, or paired t-tests
- Adjust means, standard deviations, and sample sizes in real-time
- Visualize distributions and t-distribution with rejection regions
- Calculate effect sizes (Cohen's d) and get plain-language interpretations

### Power Analysis Module
- Calculate sample size, effect size, power, or alpha (given the other three)
- Visualize Type I and Type II errors
- See power curves showing parameter relationships
- Get recommendations for study design

### Effect Size Module
- Visualize small, medium, and large effect sizes
- See distribution overlap and probability of superiority
- Understand what effect sizes mean in practice

### ANOVA Module
- Compare 3-6 groups simultaneously
- View complete ANOVA tables with F-tests
- Calculate effect sizes (η² and ω²)
- Run Tukey HSD post-hoc comparisons

## Installation

```r
# Clone the repo
git clone https://github.com/yourusername/stats-teaching-tool.git
cd stats-teaching-tool

# Install packages
install.packages("renv")
renv::restore()

# Run the app
shiny::runApp()
```

## Requirements

- R >= 4.0
- Packages: `shiny`, `bslib`, `ggplot2`, `plotly`, `pwr`, `shinyWidgets`

## Project Structure

```
stats-teaching-tool/
├── app.R                    # Main app
├── global.R                 # Settings & packages
├── modules/                 # Statistical modules
├── utils/                   # Helper functions
├── data/                    # Example datasets
└── renv/                    # Package management
```

## Contributing

Pull requests welcome! To add a new module:
1. Create file in `modules/`
2. Add to `global.R` and `app.R`
3. Follow existing module patterns

## Future Additions

- [ ] Chi-square test module
- [ ] Correlation and regression visualization
- [ ] Simulation module (Central Limit Theorem, Law of Large Numbers, sampling distributions)
- [ ] Multivariate visualization / breakdown (PCA)
