# Clinical Trial Design Shiny App

An interactive R Shiny application for clinical trial design, featuring:

- **Sample Size & Power**: Binary (proportions) and continuous (means) endpoints, power curves, dropout adjustment
- **Randomization**: Block randomization with configurable arm counts, allocation ratios, block sizes, and downloadable CSV output
- **Design Visualization**: Schema diagrams for parallel, crossover, factorial, and group sequential designs with accrual/follow-up timelines

## Running Locally

```r
# Install dependencies
install.packages(c("shiny", "bslib", "DT", "scales"))

# Launch
shiny::runApp()
```

## Running Tests

```r
testthat::test_dir("tests/testthat")
```

## Deployment

Deploy to shinyapps.io via rsconnect:

```r
rsconnect::deployApp()
```
