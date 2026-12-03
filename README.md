# varscreen

`varscreen` is a lightweight R package for numeric variable screening, distribution shape diagnostics, and outlier detection using base R (`stats`). It wraps summary statistics, skewness, excess kurtosis, and IQR or z-score outlier rules into a custom S3 class (`"var_screen"`).

## Installation

Install the development version from GitHub using `devtools`:

```r
# install.packages("devtools")
devtools::install_github("snyderdaniel269-boop/varscreen")
```

## Example

```r
library(varscreen)

# Screen horsepower in mtcars
hp_check <- screen_var(mtcars$hp, name = "Horsepower")
hp_check

# Convert to a one-row summary data frame
summary(hp_check)

# Inspect flagged outlier indices and values directly
detect_outliers(mtcars$hp, method = "iqr", threshold = 1.5)
```

## AI Use Statement

I used Gemini to assist with `roxygen2` documentation tags, S3 method signatures, and README wording.
