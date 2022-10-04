Some tips in using the metaSEM package
================
Mike Cheung
October 04, 2022

- <a href="#reading-correlation-matrices-in-r"
  id="toc-reading-correlation-matrices-in-r">Reading correlation matrices
  in R</a>
  - <a href="#example-1" id="toc-example-1">Example 1</a>

# Reading correlation matrices in R

## Example 1

- We may arrange the study characteristics and correlation coefficients
  as columns. That is, a row represents a study.
  [Boer16.xlsx](https://raw.githubusercontent.com/wiki/mikewlcheung/metasem/data/Boer16.xlsx)
  contains a sample dataset (see `help(Boer16)` in the `metaSEM` package
  for the details of this study.)

``` r
library(metaSEM)
library(readxl)

## Read the first spreadsheet in the Excel file
df <- read_excel("./data/Boer16.xlsx", sheet=1)

## Show the first few cases
head(df)
```

    ## # A tibble: 6 × 14
    ##   Study      Sampl…¹   LMX   TFL TFL-L…² JS-LM…³ OC-LM…⁴ LE-LM…⁵ JS-TF…⁶ OC-TF…⁷
    ##   <chr>        <dbl> <dbl> <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
    ## 1 Atwater &…     286  NA    0.9       NA      NA      NA   NA         NA   NA   
    ## 2 Avolio, H…     115  NA    0.93      NA      NA      NA   NA         NA   NA   
    ## 3 Awamleh &…     304  NA    0.94      NA      NA      NA   NA         NA   NA   
    ## 4 Balkundi,…      56  NA    0.92      NA      NA      NA   NA         NA   NA   
    ## 5 Barling, …      20  NA    0.97      NA      NA      NA   NA         NA   -0.03
    ## 6 Bauer et …      67   0.9 NA         NA      NA      NA    0.33      NA   NA   
    ## # … with 4 more variables: `LE-TFL` <dbl>, `OC-JS` <dbl>, `LE-JS` <dbl>,
    ## #   `LE-OC` <dbl>, and abbreviated variable names ¹​`Sample size`, ²​`TFL-LMX`,
    ## #   ³​`JS-LMX`, ⁴​`OC-LMX`, ⁵​`LE-LMX`, ⁶​`JS-TFL`, ⁷​`OC-TFL`

``` r
## Show the variable names
names(df)
```

    ##  [1] "Study"       "Sample size" "LMX"         "TFL"         "TFL-LMX"    
    ##  [6] "JS-LMX"      "OC-LMX"      "LE-LMX"      "JS-TFL"      "OC-TFL"     
    ## [11] "LE-TFL"      "OC-JS"       "LE-JS"       "LE-OC"

``` r
## Names of the variables
my.var <- c("LMX", "TFL", "JS", "OC", "LE")

## Create the variable names of the correlations
my.cor <- vechs(outer(my.var, my.var, function(x, y) paste(x, y, sep="-")))
my.cor
```

    ##  [1] "TFL-LMX" "JS-LMX"  "OC-LMX"  "LE-LMX"  "JS-TFL"  "OC-TFL"  "LE-TFL" 
    ##  [8] "OC-JS"   "LE-JS"   "LE-OC"

``` r
## Split the data by rows
my.list <- split(df, 1:nrow(df))

my.df <- lapply(my.list, 
                function(x) {mat <- vec2symMat(unlist(x[my.cor]), diag = FALSE)
                             dimnames(mat) <- list(my.var, my.var)
                             ## Assign NA in the diagonals when there is 
                             ## no correlation at all
                             index <- rowMeans(mat, na.rm=TRUE)==1
                             diag(mat)[index] <- NA
                             mat})

## Trim the trailing white space in "study"
df$Study <- trimws(df$Study)
names(my.df) <- df$Study

## Put everything into a list named "my.Boer16"
my.Boer16 <- list(data=my.df, n=df$`Sample size`, RelLMX=df$LMX, RelTFL=df$TFL)
```

    sessionInfo()
