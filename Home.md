Some tips in using the metaSEM package
================
Mike Cheung
October 04, 2022

- <a href="#reading-correlation-matrices"
  id="toc-reading-correlation-matrices">Reading correlation matrices</a>
  - <a href="#example-1" id="toc-example-1">Example 1</a>

# Reading correlation matrices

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

``` r
sessionInfo()
```

    ## R version 4.2.1 (2022-06-23)
    ## Platform: x86_64-pc-linux-gnu (64-bit)
    ## Running under: Linux Mint 21
    ## 
    ## Matrix products: default
    ## BLAS:   /usr/lib/x86_64-linux-gnu/blas/libblas.so.3.10.0
    ## LAPACK: /usr/lib/x86_64-linux-gnu/lapack/liblapack.so.3.10.0
    ## 
    ## locale:
    ##  [1] LC_CTYPE=en_US.UTF-8       LC_NUMERIC=C              
    ##  [3] LC_TIME=en_US.UTF-8        LC_COLLATE=en_US.UTF-8    
    ##  [5] LC_MONETARY=id_ID.UTF-8    LC_MESSAGES=en_US.UTF-8   
    ##  [7] LC_PAPER=id_ID.UTF-8       LC_NAME=C                 
    ##  [9] LC_ADDRESS=C               LC_TELEPHONE=C            
    ## [11] LC_MEASUREMENT=id_ID.UTF-8 LC_IDENTIFICATION=C       
    ## 
    ## attached base packages:
    ## [1] stats     graphics  grDevices utils     datasets  methods   base     
    ## 
    ## other attached packages:
    ## [1] readxl_1.4.1  metaSEM_1.2.6 OpenMx_2.20.6
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] Rcpp_1.0.9         compiler_4.2.1     cellranger_1.1.0   pillar_1.8.1      
    ##  [5] tools_4.2.1        digest_0.6.29      evaluate_0.16      lifecycle_1.0.2   
    ##  [9] tibble_3.1.8       lattice_0.20-45    pkgconfig_2.0.3    rlang_1.0.6       
    ## [13] Matrix_1.5-1       cli_3.4.1          rstudioapi_0.14    yaml_2.3.5        
    ## [17] parallel_4.2.1     mvtnorm_1.1-3      pbivnorm_0.6.0     xfun_0.33         
    ## [21] fastmap_1.1.0      stringr_1.4.1      knitr_1.40         vctrs_0.4.2       
    ## [25] stats4_4.2.1       grid_4.2.1         glue_1.6.2         ellipse_0.4.3     
    ## [29] fansi_1.0.3        rmarkdown_2.16     lavaan_0.6-12      magrittr_2.0.3    
    ## [33] htmltools_0.5.3    MASS_7.3-58.1      mnormt_2.1.1       utf8_1.2.2        
    ## [37] stringi_1.7.8      RcppParallel_5.1.5
