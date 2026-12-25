dlstats: R package download stats
---------

[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/dlstats?color=green)](https://cran.r-project.org/package=dlstats)
![](https://cranlogs.r-pkg.org/badges/grand-total/dlstats?color=green)
![](https://cranlogs.r-pkg.org/badges/dlstats?color=green)
![](https://cranlogs.r-pkg.org/badges/last-week/dlstats?color=green)



## :writing_hand: Authors ##

Guangchuang YU <https://yulab-smu.top>

School of Basic Medical Sciences, Southern Medical University


## :arrow_double_down: Installation ##

Get the released version from CRAN:

```r
install.packages("dlstats")
```

Or the development version from github:

```r
## install.packages("devtools")
devtools::install_github("GuangchuangYu/dlstats")
```

## :book: Examples ##

```r
library(dlstats)
cran_stats(c("dlstats", "emojifont", "rvcheck"))

bioc_stats(c("ChIPseeker", "clusterProfiler", "DOSE", "ggtree", "GOSemSim", "ReactomePA"))
```

`cran_stats()` accepts up to 500 packages per call; for more, split the list into batches of 500 and combine the results.

`bioc_stats()` has a `type` argument for Bioconductor repositories (`"Software"`, `"AnnotationData"`, `"ExperimentData"`, `"Workflow"`); `biocApp()` provides a repository selector in the app.

Empty package lists return a 0-row `data.frame` with the standard columns.
