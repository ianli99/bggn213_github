# Lab12
Yushi Li

## Background

The data for this hands-on session comes from a published RNA-seq
experiment where airway smooth muscle cells were treated with
dexamethasone, a synthetic glucocorticoid steroid with anti-inflammatory
effects (Himes et al. 2014).

## Bioconductor setup

``` r
# install.packages("BiocManager")
# BiocManager::install("DESeq2")

library(BiocManager)
```

    Bioconductor version '3.23' is out-of-date; the current release version '3.24'
      is available with R version '4.6'; see https://bioconductor.org/install

``` r
library(DESeq2)
```

    Loading required package: S4Vectors

    Warning: package 'S4Vectors' was built under R version 4.6.1

    Loading required package: stats4

    Loading required package: BiocGenerics

    Loading required package: generics


    Attaching package: 'generics'

    The following objects are masked from 'package:base':

        as.difftime, as.factor, as.ordered, intersect, is.element, setdiff,
        setequal, union


    Attaching package: 'BiocGenerics'

    The following objects are masked from 'package:stats':

        IQR, mad, sd, var, xtabs

    The following objects are masked from 'package:base':

        anyDuplicated, aperm, append, as.data.frame, basename, cbind,
        colnames, dirname, do.call, duplicated, eval, evalq, Filter, Find,
        get, grep, grepl, is.unsorted, lapply, Map, mapply, match, mget,
        order, paste, pmax, pmax.int, pmin, pmin.int, Position, rank,
        rbind, Reduce, rownames, sapply, saveRDS, table, tapply, unique,
        unsplit, which.max, which.min


    Attaching package: 'S4Vectors'

    The following object is masked from 'package:utils':

        findMatches

    The following objects are masked from 'package:base':

        expand.grid, I, unname

    Loading required package: IRanges

    Loading required package: GenomicRanges

    Loading required package: Seqinfo

    Loading required package: SummarizedExperiment

    Loading required package: MatrixGenerics

    Loading required package: matrixStats


    Attaching package: 'MatrixGenerics'

    The following objects are masked from 'package:matrixStats':

        colAlls, colAnyNAs, colAnys, colAvgsPerRowSet, colCollapse,
        colCounts, colCummaxs, colCummins, colCumprods, colCumsums,
        colDiffs, colIQRDiffs, colIQRs, colLogSumExps, colMadDiffs,
        colMads, colMaxs, colMeans2, colMedians, colMins, colOrderStats,
        colProds, colQuantiles, colRanges, colRanks, colSdDiffs, colSds,
        colSums2, colTabulates, colVarDiffs, colVars, colWeightedMads,
        colWeightedMeans, colWeightedMedians, colWeightedSds,
        colWeightedVars, rowAlls, rowAnyNAs, rowAnys, rowAvgsPerColSet,
        rowCollapse, rowCounts, rowCummaxs, rowCummins, rowCumprods,
        rowCumsums, rowDiffs, rowIQRDiffs, rowIQRs, rowLogSumExps,
        rowMadDiffs, rowMads, rowMaxs, rowMeans2, rowMedians, rowMins,
        rowOrderStats, rowProds, rowQuantiles, rowRanges, rowRanks,
        rowSdDiffs, rowSds, rowSums2, rowTabulates, rowVarDiffs, rowVars,
        rowWeightedMads, rowWeightedMeans, rowWeightedMedians,
        rowWeightedSds, rowWeightedVars

    Loading required package: Biobase

    Welcome to Bioconductor

        Vignettes contain introductory material; view with
        'browseVignettes()'. To cite Bioconductor, see
        'citation("Biobase")', and for packages 'citation("pkgname")'.


    Attaching package: 'Biobase'

    The following object is masked from 'package:MatrixGenerics':

        rowMedians

    The following objects are masked from 'package:matrixStats':

        anyMissing, rowMedians

## Importing countData and colData

``` r
counts <- read.csv("airway_scaledcounts.csv", row.names=1)
metadata <-  read.csv("airway_metadata.csv")

head(counts)
```

                    SRR1039508 SRR1039509 SRR1039512 SRR1039513 SRR1039516
    ENSG00000000003        723        486        904        445       1170
    ENSG00000000005          0          0          0          0          0
    ENSG00000000419        467        523        616        371        582
    ENSG00000000457        347        258        364        237        318
    ENSG00000000460         96         81         73         66        118
    ENSG00000000938          0          0          1          0          2
                    SRR1039517 SRR1039520 SRR1039521
    ENSG00000000003       1097        806        604
    ENSG00000000005          0          0          0
    ENSG00000000419        781        417        509
    ENSG00000000457        447        330        324
    ENSG00000000460         94        102         74
    ENSG00000000938          0          0          0

``` r
head(metadata)
```

              id     dex celltype     geo_id
    1 SRR1039508 control   N61311 GSM1275862
    2 SRR1039509 treated   N61311 GSM1275863
    3 SRR1039512 control  N052611 GSM1275866
    4 SRR1039513 treated  N052611 GSM1275867
    5 SRR1039516 control  N080611 GSM1275870
    6 SRR1039517 treated  N080611 GSM1275871

Q1. How many genes are in this dataset?

``` r
nrow(counts)
```

    [1] 38694

Q2. How many total samples are there? Out of those, how many ‘control’
cell lines do we have?

``` r
nrow(metadata)
```

    [1] 8

``` r
sum(metadata$dex == "control")
```

    [1] 4

``` r
table(metadata$dex)
```


    control treated 
          4       4 

## Analysis

Our control samples are SRR1039508, SRR1039512, SRR1039516, and
SRR1039520.

Let’s just extract out our control samples and then a separate one with
just the treatment as dataframes.

``` r
control.index <- metadata$dex == "control"
control.meta <- metadata[control.index,]
control.counts <- counts[, control.index]
head(control.counts)
```

                    SRR1039508 SRR1039512 SRR1039516 SRR1039520
    ENSG00000000003        723        904       1170        806
    ENSG00000000005          0          0          0          0
    ENSG00000000419        467        616        582        417
    ENSG00000000457        347        364        318        330
    ENSG00000000460         96         73        118        102
    ENSG00000000938          0          1          2          0

``` r
treated.index <- metadata$dex == "treated"
treated.meta <- metadata[treated.index,]
treated.counts <- counts[, treated.index,]
head(treated.counts)
```

                    SRR1039509 SRR1039513 SRR1039517 SRR1039521
    ENSG00000000003        486        445       1097        604
    ENSG00000000005          0          0          0          0
    ENSG00000000419        523        371        781        509
    ENSG00000000457        258        237        447        324
    ENSG00000000460         81         66         94         74
    ENSG00000000938          0          0          0          0

Q3. How would you make the above code in either approach more robust? Is
there a function that could help here? rowSums() and rowMeans().

Q4. Follow the same procedure for the treated samples (i.e. calculate
the mean per gene across drug treated samples and assign to a labeled
vector called treated.mean) (see below code chunk)

Q5.(see plots)

A simple analysis of mean of each gene:

``` r
control.counts.mean <- rowMeans(control.counts)
treated.counts.mean <- rowMeans(treated.counts)
head(control.counts.mean)
```

    ENSG00000000003 ENSG00000000005 ENSG00000000419 ENSG00000000457 ENSG00000000460 
             900.75            0.00          520.50          339.75           97.25 
    ENSG00000000938 
               0.75 

``` r
head(treated.counts.mean)
```

    ENSG00000000003 ENSG00000000005 ENSG00000000419 ENSG00000000457 ENSG00000000460 
             658.00            0.00          546.00          316.50           78.75 
    ENSG00000000938 
               0.00 

``` r
meancounts <- data.frame(control.counts.mean, treated.counts.mean)
head(meancounts)
```

                    control.counts.mean treated.counts.mean
    ENSG00000000003              900.75              658.00
    ENSG00000000005                0.00                0.00
    ENSG00000000419              520.50              546.00
    ENSG00000000457              339.75              316.50
    ENSG00000000460               97.25               78.75
    ENSG00000000938                0.75                0.00

``` r
plot(meancounts)
```

![](Lab12_files/figure-commonmark/unnamed-chunk-6-1.png)

Q6. Try plotting both axes on a log scale. What is the argument to
plot() that allows you to do this? scale_x_log() and scale_y_log().

Q7. What is the purpose of the arr.ind argument in the which() function
call above? Why would we then take the first column of the output and
need to call the unique() function? arr.ind determines whether array
indices be returned when x is an array. Anything other than a single
true value is treated as false. It will clause which() to return both
the row and column indices (i.e. positions) where there are TRUE values.
In this case this will tell us which genes (rows) and samples (columns)
have zero counts. We are going to ignore any genes that have zero counts
in any sample so we just focus on the row answer. Calling unique() will
ensure we don’t count any row twice if it has zero entries in both
samples.

``` r
library(ggplot2)

ggplot(meancounts) +
  aes(control.counts.mean, treated.counts.mean) +
  geom_point(alpha = 0.2)
```

![](Lab12_files/figure-commonmark/unnamed-chunk-7-1.png)

``` r
# let's put them in log scale
ggplot(meancounts) +
  aes(control.counts.mean, treated.counts.mean) +
  geom_point(alpha = 0.2) +
  scale_x_log10() +
  scale_y_log10()
```

    Warning in scale_x_log10(): log-10 transformation introduced infinite values.

    Warning in scale_y_log10(): log-10 transformation introduced infinite values.

![](Lab12_files/figure-commonmark/unnamed-chunk-7-2.png)

``` r
# now with base R
plot(meancounts, log = "xy")
```

    Warning in xy.coords(x, y, xlabel, ylabel, log): 15032 x values <= 0 omitted
    from logarithmic plot

    Warning in xy.coords(x, y, xlabel, ylabel, log): 15281 y values <= 0 omitted
    from logarithmic plot

![](Lab12_files/figure-commonmark/unnamed-chunk-7-3.png)

We often use the concept of “fold-change” this is just the log fraction
of treated/control

``` r
log2(20/20)
```

    [1] 0

``` r
log2(40/20)
```

    [1] 1

``` r
log2(5/10)
```

    [1] -1

``` r
log2(2.5/10)
```

    [1] -2

``` r
meancounts$log2fc <- log2(meancounts$treated.counts.mean/meancounts$control.counts.mean)
head(meancounts)
```

                    control.counts.mean treated.counts.mean      log2fc
    ENSG00000000003              900.75              658.00 -0.45303916
    ENSG00000000005                0.00                0.00         NaN
    ENSG00000000419              520.50              546.00  0.06900279
    ENSG00000000457              339.75              316.50 -0.10226805
    ENSG00000000460               97.25               78.75 -0.30441833
    ENSG00000000938                0.75                0.00        -Inf

But now we have some “Not a Number” (“NaN”) and “inf” in the output.
These are all due to having 0 counts for some genes. One way to solve
this is to add a “pseudocount” of 1. Alternatively, we can also just
remove the genes because we can’t really analyze them anyway due to
having no data.

``` r
keep <- rowSums(meancounts[,1:2]) > 10
mycounts <- meancounts[keep,]
```

Q. How many genes do we have left after this filter?

``` r
nrow(mycounts)
```

    [1] 16490

Q. How many genes are “upregulated” with log2fc \>= 2?

``` r
sum(mycounts$log2fc >= 2)
```

    [1] 127

Q8. Using the up.ind vector above can you determine how many up
regulated genes we have at the greater than 2 fc level?

``` r
up.ind <- mycounts$log2fc > 2
down.ind <- mycounts$log2fc < (-2)
sum(up.ind)
```

    [1] 124

``` r
sum(down.ind)
```

    [1] 139

Q9. Using the down.ind vector above can you determine how many down
regulated genes we have at the greater than 2 fc level?

``` r
sum(down.ind)
```

    [1] 139

Q10. Do you trust these results? Why or why not? No, because these
results are not taking into account p adjusted values.

## DESeq analysis

Let’s do this gene expression analysis properly and include some stats

``` r
library(DESeq2)
```

In order to use DESeq2, we have to make sure our input dataframe is
formatted perfectly.

We need to supply 3 thing in a very specific data structure: 1.
countData (our counts) 2. colData (metadata) 3. design (experimental
design - what to compare?)

By convention, we usually call the dataset “dds” for “DESeq data set”.

``` r
dds <- DESeqDataSetFromMatrix(countData = counts, colData = metadata, design = ~dex)
```

    converting counts to integer mode

    Warning in DESeqDataSet(se, design = design, ignoreRank): some variables in
    design formula are characters, converting to factors

``` r
dds.DESeq <- DESeq(dds)
```

    estimating size factors

    estimating dispersions

    gene-wise dispersion estimates

    mean-dispersion relationship

    final dispersion estimates

    fitting model and testing

``` r
dds.res <- results(dds.DESeq)
dds.res
```

    log2 fold change (MLE): dex treated vs control 
    Wald test p-value: dex treated vs control 
    DataFrame with 38694 rows and 6 columns
                     baseMean log2FoldChange     lfcSE      stat    pvalue
                    <numeric>      <numeric> <numeric> <numeric> <numeric>
    ENSG00000000003  747.1942      -0.350703  0.168242 -2.084514 0.0371134
    ENSG00000000005    0.0000             NA        NA        NA        NA
    ENSG00000000419  520.1342       0.206107  0.101042  2.039828 0.0413675
    ENSG00000000457  322.6648       0.024527  0.145134  0.168996 0.8658000
    ENSG00000000460   87.6826      -0.147143  0.256995 -0.572550 0.5669497
    ...                   ...            ...       ...       ...       ...
    ENSG00000283115  0.000000             NA        NA        NA        NA
    ENSG00000283116  0.000000             NA        NA        NA        NA
    ENSG00000283119  0.000000             NA        NA        NA        NA
    ENSG00000283120  0.974916       -0.66825   1.69441 -0.394385  0.693297
    ENSG00000283123  0.000000             NA        NA        NA        NA
                         padj
                    <numeric>
    ENSG00000000003  0.163017
    ENSG00000000005        NA
    ENSG00000000419  0.175937
    ENSG00000000457  0.961682
    ENSG00000000460  0.815805
    ...                   ...
    ENSG00000283115        NA
    ENSG00000283116        NA
    ENSG00000283119        NA
    ENSG00000283120        NA
    ENSG00000283123        NA

``` r
write.csv(dds.res, "my_DESeq_results.csv")
```

## Summary results figure

A common summary figure for all DESeq2 analysis combines log2 fold
changes with padj in a volcano plot

``` r
ggplot(dds.res) +
  aes(log2FoldChange, -log(padj)) +
  geom_point() +
  geom_vline(xintercept = c(2, -2), col="red", alpha=0.5) +
  geom_hline(yintercept = -log(0.05), col="red", alpha=0.5)
```

    Warning: Removed 23549 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](Lab12_files/figure-commonmark/unnamed-chunk-17-1.png)

Now let’s set up some color vectors

``` r
mycol <- rep("grey", nrow(dds.res))
mycol[dds.res$log2FoldChange >= 2 & dds.res$padj <= 0.05] <- "salmon"
mycol[dds.res$log2FoldChange <= -2 & dds.res$padj <= 0.05] <- "skyblue"
```

``` r
ggplot(dds.res) +
  aes(log2FoldChange, -log(padj)) +
  geom_point(col=mycol) +
  geom_vline(xintercept = c(2, -2), col="red", alpha=0.5) +
  geom_hline(yintercept = -log(0.05), col="red", alpha=0.5)
```

    Warning: Removed 23549 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](Lab12_files/figure-commonmark/unnamed-chunk-19-1.png)

## Adding annotation data

``` r
# BiocManager::install("AnnotationDbi")
# BiocManager::install("org.Hs.eg.db")
library(AnnotationDbi)
library(org.Hs.eg.db)
```

``` r
columns(org.Hs.eg.db)
```

     [1] "ACCNUM"       "ALIAS"        "ENSEMBL"      "ENSEMBLPROT"  "ENSEMBLTRANS"
     [6] "ENTREZID"     "ENZYME"       "EVIDENCE"     "EVIDENCEALL"  "GENENAME"    
    [11] "GENETYPE"     "GO"           "GOALL"        "IPI"          "MAP"         
    [16] "OMIM"         "ONTOLOGY"     "ONTOLOGYALL"  "PATH"         "PFAM"        
    [21] "PMID"         "PROSITE"      "REFSEQ"       "SYMBOL"       "UCSCKG"      
    [26] "UNIPROT"     

``` r
dds.res$symbol <- mapIds(org.Hs.eg.db,
       keys = rownames(dds.res), # current IDs
       keytype = "ENSEMBL",      # current ID format
       column = "SYMBOL",        # the new format we want to map to
       mutiVals = "first")
```

    'select()' returned 1:many mapping between keys and columns

``` r
dds.res$genename <- mapIds(org.Hs.eg.db,
       keys = rownames(dds.res), # current IDs
       keytype = "ENSEMBL",      # current ID format
       column = "GENENAME",        # the new format we want to map to
       mutiVals = "first")
```

    'select()' returned 1:many mapping between keys and columns

``` r
dds.res$entrez <- mapIds(org.Hs.eg.db,
       keys = rownames(dds.res), # current IDs
       keytype = "ENSEMBL",      # current ID format
       column = "ENTREZID",        # the new format we want to map to
       mutiVals = "first")
```

    'select()' returned 1:many mapping between keys and columns

``` r
head(dds.res$genename)
```

                                                  ENSG00000000003 
                                                  "tetraspanin 6" 
                                                  ENSG00000000005 
                                                    "tenomodulin" 
                                                  ENSG00000000419 
    "dolichyl-phosphate mannosyltransferase subunit 1, catalytic" 
                                                  ENSG00000000457 
                                       "SCY1 like pseudokinase 3" 
                                                  ENSG00000000460 
      "FIGNL1 interacting regulator of recombination and mitosis" 
                                                  ENSG00000000938 
                 "FGR proto-oncogene, Src family tyrosine kinase" 

``` r
head(dds.res$entrez)
```

    ENSG00000000003 ENSG00000000005 ENSG00000000419 ENSG00000000457 ENSG00000000460 
             "7105"         "64102"          "8813"         "57147"         "55732" 
    ENSG00000000938 
             "2268" 

``` r
head(dds.res)
```

    log2 fold change (MLE): dex treated vs control 
    Wald test p-value: dex treated vs control 
    DataFrame with 6 rows and 9 columns
                      baseMean log2FoldChange     lfcSE      stat    pvalue
                     <numeric>      <numeric> <numeric> <numeric> <numeric>
    ENSG00000000003 747.194195      -0.350703  0.168242 -2.084514 0.0371134
    ENSG00000000005   0.000000             NA        NA        NA        NA
    ENSG00000000419 520.134160       0.206107  0.101042  2.039828 0.0413675
    ENSG00000000457 322.664844       0.024527  0.145134  0.168996 0.8658000
    ENSG00000000460  87.682625      -0.147143  0.256995 -0.572550 0.5669497
    ENSG00000000938   0.319167      -1.732289  3.493601 -0.495846 0.6200029
                         padj      symbol               genename      entrez
                    <numeric> <character>            <character> <character>
    ENSG00000000003  0.163017      TSPAN6          tetraspanin 6        7105
    ENSG00000000005        NA        TNMD            tenomodulin       64102
    ENSG00000000419  0.175937        DPM1 dolichyl-phosphate m..        8813
    ENSG00000000457  0.961682       SCYL3 SCY1 like pseudokina..       57147
    ENSG00000000460  0.815805       FIRRM FIGNL1 interacting r..       55732
    ENSG00000000938        NA         FGR FGR proto-oncogene, ..        2268
