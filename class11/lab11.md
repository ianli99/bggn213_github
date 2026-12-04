# Lab11
Yushi Li

## Background

We ran AlphaFold2 from
[colabfold](https://colab.research.google.com/github/sokrypton/ColabFold/blob/main/AlphaFold2.ipynb)

## HIV-Pr Monomer

We get a zip archive file from colabfold that I have moved and unzipped
in the project directory

### 1. Read the pdb model files from AlphaFold2

``` r
model_directory <- "HIVpr_monomer_94b5b_0/"

list.files(model_directory)
```

     [1] "cite.bibtex"                                                                 
     [2] "config.json"                                                                 
     [3] "HIVpr_monomer_94b5b_0_coverage.png"                                          
     [4] "HIVpr_monomer_94b5b_0_env"                                                   
     [5] "HIVpr_monomer_94b5b_0_pae.png"                                               
     [6] "HIVpr_monomer_94b5b_0_plddt.png"                                             
     [7] "HIVpr_monomer_94b5b_0_predicted_aligned_error_v1.json"                       
     [8] "HIVpr_monomer_94b5b_0_scores_rank_001_alphafold2_ptm_model_4_seed_000.json"  
     [9] "HIVpr_monomer_94b5b_0_scores_rank_002_alphafold2_ptm_model_5_seed_000.json"  
    [10] "HIVpr_monomer_94b5b_0_scores_rank_003_alphafold2_ptm_model_3_seed_000.json"  
    [11] "HIVpr_monomer_94b5b_0_scores_rank_004_alphafold2_ptm_model_1_seed_000.json"  
    [12] "HIVpr_monomer_94b5b_0_scores_rank_005_alphafold2_ptm_model_2_seed_000.json"  
    [13] "HIVpr_monomer_94b5b_0_unrelaxed_rank_001_alphafold2_ptm_model_4_seed_000.pdb"
    [14] "HIVpr_monomer_94b5b_0_unrelaxed_rank_002_alphafold2_ptm_model_5_seed_000.pdb"
    [15] "HIVpr_monomer_94b5b_0_unrelaxed_rank_003_alphafold2_ptm_model_3_seed_000.pdb"
    [16] "HIVpr_monomer_94b5b_0_unrelaxed_rank_004_alphafold2_ptm_model_1_seed_000.pdb"
    [17] "HIVpr_monomer_94b5b_0_unrelaxed_rank_005_alphafold2_ptm_model_2_seed_000.pdb"
    [18] "HIVpr_monomer_94b5b_0.a3m"                                                   
    [19] "HIVpr_monomer_94b5b_0.csv"                                                   
    [20] "HIVpr_monomer_94b5b_0.done.txt"                                              
    [21] "log.txt"                                                                     

Get the pdb files

``` r
pdb_files <- list.files(model_directory, pattern = ".pdb", full.names = T)
```

``` r
library(bio3d)

pdbs <- pdbaln(pdb_files, fit = T, exefile="msa")
```

    Reading PDB files:
    HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_001_alphafold2_ptm_model_4_seed_000.pdb
    HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_002_alphafold2_ptm_model_5_seed_000.pdb
    HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_003_alphafold2_ptm_model_3_seed_000.pdb
    HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_004_alphafold2_ptm_model_1_seed_000.pdb
    HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_005_alphafold2_ptm_model_2_seed_000.pdb
    .....

    Extracting sequences

    pdb/seq: 1   name: HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_001_alphafold2_ptm_model_4_seed_000.pdb 
    pdb/seq: 2   name: HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_002_alphafold2_ptm_model_5_seed_000.pdb 
    pdb/seq: 3   name: HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_003_alphafold2_ptm_model_3_seed_000.pdb 
    pdb/seq: 4   name: HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_004_alphafold2_ptm_model_1_seed_000.pdb 
    pdb/seq: 5   name: HIVpr_monomer_94b5b_0//HIVpr_monomer_94b5b_0_unrelaxed_rank_005_alphafold2_ptm_model_2_seed_000.pdb 

### 2. Calculate RMSD between all models

``` r
rd <- rmsd(pdbs)
```

    Warning in rmsd(pdbs): No indices provided, using the 99 non NA positions

``` r
library(pheatmap)
colnames(rd) <- paste0("m", 1:5)
rownames(rd) <- paste0("m", 1:5)

pheatmap(rd)
```

![](lab11_files/figure-commonmark/unnamed-chunk-4-1.png)

### 3. Calculate RMSF between all residues of all models

``` r
rf <- rmsf(pdbs$xyz)

plot(rf, type = "h")
```

![](lab11_files/figure-commonmark/unnamed-chunk-5-1.png)

### 4. Plotting the pLDDT (predicted local distance difference test)

``` r
plot(pdbs$b[1,], type = "l")
points(pdbs$b[2,], type = "l", col = "red")
points(pdbs$b[3,], type = "l", col = "blue")
points(pdbs$b[4,], type = "l", col = "purple")
points(pdbs$b[5,], type = "l", col = "green")
```

![](lab11_files/figure-commonmark/unnamed-chunk-6-1.png)

### 5. Calculate residue conservation scores for all residues

``` r
aln_file <- list.files(model_directory, pattern = ".a3m", full.names = T)

aln <- read.fasta(aln_file, to.upper = T)
```

    [1] " ** Duplicated sequence id's: 101 **"

``` r
s <- conserv(aln)
```

``` r
plot(s, type = "h")
```

![](lab11_files/figure-commonmark/unnamed-chunk-9-1.png)

Identify residues over 90% conserved

``` r
consensus(aln, cutoff = 0.9)$seq
```

      [1] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [19] "-" "-" "-" "-" "-" "-" "D" "T" "G" "A" "-" "-" "-" "-" "-" "-" "-" "-"
     [37] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [55] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [73] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [91] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [109] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [127] "-" "-" "-" "-" "-" "-"

``` r
library(bio3dview)

view.pdbs(pdbs)
```
