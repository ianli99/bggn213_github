# Lab09
Yushi Li

## Background

The [PDB database](https://www.rcsb.org) is the main repository of
biomolecular data.

We can “scrape” the PDB statistics data from
https://www.rcsb.org/statistics/summary with the **datapasta** package.

Reading data from a web page into a csv file. (This chunk is hidden on
the report)

Preview of the pdb dataframe derived from PDB statistics (shown)

``` r
pdb
```

               Molecular.Type X-ray.▼    EM   NMR Integrative Multiple.methods
    1          Protein (only)  184948 25926 12907         365              232
    2 Protein/Oligosaccharide   10729  4048    34           8               11
    3              Protein/NA    9345  7539   288          27                8
    4     Nucleic acid (only)    3222   347  1599           3               15
    5                   Other     178    27    35           4                0
    6  Oligosaccharide (only)      11     1     6           0                1
    7                   Total  208433 37888 14869         407              267
      Neutron Other  Total
    1      86    32 224496
    2       1     0  14831
    3       0     0  17207
    4       3     1   5190
    5       0     0    244
    6       0     4     23
    7      90    37 261991

Q1: What percentage of structures in the PDB are solved by X-Ray and
Electron Microscopy.

``` r
total <- pdb$Molecular.Type=="Total"
n.xray <- pdb$`X-ray.▼`[total]
n.em <- pdb$EM[total]
n.total <- pdb$Total[total]

(n.xray + n.em)/n.total # sum of X-ray and EM
```

    [1] 0.9401888

``` r
round(n.xray/n.total*100, 2) # X-ray
```

    [1] 79.56

``` r
round(n.em/n.total*100, 2) # EM
```

    [1] 14.46

Q2: What proportion (percent) of structures in the PDB are protein?

``` r
protein <- pdb$Molecular.Type=="Protein (only)"
n.protein.only <- pdb$Total[protein]
round(n.protein.only/n.total*100,2)
```

    [1] 85.69

Q3: What percent of known protein sequences have a known protein
structures?

``` r
round(224496/149430635*100,2)
```

    [1] 0.15

## Mol-star viewer

An image from Mol-star of HIV-protease

Q4: Water molecules normally have 3 atoms. Why do we see just one atom
per water molecule in this structure? Because the hydrogen atoms are too
small and below the resolution of the detection method. ![HIV-PR is a
homo-dimer with two chains](1HSG.png) Q5: There is a critical
“conserved” water molecule in the binding site. Can you identify this
water molecule? What residue number does this water molecule have Water
308.

Q6: Generate and save a figure clearly showing the two distinct chains
of HIV-protease along with the ligand. You might also consider showing
the catalytic residues ASP 25 in each chain and the critical water (we
recommend “Ball & Stick” for these side-chains). Add this figure to your
Quarto document.

![The water molecule (308) is shown at the binding site](1HSG_asp.png)

![Surface display showing active site cavity](1HSG_surf.png)

## Reading structural data in R

``` r
# install.packages("bio3d")
library(bio3d)

hiv <- read.pdb("1hsg")
```

      Note: Accessing on-line PDB file

``` r
hiv
```


     Call:  read.pdb(file = "1hsg")

       Total Models#: 1
         Total Atoms#: 1686,  XYZs#: 5058  Chains#: 2  (values: A B)

         Protein Atoms#: 1514  (residues/Calpha atoms#: 198)
         Nucleic acid Atoms#: 0  (residues/phosphate atoms#: 0)

         Non-protein/nucleic Atoms#: 172  (residues: 128)
         Non-protein/nucleic resid values: [ HOH (127), MK1 (1) ]

       Protein sequence:
          PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIGGFIKVRQYD
          QILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNFPQITLWQRPLVTIKIGGQLKE
          ALLDTGADDTVLEEMSLPGRWKPKMIGGIGGFIKVRQYDQILIEICGHKAIGTVLVGPTP
          VNIIGRNLLTQIGCTLNF

    + attr: atom, xyz, seqres, helix, sheet,
            calpha, remark, call

Q7: How many amino acid residues are there in this pdb object?
residues/Calpha atoms#: 198

Q8: Name one of the two non-protein residues? MK1 Non-protein/nucleic
resid values: \[ HOH (127), MK1 (1) \]

Q9: How many protein chains are in this structure? Chains#: 2

``` r
head(hiv$atom)
```

      type eleno elety  alt resid chain resno insert      x      y     z o     b
    1 ATOM     1     N <NA>   PRO     A     1   <NA> 29.361 39.686 5.862 1 38.10
    2 ATOM     2    CA <NA>   PRO     A     1   <NA> 30.307 38.663 5.319 1 40.62
    3 ATOM     3     C <NA>   PRO     A     1   <NA> 29.760 38.071 4.022 1 42.64
    4 ATOM     4     O <NA>   PRO     A     1   <NA> 28.600 38.302 3.676 1 43.40
    5 ATOM     5    CB <NA>   PRO     A     1   <NA> 30.508 37.541 6.342 1 37.87
    6 ATOM     6    CG <NA>   PRO     A     1   <NA> 29.296 37.591 7.162 1 38.40
      segid elesy charge
    1  <NA>     N   <NA>
    2  <NA>     C   <NA>
    3  <NA>     C   <NA>
    4  <NA>     O   <NA>
    5  <NA>     C   <NA>
    6  <NA>     C   <NA>

``` r
# install.packages("remotes")
# remotes::install_github("bioboot/bio3dview")
# install.packages("NGLVieweR")
```

``` r
library(bio3dview)
library(NGLVieweR)
```

    Warning: package 'NGLVieweR' was built under R version 4.6.1

``` r
# view.pdb(hiv) |>
#  setSpin()
```

``` r
# Select the important ASP 25 residue
sele <- atom.select(hiv, resno=25)

# and highlight them in spacefill representation
# view.pdb(hiv, cols=c("navy","teal"), 
#         highlight = sele,
#         highlight.style = "spacefill") |>
#  setRock()
```

## Predicting protein dynamics

Let’s predict the internal dynamics and flexibility of ADK:

``` r
adk <- read.pdb("6s36")
```

      Note: Accessing on-line PDB file
       PDB has ALT records, taking A only, rm.alt=TRUE

``` r
adk
```


     Call:  read.pdb(file = "6s36")

       Total Models#: 1
         Total Atoms#: 1898,  XYZs#: 5694  Chains#: 1  (values: A)

         Protein Atoms#: 1654  (residues/Calpha atoms#: 214)
         Nucleic acid Atoms#: 0  (residues/phosphate atoms#: 0)

         Non-protein/nucleic Atoms#: 244  (residues: 244)
         Non-protein/nucleic resid values: [ CL (3), HOH (238), MG (2), NA (1) ]

       Protein sequence:
          MRIILLGAPGAGKGTQAQFIMEKYGIPQISTGDMLRAAVKSGSELGKQAKDIMDAGKLVT
          DELVIALVKERIAQEDCRNGFLLDGFPRTIPQADAMKEAGINVDYVLEFDVPDELIVDKI
          VGRRVHAPSGRVYHVKFNPPKVEGKDDVTGEELTTRKDDQEETVRKRLVEYHQMTAPLIG
          YYSKEAEAGNTKYAKVDGTKPVAEVRADLEKILG

    + attr: atom, xyz, seqres, helix, sheet,
            calpha, remark, call

``` r
# Perform flexiblity prediction
m <- nma(adk)
```

     Building Hessian...        Done in 0.017 seconds.
     Diagonalizing Hessian...   Done in 0.345 seconds.

``` r
plot(m)
```

![](Lab09_files/figure-commonmark/unnamed-chunk-12-1.png)

``` r
# peaks on the "Fluctuations" plot show positions on the protein which are more flexible.
```

``` r
#viewing the structure with bio3dview
# view.nma(m)
```

``` r
# making a pdb file of adk to view in Mol-star
mktrj(m, file="adk_dynamics.pdb")
```

Q10. Which of the packages above is found only on BioConductor and not
CRAN? msa

Q11. Which of the above packages is not found on BioConductor or CRAN?:
bio3dview

Q12. True or False? Functions from the pak package can be used to
install packages from GitHub and BitBucket? TRUE
