# Lab06
Yushi Li

## Background

All functions in R have at least 3 thingsL

- a *name* (what do we call this function?)
- input *arguments* (one or more comma-separated inputs)
- the *body* (the lines of R code doing the work)

## A first function

Write a function to add some numbers

``` r
#Defining the function
silly_add <- function(x=0, y=0) {
  x + y
}

#Using the function
silly_add(1, 4)
```

    [1] 5

``` r
silly_add(c(1,2,10), 100)
```

    [1] 101 102 110

``` r
silly_add()
```

    [1] 0

``` r
silly_add(2)
```

    [1] 2

``` r
silly_add(,3)
```

    [1] 3

Function arguments can be *required* or *optional*. An optional argument
have a defined default fallback if the user does not provide an input.

What if we want to add 3 inputs with our function?

``` r
# silly_add(1,2,3) would give an error because the third argument is not specified.
silly_add <- function(x=0, y=0, z=0) {
  x + y + z
}
silly_add(1,2,3)
```

    [1] 6

``` r
# this new version of silly_add would work with 3 inputs
```

What if we want an unlimited number of inputs? - we can use ‘…’ to
define an infinite number of inputs (known as ‘dots’ or ‘elipses’), and
use a specialized function to grab those inputs

We can also define an explicit return from a function using ‘return()’

``` r
silly_add_return <- function(x=0, y=0, z=0) {
  a <- x + y + z
  a*x/y
  a*y/z
  return(a)
}
silly_add_return(1,2,3)
```

    [1] 6

## A DNA sequence generator

Write a function to generate random nucleotide sequences using
user-specified length

``` r
DNA_generator <- function(x=1){
  sample(c("A","T","C","G"), x, replace=T, prob=c(0.25,0.25,0.25,0.25))
}
bp100 <- DNA_generator(100)
bp100
```

      [1] "A" "A" "T" "A" "A" "C" "T" "G" "T" "A" "G" "T" "T" "T" "C" "G" "C" "C"
     [19] "C" "T" "G" "C" "T" "C" "A" "C" "G" "C" "T" "C" "T" "T" "C" "A" "T" "G"
     [37] "A" "C" "T" "C" "T" "C" "C" "G" "G" "T" "T" "C" "C" "C" "T" "G" "C" "T"
     [55] "T" "A" "C" "A" "T" "C" "C" "C" "T" "G" "T" "A" "C" "G" "G" "C" "G" "G"
     [73] "C" "T" "C" "G" "T" "A" "C" "A" "C" "G" "C" "T" "A" "T" "A" "G" "G" "A"
     [91] "C" "A" "A" "G" "T" "C" "T" "C" "G" "T"

``` r
#QC to check whether the frequency of random nucleotides is close to what is specified.
c(sum(bp100 == "A")/100, sum(bp100 == "T")/100, sum(bp100 == "C")/100, sum(bp100 == "G")/100)
```

    [1] 0.18 0.29 0.33 0.20

### Optional format switch for our DNA sequence as a vector. We want it to look like “GATGC”.

A base R function which might be helpful here is ‘paste()’

``` r
#here's our updated DNA seq generator
DNA_generator_continuous <- function(x){
  seq_discrete <- sample(c("A","T","C","G"), x, replace=T, prob=c(0.25,0.25,0.25,0.25))
  seq_cont <- paste(seq_discrete, collapse = "")
  return(seq_cont)
}
DNA_generator_continuous(100)
```

    [1] "CGCTAGATGTCCAAAAGGAAGGCGGGTAGTTTTAACAATTGCCTCGGTAAATTTACGCGCGCCGCTGACGGACCAGCTACTTACACTGATCGTATTGATG"

What if we want the user to select their output format?

``` r
#here's our updated DNA seq generator with format specification
DNA_generator_continuous <- function(x,fasta=T){
  seq_discrete <- sample(c("A","T","C","G"), x, replace=T, prob=c(0.25,0.25,0.25,0.25))
  seq_cont <- paste(seq_discrete, collapse = "")
  output <- seq_discrete
  if(fasta==T){
    output <- seq_cont
    id <- paste(">len", x, sep = "")
    ouput <- cat(id, seq_cont, sep = "\n")
  }
  return(output)
}
DNA_generator_continuous(10,F)
```

     [1] "C" "C" "C" "G" "T" "G" "C" "A" "T" "C"

``` r
DNA_generator_continuous(10,T)
```

    >len10
    TAGTTTGACA

    [1] "TAGTTTGACA"

Q. Write a function that’s called ‘generate_protein()’ that makes random
peptide sequences of a user special length in FASTA format

``` r
protein_generator <- function(x, fasta=T){
  seq_discrete <- sample(c("S","R","L","P","T","A","V","G","I","F","Y","C","H","Q","N","K","D","E","M","W"), x, replace=T, prob=c(1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1))
  seq_cont <- paste(seq_discrete, collapse = "")
  output <- seq_discrete
  if(fasta==T){
    output <- seq_cont
    id <- paste(">len", x, sep = "")
    ouput <- cat(id, seq_cont, sep = "\n")
  }
  return(output)
}

protein_generator(100)
```

    >len100
    GKSGSFGPWFADNREFICHALWMRKVTFQGVINPDHGWIFRDCVMDWHWETCDMWGRMSDTWDSAPTGIMAGMLRHFMMQRQKPVERPDCFKEQRPVDEY

    [1] "GKSGSFGPWFADNREFICHALWMRKVTFQGVINPDHGWIFRDCVMDWHWETCDMWGRMSDTWDSAPTGIMAGMLRHFMMQRQKPVERPDCFKEQRPVDEY"

Q. Use the protein function to make a series of random protein sequences
ranging from 6 to 13 aa’s long.

``` r
protein_generator_6to13 <- function(){
  for (i in 6:13) {
    x <- protein_generator(i)
  }
}

protein_generator_6to13()
```

    >len6
    LRDIWW
    >len7
    NAHRALW
    >len8
    KWKNSWCR
    >len9
    RAITDMFFE
    >len10
    CHMCDAMMMH
    >len11
    PEPRSNAIGTD
    >len12
    FKCVLRDATNSS
    >len13
    KAMMLRPNENGRN

Now to use sapply

``` r
sapply(6:13, protein_generator)
```

    >len6
    YADAKI
    >len7
    EIDTQFH
    >len8
    WAKDPRIW
    >len9
    VLFDCTKKC
    >len10
    TIYTKEDCFF
    >len11
    WSSFSCCKQEA
    >len12
    TNQQHWYLQIHE
    >len13
    QDASLSTSLSARL

    [1] "YADAKI"        "EIDTQFH"       "WAKDPRIW"      "VLFDCTKKC"    
    [5] "TIYTKEDCFF"    "WSSFSCCKQEA"   "TNQQHWYLQIHE"  "QDASLSTSLSARL"

Q. Are these sequences unique in nature? BLAST \>len6 WHPNET \>len7
DWRHGNG \>len8 CDARECTM \>len9 WACQDSNYQ \>len10 RDSNTSTTHH \>len11
LFTCEAEKIKK \>len12 QADMQALLRCRK \>len13 ASHMREHEFQVFV

| Length | %Cov | %Iden | Unique? |
|--------|------|-------|---------|
| 6      | 100  | 100   | no      |
| 7      | 100  | 100   | no      |
| 8      | 100  | 87.5  | yes     |
| 9      | 89   | 100   | yes     |
| 10     | 100  | 80    | yes     |
| 11     | 91   | 90    | yes     |
| 12     | 92   | 91    | yes     |
| 13     | 85   | 77    | yes     |

Why is the breakpoint is 8-9 aa? MHC evolved to recognize unique 9mers,
likely due to this exact phenomenon!

``` r
v <- c(1,NA,2,NA,3)
sum(is.na(v))
```

    [1] 2

``` r
mean(na.omit(v))
```

    [1] 2

``` r
mean(v,na.rm = T)
```

    [1] 2

``` r
mean(v)
```

    [1] NA

``` r
?mean
help(mean)
```
