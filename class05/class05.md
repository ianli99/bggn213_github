# Class05
Yushi Li

- [Background](#background)
  - [Comparing base graphics with
    ggplot](#comparing-base-graphics-with-ggplot)
- [Gene expression plot](#gene-expression-plot)
- [The GapMinder data](#the-gapminder-data)

## Background

Today we are going to learn all about the **ggplot2** package in R.

There are tonnes of graphics packages in R. These include “base R
graphics” (like the ‘plot()’ function we used last class) and add on
packages like **ggplot2**.

### Comparing base graphics with ggplot

We can use the in-built dataframe ‘cars’ to play with plotting:

``` r
head(cars, 3)
```

      speed dist
    1     4    2
    2     4   10
    3     7    4

``` r
tail(cars, 3)
```

       speed dist
    48    24   93
    49    24  120
    50    25   85

------------------------------------------------------------------------

**Base R plot:**

``` r
plot(cars)
```

![](class05_files/figure-commonmark/unnamed-chunk-2-1.png)

**Now with ggplot:** First we need to install the package. However, we
don’t wnat to install the package more than once, so either put a “\#”
in front of the install command (‘install.packages(“ggplot2”)’) or run
it in the console only.

``` r
#Installing ggplot (only for the first run):
#install.packages("ggplot2")

#load ggplot2:
library(ggplot2)
ggplot(cars)
```

![](class05_files/figure-commonmark/unnamed-chunk-3-1.png)

Every ggplot needs at least 3 thing:

- the **data** (data.frame we want to plot from)
- the **aesthetics** (how the columns of the data map to the plot)
- the **geom** (how you want the plot drawn - points, lines, etc)

``` r
ggplot(data=cars, aes(x=speed, y=dist)) +
  geom_point() +
  geom_smooth(method=lm, color="skyblue") +
  #geom_line()
  theme_grey() +
  labs(x="Speed (mph)", 
       y="Distance (ft)",
       title = "Silly Plot about Cars")
```

    `geom_smooth()` using formula = 'y ~ x'

![](class05_files/figure-commonmark/unnamed-chunk-4-1.png)

‘ggplot()’ is easier to customize in the long run than base R ‘plot()’.

Important side quest: get ggcats:

``` r
# install.packages("remotes")
# remotes::install_github("R-CoderDotCom/ggcats@main")
library(ggcats)
```

    ~~ Package ggcats
    Visit https://r-coder.com/ for R tutorials ~~

``` r
grid <- expand.grid(1:5, 3:1)

df <- data.frame(x = grid[, 1],
                 y = grid[, 2],
                 image = c("nyancat", "bongo",
                           "colonel", "grumpy",
                           "hipster", "lil_bub",
                           "maru", "mouth",
                           "pop", "pop_close", 
                           "pusheen", "pusheen_pc",
                           "toast", "venus",
                           "shironeko"))

ggplot(df) +
   geom_cat(aes(x, y, cat = image), size = 5) +
   geom_text(aes(x, y - 0.5, label = image), size = 2.5) +
   xlim(c(0.25, 5.5)) + 
   ylim(c(0.25, 3.5))
```

![](class05_files/figure-commonmark/unnamed-chunk-5-1.png)

Now lets make some major improvements to the “cars” plot

``` r
ggplot(data=cars, aes(x=speed, y=dist)) +
  geom_cat(cat="pop", size=2)
```

![](class05_files/figure-commonmark/unnamed-chunk-6-1.png)

## Gene expression plot

Read the dataframe from the URL:

``` r
url <- "https://bioboot.github.io/bimm143_S20/class-material/up_down_expression.txt"
genes <- read.delim(url)
head(genes)
```

            Gene Condition1 Condition2      State
    1      A4GNT -3.6808610 -3.4401355 unchanging
    2       AAAS  4.5479580  4.3864126 unchanging
    3      AASDH  3.7190695  3.4787276 unchanging
    4       AATF  5.0784720  5.0151916 unchanging
    5       AATK  0.4711421  0.5598642 unchanging
    6 AB015752.4 -3.6808610 -3.5921390 unchanging

``` r
ggplot(genes, aes(Condition1, Condition2)) +
  geom_point() 
```

![](class05_files/figure-commonmark/unnamed-chunk-7-1.png)

Q. How many genes are in this dataset?

``` r
nrow(genes)
```

    [1] 5196

``` r
ncol(genes)
```

    [1] 4

``` r
colnames(genes)
```

    [1] "Gene"       "Condition1" "Condition2" "State"     

Q. How many genes are upregulated?

``` r
table(genes$State)
```


          down unchanging         up 
            72       4997        127 

``` r
sum(genes$State == "up")
```

    [1] 127

``` r
#calculate the percentage of genes that are upregulated
sum(genes$State == "up")/nrow(genes)*100
```

    [1] 2.444188

Q. What percentage of genes are downregulated?

``` r
sum(genes$State == "down")/nrow(genes)*100
```

    [1] 1.385681

``` r
#rounding
round(sum(genes$State == "down")/nrow(genes)*100, 2)
```

    [1] 1.39

Color datapoints based on “State”

``` r
p <- ggplot(genes, aes(Condition1, Condition2, color=State)) +
  geom_point()
p
```

![](class05_files/figure-commonmark/unnamed-chunk-11-1.png)

``` r
p_color <- p + 
  scale_color_manual(values = c("skyblue","grey","orange"))
p_labeled <- p_color +
  labs(x = "Control (no drug)",
       y = "Drug treated",
       title = "Gene expression changes upon drug treatment",
       subtitle = "GLP-1 inhibitor from Novo")
p_labeled
```

![](class05_files/figure-commonmark/unnamed-chunk-12-1.png)

Making figure panels

``` r
#install.packages("patchwork")
library("patchwork")
# Setup some example plots 
p1 <- ggplot(mtcars) + geom_point(aes(mpg, disp))
p2 <- ggplot(mtcars) + geom_boxplot(aes(gear, disp, group = gear))
p3 <- ggplot(mtcars) + geom_smooth(aes(disp, qsec))
p4 <- ggplot(mtcars) + geom_bar(aes(carb))

# Use patchwork to combine them here:
(p1 | p2) /
(p3 | p4)
```

    `geom_smooth()` using method = 'loess' and formula = 'y ~ x'

![](class05_files/figure-commonmark/unnamed-chunk-13-1.png)

``` r
p_labeled +
  facet_wrap(~State)
```

![](class05_files/figure-commonmark/unnamed-chunk-13-2.png)

Trying to plot “up”, “down”, “unchanging” as different cats

``` r
#modify the dataframe to have "cats" column
genes$cat <- factor(genes$State, labels = c("grumpy", "mouth", "pop"))
#now we plot
p_cat <- ggplot(genes, aes(Condition1, Condition2)) +
  geom_cat(aes(cat = cat), size=1)
p_cat
#HAPPY DAY!
```

## The GapMinder data

The gapminder dataset is famous but sad.

``` r
# File location online
url <- "https://raw.githubusercontent.com/jennybc/gapminder/master/inst/extdata/gapminder.tsv"

gapminder <- read.delim(url)
# install.packages("dplyr")  ## un-comment to install if needed
library(dplyr)
```


    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

Q. How many data entries are there?

``` r
head(gapminder)
```

          country continent year lifeExp      pop gdpPercap
    1 Afghanistan      Asia 1952  28.801  8425333  779.4453
    2 Afghanistan      Asia 1957  30.332  9240934  820.8530
    3 Afghanistan      Asia 1962  31.997 10267083  853.1007
    4 Afghanistan      Asia 1967  34.020 11537966  836.1971
    5 Afghanistan      Asia 1972  36.088 13079460  739.9811
    6 Afghanistan      Asia 1977  38.438 14880372  786.1134

``` r
nrow(gapminder)
```

    [1] 1704

Q. How many countries are in this dataset?

``` r
head(gapminder$country)
```

    [1] "Afghanistan" "Afghanistan" "Afghanistan" "Afghanistan" "Afghanistan"
    [6] "Afghanistan"

``` r
length(unique(gapminder$country))
```

    [1] 142

``` r
ggplot(gapminder, aes(log(gdpPercap), lifeExp, col = continent)) +
  geom_point(aes(alpha=year)) +
  facet_wrap(~continent)
```

![](class05_files/figure-commonmark/unnamed-chunk-18-1.png)

``` r
#histogram
ggplot(gapminder) +
  aes(lifeExp, fill = continent) +
  geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](class05_files/figure-commonmark/unnamed-chunk-18-2.png)

``` r
#boxplot
ggplot(gapminder) +
  aes(x=lifeExp, continent, fill=continent) +
  geom_boxplot()
```

![](class05_files/figure-commonmark/unnamed-chunk-18-3.png)
