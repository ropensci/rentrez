<!-- README.md is generated from README.Rmd. Please edit that file -->

# rentrez

<!-- badges: start -->

[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active) [![CRAN status](https://www.r-pkg.org/badges/version/rentrez)](https://CRAN.R-project.org/package=rentrez) [![CRAN checks](https://badges.cranchecks.info/worst/rentrez.svg)](https://cran.r-project.org/web/checks/check_results_rentrez.html) [![CRAN downloads](https://cranlogs.r-pkg.org/badges/last-month/rentrez)](https://CRAN.R-project.org/package=rentrez) [![R-universe](https://ropensci.r-universe.dev/badges/rentrez)](https://ropensci.r-universe.dev/rentrez) [![R-CMD-check](https://github.com/ropensci/rentrez/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ropensci/rentrez/actions/workflows/R-CMD-check.yaml) [![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.32420-1682D4)](https://doi.org/10.5281/zenodo.32420)

<!-- badges: end -->

`rentrez` provides functions that work with the [NCBI Eutils](https://www.ncbi.nlm.nih.gov/books/NBK25500/) API to search, download data from, and otherwise interact with NCBI databases.

## Install

`rentrez` is on CRAN, so you can get the latest stable release with `install.packages("rentrez")`. This repository will sometimes be a little ahead of the CRAN version, if you want the latest (and possibly greatest) version you can install the current github version using Hadley Wickham's [devtools](https://github.com/r-lib/devtools).

    library(devtools)
    install_github("ropensci/rentrez")

## The EUtils API

Each of the functions exported by `rentrez` is documented, and this README and the package vignette provide examples of how to use the functions together as part of a workflow. The API itself is [well-documented](https://www.ncbi.nlm.nih.gov/books/NBK25500/). Be sure to read the official documentation to get the most out of API. In particular, be aware of the NCBI's usage policies and try to limit very large requests to off peak (USA) times (`rentrez` takes care of limiting the number of requests per second, and setting the appropriate entrez tool name in each request).

Hopefully this README, and the package's vignette and in-line documentation, provide you with enough information to get started with `rentrez`. If you need more help, or if you discover a bug in `rentrez` please let us know, either through one of the [contact methods described here](https://ropensci.org/contact/), or [by filing an issue](https://github.com/ropensci/rentrez/issues)

## Examples

In many cases, doing something interesting with `EUtils` will take multiple calls. Here are a few examples of how the functions work together (check out the package vignette for others).

### Getting data from that great paper you've just read

Let's say I've just read a paper on the evolution of Hox genes, [Di-Poi *et al*. (2010)](https://doi.org/10.1038/nature08789), and I want to get the data required to replicate their results. First, I need the unique ID for this paper in pubmed (the PMID). Unfortunately, many journals don't give PMIDS for their papers, but we can use `entrez_search` to find the paper using the doi field:

``` r
library(rentrez)
hox_paper <- entrez_search(db="pubmed", term="10.1038/nature08789[doi]")
hox_paper$ids
```

    # [1] "20203609"

Now, what sorts of data are available from other NCBI database for this paper?

``` r
hox_data <- entrez_link(db="all", id=hox_paper$ids, dbfrom="pubmed")
hox_data
```

    # elink object with contents:
    #  $links: IDs for linked records from NCBI
    # 

In this case all the data is in the `links` element:

``` r
hox_data$links
```

    # elink result with information from 10 databases:
    #  [1] pubmed_nuccore             pubmed_protein            
    #  [3] pubmed_pubmed              pubmed_pubmed_alsoviewed  
    #  [5] pubmed_pubmed_citedin      pubmed_pubmed_combined    
    #  [7] pubmed_pubmed_five         pubmed_pubmed_refs        
    #  [9] pubmed_pubmed_reviews      pubmed_pubmed_reviews_five

Each of the character vectors in this object contain unique IDs for records in the named databases. These functions try to make the most useful bits of the returned files available to users, but they also return the original file in case you want to dive into the XML yourself.

In this case we'll get the protein sequences as fasta files, using ' `entrez_fetch`:

``` r
hox_proteins <- entrez_fetch(db="protein", id=hox_data$links$pubmed_protein, rettype="fasta")
cat(substr(hox_proteins, 1, 219))
```

    # >ADD54588.1 HOXA10, partial [Saiphos equalis]
    # MACSESPAANSFLVDSLISSASVRGEGGGGGGGGGGAGGGGGEGGGGGGGVYYPNNSSVYLPQTSELSYG
    # LPSYGLFPVLSKRNEGPSQSMVPASHTYMSGMEVWLDPPRSCRLEDPESPQATSCSFTPNIKEENSYCLY
    # DSDKGPKEATATDLSTFPRLTSEVCSMNNV

### Retrieving sequences for a particular organism

The katipo (*Latrodectus katipo*) is a widow spider found only in New Zealand. The `nuccore` database holds nucleotide sequence records from GenBank, RefSeq and other sources, and the `[Organism]` field finds the ones from the katipo:

``` r
katipo_search <- entrez_search(db="nuccore", term="Latrodectus katipo[Organism]")
katipo_search$count
```

    # [1] 92

`count` is the number of records that match the search. The `ids` element holds only the first 20 of them, because `retmax` is 20 by default. `entrez_summary()` returns one `esummary` record for each ID it is given:

``` r
katipo_summs <- entrez_summary(db="nuccore", id=katipo_search$ids[1:4])
katipo_summs
```

    # List of  4 esummary records. First record:
    # 
    #  $`3277378348`
    # esummary result with 25 items:
    #  [1] uid              term             caption          title           
    #  [5] extra            gi               createdate       updatedate      
    #  [9] taxid            slen             biomol           moltype         
    # [13] topology         sourcedb         projectid        subtype         
    # [17] subname          tech             geneticcode      organism        
    # [21] biosample        statistics       properties       oslt            
    # [25] accessionversion

`extract_from_esummary()` takes the same element from each record:

``` r
titles <- extract_from_esummary(katipo_summs, "title")
unname(titles)
```

    # [1] "Latrodectus katipo isolate 64K123, whole genome sequencing project"   
    # [2] "Latrodectus katipo isolate 64K123 chromosome 1, whole genome sequence"
    # [3] "Latrodectus katipo isolate 64K123 chromosome 2, whole genome sequence"
    # [4] "Latrodectus katipo isolate 64K123 chromosome 3, whole genome sequence"

Some of the katipo records hold the mitochondrial COI gene, the usual DNA barcode for animals. GenBank records use more than one name for this gene, so the search term lists COI, COX1 and CO1. With `retmax=100` the search returns up to 100 IDs, and `entrez_fetch()` downloads those records as FASTA text:

``` r
coi <- "(COI[Gene] OR COX1[Gene] OR CO1[Gene])"
katipo_coi <- entrez_search(db="nuccore",
                            term=paste("Latrodectus katipo[Organism] AND", coi),
                            retmax=100)
coi_fasta <- entrez_fetch(db="nuccore", id=katipo_coi$ids, rettype="fasta")
cat(substr(coi_fasta, 1, 300))
```

    # >EU305455.1 Latrodectus katipo voucher Lk20 cytochrome oxidase subunit 1 (COI) gene, partial cds; mitochondrial
    # TTTTGGGGCTTGGGCAGCTATAGTTGGGACAGCAATAAGAGTATTAATTCGTACTGAGTTAGGACAACCT
    # GGTAGATTATTAGGTGACGACCAGTTATATAATGTAATTGTAACAGGGCATGCTTTTGTTATAATTTTTT
    # TTATAGTAATGCCTATTTTGATTGGAGGGTTTGGGAACTGATTAGT

The result is plain text, so `write()` saves it as a FASTA file:

``` r
write(coi_fasta, "katipo_COI.fasta")
```

The same gene search over the whole genus shows how the katipo compares with the other widow spiders. With `retmax=1000` the search returns up to 1000 IDs, and the summary of each record gives its species name:

``` r
genus_coi <- entrez_search(db="nuccore",
                           term=paste("Latrodectus[Organism] AND", coi),
                           retmax=1000)
genus_coi$count
```

    # [1] 388

``` r
genus_summs <- entrez_summary(db="nuccore", id=genus_coi$ids)
species <- unlist(extract_from_esummary(genus_summs, "organism"))
head(sort(table(species), decreasing=TRUE))
```

    # species
    #      Latrodectus hesperus   Latrodectus geometricus        Latrodectus katipo 
    #                        83                        53                        36 
    #           Latrodectus sp. Latrodectus curacaviensis  Latrodectus occidentalis 
    #                        24                        21                        21

The figure below counts these records for each species. The ggplot2 code that draws it is in [README.Rmd](https://github.com/ropensci/rentrez/blob/master/README.Rmd).

<img src="man/figures/README-widow-coi-1.png" alt="Horizontal bar chart of the number of COI sequences in GenBank for each widow spider species, with the katipo bar in dark blue."  />

### web_history and big queries

The NCBI provides search history features, which can be useful for dealing with large lists of IDs or repeated searches.

As an example, imagine you wanted to learn something about all of the SNPs in the non-recombing portion of the Y chromsome in humans. You could first find these SNPs using `entrez_search`, using the "CHR" (chromosome) and "CPOS" (position in chromosome) to specify the region of interest. (The syntax for these search terms is described in the vignette and the documentation for `entrez_search`):

``` r
snp_search <- entrez_search(db="snp", 
                            term="(Y[CHR] AND Homo[ORGN]) NOT 10001:2781479[CPOS]")
snp_search
```

    # Entrez search result with 1787572 hits (object contains 20 IDs and no web_history object)
    #  Search term (as translated):  (Y[CHR] AND "Homo"[Organism]) NOT 10001[CHRPOS] :  ...

The search finds more than a million SNPs, so it's probably not a good idea to set `retmax` that high and just download all of those identifiers. Instead, we could store this list of IDs on the NCBI's server and refer to them in later calles to functions like `entrez_link` and `entrez_fetch` that accept a web history object.

``` r
snp_search <- entrez_search(db="snp", 
                            term="(Y[CHR] AND Homo[ORGN]) NOT 10001:2781479[CPOS]", 
                            use_history = TRUE)
snp_search
```

    # Entrez search result with 1787572 hits (object contains 20 IDs and a web_history object)
    #  Search term (as translated):  (Y[CHR] AND "Homo"[Organism]) NOT 10001[CHRPOS] :  ...

As you can see, the result of the search now includes a `web_history` object. We can use that object to refer to these IDs in later calls. Heree we will just fetch complete records of the first 5 SNPs.

``` r
recs <- entrez_fetch(db="snp", web_history=snp_search$web_history, retmax=5, rettype="xml", parsed=TRUE)
class(recs)
```

    # [1] "XMLInternalDocument" "XMLAbstractDocument"

The records come to us as parsed XML objects, which you could futher process with the `XML` library or write to disk for later use.

### Getting information about NCBI databases

Most of the examples above required some background information about what databases NCBI has to offer, and how they can be searched. `rentrez` provides a set of functions with names starting `entrez_db` that help you to discover this information in an interactive session.

First up, `entrez_dbs()` gives you a list of database names

``` r
entrez_dbs()
```

    #  [1] "pubmed"          "protein"         "nuccore"         "ipg"            
    #  [5] "nucleotide"      "structure"       "genome"          "gap"            
    #  [9] "grasp"           "annotinfo"       "assembly"        "bioproject"     
    # [13] "biosample"       "blastdbinfo"     "books"           "cdd"            
    # [17] "clinvar"         "dbvar"           "gene"            "gds"            
    # [21] "geoprofiles"     "medgen"          "mesh"            "nlmcatalog"     
    # [25] "omim"            "orgtrack"        "pmc"             "proteinclusters"
    # [29] "pcassay"         "protfam"         "pccompound"      "pcsubstance"    
    # [33] "seqannot"        "snp"             "sra"             "taxonomy"       
    # [37] "biocollections"  "gtr"

Some of the names are a little opaque, so you can get some more descriptive information about each with `entrez_db_summary()`

``` r
entrez_db_summary("cdd")
```

    #  DbName: cdd
    #  MenuName: Conserved Domains
    #  Description: Conserved Domain Database
    #  DbBuild: Build261211-1320.1
    #  Count: 76716
    #  LastUpdate: 2026/12/11 13:44

`entrez_db_searchable()` lets you discover the fields available for search terms for a given database. You get back a named-list, with names are fields. Each element has additional information about each named search field (you can also use `as.data.frame` to create a dataframe, with one search-field per row):

``` r
search_fields <- entrez_db_searchable("pmc")
search_fields$GRNT
```

    #  Name: GRNT
    #  FullName: Grants and Funding
    #  Description: NIH Grant Numbers
    #  TermCount: 
    #  IsDate: N
    #  IsNumerical: N
    #  SingleToken: Y
    #  Hierarchy: N
    #  IsHidden: N

Finally, `entrez_db_links` takes a database name, and returns a list of other NCBI databases which might contain linked-records.

``` r
entrez_db_links("omim")
```

    # Databases with linked records for database 'omim'
    #  [1] biosample   books       clinvar     dbvar       gene        geoprofiles
    #  [7] gtr         medgen      medgen      nuccore     omim        pcassay    
    # [13] pccompound  pcsubstance pmc         protein     pubmed      structure

### Trendy topics in genetics

`entrez_search()` can also count PubMed papers by year. The `mindate` and `maxdate` arguments limit a search to a range of dates, `datetype="pdat"` uses the publication date, and `retmax=0` returns the count with no IDs. This function counts the papers that match a term in each of several years:

``` r
papers_by_year <- function(years, search_term) {
  sapply(years, function(y) {
    entrez_search(db="pubmed", term=search_term, mindate=y, maxdate=y,
                  datetype="pdat", retmax=0)$count
  })
}
```

A search with an empty term counts every paper from a year. Each omics word carries the `[tiab]` tag, which limits it to the title, abstract and author keywords. Without a tag, PubMed matches a word against a translation table that includes MeSH terms, so the count would include papers that do not use the word. These searches send 288 requests, so run your own version outside peak hours in the USA:

``` r
years <- 1990:2025
total_papers <- papers_by_year(years, "")
omics <- c("genomic", "epigenomic", "metagenomic", "proteomic",
           "transcriptomic", "pharmacogenomic", "connectomic")
trend_data <- sapply(omics, function(t) papers_by_year(years, paste0(t, "[tiab]")))
trend_props <- trend_data / total_papers
```

`trend_props` has one row for each year and one column for each word. The figure below plots each word on a log scale from the first year with at least 5 papers, and its ggplot2 code is in [README.Rmd](https://github.com/ropensci/rentrez/blob/master/README.Rmd).

<img src="man/figures/README-omics-trend-1.png" alt="Line chart of the share of PubMed papers from 1990 to 2025 that use each of seven omics words, on a log scale."  />

Please note that this package is released with a [Contributor Code of Conduct](https://ropensci.org/code-of-conduct/). By contributing to this project, you agree to abide by its terms.

------------------------------------------------------------------------

[![](https://ropensci.org/public_images/github_footer.png)](https://ropensci.org/)
