# Retrieve updated cellxgene database metadata

Retrieve updated cellxgene database metadata

## Usage

``` r
db(overwrite = .db_online() && .db_first())
```

## Arguments

- overwrite:

  logical(1) indicating whether the database of collections should be
  updated from the internet (the default, when internet is available
  and, in an interactive session, the user requests the update), or read
  from disk (assuming previous successful access to the internet).
  `overwrite = FALSE` might be useful for reproducibility, testing, or
  when working in an environment with restricted internet access.

## Value

`db()` returns an object of class 'cellxgene_db', summarizing available
collections, datasets, and files.

## Details

The database is retrieved from the cellxgene data portal web site.
'collections' metadata are retrieved on each call; metadata on each
collection is cached locally for re-use.

## Examples

``` r
db()
#> Collections ■■                                 3% | ETA: 34s
#> Collections ■■■■                              10% | ETA: 32s
#> Collections ■■■■■■■                           20% | ETA: 26s
#> Collections ■■■■■■■■■■                        29% | ETA: 24s
#> Collections ■■■■■■■■■■■■                      37% | ETA: 22s
#> Collections ■■■■■■■■■■■■■■                    43% | ETA: 20s
#> Collections ■■■■■■■■■■■■■■■■                  51% | ETA: 18s
#> Collections ■■■■■■■■■■■■■■■■■■■               59% | ETA: 15s
#> Collections ■■■■■■■■■■■■■■■■■■■■■             68% | ETA: 11s
#> Collections ■■■■■■■■■■■■■■■■■■■■■■■■■         79% | ETA:  7s
#> Collections ■■■■■■■■■■■■■■■■■■■■■■■■■■■■      89% | ETA:  4s
#> Collections ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■   99% | ETA:  0s
#> Collections ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
#> cellxgene_db
#> number of collections(): 382
#> number of datasets(): 2198
#> number of files(): 2238
```
