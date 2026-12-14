## R CMD check results

0 errors | 0 warnings | 2 notes

* checking CRAN incoming feasibility ... [18s] NOTE
  Maintainer: 'Nathaniel E. D. Morley <nathaniel.morley2000@gmail.com>'
  
  Version contains large components (1.0.2.9000)
  
  Size of tarball: 6193320 bytes
  
  Because this package is a `shiny` application, there are CSV files in tests/testthat/testdata/
  that simulate the kinds of data the application will handle in the unit tests. There are
  also PNGs in vignettes/Figures that show users how to interact with the dashboard. Removing either
  would make the package less reliable for users.
  

* checking dependencies in R code ... NOTE
  Namespaces in Imports field not imported from:
    'rnaturalearth' 'rnaturalearthdata'
    All declared Imports should be used.

    A function from 'rnaturalearth' is used on line 100 of R/DataOrganization.R and must have
    been missed by the check. 'rnaturalearthdata' is a helper package for 'rnaturalearth'.
    


## revdepcheck results

There are currently no reverse dependencies for this package.
