<!-- badges: start -->
  [![R-CMD-check](https://github.com/deepchocolate/rqcr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/deepchocolate/rqcr/actions/workflows/R-CMD-check.yaml)
  [![codecov](https://codecov.io/gh/deepchocolate/rqcr/graph/badge.svg?token=V5UV9G9WDE)](https://codecov.io/gh/deepchocolate/rqcr)
  [![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.22916814-blue)](https://doi.org/10.5281/zenodo.22916814)
<!-- badges: end -->


# RQCR: Register Quality-Control in R
An R-package with utilities to simplify the processing of data in register data.

While development focuses on Norwegian registers, applications likely extend to 
registers in other countries and similar data structures.

NOTE: 

## Installation

Get latest version from github:
```R
devtools::install_github('https://github.com/deepchocolate/rqcr')
```

Download a release and issue the following in R:
```R
install.packages(pkgs='path/rqcr_vX.Y.Z.tar.gz')
```

### Dependencies
Some functionality depend on R-packages `rio` and `getStatisticsFHI`. `getStatisticsFHI`
and `rio` dependencies are not installed by default. Consult [https://github.com/deepchocolate/get-statistics-fhi](getStatisticsFHI)
github page and `rio::install_formats` for more information.

## Usage
Much of the functionality relies on configuring key columns such as dates and identifiers correctly. This can either be done
through a configuration file (yaml format) or. The example below illustrates the behavior using the function `getDrugIndications`.

```R
dta <- drugRegister(dta)
dta <- setColumn(dta, 'individual', 'id')
dta <- setColumn(dta, 'dispensation_date', 'date')
```
`dta` above is a data.frame or similar. Passing it through `drugRegister()` assigns an attribute of the type of data.
`registerType()` can be used to retrieve the type. `setColumn` tells RQCR what names of key columns have been assigned.
Patient data is treated similarly, but as long as the column name for the individual identifier it is not necessary to
assign this variable again.

```R
dtaPat <- patientRegister(dtaPat)
dta <- setColumn(dtaPat, 'date', 'date')
```
`getDrugIndications` can now be executed. See the function documentation for further details.
```R
dta <- getDrugIndications(dta, dtaPat, impute=10)
```
Note that class assignment with `drugRegister()` or `patientRegister` does not interfere with other functionality in R, these
objects can be treated like regular `data.frame`, `data.table`, and other objects.
