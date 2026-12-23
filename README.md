# School Common Data Set

An R package to collect, process, and work with school Common Data Set (CDS) data,
as defined by the [Common Data Set Initiative](https://commondataset.org/).

## Data

The current version of the extract dataset is available at [docs/cds_data.csv](docs/cds_data.csv),
and a version is included in the package as `cds_data`.

## Installation

Download R from [r-project.org](https://www.r-project.org), then install the package from an R console:

```R
# install.packages("remotes")
remotes::install_github("DISSC-yale/schoolCDS")
```

And load the package:

```R
library(schoolCDS)
```

## Sources

Schools are listed in [reports/sources.csv](reports/sources.csv), with a link to the page (or pages, in separate rows)
where each publishes its reports. If a page lists the reports of multiple campuses, `filter` is a regular expression
that a school's links must match. Schools that publish reports which could not be collected are in
[reports/sources_unavailable.csv](reports/sources_unavailable.csv).

The [process.R](process.R) script collects any new reports from these pages, then processes all reports.
It uses the installed version of the package, so reinstall the package after making changes to it.

Reports can be PDF or Excel files. Some PDF files have no text, or have text that is missing characters; these
need Optical Character Recognition to be processed.

## Alternate OCR Method

The [process_mistral.py](process_mistral.py) script uses the [Mistral API](https://docs.mistral.ai/api/#tag/ocr)
to extract text from the PDF reports, and save results to [reports/mistral](reports/mistral/):

```sh
python process_mistral.py
```

These are used as an alternate version of each report: values come from the text of the PDFs, unless an
item is missing from that text, or its totals only match their parts in the Mistral version. This can also
be done for individual reports:

```R
report <- cds_process_report(
  "Yale University", "reports/text/Yale University/cds2008_2009_1.txt",
  alternate = "reports/mistral/Yale University/cds2008_2009_1.json"
)

# totals that do not match their parts, which may be worth checking
report$locations$H$items$H1$mismatched
```
