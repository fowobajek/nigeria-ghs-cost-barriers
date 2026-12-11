# Cost as a reason for nonconsultation

Standalone F06 implementation v0.4 for SAP v0.3, Nigeria General Household Survey Panel Wave 5 (2023–24), public use release v03. Obtain the SPSS files separately under the [World Bank Microdata Library terms](https://microdata.worldbank.org/catalog/6410). No survey data or study estimates are distributed here.

## Reproduction

The analysis uses R with haven and survey. The figure uses base R. Test the analysis on fictional records before using the authorised release. Run from this directory, replacing the example paths with local paths. Both output folders must be new and outside the repository.

```sh
shasum -a 256 -c SHA256SUMS
Rscript F06.R --self-test
Rscript F06.R --run /path/to/spss /private/path/results
Rscript F06_Figure_1.R /private/path/results /private/path/display
```

The last command constructs a display CSV and a vector PDF from completed outputs. A reviewed F06_Aggregate.csv can replace the input directory for figure reproduction. Treat all outputs as private. Review small cells and overlapping margins before sharing any tables. Never commit data, logs, participant keys, estimates, figures or manuscripts.

## Interpretation

The primary measure is the weighted proportion of ill or injured members who reported cost as a reason for consulting nobody about their leading condition. The secondary residence comparison uses that same denominator within each sector. The difference is urban minus rural in percentage points, with the full stratified design retained for the joint Taylor variance. The intervals for the two proportions use the logit scale.

## Correction to the original implementation

The original roster join omitted residence. Version 0.4 obtains sector from the post-planting household cover by hhid, checks it against the health file and verifies that the two domains partition all eligible members and events. The fixture has no roster sector and deliberately changes source row order. The display script rejects legacy empty residence rows. Figure 1 still describes reasons for nonconsultation. The residence comparison is in the aggregate CSV.

## Audit checks

The public analysis script omits the fixed numeric targets used for private denominator checks. It computes the observed counts and retains the original derivations and estimation code. The audited column is therefore empty. Confirm the release and inspect the observed counts locally.
