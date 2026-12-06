# Food Product Validation Dashboard

This Shiny app helps a reviewer work through unvalidated food products and inspect possible matches in two separate workbooks. It is a decision aid: a person reviews the evidence and records each decision. Similarity scores rank candidates; they are not probabilities of identity.

## Start here

1. Open `DataVisualisation.Rproj` in RStudio, or open this folder in RStudio.
2. Open `app.R` and select **Run App**.

The app loads `text_food.xlsx` and `numeric_food.xlsx` from this folder (or their `.rds` caches, if present). The two datasets stay separate. If required packages are missing, install them with the code below before starting the app. Online nutrition lookup needs internet access.

## Reviewer workflow

1. Choose **Text dataset** or **Numerical dataset** on Overview.
2. Select **Start validating**. In Validate, choose a pending product and review the ranked candidates and comparison evidence.
3. Select a candidate to open the comparison, then choose **Continue to decision**. If none looks right, choose **None looks right — continue as new**. Earlier steps stay available in collapsed panels while you decide.
4. Choose **Identical duplicate**, **Similar but distinct**, or **Genuinely new product**, then confirm. The app records the decision and opens the next undecided item.
5. For a new product, look up or enter nutrition values for dietitian review. Lookup results are suggestions and do not validate or update the source workbook.
6. Use **Threshold** to see how the cutoff changes candidate workload. The curve bend is only a workload summary. It is not a recommended cutoff or a measure of accuracy.
7. Use **Quality** to inspect missing data and text encoding issues.

## Saved decisions

Confirmed decisions are stored in `review_log.csv` beside the app and loaded on the next launch. The log includes the record key, candidate, disposition, category, note, lookup reference, and proposed nutrition summary. It is separate from the source workbooks; the app does not edit those workbooks. Keep the CSV with the project if you want to retain the review history. The log is local to this copy of the app and is not a shared multi-user database. Record keys are based on workbook row order, so keep the same workbook ordering while using this log; if you replace or reorder a workbook, archive or remove the old log before continuing reviews.

Batch fix fills reversible repairs automatically and lets you edit the **After** value for unresolved or incorrect suggestions. It repairs encoding; it does not translate. Review suggested Cyrillic or other valid-language text and keep it if it is correct. Applied text corrections are held in memory and last only until the app process stops. They do not change the source workbook or the `.rds` cache.

## Matching and evaluation limits

- Text candidate scores combine name similarity, brand similarity, and category agreement. Barcode evidence is shown separately. Inspect the field evidence before deciding.
- Numerical candidate scores compare energy, protein, fat, carbohydrates, sugar, and salt. The workbook does not specify their units or measurement basis, so numeric scores are exploratory until those details are confirmed. Missing measurements are excluded from the distance calculation rather than filled with zero.
- The threshold view reports the average number of candidates surfaced per pending item. In the text case it also shows how many pending items with a barcode matching a validated row are surfaced. This barcode check is incomplete: a different barcode does not prove a different product, and these labels do not establish overall precision or recall.
- The numerical workbook has no reviewed match labels. Neither case currently has a representative manually reviewed sample of both matches and non-matches. Therefore the dashboard cannot estimate real-world match accuracy. Build and review such a sample before using threshold evaluation to compare false matches and missed matches.
- Nutrition lookup is a proposal for a dietitian. Verify the product identity, values, units, and source before using them.

## Packages

Install these packages in R if they are not already available:

```r
install.packages(c(
  "shiny", "bslib", "DT", "plotly", "ggplot2", "dplyr", "tidyr",
  "stringdist", "httr", "jsonlite", "readxl", "cicerone"
))
```

`readxl` is needed when the `.rds` caches are absent. `cicerone` provides the guided tour.
