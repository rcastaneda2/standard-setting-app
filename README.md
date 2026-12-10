# Standard Setting Studio

A [shinydashboard](https://rstudio.github.io/shinydashboard/) app for computing and evaluating cut scores on tests. It runs as an ordinary Shiny app or entirely in the browser with [shinylive](https://posit-dev.github.io/r-shinylive/) (no server needed).

## Methods

| Page | Method | What it reports |
|---|---|---|
| Angoff | Modified Angoff (Angoff, 1971) | Panel cut, SE of the cut, 95% interval, cut on the IRT θ scale, conditional SEM at the cut, ICC(2,1) and ICC(2,k), G-theory variance components, items and panelists to discuss, round 1 → round 2 change, impact |
| Bookmark | Bookmark / ordered item booklet (Lewis, Mitzel & Green, 1996) | Booklet ordered by RP location (RP67 by default; Huynh, 2006), panel cut θ, expected raw score, impact |
| Compromise | Hofstee (1983), Beuk (1984) | Compromise cut and the failure or pass rate it implies |
| Examinee-centred | Contrasting groups, borderline group (Livingston & Zieky, 1982) | Misclassification-minimising cut (with adjustable cost of false passes), logistic P = .50 cut, borderline median |
| Summary | All of the above | Side-by-side table, cuts on the score distribution, CSV and HTML report downloads |

Demo data in `data/` are **synthetic** (see `data-raw/make_sample_data.R`).

## Your data

Upload CSVs on the **Data** page (templates are downloadable there):

* **Angoff ratings**: `Item` column, then one column per panelist. Values are 0–1 or 0–100. Round 1 and round 2 are separate files.
* **Item parameters** (optional; needed for Bookmark and the θ-scale results): `Item, a, b, c` for the 3PL with D = 1.7, in the same item order as the ratings.
* **Examinee scores** (optional; needed for impact, Hofstee, Beuk and examinee-centred methods): `Score` and optionally `Group` = `Master` / `Nonmaster` / `Borderline`.

## Run locally

```r
install.packages(c("shiny", "shinydashboard", "DT"))
shiny::runApp()
```

Tests for the calculations: `Rscript tests/test_standard_setting.R` (checks the ICC against Shrout & Fleiss, 1979, Table 2, among others).

## Publish

The live site is the `gh-pages` branch, built with `tools/publish.R` (shinylive export, then push). To automate it instead, copy `tools/deploy-pages-workflow.yml` to `.github/workflows/` (pushing it needs a token with the `workflow` scope: `gh auth refresh -s workflow`) and set Pages to deploy from GitHub Actions.

## What changed from the 2023 version

The 2023 app was an unfinished prototype. Bugs fixed in the rewrite:

* `server.R` overwrote the loaded `ratings` data with a `reactiveVal` that referred to itself, so the table never had data.
* `c(input$score1, input$score2, ..., input$score10)` used a literal `...`, which errors; the add-panelist form had three hard-coded inputs for a 30-item test. It now builds one input per item.
* `ratings()[[name]] <- x` cannot assign into a `reactiveVal`.
* The dark-mode code used `toggleSwitch`, which does not exist, wrote to `session$darkmode`, which is read-only, and built style tags that were never rendered.
* Data were read with a Windows-only path (`data\\rater_data.rds`); dependencies on `dplyr`, `shinyjs` and `shinyWidgets` were loaded but unused.

## Recommendations from the standard-setting literature

What the app now does, and what to do in the process around it.

1. **Report the standard error of the cut, not just the cut.** The SE (SD of panelist cuts / √J) and a G-theory estimate are shown, with a ±2 SE band (Hambleton & Pitoniak, 2006; Brennan & Lockwood, 1980). Compare it with the conditional SEM at the cut; the policy body should see both sources of error.
2. **Use more than one round, with feedback in between.** Normative feedback (where each panelist sits relative to the panel), discussion of the items with the most disagreement, and impact data before the final round are standard practice; panelists converge across rounds (Cizek & Bunch, 2007; Hurtz & Auerbach, 2003). The Items, Panelists, Rounds and Impact tabs produce that feedback.
3. **Check panelist consistency rather than silently dropping panelists.** Ratings that do not track item difficulty signal intrajudge inconsistency (van der Linden, 1982). The app flags panelists for discussion and lets you run a sensitivity analysis by excluding them; report any exclusion.
4. **State the rounding rule in advance.** Rounding up, down or to the nearest point changes the pass rate; pick a rule and document it.
5. **Triangulate.** Compare test-centred (Angoff, Bookmark), compromise (Hofstee, Beuk) and examinee-centred methods. Disagreement between methods is itself evidence about the standard (Hambleton & Pitoniak, 2006).
6. **Collect validity evidence for the whole process** (Kane, 1994; AERA, APA & NCME, 2014, Standards 5.21–5.23): procedural (panel selection, training, performance level descriptors, panelist evaluation surveys), internal (SE, agreement, consistency across rounds) and external (agreement with other methods or criteria).
7. **Possible next additions:** Ebel and Nedelsky ratings, the Yes/No variant of Angoff (Impara & Plake, 1997), multiple cut scores (several performance levels), and a panelist evaluation survey page.

## References

* American Educational Research Association, American Psychological Association, & National Council on Measurement in Education. (2014). *Standards for educational and psychological testing.* AERA.
* Angoff, W. H. (1971). Scales, norms, and equivalent scores. In R. L. Thorndike (Ed.), *Educational measurement* (2nd ed., pp. 508–600). American Council on Education.
* Beuk, C. H. (1984). A method for reaching a compromise between absolute and relative standards in examinations. *Journal of Educational Measurement, 21*(2), 147–152.
* Brennan, R. L., & Lockwood, R. E. (1980). A comparison of the Nedelsky and Angoff cutting score procedures using generalizability theory. *Applied Psychological Measurement, 4*(2), 219–240.
* Cizek, G. J. (Ed.). (2012). *Setting performance standards: Foundations, methods, and innovations* (2nd ed.). Routledge.
* Cizek, G. J., & Bunch, M. B. (2007). *Standard setting: A guide to establishing and evaluating performance standards on tests.* Sage.
* Hambleton, R. K., & Pitoniak, M. J. (2006). Setting performance standards. In R. L. Brennan (Ed.), *Educational measurement* (4th ed., pp. 433–470). American Council on Education/Praeger.
* Hofstee, W. K. B. (1983). The case for compromise in educational selection and grading. In S. B. Anderson & J. S. Helmick (Eds.), *On educational testing* (pp. 109–127). Jossey-Bass.
* Hurtz, G. M., & Auerbach, M. A. (2003). A meta-analysis of the effects of modifications to the Angoff method on cutoff scores and judgment consensus. *Educational and Psychological Measurement, 63*(4), 584–601.
* Huynh, H. (2006). A clarification on the response probability criterion RP67 for standard settings based on bookmark and item mapping. *Educational Measurement: Issues and Practice, 25*(2), 19–20.
* Impara, J. C., & Plake, B. S. (1997). Standard setting: An alternative approach. *Journal of Educational Measurement, 34*(4), 353–366.
* Kane, M. (1994). Validating the performance standards associated with passing scores. *Review of Educational Research, 64*(3), 425–461.
* Lewis, D. M., Mitzel, H. C., & Green, D. R. (1996, June). *Standard setting: A bookmark approach.* Symposium presented at the CCSSO National Conference on Large-Scale Assessment, Phoenix, AZ.
* Livingston, S. A., & Zieky, M. J. (1982). *Passing scores: A manual for setting standards of performance on educational and occupational tests.* Educational Testing Service.
* Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. *Psychological Bulletin, 86*(2), 420–428.
* van der Linden, W. J. (1982). A latent trait method for determining intrajudge inconsistency in the Angoff and Nedelsky techniques of standard setting. *Journal of Educational Measurement, 19*(4), 295–308.
