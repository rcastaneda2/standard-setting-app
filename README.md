# Standard Setting

A [shinydashboard](https://rstudio.github.io/shinydashboard/) app for computing and evaluating cut scores on tests. It runs as an ordinary Shiny app or entirely in the browser with [shinylive](https://posit-dev.github.io/r-shinylive/) (no server needed).

## One or several cuts

**Start here** asks whether you need a single cut score or multiple cut scores, and explains when each is the right choice. The answer decides the pages and settings in the sidebar. You can write down the reason for the choice, and the report prints it.

| | Single cut score | Multiple cut scores |
|---|---|---|
| Use it for | One decision, such as pass or fail | Ordered performance levels, such as Basic, Proficient and Advanced |
| Angoff | Modified | Modified, yes/no and extended |
| Bookmark, Hofstee, Beuk, contrasting groups, borderline group | Yes | Yes, for every cut |
| Order & distance of cuts | | Precision of the distance between neighbouring cuts, and judgments that reverse the levels |
| Impact | Pass rate | Percentage of examinees in each level |
| Panelist agreement, diagnostics, round-to-round change, CSV and HTML report | Yes | Yes |

## Calculations

Every cut score, standard error and diagnostic comes from the [standardsetting](https://github.com/rcastaneda2/standardsetting) R package. The app only reads the data and displays the results.

## Your data

Demo data in `data/` are **synthetic** (see `data-raw/`). Upload CSVs on the **Data** page, where you can also download templates and the full demo data as a ZIP file. Item parameters and examinee scores are optional.

**Single cut score**

* **Angoff ratings**: `Item` column, then one column per panelist. Values are 0–1 or 0–100. Round 1 and round 2 are separate files.
* **Item parameters**: `Item, a, b, c` for the 3PL with D = 1.7.
* **Examinee scores**: `Score` and optionally `Group` = `Master` / `Nonmaster` / `Borderline`.

**Multiple cut scores**

* **Angoff ratings**: one file with `cut` and `item`, an optional `round`, then one column per panelist. Long files with `cut, item, panelist, rating` also work. Cut names must match the levels named on Start here.
* **Item parameters**: `item, a, b, c`, or `b1, b2 ...` with `model` for polytomous items. A `max_points` column is needed for items worth more than one point.
* **Examinee scores**: `score`, optionally `level` (the judged performance level) and `borderline` (the name of the cut the examinee sits on).

## Run locally

```r
install.packages(c("shiny", "shinydashboard", "DT", "remotes"))
remotes::install_github("rcastaneda2/standardsetting")
shiny::runApp()
```

Tests: `Rscript tests/test_single.R` checks the single-cut results against the numbers from before the package was used, and `Rscript tests/test_multiple.R` checks the multiple-cut pages against direct calls to the package.

## Publish

The live site is the `gh-pages` branch, built with `tools/publish.R` (shinylive export, then push). The script puts the installed copy of the standardsetting package inside the site, because the browser cannot install it from GitHub. To automate it instead, copy `tools/deploy-pages-workflow.yml` to `.github/workflows/` (pushing it needs a token with the `workflow` scope: `gh auth refresh -s workflow`) and set Pages to deploy from GitHub Actions.

## Recommendations from the standard-setting literature

What the app now does, and what to do in the process around it.

1. **Report the standard error of the cut, not just the cut.** The SE (SD of panelist cuts / √J) and a t-based 95% interval are shown (Hambleton & Pitoniak, 2006). For a fixed form this equals the G-theory error with items fixed; the app also reports the larger items-random SE of Brennan & Lockwood (1980) for cuts meant to carry over to other forms. Compare it with the conditional SEM at the cut; the policy body should see both sources of error.
2. **Use more than one round, with feedback in between.** Normative feedback (where each panelist sits relative to the panel), discussion of the items with the most disagreement, and impact data before the final round are standard practice; panelists converge across rounds (Cizek & Bunch, 2007; Hurtz & Auerbach, 2003). The Items, Panelists, Rounds and Impact tabs produce that feedback.
3. **Check panelist consistency rather than silently dropping panelists.** Ratings that do not track item difficulty signal intrajudge inconsistency (van der Linden, 1982). The app reports an index after his, which compares ratings with the item parameters, flags panelists for discussion and lets you run a sensitivity analysis by excluding them; report any exclusion.
4. **State the rounding rule in advance.** Rounding up, down or to the nearest point changes the pass rate; pick a rule and document it.
5. **Triangulate.** Compare test-centred (Angoff, Bookmark), compromise (Hofstee, Beuk) and examinee-centred methods. Disagreement between methods is itself evidence about the standard (Hambleton & Pitoniak, 2006).
6. **Collect validity evidence for the whole process** (Kane, 1994; AERA, APA & NCME, 2014, Standards 5.21–5.23): procedural (panel selection, training, performance level descriptors, panelist evaluation surveys), internal (SE, agreement, consistency across rounds) and external (agreement with other methods or criteria).
7. **Possible next additions:** Ebel and Nedelsky ratings, and a panelist evaluation survey page.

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
* Lord, F. M. (1980). *Applications of item response theory to practical testing problems.* Erlbaum.
* Mitzel, H. C., Lewis, D. M., Patz, R. J., & Green, D. R. (2001). The Bookmark procedure: Psychological perspectives. In G. J. Cizek (Ed.), *Setting performance standards: Concepts, methods, and perspectives* (pp. 249–281). Erlbaum.
* Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. *Psychological Bulletin, 86*(2), 420–428.
* van der Linden, W. J. (1982). A latent trait method for determining intrajudge inconsistency in the Angoff and Nedelsky techniques of standard setting. *Journal of Educational Measurement, 19*(4), 295–308.
