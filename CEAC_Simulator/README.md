# Trial-based cost-effectiveness simulator — version 1.3

An English-language teaching app based on Tobias Niedermaier's original 2025 Shiny simulator. This is a standalone statistical redesign, not an update to an existing shinyapps.io deployment.

## Run locally

Requires R 3.6 or newer (a current R version is recommended) and the `shiny` package. No `shinyjs`, external datasets, or external services are required.

```r
install.packages("shiny")  # only if not already installed
shiny::runApp("path/to/ceac_simulator")
```

Alternatively, open `app.R` in RStudio and click **Run App**. The app starts with two identically parameterized strategies. Edit settings and click **Run simulation** to apply them. Changing WTP does not resimulate data. A fresh seed is used by default; enable **Use fixed random seed** to reproduce a particular draw. The seed used for every run appears above the results and is included in the exported settings. To deploy to a new shinyapps.io account, deploy the folder containing `app.R` from RStudio or with `rsconnect::deployApp()` after configuring the new account.

## Changes in version 1.3

- Removed the non-monotonic CEAC scenario from the guided examples (nine scenarios remain). The underlying INMB-based computation is unchanged; unusual curve shapes remain possible for freely chosen inputs. The former scenario is retained only as an internal statistical regression test.
- Renamed the learner-facing decision-curve headings to acceptability curves and added a short distinction between acceptability proportions and the expected-net-benefit decision rule.

## Changes in version 1.2

- **Random seed is optional.** By default each run generates a new seed, producing new simulated observations. Enable the fixed-seed checkbox and enter an integer from 0 to 2,147,483,647 to reproduce a run. Negative values are clamped to zero, oversized values to the maximum, and fractional values are rounded down when committed. A blank/invalid fixed seed is reset to 1234 by the server. Every actual seed is recorded in the results and the settings CSV, including in fresh-draw mode.
- **Linked CE plane and decision curve.** Both plots are shown side by side on wide screens, and stacked on narrow screens. A single WTP slider moves the line, updates point classification, and marks the exact selected WTP on both strategy curves. Numerical fractions below the plots use all replicates. The main curve is cached by simulation snapshot and axis range; moving the slider does not regenerate patients or recompute the full curve.
- **Adaptive WTP axis (default).** A positive finite decision-switch threshold occurs when incremental costs and QALYs have the same nonzero sign. If such thresholds occur in at least 1% of replicates, the display upper limit is a rounded-up value based on 110% of their 95th percentile. Otherwise a robust cost/effect scale (twice the ratio of median absolute differences) or a fallback of EUR 1,000 is used. This is a display heuristic, not a confidence limit or a decision rule; some tail transitions may fall outside the default view. Toggle off automatic scaling to enter a manual upper limit. The current WTP is preserved when it fits the new range, otherwise it moves to approximately the midpoint. The slider step adapts to the range.
- **Readable numeric precision.** The interval table uses four decimals for incremental QALYs, zero for incremental costs, and two for INMB. The overview also displays incremental costs as whole euros. Calculations and CSV exports retain their underlying numeric precision.

## Changes in version 1.1

- Progress updates after each simulation/resampling chunk, weighted by approximate computational work in each arm, with the completed replicate count. This is a work-completion indicator, not a wall-clock estimate; rendering may continue after simulation.
- Replicate-mean histograms now use solid blue bars, a high-contrast reference line, and their own x-axis by default. Select **Use shared x-axis within each strategy** for direct comparison of dispersion with individual outcomes. Exact sampling densities are overlaid where available; y-axis limits include both the histogram and the curve.
- In Beta mode the mean is constrained to [0,1] and the maximum SD is dynamically limited to the largest hundredth strictly below sqrt(mean * (1-mean)). Out-of-range entries are corrected on commit (e.g. mean 0.60, SD 0.50 becomes 0.48). A constant effect has zero correlation. Returning to Normal removes the Beta bounds but does not restore previously adjusted values. The effective inputs are also constrained in the server; direct calls to the statistical engine still reject invalid settings. Other input validation remains in place.

## Learning objectives

- Distinguish repeated sampling from nonparametric bootstrap uncertainty conditional on an observed trial.
- Contrast individual outcome distributions with the sampling distribution of their means.
- Understand dominance, ICERs, incremental net monetary benefit (INMB), and acceptability curves.
- Explore the effects of sample size, skewness, dependence, and willingness to pay (WTP).

## Statistical design

Two independent randomized arms; independent patient pairs within each arm. Effects are Normal or Beta, costs Gamma or constant. A Gaussian copula permits within-patient dependence. Its latent correlation is not generally the Pearson correlation. The diagnostics report the corresponding simulated or observed patient correlation. Independent Normal/Gamma sampling distributions are generated exactly; other cases use patient-level simulation. In bootstrap mode one trial is generated, and paired observations are resampled within each arm. The same seed and patient parameters reproduce the observed trial even when the number of bootstrap replicates changes.

The decision rule is `WTP * (effect2 - effect1) - (cost2 - cost1) > 0`. Numerical roundoff at zero is treated as a tie. Both strategies' proportions and ties are reported. No ICER ratios are used for decisions. Repeated-trial proportions are decision frequencies under a known data-generating process, not posterior probabilities. Bootstrap proportions are conventional bootstrap acceptability measures. Percentile intervals are descriptive; coverage is not guaranteed. No PSA, covariate adjustment, censoring, missingness, or clustering is modeled.

Defaults: 200 patients per arm, 10,000 replicates, fresh random seed (1234 is the initial optional fixed seed), mean QALYs 0.5 and SD 0.15, mean cost EUR 500 and SD EUR 500. The effect SD was reduced from the old default 0.5 to make implausible Normal tails less frequent. Use Beta for strictly bounded outcomes when appropriate. The WTP range is automatic by default and manually configurable up to EUR 100,000,000/QALY; it is not an official decision threshold. The app limits patient-level work to 20 million draws or bootstrap indices and imposes numerical safety bounds.

## Automated tests

From the app folder, run in a terminal (not at the R prompt):

```sh
Rscript app.R --test
```

The 16 test groups use base R only and cover the four quadrants, WTP=0 and large WTP, ties, Gamma/Beta moments, identical strategies, standard-error scaling, dominance, threshold crossing, paired copula draws, within-arm bootstrap, preservation of the observed trial across bootstrap counts, non-monotone curves (internal regression test only), reproducibility, invalid input rejection, monotone work-progress callbacks, the reported Beta scenario, dynamic Beta input bounds, fresh-seed generation and replay, seed normalization, adaptive WTP scaling, and the exact selected WTP point.

**Validation status:** independent Python/SciPy numerical checks and static source checks were performed (see `VALIDATION.txt`). R could not be installed in the build environment. The R self-tests and actual Shiny browser runtime have not been executed. Run the tests and open the app in RStudio before teaching or deployment.

## Files

- `app.R` — self-contained Shiny app and base-R test suite
- `README.md` — setup and methods
- `VALIDATION.txt` — independent reference check results and limitations
