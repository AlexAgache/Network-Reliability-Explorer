# Network Reliability Explorer 1.0.0

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25518946.svg)](https://doi.org/10.5281/zenodo.25518946)

**How sensitive is your network to assumptions about measurement reliability?**

Open the Network Reliability Explorer in your browser to work through four examples. Start with **Memory** and **Reading**. Keep their reliabilities at .80 and .90 and change the assumed reliability of **Vocabulary** from .70 to .85. The partial correlation changes from zero to about +.11.

**[Download the User Guide (PDF)](docs/User-Guide.pdf)** or [read the text version](User-Guide.md).

The Explorer uses netRel 0.9.0. The sample and observed correlations stay fixed while you vary the reliability assumptions. The examples-only browser configuration disables data import. To analyze your own data, [run the Explorer locally](#local-installation). The [R examples](docs/R-examples.md) show how to reproduce results and import fitted networks.

## Three phases of the analysis

1. **Measurement assumptions.** Choose scores and substantively credible reliabilities (Step 1). Check compatibility with the sample (Step 2). Independent measurement errors are the default. In Step 3, consider possible sources of shared measurement error. Compare an alternative model if the measurement process supports it.
2. **Network estimates.** Compare weights at particular settings (Step 4) and assess the ranges (Step 5). In R, resample participants for edge-weight accuracy at a stated setting with `netrel_boot()` (Step 6) and assess centrality stability with `netrel_stability()` (Step 7).
3. **Reporting.** Save the relevant settings and report the scope of each conclusion (Step 8). The Explorer holds the correlations fixed. Bootstrap intervals require participant data.

## Choose a view

| Example | Analytic sample used for the network | Items | Possible pairs |
|---|---|---:|---:|
| Figure 1 | Supplied correlation matrix, sample size unknown | 3 | 3 |
| BFI, Application A | *N* = 2,694 | 5 | 10 |
| BFI, Application B | Network subsample, *n* = 300 | 25 | 300 |
| SPI | *N* = 4,000 | 35 | 595 |

Application B uses the original item coding and seed 2025. Of the *N* = 2,436 complete records, the calibration subsample contains *n* = 2,136. Only the network subsample enters the displayed matrix.

**One item** changes one reliability. **All items together** applies one common reliability. Fields accept a decimal point or comma and retain typed precision. Sliders advance in .001 steps. Results and generated R code use decimal points. Select **Show network at this setting** to see a fitted network and the signed weight for the selected pair. **Display** controls labels, legends, BFI scale colors and the display filter.

**Compare networks across settings** is available in **One item** with either BFI sample, SPI or prepared data. It has its own controls. Select **Calculate profile** to fit the grid. A reliability profile assigns one reliability to each node. Each point on the curve represents one profile. After changing the error model or the other reliabilities, calculate the curve again. The five-item preset reproduces Figure 4b. The 25-item preset reproduces Figure 8b with a fixed penalty. Select **Compare both rules** to inspect whether reselecting the penalty changes the estimate. The [profile guide](docs/R-examples.md#compare-networks-across-settings) explains the examples, saved results and numerical checks.

**Item-specific ranges** opens **Set values or ranges by item**. Clear the selected entry with Backspace to search by code or wording. Choose **Use shared range**, **Fixed value** or **Individual range**. **Bulk edit and prefilled template** shows the synchronized plan with actual item codes and labels. For SPI, these three overrides leave 32 items at the shared [.822, .950] range.

```text
q_152 .50 .50
q_1744 .60 .60
q_253 .70 .70
```

Equal bounds fix an item. A numeric row remains an individual setting even if it matches the shared numbers. Delete the row or use `q_253 shared` to restore inheritance. Text after `#` is a note.

**None**, **Some** and **All** tell you which settings of the other items work at each proposed slider value. The whole plan must pass jointly. A preview leaves your entries intact. The margin is the smallest eigenvalue of the covariance matrix at the assumed reliabilities. Inversion requires a margin above .0000001. Below .05, vary the reliability slightly within a plausible range and compare the weight of the same edge. The .05 warning is a practical prompt to inspect nearby estimates. Use measurement evidence to assess which assumptions are credible.

To reproduce the SPI example, clear the overrides and check that all 35 items use [.822, .950]. Choose **Assess all 595 pairs**. The button count follows the selected data. **Network → Table / Plot** summarizes all pairs. **Pairs** filters by class, sign, direction, item or pair and allows sorting. Changing the focused pair or path item retains the assessment. Changes to the data, plan, threshold or search settings require a fresh assessment. A fixed plan gives weights at one setting.

The illustrative magnitude threshold is τ = .10. Both +.10 and −.10 qualify using unrounded weights. At a sign reversal, the partial correlation crosses zero. A zero at the end of a range alone does not establish a reversal. The point curve and range assessment use unregularized partial correlations under the selected error model. **Regularized (EBICglasso)** in **Show network at this setting** estimates one network. The separate profile comparison can estimate regularized networks across a grid. Under independent errors, after the original BFI 25 range assessment, **Saved BFI 25 profiles** offers the observed input and 500 matched profiles. See [Fitted networks](docs/R-examples.md#fitted-networks) for the penalty choices and limitations.

### Choosing an error model

Open **Step 3. Could the items share a source of measurement error?** in any of the three modes. New analyses assume independent errors. You can compare an alternative when the measurement process suggests a specific shared influence. To compare a shared component, select two or more items or the whole network. Enter `4` under **Shared variance (%)** or `.04` under **Error covariance (κ)**. Both inputs specify a covariance of .04 for each selected pair. Equal shares require each affected reliability to be at most .96. A direct covariance allows different contributions to the two items. A shared component of 4% leaves 1% specific to the item at reliability .95. A .20 loading on a unit-variance source gives .20 × .20 = .04. A fixed covariance stays constant as reliabilities vary. A fixed error correlation instead gives a covariance that changes with both error variances. At .85 for each item an error correlation of .40 implies covariance .06. The [pair example in R](docs/R-examples.md#one-error-correlation-in-r) shows how to hold this correlation fixed.

The [example guide](User-Guide.md#when-is-the-error-model-compatible) explains the matrix checks and the matched comparisons. In a range assessment the comparison uses the first magnitude threshold. The main download includes the shared error assumptions, implied error correlations and comparison when available.

### Choosing the profile design and penalty rule

Select **BFI (25 items)** and **Item-specific ranges**. We chose .83 after checking which values were compatible with the sample correlations. The upper limit of .95 is illustrative. This exploratory range lets us ask which edges would depend on the assumed reliabilities even if all 25 items were measured this reliably.

Assess the .83 to .95 plan under **Independent errors**, then open **Regularized networks across reliability profiles**. Compare the 1,002 combined profiles with the original 500 uniform draws, and the original penalty with the penalty reselected by EBIC. The [example guide](docs/R-examples.md#regularized-networks-across-reliability-profiles) explains the separate denominators for edge selection and magnitude and reproduces the figure in R.

For a Step 3 comparison, select a shared component before assessing the plan. Choose **Fit shared error model** in the regularized panel to recalculate both penalty rules on the same reliability profiles. Allow several minutes. **Show changes from independent errors** compares matched settings.

**Download overview** saves the selected penalty rule. Download each rule separately to retain both. The main download also includes the completed overview for this BFI 25 plan. Run `overview.R` for the regularized comparison and `reproduce.R` for the range assessment. The Explorer holds the sample correlations fixed. Counts describe the profiles examined. Resampling participants in R addresses sampling uncertainty at a specified setting.

## Local installation

Extract the complete folder to a writable location. Installation creates a sibling folder named `netRel-runtime-0.9.0` with a separate library for each R version and platform. Keep `app/`, `docs/`, `package/` and the launch scripts together. On macOS, double-click **Start-Explorer.command** and keep the terminal open. The launcher uses Rscript on the command path. Set `NETREL_RSCRIPT` to choose another Rscript executable.

In a fresh R session, set the working directory to the extracted folder. The first command installs the bundled package from the verified source archive in its own library.

```r
source("install.R")
source("launch.R")
```

Run the installer once per R version and platform. On later starts, run `source("launch.R")`. The app listens on `127.0.0.1`. Open the address shown in the console if the browser does not open automatically. Stop with Ctrl+C in Terminal or Stop in RStudio.

### Dependencies and installation options

R 4.1.0 or later is required. The bundle includes the netRel source archive. Setup checks its SHA-256 digest first. If your R version lacks tools::sha256sum, this initial check needs the digest package or an available shasum, sha256sum or certutil utility. Installation works offline when `generics`, `lifecycle`, `shiny`, `htmltools`, `jsonlite`, `psych`, `psychTools` and their dependencies are available. Otherwise, the installer lists what is missing.

[Dependency versions and roles](app/data/dependencies.csv) list the two tested environments. To request all network and SPSS features and allow installation of missing dependencies, use these options before setup.

```r
options(netRel.explorer.cran = TRUE, netRel.explorer.networks = TRUE,
        netRel.explorer.spss = TRUE)
source("install.R")
source("launch.R")
```

Existing packages remain in place. SPSS import uses haven. New regularized fits use qgraph and glasso. Saved BFI fits are available independently of a new fit. Without qgraph the network uses a circular layout. ZIP downloads require the system `zip` utility. The installer records versions in the local library. A missing dependency or mismatched package or cache stops setup with an explanation.

For the examples-only configuration, set `options(netRel.examples_only = TRUE)` before `source("launch.R")`. This restricts the data sources on the server as well as in the menus. The local installation uses the included package archive in either configuration. The version and SHA-256 checks protect against mismatched saved networks. To return to local data import, restart R and use the normal launch command.

### Troubleshooting

If a source or saved network check fails, extract a fresh copy of the complete distribution. Start a new R session in that folder and run the installer again. Check write permissions and the package versions in the local library if setup stops.

## Local CSV and SPSS data

Choose **Load your own data…**. Use a UTF-8 CSV with a header, commas or semicolons and a decimal point or comma. Confirm the detected settings. Blank fields and `NA` are missing. Enter additional missing codes one per line. SPSS `.sav` import uses `haven` and respects user-defined missing values and ranges.

Choose numeric scores and their order. Check any identifier flags, coding and reverse scoring. Each column has a unique code, even when headers repeat. You can rename scores for display. Review exclusions and confirm complete cases or change the selection. **Prepare network** uses Pearson correlations of recorded values. It requires at least four complete records, more records than scores and an invertible positive definite correlation matrix. Initial reliabilities of 1 reproduce the observed network.

Remove identifiers and perform reverse scoring before import. Pearson correlations include numeric ratings. In this local build, Shiny can store the original file temporarily. The examples-only configuration disables import. Clear the file when finished. Keep the folder on a trusted device. The default Shiny upload limit is 5 MiB. For larger files, set `options(shiny.maxRequestSize = 25 * 1024^2)` before sourcing `launch.R` in R.

## Importing a fitted network from R

The [worked example](docs/R-examples.md#a-network-from-r) starts with a qgraph or bootnet network in R. In **Load your own data…**, select **Use network from R**. The app uses the verified Pearson correlations and sample size for new fits. The download reproduces the analysis from the aggregate matrix.

## Save and reproduce an analysis

**R code and download** saves only the current analysis. A displayed network adds its PDF, exact coordinates, weights, reliabilities and summary. A valid **Pairs** selection adds `filtered-pairs.csv` across all matching pages. Compatible range downloads include `explore.html` for offline review.

A standard custom export includes the aggregate matrix (`correlations.csv`) and the name key (`name-key.tsv`). Original variable names, labels and display names can also occur in the data stored in `reproduce.R`. Review the entire archive before sharing. The ZIP excludes individual records, original files and local paths.

Extract the download. For built-in examples, open a fresh R session in the extracted analysis folder and run `source("reproduce.R")` with netRel 0.9.0 and the packages used by that example. The regularized overview uses `overview.R`. With the installed Explorer it can reuse the saved BFI networks. A standalone rerun refits them with qgraph and glasso.

For a standard custom analysis, use the matching local Explorer installation. Start R in the installed Explorer folder and supply the actual script path.

```r
source("analysis/reproduce.R")
```

From elsewhere, set `NETREL_EXPLORER` to the installed Explorer folder. For CSV or SPSS data, select the original local file when prompted in interactive R, or set `NETREL_INPUT` to its path before a noninteractive run. Replay checks the selected key, sample size and exclusions. Use the same data and R library.

**Download profile** saves the active grid comparison separately, including the figure, settings, fitted network arrays, exclusions, margins, transitions, full-precision values and R code. Extract the ZIP, then run `source("reproduce.R")` from its folder with netRel installed or set `NETREL_EXPLORER` as above. For custom profiles the script reads the aggregate Pearson matrix shipped in the same folder and needs no original data file. This matrix can still be sensitive. The export excludes participant records, filenames and original labels.

### Optional session record

Use the separate profile download for grid comparisons. For the other views, an entry is the current completed result or compatibility check at the moment you click **Record current analysis** in **Session record**. Moving controls alone does not save entries. Use **Download record** to save a CSV locally. A record gives the UTC time, pair, effective reliability values or ranges, thresholds, active search settings, model and any displayed network and penalty policy. Each row represents one item within an entry. Ordered threshold classes follow the order of the thresholds. For imports, the codes refer to the current file's column positions. Keep the corresponding analysis ZIP separately if you need to connect the codes with labels or reproduce the calculation.

The record stays in session memory until you click **Clear record** or the session ends. It excludes labels, source paths, raw records and correlation matrices. Review settings and estimates before sharing. Clearing the record leaves previously downloaded files on disk.

## Software citations and source

Agache, A. (2026). *Network Reliability Explorer* (Version 1.0.0) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.25518947](https://doi.org/10.5281/zenodo.25518947)

Agache, A. (2026). *netRel: Sensitivity of psychological networks to measurement reliability* (Version 0.9.0) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.25506969](https://doi.org/10.5281/zenodo.25506969)

The [bundled R package](package/netRel_0.9.0.tar.gz) matches the [netRel 0.9.0 release](https://github.com/AlexAgache/netRel/releases/tag/v0.9.0). It includes the original notices and GPL (≥ 2) license.

Contact [Alexandru Agache, TU Dortmund University](mailto:alex.agache@gmail.com).

## License

Copyright © 2026 Alexandru Agache. The original code of Network Reliability Explorer is licensed under the GNU General Public License, version 2 or any later version (GPL-2.0-or-later). See [COPYING](COPYING) for the license text. The application is provided without warranty.

The bundled netRel package retains its own notices. Third-party packages and datasets remain subject to their respective terms. The personality examples use `psych::bfi` and `psychTools::spi`. The three-score example uses an illustrative correlation matrix.
