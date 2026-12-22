# Local R examples for Network Reliability Explorer 1.0.0

These examples use netRel 0.9.0. The [illustrated User Guide](User-Guide.pdf) covers the four examples in the browser. The [local installation instructions](../README.md#local-installation) explain how to install the matching R package and open your own data. Use the original item coding unless stated otherwise.

## R setup for the worked examples

After installing the Explorer, open a fresh R session in the extracted folder. Run this block once at the start of each session to select its library. All R examples below use this setup.

```r
lib <- file.path("..", "netRel-runtime-0.9.0", R.version$platform,
                 paste0("R-", getRversion()))
stopifnot(dir.exists(file.path(lib, "netRel")))
.libPaths(c(lib, .libPaths()))
library(netRel)
stopifnot(as.character(getNamespaceVersion("netRel")) == "0.9.0",
          normalizePath(find.package("netRel")) ==
            normalizePath(file.path(lib, "netRel")))
```

## One error correlation in R

To hold an error correlation fixed, use `error_cor` in R. Replace the two item names to study another pair. The example uses original item coding and the same subsample as the Explorer.

```r
library(netRel)
pool <- na.omit(psych::bfi[1:25])
set.seed(2025, kind = "Mersenne-Twister", normal.kind = "Inversion",
         sample.kind = "Rejection")
sub25 <- pool[sample(nrow(pool), 300), ]
base25 <- netrel(sub25, reliability = .89)
pair25 <- netrel(sub25, reliability = .89,
                 error_cor = data.frame(from = "E4", to = "E5", delta = .30))
c(independent = base25$network["E4", "E5"],
  correlated = pair25$network["E4", "E5"])
```

At these illustrative reliabilities, δ = .30 implies κ = .30 × .11 = .033. The E4–E5 partial correlation changes from +.012 to −.106. This comparison concerns one profile. At equal reliabilities of .85, δ = .40 would give κ = .06. For unequal reliabilities, multiply δ by the geometric mean of the two error variances.

For fixed pair-specific covariances of different sizes or signs, supply `error_cov` in R as a table with columns `from`, `to` and `kappa`. Check the error matrix at the upper limits and the remaining covariance matrix at the lower limits. With compatible ranges and direct inversion, the corners establish possible signs and maximum magnitude. A lower magnitude bound or separate search addresses minimum magnitude. Reaching zero and reversing sign are distinct outcomes. An unresolved search leaves the decision open.

The following examples use **Independent errors** unless another setting is specified.

## BFI network comparisons

### Compare networks across settings

Select **BFI (5 items)** or **BFI (25 items)** first. In **One item**, select **Compare networks across settings**. The comparison has its own item, grid and threshold. **Calculate profile** fits the grid once. After changing the error model or the other reliabilities, calculate the curve again. Changing the data, the item being varied, the estimator or the grid also requires a fresh calculation. Changing the pair, magnitude threshold, penalty view or displayed setting reuses the fitted networks. Choose **Curves only** for a larger plot. Missing fits leave gaps. New regularized fits require qgraph and glasso.

#### Figure 4b, unregularized

Select **BFI (5 items)** and **Unregularized**. Vary N1 from .76 to .95 by .001 with the other four items at .85. The 191 settings trace N2–N3 and N1–N5. Anger belongs to the second pair and serves as a conditioning item for the first. N2–N3 rises from .087 to .249. N1–N5 falls from .127 to .084. The panels use the same node positions and line width scale. Six of ten pairs reach .10 at each end of the range. Five pairs qualify at both ends. At .80, seven pairs qualify. On the ascending .001 grid, N2–N3 first reaches .10 at .770 and N1–N5 first falls below it at .852. These are the first grid values showing each change.

#### Figure 8b, regularized

Select **BFI (25 items)** and **Graphical lasso**. For this comparison we extended the exploratory .83 to .95 range for anger alone down to .70. Choose N1, set **Other items** to .95 and enter .70 in **Change to**. With a .001 step, the curve contains 251 settings. The figure distinguishes the original range from the extension. The two panels use the same positions and weight scale. The displayed magnitude threshold applies to the absolute unrounded partial correlation.

- **Keep the original penalty** is the primary comparison. EBIC chooses λ once on the observed matrix (about .10594522). The same unrounded λ applies to every adjusted matrix. The amount of shrinkage and the selected edges can change. At .70 the margin of .034 prompts a closer look at nearby settings.
- **Reselect at each setting** repeats the EBIC search on each adjusted matrix. This exploratory comparison uses the nominal sample size. Both searches use the EBIC tuning parameter γ = .50 and 100 candidate penalties from .01 times the matrix-specific maximum to that maximum. The diagonal is unpenalized.
- **Compare both rules** shows both fits at the same value of N1. Choose a focal pair and optionally a second pair. **Largest weight difference** finds the largest absolute gap between the signed estimates at jointly usable settings for the focal pair. **Different selection** restricts the search to settings where exactly one rule retained the edge. If several settings tie, the smallest is shown and the download lists them all. **Specific reliability** requires an exact grid value.

For N2–N3 the largest gap is .00796 at .720. Both estimates are positive. Restricting the comparison to different selection decisions gives .719. Both margins round to .047. On the ascending grid the first selected estimates occur at .714 (fixed) and .720 (reselected). The first magnitudes reaching .10 occur at .825 and .823, respectively. Both estimates reach .10 at all 121 tested N1 settings from .83 to .95 when the other 24 items are at .95.

For C3–O1 choose **None** for the second pair. Compare both rules at .950, .882 and .883. With reselection the edge changes selection status 13 times. All magnitudes remain below .007. Regularized selection uses every nonzero fitted weight, including tiny values shown in scientific notation. A transition to zero and a sign reversal have separate columns in the export.

**Fit checks and transitions** reports the number of attempted, mathematically compatible, numerically admissible and fitted settings. With shared measurement error, we check two matrices. The score covariance matrix must be positive definite, and the error covariance matrix must be positive semidefinite. The score margin is computed before conversion to correlations. It must exceed .0000001 for inversion. A small positive score margin below .05 prompts a check of edge weights at nearby settings. In the export, a change in selection covers both entering and leaving the network. A sign reversal requires two nonzero weights with opposite signs.

**Download profile** includes the settings, grid, network arrays for all fitted rules, checks and exclusions, displayed edge weights, ties, transitions, PNG and replay script. The RDS preserves the exact stored values. For imported data the profile uses the confirmed complete cases and exports an aggregate Pearson matrix with item codes. Retain the local mapping of codes to score names. Review aggregates before sharing.

## Fitted networks

Select **Show network at this setting**. After a range assessment the default network uses all lower bounds. Under **Display**, adjust **Node labels**, **Legend**, **Hide small weights** and, for BFI, **Color nodes by scale**. BFI colors represent prespecified scales. Open **Item names and fitted values** for the key. With several thresholds, choose the active **Network threshold**.

Positive edges are solid and negative edges are red and dashed. A highlighted nonzero edge below the display threshold remains visible as a dotted line. Filtering preserves the fitted weights, selection counts and node positions. The hidden count excludes the highlighted exception.

**Regularized (EBICglasso)** requires a sample size for new fits. With qgraph and glasso available, choose **Fit EBICglasso at this setting** to fit the exact entered values with γ = .50. The exploratory display distinguishes live and saved fits, gives the penalty and distinguishes an estimator zero from a small selected weight. EBIC selection after reliability adjustment is heuristic. The findings apply to fitted settings only.

For **BFI (25 items)** with independent errors, assess the .83 to .95 plan. Highlight E4–E5, choose **Show network at this setting**, **Regularized (EBICglasso)** and **Saved BFI 25 profiles**. Compare **Observed input** or one of the 500 matched profiles drawn with seed 2026. **Penalty policy** lets you reselect the penalty for each profile or hold the observed penalty fixed. The observed EBICglasso fit selects 112 of 300 pairs. It sets 188 to zero. Of the 112 selected, 73 fall below .10 and 39 reach it. At τ = .10, choose **Observed input** and turn on **Hide small weights**. The highlighted E4–E5 edge remains visible and the filter hides the other 72 of 73 small selected weights. **Evaluated profiles** summarizes the same 500 settings. Their frequencies describe these draws.

## Regularized networks across reliability profiles

In **BFI (25 items)**, select **Item-specific ranges** and **Independent errors**. Keep the .83 to .95 range for every item and assess all 300 pairs. Open **Regularized networks across reliability profiles**. The first view compares 1,002 reliability profiles using the original penalty. The network sample remains fixed at *n* = 300. The saved profiles apply to the original independent-error model. The shared error comparison reuses those reliability settings.

A uniform draw samples a value independently for each item. A corner places each item at either .83 or .95. The combined design includes 500 uniform draws, 500 random corners and two profiles with every reliability at .83 or every reliability at .95. **500 uniform draws** shows the original subset on its own. Under independent errors the separate **Evaluated profiles** tab also uses this subset.

- **Panel A** shows the network estimated from the observed correlations. EBIC chooses the penalty λ on these data with γ = .50. An edge is selected when its unrounded weight differs from zero. The display filter determines which selected edges are visible. With the filter off, C2–C5 is present as a thin edge. Bold lines identify the 39 observed edges with an absolute weight of at least .10. In panels B and C, thicker, darker blue lines indicate more profiles with the specified change.
- **Panel B** counts the profiles in which a selected reference edge drops out. With the original penalty held fixed, 12 of 112 drop out at least once. N2–N5 stays below .10 in magnitude in all 1,002 profiles, including 869 with a zero weight.
- **Panel C** starts from the 39 reference edges whose magnitude reaches .10. A different group of 12 falls below .10 at least once. For example, N1–N5 remains selected throughout but falls below .10 in 194 profiles. Choose the threshold to reflect how large an association would matter for your study.

Under independent errors with the original penalty held fixed, the two groups of 12 have no pairs in common across this combined design. **Matrices** and **Counts for all 300 pairs** also show newly selected pairs and pairs absent throughout. **Reselected by EBIC** estimates the penalty anew for each profile. This comparison is exploratory. The reference network and the node layout stay the same.

**Download overview** exports the selected penalty rule. Download each rule separately to retain both. Each ZIP supplies a PDF, the complete table, per-profile λ values, settings, coordinates, an R object at full precision and the matching R code. The first two pages show the network overview and the pair matrix. When a shared error model is fitted, a third page compares it with independent errors at the same profiles. The regularized comparison is separate from the sign classifications over continuous ranges for unregularized networks. A profile fraction describes the settings examined. Its value depends on how those settings were chosen.

### Sampling uncertainty in R

The Explorer holds the sample correlations fixed. Counts describe the profiles examined. Resampling participants in R addresses sampling uncertainty at a specified setting. For example, Step 5 varies the assumed reliabilities for the same 300 participants. Under independent errors, Step 6 uses `netrel_selection()` to compare selection across profiles with selection across 500 participant resamples at a common reliability. EBIC reselects the penalty in both analyses. A frequently selected edge in Step 5 can appear infrequently in Step 6.

### Recreate the combined comparison

The following example estimates all profiles again with qgraph and glasso. To reuse the distributed fits, run the shorter path in the downloaded `overview.R` from the installed Explorer folder.

```r
library(netRel)
pool <- na.omit(psych::bfi[1:25])
set.seed(2025, kind = "Mersenne-Twister", normal.kind = "Inversion",
         sample.kind = "Rejection")
x <- pool[sample(nrow(pool), 300), ]
reg <- netrel_regularized(x, c(.83, .95), B = 500, seed = 2026,
                          gamma = .50, design = "combined")
groups <- split(names(x), substr(names(x), 1, 1))
names(groups) <- c("Agreeableness", "Conscientiousness", "Extraversion",
                   "Neuroticism", "Openness")
g <- netrel_network(reg, overview = TRUE, groups = groups,
                    sample_role = "subsample", label_position = "inside",
                    penalty = "fixed", effect_threshold = .10)
plot(g)
g$summary
g$edges[g$edges$edge %in% c("N2--N5", "N1--N5"),
        c("edge", "n_selected", "n_zero", "n_below")]
```

For the second penalty rule, use `penalty = "retuned"`. To restrict the comparison to uniform draws, add `scenarios = rownames(reg$profiles)[1:500]`. The 1,002-profile comparison uses the combined design in `netrel_regularized()`. Setting `B = 1002` with its default uniform design would draw a different set of profiles.


### Regularized comparison under shared measurement error

A connection can remain in the network even when its estimated weight changes substantially. The following comparison separates two questions. How often does the estimator select an edge? How often does its absolute weight reach .10?

For **BFI (25 items)**, keep the .83 to .95 range for each item and the same 300 participants. This optional example assumes that a single response tendency contributes 4% of the observed variance of every item in the original scoring direction. In Step 3, choose **Shared error for every item, including controls**, enter `4` percent and assess the ranges. In **Regularized networks across reliability profiles**, choose **1,002 combined** and **Fit shared error model**. This calculation requires qgraph and glasso and can take several minutes.

**Held fixed** uses the penalty λ chosen for the observed network throughout. **Reselected by EBIC** allows the penalty to change with the adjusted correlations. Switching between the two rules reuses the fitted networks. While the view updates, the previous counts, graph and download are hidden. Changing the profile design, error model or magnitude threshold requires a new comparison.

**Show changes from independent errors** compares the two error models under the selected penalty rule. Clear the checkbox to inspect **Networks** or **Matrices** under shared error. The download gives counts for each pair and identifies the profiles with usable fits under both models.

#### What changes across the network?

For each pair, the Explorer classifies selection as always, sometimes or never across the matched profiles. It applies the same three categories separately to reaching |w| ≥ .10. A pair changes class when its category differs between the two error models. A difference in sign class counts only for pairs selected at least once under each error model.

| Penalty rule | Selection class changed | Sign class changed | Magnitude class changed | Any class changed |
|---|---:|---:|---:|---:|
| Held fixed | 60 | 0 | 34 | 94 |
| Reselected by EBIC | 72 | 0 | 34 | 102 |

Each row counts pairs out of 300. A pair can contribute to more than one column. The last column counts each affected pair once. The two rules agree on 31 of the 34 pairs that change magnitude class. Each rule identifies three additional pairs. For selection, the two sets overlap on 54 pairs.

#### How large is the change for a particular edge?

The entries below count profiles out of 1,002. Each arrow runs from independent errors to the 4% shared component. The observed network supplies the reference penalty and is excluded from these counts.

| Pair | Penalty rule | Selected | Magnitude ≥ .10 |
|---|---|---:|---:|
| E1–E2 | Held fixed | 1,002 → 1,002 | 1,002 → 34 |
| E1–E2 | Reselected by EBIC | 1,002 → 1,002 | 1,002 → 22 |
| Irritation–mood swings (N2–N3) | Held fixed | 1,002 → 1,002 | 1,002 → 1,002 |
| Irritation–mood swings (N2–N3) | Reselected by EBIC | 1,002 → 1,002 | 998 → 1,002 |

Both rules retain E1–E2 in every profile. Its magnitude depends strongly on the proposed error model. For irritation and mood swings, only four profiles separate *sometimes* from *always* when EBIC reselects the penalty. The counts show how much a change in category matters for the interpretation of a particular connection.

Across the network, 27 pairs reach .10 in every profile under independent errors and 33 reach it under shared error with λ held fixed. With λ reselected, the counts are 24 and 31. These findings describe the 1,002 evaluated profiles for this sample.

#### Reproducing the comparison in R

The object `reg` from the preceding example contains the same sample and profiles. In the output, `ref` denotes independent errors and `alt` denotes the shared component.

```r
shared <- netrel_regularized(reg, error_cov = list(shared_percent = 4, items = names(x)),
                             effect_threshold = .10)
shared$comparison_summary
subset(shared$comparison, edge %in% c("E1--E2", "N2--N3"),
       select = c(penalty, edge, usable, n_selected_ref, n_selected_alt,
                  n_reached_ref, n_reached_alt))

changed <- subset(shared$comparison, magnitude_changed)
fixed <- subset(changed, penalty == "fixed")$edge
retuned <- subset(changed, penalty == "retuned")$edge
length(intersect(fixed, retuned))  # 31 pairs under both rules
setdiff(fixed, retuned)            # Three pairs only with the original penalty
setdiff(retuned, fixed)            # Three pairs only with a reselected penalty
```

## Check the same SPI choices in R

Use a fresh session with netRel 0.9.0. For the local Explorer installation, start in its top-level folder and first run `.libPaths(c(file.path("..", "netRel-runtime-0.9.0", R.version$platform, paste0("R-", getRversion())), .libPaths()))`.

```r
library(netRel)
x <- psychTools::spi[, 11:45]
plan <- netrel_ranges(x, default = c(.822, .95))
lim <- netrel_limits(x, ranges = plan)
netrel_table(lim, "range_bands", item = "q_253")
plot(lim, item = "q_253")
netrel_range_guidance(lim, item = "q_253", value = .70)$proposed
assessment <- netrel_sensitivity(x, ranges = plan, effect_threshold = .10,
                                 max_corners = 1024, max_splits = 1024,
                                 tolerance = .001)
netrel_table(assessment, "effect_summary")
netrel_table(assessment, "sign_summary")
netrel_table(assessment, "effect_thresholds", item = "q_253")
```

Use `reaches = "positive"` for inclusive positive reach and `direction = "positive"` for positive only. **R code and download** supplies the selected analysis and, when displayed, the exact fitted network coordinates.

## A network from R

After installation, start a fresh R session in the Explorer folder. The following example uses qgraph and the three scores supplied with netRel.

```r
lib <- file.path("..", "netRel-runtime-0.9.0", R.version$platform,
                 paste0("R-", getRversion()))
.libPaths(c(lib, .libPaths()))
x <- netRel::netrel_scores
g <- qgraph::qgraph(cor(x), graph = "pcor", DoNotPlot = TRUE)
checked <- netRel::netrel_import(g, method = "pearson", n = nrow(x))
options(netRel.explorer_input = checked)
source("launch.R")
```

With bootnet installed, the next example can replace the lines from `g <-` to `options(...)` above.

```r
fit <- bootnet::estimateNetwork(x, default = "pcor", corMethod = "cor",
                                missing = "listwise")
options(netRel.explorer_input = fit)
```

In the local app, under **Load your own data…**, choose **Use network from R**. The Explorer checks that netRel can reproduce the original network and recover the Pearson matrix for one common sample. At least four participants are required, with more participants than scores. The new fits start from the original correlations. The examples-only configuration offers the built-in datasets.

A standard custom export includes the aggregate matrix (`correlations.csv`) and the name key (`name-key.tsv`). Original variable names, labels and display names can also occur in the data stored in `reproduce.R`. Review the entire archive before sharing. **Download profile** separately saves the coded aggregate Pearson matrix and sample size without the original names or labels. Retain the mapping between codes and score names. After stopping the app, `options(netRel.explorer_input = NULL)` clears the setting.

## R package citation

Agache, A. (2026). *netRel: Sensitivity of psychological networks to measurement reliability* (Version 0.9.0) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.25506969](https://doi.org/10.5281/zenodo.25506969)
