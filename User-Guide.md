# Network Reliability Explorer

**User Guide** for version 1.0.0, based on netRel 0.9.0.

How sensitive are the results of a network analysis to assumptions about measurement reliability?

Alexandru Agache, TU Dortmund University. Contact [alexandru.agache@tu-dortmund.de](mailto:alexandru.agache@tu-dortmund.de).

The browser version uses four built-in examples. The ranges illustrate assumptions. Their suitability for a study depends on how each variable was measured. The local edition of the Explorer also accepts CSV and SPSS files and supported networks estimated in R.

Page numbers refer to the [illustrated User Guide](docs/User-Guide.pdf).

## How does reliability affect a partial correlation?

The observed correlation between Memory and Reading is .35. How much of that association remains after controlling for Vocabulary? First, vary the assumed reliability of Vocabulary while holding the other two reliabilities fixed.

### Start in the browser

Open **Network Reliability Explorer** and select **One item**. All four examples run in the browser. You can save the results without installing R.

[Illustration on page 3](docs/User-Guide.pdf#page=3). The circle marks the partial correlation between Memory and Reading at the current Vocabulary reliability.

### Memory and Reading after controlling for Vocabulary

1. Under **Data source**, use **Figure 1 (3 scores)**. Select **Memory** and **Reading** as the first and second items. Under **Vary one item**, select **Vocabulary**.

2. Set the reliabilities of Memory and Reading to .80 and .90, respectively. Enter .70 for Vocabulary under **Assumed reliability**. Leave **Independent errors** selected.

3. Read the partial correlation above the **Memory–Reading** plot. At .70 for Vocabulary, it is zero. Increase the assumed reliability of Vocabulary to .85. The partial correlation is now about +.11.

**Why does the partial correlation change?**

At .70, the linear association between Memory and Reading is fully accounted for by Vocabulary under the model. At .85, a positive association remains. The three observed correlations are identical in both analyses.

## Reading the curve

The line shows how an **edge weight** (w) changes. Here, w is the partial correlation between two variables after controlling for all other variables in the network.

### When does the partial correlation change sign?

In **One item**, vary the assumed reliability of Vocabulary (ρ) on the horizontal axis. The vertical axis shows the partial correlation between Memory and Reading. The table uses a magnitude threshold of τ = .10.

| Vocabulary reliability | Weight w | Interpretation at τ = .10 |
| --- | --- | --- |
| .55 | −.237 | Negative, magnitude above .10 |
| .70 | .000 | No residual linear association |
| .85 | +.110 | Positive, magnitude above .10 |

The **magnitude** is the absolute value of the partial correlation, |w|. The threshold τ is the smallest magnitude of interest for your research question. At τ = .10, both −.10 and +.10 qualify. The Explorer uses unrounded weights. The default of .10 is illustrative.

### What changes if only Memory reliability varies?

With Vocabulary at .85 and Reading at .90, select **Memory** under **Vary one item**. Increase its reliability from .55 to .85. The weight decreases from +.153 to +.105 and remains positive.

[Illustration on page 4](docs/User-Guide.pdf#page=4). Memory now varies. The highlighted point is the estimate at .55. The shaded band marks magnitudes below .10.

**Why is the curve flat when Vocabulary is at .70?**

At this setting, the residual covariance between Memory and Reading is zero. Changing the assumed reliability of Memory affects its residual variance. The partial correlation therefore remains zero.

## What does a small margin mean?

In **All items together**, one reliability applies to every item. The 25-item example shows why the Explorer checks this assumption before estimating the network.

### Two estimates near the compatibility boundary

Choose **BFI (25 items)**, select **All items together** and set the pair to **A5** and **C5**. Select **Independent errors**. Compare .78 with .79 under **Common reliability**.

[Illustration on page 5](docs/User-Guide.pdf#page=5). At ρ = .78 the partial correlation is −.439. Raising the common reliability to .79 gives −.224 for the same pair.

### When are the assumed reliabilities incompatible?

At lower reliabilities, less variance remains to account for the observed correlations. Below a certain point, the implied covariance matrix is no longer positive definite. The gray part of the plot marks incompatible settings. The check concerns the correlations in this sample.

The **margin** is the smallest eigenvalue of the implied covariance matrix for standardized variables. At ρ = .78, it is about .008. Reducing all 25 reliabilities by .008 would bring the matrix close to singularity. At the boundary, the matrix has no inverse.

**Interpreting the warning**

The Explorer flags margins below .05. This is a practical reminder to examine nearby values. Here an increase of .01 in ρ nearly halves the magnitude of the partial correlation. No validated margin cutoff predicts such a change.

## Which edges reach the magnitude threshold?

Changing the assumed reliability of anger (N1) can affect the edge between irritation and mood swings because the partial correlation between them controls for anger.

1. Choose **BFI (5 items)** and **One item**. Turn on **Compare networks across settings**. This view has its own controls.

2. Select **Unregularized** and vary **N1** from .76 to .95 in steps of .001. Set **Other items** to .85 and select **Calculate profile**.

3. Compare **N2–N3** (irritation and mood swings) with **N1–N5** (anger and panic). Set the magnitude threshold to .10.

[Illustration on page 6](docs/User-Guide.pdf#page=6). The two networks use the same node positions and line scale. The curves follow the two highlighted edges over 191 settings.

| N1 reliability | N2–N3 | N1–N5 | Pairs reaching .10 |
| --- | --- | --- | --- |
| .76 | +.087 | +.127 | 6 of 10 |
| .80 | +.139 | +.113 | 7 of 10 |
| .95 | +.249 | +.084 | 6 of 10 |

Six edges reach .10 at each end of the range, but only five are the same. As the assumed reliability of anger increases, the irritation–mood swings edge rises above .10 and the anger–panic edge falls below it.

## Specifying a reliability range for each item

In **Item-specific ranges**, each reliability can vary independently within its limits or remain fixed. The analysis covers every pair in the network.

### Varying two reliabilities in a 25-item network

Choose **BFI (25 items)** and **Item-specific ranges**. Set both shared limits to .90 and select **Independent errors**. Open **Set values or ranges by item**. The two methods below specify the same ranges.

**One item at a time.** Under **Item**, clear the current entry with Backspace. Search for **N1** or its wording. Choose **Individual range** and enter .70 and .90. Repeat for **N2**. The other 23 items remain fixed at .90.

**Several items at once.** Open **Bulk edit and prefilled template**. In **Bulk edit**, enter one line per item with its code, lower limit and upper limit separated by spaces.

~~~text
N1 .70 .90
N2 .70 .90
~~~

**Current plan by item** shows the resulting settings for all 25 items. Match the codes exactly, including capitalization. For example, the first dataset uses **Memory** with a capital M. Text after # is a comment.

| Setting | What happens when the shared limits change? |
| --- | --- |
| Use shared range | The item follows the new shared limits. |
| Fixed value | The reliability remains fixed. Equal lower and upper limits have the same effect. |
| Individual range | Both item limits remain fixed, even if they initially match the shared limits. |

### Restoring the shared limits

**Reset to shared** restores the shared limits for the selected item. In **Bulk edit**, delete the corresponding line or replace it with **N2 shared** for N2. Check the result in **Current plan by item**.

**Which items will the Explorer assess?**

**First item** and **Second item** identify the pair shown in detail. All 25 items remain in the model, so the analysis covers 25 × 24 / 2 = 300 distinct node pairs.

## Which reliability values are compatible?

Using the ranges on page 7, select N2 and set its lower limit to .78. The bands beside the slider show whether each value for N2 is compatible with none, some or all of the values for N1.

[Illustration on page 8](docs/User-Guide.pdf#page=8). The bands apply to N2 with N1 between .70 and .90 and the other 23 items fixed at .90. The numbers are specific to this sample and this plan.

| Band | N2 slider | When N1 can vary |
| --- | --- | --- |
| None | .001–.618 | No value in the N1 range is compatible. |
| Some | .619–.830 | Only part of the N1 range is compatible. |
| All | .831–.900 | Every value in the N1 range is compatible. |

### Why check the ranges jointly?

At .78 for N2, only part of the range for N1 is compatible. To retain the entire N1 range from .70 to .90, the first compatible N2 value on the slider is .831. The slider advances in steps of .001, so the exact boundary may lie between two grid points.

Return the lower limit for N2 to .70. **Show one joint option** displays another way to achieve compatibility. Raising both lower limits to .747 allows every combination in the revised ranges. The preview leaves your entries unchanged. Measurement evidence is still needed to justify the limits.

**What determines a lower limit?**

A common limit assumes equal reliability for all items. A limit for one item alone assumes perfect reliability for the others. A conditional limit uses the values or ranges specified for the other items.

## Reading the network table

The **Network** tab reports counts for each class. The **Pairs** tab identifies the node pairs in each class. A row labeled 2/3 means that two of the three possible node pairs belong to that class. A row labeled 0/3 means none do.

### Classifying three pairs by sign and magnitude

In **Figure 1 (3 scores)**, choose **Item-specific ranges** and independent errors. Under **Bulk edit and prefilled template**, use the three lines below. Set τ to .10 and assess all three pairs.

~~~text
Memory .55 .85
Reading .50 .80
Vocabulary .60 .85
~~~

| Sign | At τ = .10 | Pairs | What the row means |
| --- | --- | --- | --- |
| Fixed sign | Always reaches | 2/3 | The sign is fixed and the magnitude is at least .10 throughout. |
| Fixed sign | Sometimes reaches | 0/3 | The sign is fixed. The magnitude reaches .10 for some settings only. |
| Fixed sign | Stays below | 0/3 | The sign is fixed. The magnitude is below .10. |
| Both signs | Neither sign reaches | 0/3 | Both signs occur. The magnitude is below .10. |
| Both signs | One sign reaches | 0/3 | The sign changes. Only one direction reaches a magnitude of .10. |
| Both signs | Both signs reach | 1/3 | The weight reaches at least +.10 in one setting and at most −.10 in another. |
| Open | Open | 0/3 | The search could not establish the joint class. |

Select **Table** for counts or **Plot** for an overview. In **Pairs**, look up Memory and Reading. Their partial correlation can be positive or negative. Both partial correlations involving Vocabulary remain at or above +.10.

**Why does “Magnitude alone” say “sometimes”?**

For Memory and Reading, the partial correlation reaches both +.10 and −.10. As it changes sign, it passes through zero. Its magnitude therefore falls below .10 for some combinations of reliabilities.

## What does an open classification mean?

**Open** means the search could not fully classify a node pair. The results for sign and magnitude may still resolve part of the question.

### Inspecting the result for one pair

In **Pairs**, filter by sign, class, item or direction. For a specific pair, enter the two item codes separated by a space. For full names, separate them with a comma. Expand the row to see the reason for an open result.

**Compare thresholds** lets you enter values such as .05 .10 .20 separated by spaces. Assess the ranges again, then switch between the calculated thresholds. **+τ (includes both)** includes pairs that can also reach the negative threshold. **+τ only** excludes those pairs.

### What does the graph for a selected pair cover?

Under **Selected pair**, one curve varies all reliabilities together over the interval they share. The other varies one item with the others at their lower limits. If the ranges do not overlap, only the second path is available. The table summarizes the full region.

### Advanced settings

| Control | How to read it |
| --- | --- |
| Automatic | The Explorer selects the search method. At a corner, each reliability is at its lower or upper limit. Ten varying reliabilities give 1,024 corners. |
| All relevant corners | Checks the relevant corners if their number is within the limit of 1,024. The smallest magnitude can occur between corners. |
| Adaptive | Checks groups of corners together. A split divides a group according to the lower or upper limit of one conditioning item. |
| Splits per edge | The default permits up to 1,024 splits per pair. More splits can help if the search stopped at this limit. |
| Target gap | The requested precision for the largest absolute weight. Bounds of .2140 and .2148 differ by .0008 and meet a target of .001. |

**If a classification remains open**

Check budget_exhausted and stop_reason in the export. If the search reached its limit, increase **Splits per edge** and compare the bounds. If they stop improving, split one reliability range into two adjoining intervals. To conclude “always,” the result must hold in both. Report any unresolved cases.

## Can one item fall below the common limit?

In the 35-item SPI network, assigning .80 to every item fails the compatibility check. A reliability of .70 for a single item can still be compatible if the other items are sufficiently reliable.

### One value for all 35 items

Select **SPI (35 items)** and **All items together**. Under independent errors, .80 is below the compatibility boundary of about .80584. The first compatible value on the slider is .806. This boundary applies when all items have the same reliability.

### One item at .70

In **Item-specific ranges**, set the shared limits to .822 and .950. Select **q_253** under **Item**. The bands show how compatibility depends on the other 34 reliabilities.

| Band | Value for q_253 | Implication for the other items |
| --- | --- | --- |
| None | .001–.489 | No combination is compatible. |
| Some | .490–.549 | Some combinations are compatible. |
| All | .550–.950 | All combinations are compatible. |

Under **Fixed value**, enter .70 for q_253. The ranges are jointly compatible even though .70 falls below the common limit. The other items can each have a different reliability between .822 and .950.

### How many pairs have a fixed sign?

Choose **Reset to shared** for q_253 and clear any other overrides. All 35 items should again have limits of .822 and .950. Select **Assess all 595 pairs** with the default search settings. Of the 595 pairs, 427 have a fixed sign and 167 can take both signs. The sign of one pair remains unresolved. Filtering **Pairs** by q_253 returns 34 pairs.

**Why the warning still appears**

The margin at the lower limits is about .016. Examine how the edges of interest vary near those limits. A low margin alone cannot tell you which estimates will change appreciably.

## Could two items share a source of error?

A recent event might affect how someone rates both anger and irritation. For a measure of an enduring trait, this temporary shift may count as measurement error. For a measure of current feelings, it may be part of the construct.

### A comparison for anger and irritation

1. Choose **BFI (5 items)** and **All items together**. Select **N1** and **N2** and enter .85 for the common reliability. With **Independent errors**, the partial correlation is +.699.

2. Open **Step 3**. Under **Measurement errors**, choose **Shared error for selected items**. Under **Items sharing the influence**, select N1 and N2 only. Choose **Shared variance (%)** and enter **4** in **Value**.

3. The partial correlation decreases to +.615. Its sign remains positive. Under this model, shared measurement error accounts for part of the observed covariance between anger and irritation.

### What does 4% mean?

At a reliability of .85, measurement error accounts for 15% of each item’s observed variance. We assume that the same source contributes 4% of each item’s observed variance in the same direction. This leaves 11% of each item’s observed variance as item-specific error.

| Setting | Assumption on the standardized scale |
| --- | --- |
| Shared variance (%) | A value of 4 assigns 4% of each selected item’s observed variance to one shared source. This implies an error covariance of .04. |
| Error covariance (κ) | A value of .04 fixes the covariance directly. The shared source may contribute different amounts of variance to the two items. Opposite coding can imply a negative covariance. |

**When is Step 3 useful?**

The Explorer assumes independent errors by default. A comparison is useful when the measurement procedure suggests a specific shared source. Its expected size and direction need a rationale. Changing views preserves the error model. Loading new data restores the default.

## Shared error in one pair versus all 25 items

A temporary mood might affect ratings of anger and irritation. A tendency to agree with statements could affect all 25 responses in their original coding. How much does the assumed source of error matter for the network?

### Comparing four error models

Choose **BFI (25 items)** and **Item-specific ranges**. Clear any individual settings. Use .83 to .95 for every item and τ = .10. Start with **Independent errors**. Select **Assess all 300 pairs** for each model below.

In **Step 3**, choose **Shared error for selected items** and select N1 and N2. Under **Shared variance (%)**, enter 4. For the last two rows, choose **Shared error for every item, including controls** and repeat the analysis with 2 and then 4.

The ranges are hypothetical. We chose the lower limit of .83 after checking compatibility in this sample. The upper limit of .95 illustrates high reliability. Neither limit estimates item reliability.

| Error model | Always ≥ .10 | Sometimes ≥ .10 | Always < .10 |
| --- | --- | --- | --- |
| Independent errors | 63 | 164 | 73 |
| 4% for N1 and N2 only | 63 | 156 | 81 |
| 2% for all items | 63 | 149 | 88 |
| 4% for all items | 76 | 164 | 60 |

Each row classifies the same 300 node pairs by the magnitude of their unregularized partial correlation over the full reliability ranges. Relative to independent errors, 10 pairs change magnitude class when only N1 and N2 share error.

### Why does the Explorer report 131 changes?

With 4% shared across all 25 items, the Explorer counts **131 pairs** with a change in sign class, magnitude class or which sign reaches .10. Expand the comparison to see that **96 pairs** change magnitude class. A pair can change in more than one way.

**Are the same 164 pairs in the middle column?**

Only 118 pairs are in the “sometimes” class under both independent errors and 4% shared error across all items. The total stays at 164 because 46 pairs leave this class and 46 others enter it. **Compare classifications** shows these transitions.

## When is the error model compatible?

The Explorer checks both ends of a reliability range. At the lower limits, enough variance must remain to account for the observed correlations. At the upper limits, the assumed shared error must fit within the available error variance.

### Why can 4% fail when a covariance of .04 is possible?

In **Figure 1 (3 scores)**, choose **One item**. Set Memory to .98, Reading to .90 and Vocabulary to .70. In **Step 3**, choose **Shared error for selected items** and select Memory and Reading. Under **Shared variance (%)**, enter **4**.

Only 2% of the observed variance in Memory is available for measurement error. A shared component of 4% exceeds that amount. For both items to share 4%, each reliability must be .96 or lower.

Now select **Error covariance (κ)** and enter **.04**. The error variances of Memory and Reading are .02 and .10. A covariance of .04 implies an error correlation of about +.89. This is possible because the shared source can contribute different amounts of variance to the two items.

### How reliability affects the implied error correlation

For comparison, suppose both items have the same reliability. The error correlation then equals the covariance divided by either item’s error variance.

| Reliability | Error variance | Covariance κ | Error correlation |
| --- | --- | --- | --- |
| .83 | .17 | .04 | .235 |
| .95 | .05 | .04 | .800 |

At .95, the same covariance implies a much stronger error correlation. If your hypothesis specifies a fixed error correlation, use the error_cor argument in netRel.

**Reading “Matrix checks”**

The implied covariance matrix must be positive definite. The Explorer requires its smallest eigenvalue to exceed .0000001 for inversion. The error covariance matrix must be positive semidefinite, so a zero eigenvalue is permissible.

## Which edges appear in the graph?

**Show network at this setting** displays all nodes at one reliability profile. A profile specifies one reliability per node. After a range assessment, the initial graph uses each item’s lower limit.

### Reading a network

Solid lines show positive edges and red dashed lines show negative edges. A highlighted nonzero edge below the display threshold can remain visible as a dotted line. Under **Display**, change **Node labels**, **Legend** or **Hide small weights**. In the BFI examples, **Color nodes by scale** identifies the questionnaire scales. Open **Item names and fitted values** to match the codes to item wording.

### Is an edge hidden or estimated as zero?

Use **BFI (25 items)**, **Independent errors** and **Item-specific ranges** from .83 to .95. Set τ to .10 and assess all 300 pairs. Select E4 and E5. Open **Show network at this setting**, then **Regularized (EBICglasso)**, **Saved BFI 25 profiles** and **Observed input**. Check that **Hide small weights** is selected.

| Observed result | What it means for the 300 pairs |
| --- | --- |
| 112 selected | The regularized estimator gives 112 pairs a nonzero weight. The remaining 188 receive exactly zero. |
| 39 reach .10 | Of the 112 selected edges, 39 have an absolute weight of at least .10 and 73 fall below .10. |
| 72 hidden | With the filter on, the highlighted E4–E5 edge remains visible. The other 72 small selected edges are hidden. |

The display filter leaves all estimated weights and counts unchanged. For example, the E4–E5 weight is about +.015. Even if a rounded label shows zero, selection depends on the stored value. **Full precision** displays that value.

**Two sets of profiles**

The saved network selector offers the observed input and 500 uniform draws. The separate overview on page 16 adds 500 random corners and two common settings. Check the denominator before comparing counts.

## Which edges disappear or fall below .10?

Panel A shows the network estimated from the observed correlations. Panel B starts with all 112 selected edges. Panel C starts with the 39 of those edges whose magnitude is at least .10.

In **BFI (25 items)**, assess .83 to .95 for all items with independent errors and τ = .10. Open **Regularized networks across reliability profiles**. Choose **1,002 combined**, **Held fixed** and **Networks**.

[Illustration on page 16](docs/User-Guide.pdf#page=16). Bold lines in A mark weights with |w| ≥ .10. In B and C, thicker, darker lines indicate more profiles with the stated change. All panels use the same node positions.

### How to interpret the two counts of 12

**B. Set to zero.** Of the 112 reference edges, 12 have a weight of zero in some profiles. The other 100 remain selected throughout. “Always 0” means that no reference edge is absent from all profiles. The weight for irritation–panic (N2–N5) is zero in 869 of 1,002 profiles.

**C. Below .10.** Of the 39 reference edges that reach .10 in magnitude, 12 fall below it in some profiles. The other 27 always reach .10. Anger–panic (N1–N5) remains selected in all 1,002 profiles and falls below .10 in 194.

**Do the two groups overlap?**

The two groups of 12 are distinct here. In other data, a reference edge with a magnitude of at least .10 that falls to zero would appear in both panels. **Counts for all 300 pairs** also includes 16 previously absent edges selected at least once and 172 absent throughout.

## Reliability profiles and the lasso penalty

Each profile assigns a reliability to each of the 25 items. The data from the same 300 participants enter every analysis. The profile counts depend on how the reliabilities were chosen.

| Profiles | How the 1,002 profiles were formed |
| --- | --- |
| 500 uniform draws | Each item independently receives a value drawn uniformly between .83 and .95. |
| 500 random corners | Each item independently receives either .83 or .95 with equal probability. |
| 2 common settings | All items receive .83 in one profile and .95 in the other. |

The reference network uses the observed correlations, equivalent here to assuming perfect reliability for every item. It is separate from the 1,002 profiles. Select **500 uniform draws** to examine the effect of profile selection. The resulting proportions describe those profiles and do not estimate population probabilities.

### Should the penalty remain fixed?

Graphical lasso shrinks estimated associations and can set edge weights to zero. The penalty parameter λ controls shrinkage. **Held fixed** uses the value selected by the extended Bayesian information criterion (EBIC) for the observed network. This isolates the effect of changing the assumed reliabilities.

**Reselected by EBIC** allows λ to vary across profiles. Differences can reflect both the reliability assumptions and the choice of penalty. This comparison is exploratory. The BFI example uses γ = .50.

### Comparing two rules for one edge

In **BFI (25 items)**, choose **One item** and **Compare networks across settings**. Select **Graphical lasso** and vary N1. Set **Other items** to .95, **Change to** to .70 and **Step size** to .001. Select **Calculate profile**, choose N2–N3 as the **Focal pair** and select **Compare both rules**.

**When is the edge selected?**

Reading the 251 settings from low to high reliability, N2–N3 first has a nonzero weight at .714 with fixed λ and .720 with reselection. Its magnitude first reaches .10 at .825 and .823, respectively.

## An edge can weaken and remain selected

Does the partial correlation between two extraversion items, E1 and E2, still reach .10 in magnitude if the model allows shared measurement error? We can compare the same 1,002 profiles under two error models.

### Comparing edge weights at a fixed penalty

1. Return to **BFI (25 items)** and **Item-specific ranges**. Use .83 to .95 for every item and τ = .10. In **Step 3**, choose **Shared error for every item, including controls** and enter 4 under **Shared variance (%)**. Assess all 300 pairs.

2. Open **Regularized networks across reliability profiles**. Choose **1,002 combined** and **Fit shared error model**. Both penalty rules are calculated together. This can take several minutes.

3. Choose **Held fixed** and **Show changes from independent errors**. Open **Counts for all 300 pairs** and look for E1–E2. The comparison uses the same n = 300 throughout.

| Error assumption | Selected | Reaches .10 | Weight range |
| --- | --- | --- | --- |
| Independent errors | 1,002 of 1,002 | 1,002 of 1,002 | +.181 to +.257 |
| 4% for all 25 items | 1,002 of 1,002 | 34 of 1,002 | +.042 to +.111 |

E1–E2 remains positive and selected in every profile under both models. Yet with shared error, even the largest weight is smaller than the smallest weight under independent errors. The choice of error model changes how often the magnitude reaches .10, despite identical selection counts.

### Would the same happen with only two affected items?

When the 4% component applies only to anger and irritation (N1 and N2), E1–E2 reaches .10 in all 1,002 profiles at the same fixed penalty. The result depends on which items are assumed to share error.

**What do the counts describe?**

With 4% shared error across all items, 60 of 300 pairs change selection class and 34 others change magnitude class. These counts describe the 1,002 profiles examined. The unregularized analysis on page 13 covers the full reliability ranges.

## Saving and reproducing results

To reproduce a result, save the settings and the corresponding estimates together. The download depends on whether you analyzed one setting, a grid of values or a set of reliability profiles.

| Control | Files and results |
| --- | --- |
| R code and download | The current analysis. A displayed network adds its plot, node positions and weights. With an active Pairs filter, the CSV includes matches from every page. |
| Download profile | The grid comparison from One item. The export includes the plot, grid, estimated weights, exclusions and corresponding R script. |
| Download overview | The 25-item regularized overview for the chosen penalty rule. Download each rule separately to retain both. The ZIP includes the figure and the full pair table. |
| Session record | Select **Record current analysis** after each analysis you wish to document. **Download record** saves a CSV with one row per item for each entry. |

### Which changes require a new analysis?

Repeat the range assessment after changing the data, error model, ranges, thresholds or search settings. With several thresholds, the error model comparison uses the first one.

For a profile, recalculate after changing the item that varies, the other reliabilities, the estimator or the grid. Selecting another pair on a completed grid reuses the fitted networks.

### How long are session records available?

The session record lasts until you clear it or end the session. Moving a slider alone does not save a result. Before closing the Explorer, download the session record to document the settings and the analysis ZIP to reproduce the estimates.

**Reproducing the analysis in R**

You can inspect the downloaded tables and figures without R. To run the scripts, extract the ZIP and use netRel 0.9.0 with the R packages listed in the script. The session record alone does not contain the analysis code.

## Reporting a sensitivity analysis

Which conclusions depend on the assumed reliabilities or the error model? Report these separately from the sampling uncertainty of the estimates.

### Example of a results paragraph

“For 25 personality items (n = 300), we compared 1,002 reliability profiles with values from .83 to .95. We held the graphical lasso penalty at the value selected by EBIC for the observed network. The E1–E2 edge remained positive and selected in every profile. Its magnitude reached .10 in all 1,002 profiles under independent errors and in 34 when a shared source accounted for 4% of each item’s variance.”

The shared source was hypothetical. In a substantive study, the report would explain why this source, the ranges and the threshold were relevant.

### How does sampling variability affect the results?

The Explorer holds the sample correlations fixed. In Application A of the tutorial listed on page 21, we used **bootstrapping** for the five-item network. In R, we resampled participants with replacement and ran netrel_sensitivity() on each of 1,000 correlation matrices. We assumed independent errors and reliabilities of .76 to .95 for N1 and N2 and .65 to .90 for N3 to N5.

The partial correlation of panic with mood swings was at least +.10 throughout the ranges in 529 bootstrap samples. For panic and feeling blue, the count was 506. At least one edge met the criterion in 860 samples, but both did so in only 175. Which edge met the criterion varied across samples.

| Analysis | Function in netRel 0.9.0 |
| --- | --- |
| Reliability profiles | netrel_regularized() compares edge selection and weights across the specified profiles. |
| Edge weight precision | netrel_boot() estimates 95% bootstrap percentile intervals for edge weights at specified reliabilities. |
| Edge selection | netrel_selection() compares selection frequencies across profiles and across bootstrap samples at one common reliability. Both analyses assume independent errors and reselect λ by EBIC. |
| Centrality stability | netrel_stability() estimates the correlation stability (CS) coefficient by subsampling participants without replacement. |

**Which evidence would help most?**

If a conclusion depends mainly on one item’s reliability, look for evidence on that item in a comparable population. If it depends on shared error, identify a feature of the measurement procedure that could explain the covariance.

## Examples and software

The four examples use the same workflow. Specify the measurement assumptions, examine how they affect the network estimates and report which conclusions hold across the settings examined.

| Data source | Sample | Pairs | Where to start |
| --- | --- | --- | --- |
| Figure 1 (3 scores) | Illustrative | 3 | Memory and Reading, p. 3 |
| BFI (5 items) | N = 2,694 | 10 | Anger and panic, p. 6 |
| BFI (25 items) | n = 300 | 300 | Ranges, p. 7. Networks, p. 16 |
| SPI (35 items) | N = 4,000 | 595 | Compatibility, p. 11 |

In the illustrative matrix, the correlations are .35 for Memory and Reading, .49 for Memory and Vocabulary and .50 for Reading and Vocabulary.

The Big Five examples use the bfi data from the R package psych. The five-item analysis includes all 2,694 respondents with complete data on the neuroticism items. Of 2,436 respondents with complete data on all 25 items, 300 form the network subsample and 2,136 form the calibration sample. The SPI example uses columns 11 to 45 of psychTools::spi.

### Software

Agache, A. (2026). **Network Reliability Explorer** (Version 1.0.0) [Shiny application and user guide].

Agache, A. (2026). *netRel: Sensitivity of psychological networks to measurement reliability* (Version 0.9.0) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.25506969](https://doi.org/10.5281/zenodo.25506969)

### Further reading

Agache, A. (2026). *How sensitive are psychological network analyses to assumptions about reliability? A tutorial with netRel* [Manuscript in preparation]. TU Dortmund University.

Markus, K. A. (2010). Questions about networks, measurement, and causation. Behavioral and Brain Sciences, 33, 164–165. [https://doi.org/10.1017/S0140525X10000658](https://doi.org/10.1017/S0140525X10000658)

**Questions about the Explorer**

Alexandru Agache, TU Dortmund University. Contact **[alexandru.agache@tu-dortmund.de](mailto:alexandru.agache@tu-dortmund.de)**. When reporting a problem, include the view, example and settings. Please omit personal data.
