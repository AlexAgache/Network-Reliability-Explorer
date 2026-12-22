# Network Reliability Explorer 1.0.0

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25518946.svg)](https://doi.org/10.5281/zenodo.25518946)

This branch runs four examples on Posit Connect Cloud with [netRel 0.9.0](https://doi.org/10.5281/zenodo.25506969). Change the reliability assumptions to see which associations keep their sign and how their estimated weights change.

**[User Guide (PDF)](docs/User-Guide.pdf)** · [Text version](User-Guide.md)

| Example | What to examine |
|---|---|
| Memory, Reading, Vocabulary | How the assumed reliability of Vocabulary affects the partial correlation between Memory and Reading |
| BFI, 5 items | How a possible shared source of measurement error affects anger and irritation |
| BFI, 25 items | Which results hold across ranges and how regularization affects edge selection |
| SPI, 35 items | How the reliability of one item limits the compatible values for other items |

## Data and privacy

This edition accepts analysis settings for the examples only. Shiny sends those settings, including text entered in the controls, to the server. Keep participant information, personal identifiers and descriptions of your own data out of every field. The [Posit Service Terms of Use](https://posit.co/about/posit-service-terms-of-use) prohibit entering or transmitting sensitive data.

For your own data, use the separate local edition on an approved computer. It supports CSV and SPSS import. The hosted entry point keeps file import disabled even when an R startup profile requests the local mode.

## Hosting configuration

| Setting | Value |
|---|---|
| Branch | `posit-connect-cloud` |
| Content type | Shiny for R |
| Primary file | [app/app.R](app/app.R) |
| Dependency manifest | [app/manifest.json](app/manifest.json) |
| R version recorded in the manifest | 4.4.2 |
| Package source | [netRel 0.9.0 at the release commit](https://github.com/AlexAgache/netRel/tree/2f369f8edd653d5780b6f4b8c48ecf5ee561915a) |
| Automatically publish on push | Off |

The manifest includes the [dependency declarations](app/deployment-dependencies.R) for qgraph and glasso. The app reads its own [PDF](app/docs/User-Guide.pdf) and [browser guide](app/www/User-Guide.html). To test locally with the recorded packages already installed, start a fresh R session at the root of this branch.

```r
shiny::runApp("app", host = "127.0.0.1")
```

See the [Posit Shiny guide](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html) and [R dependency guide](https://docs.posit.co/connect-cloud/how-to/r/dependencies.html) for the branch and manifest settings.

## Software citations

Agache, A. (2026). *Network Reliability Explorer* (Version 1.0.0) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.25518947](https://doi.org/10.5281/zenodo.25518947)

Agache, A. (2026). *netRel: Sensitivity of psychological networks to measurement reliability* (Version 0.9.0) [Computer software]. Zenodo. [https://doi.org/10.5281/zenodo.25506969](https://doi.org/10.5281/zenodo.25506969)

Contact [Alexandru Agache, TU Dortmund University](mailto:alex.agache@gmail.com).

## License

Copyright © 2026 Alexandru Agache. The original code of Network Reliability Explorer is licensed under the GNU General Public License, version 2 or any later version (GPL-2.0-or-later). See [COPYING](COPYING) for the license text. The application is provided without warranty.

Third-party packages and datasets remain subject to their respective terms. The personality examples use `psych::bfi` and `psychTools::spi`. The three-score example uses an illustrative correlation matrix.
