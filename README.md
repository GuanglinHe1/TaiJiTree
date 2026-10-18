# TaiJiTree 🌳

**English** | [简体中文](README.zh-CN.md)

<p align="center"><img src="img/taijitree.svg" alt="TaiJiTree logo" width="180"></p>

**Phylogenetic tree visualization in R and the browser.**

TaiJiTree combines a concise, layer-based R interface with **TaiJiTree studio**, an interactive WebGL-powered environment for exploring, annotating, and exporting phylogenetic trees. It is designed for researchers who need flexible figure composition, reproducible analyses, and responsive interaction with large trees.


## ✨ Highlights

- **A consistent visualization workflow.** Build and customize trees in R, or explore them interactively in TaiJiTree studio.
- **Flexible layouts.** Work with rectangular, circular, radial, fan, unrooted, and other tree representations.
- **Rich annotations.** Add tip and node labels, highlights, node pies, branch information, scale guides, and external data layers such as heatmaps and statistical plots.
- **Data-driven aesthetics.** Map categorical and continuous variables to colors, sizes, shapes, and other graphical properties.
- **Interactive exploration.** Navigate large trees, search for taxa, inspect nodes, and perform supported tree-editing operations in the browser.
- **Reproducible output.** Configure visualizations programmatically and export figures for downstream use.

## Two ways to work

| | **TaiJiTree R package** | **TaiJiTree studio** |
| --- | --- | --- |
| Primary workflow | Scriptable visualization and figure generation | Interactive visual exploration and editing |
| Interface | R functions and layered plotting operations | Browser-based graphical interface |
| Strength | Reproducible analyses and fine-grained customization | Responsive navigation and direct manipulation |
| Rendering | Static plotting backend | WebGL-based interactive renderer |

The two interfaces are developed together, with an emphasis on consistent tree topology, node associations, annotations, and visual settings.

## 📦 Installation

Clone or download this repository, open R in the project directory, and install the package from source:

```r
install.packages("remotes")
remotes::install_local(".", dependencies = TRUE)
```

Load the package and explore the bundled example data and available functions:

```r
library(taijitree)

data("Example_tree", package = "taijitree")
help(package = "taijitree")
```

For complete plotting examples, start with the [TaiJiTree introduction](vignettes/taijitree.qmd) and the topic-specific guides in [`vignettes/`](vignettes/).

## 🖥️ TaiJiTree studio

TaiJiTree studio provides an interactive workspace for phylogenetic trees, including layout selection, annotation controls, node and clade operations, data mapping, and figure export. You can visit this link to open the Studio in your browser: [TaiJiTree studio](http://47.109.158.115:8070/).

The Studio source is maintained in [`webgl/`](webgl/), with the browser entry point at [`webgl/index.html`](webgl/index.html). See the [Studio guide](vignettes/studio.qmd) for an overview and [`webgl/ARCHITECTURE.md`](webgl/ARCHITECTURE.md) for implementation details.

The standalone Studio and the R package share a development goal: visual changes should remain scientifically accurate and reproducible across workflows.

## 🧬 Annotation and layout capabilities

TaiJiTree supports common phylogenetic figure-building tasks:

- Displaying branches, tips, internal nodes, labels, and branch lengths.
- Highlighting clades and encoding metadata as graphical aesthetics.
- Adding node-level summaries and annotation tracks alongside trees.
- Adjusting tree orientation, labeling, styling, and plot elements.
- Exporting visualizations for presentations and scientific figures.

Available controls depend on the selected R or Studio workflow. The package reference and guides document the corresponding functions and settings.

## ⚡ Performance and reproducibility

Large phylogenies are an important design target. The repository includes benchmark inputs, scripts, environment records, and results covering multiple tree sizes and structures, including tests with up to one million tips.

See [`benchmark/README.md`](benchmark/README.md) for the benchmark methodology and [`benchmark/results/`](benchmark/results/) for recorded results. Performance should be interpreted alongside the tested hardware, browser, tree structure, and rendering workload.

## 📚 Documentation

| Resource | Contents |
| --- | --- |
| [`vignettes/`](vignettes/) | Tutorials covering layouts, labels, branches, colors, annotation tracks, and exports |
| [`man/`](man/) | R function reference |
| [`webgl/ARCHITECTURE.md`](webgl/ARCHITECTURE.md) | Studio architecture |
| [`benchmark/README.md`](benchmark/README.md) | Benchmark setup and methodology |

## 🗂️ Repository structure

```text
R/           R package implementation
man/         R function documentation
data/        Bundled example data
inst/        Installed resources and widget assets
tests/       R package tests
vignettes/   Tutorials and usage guides
webgl/       TaiJiTree studio source and tests
benchmark/   Performance evaluation and reproducibility assets
pkgdown/     Documentation website sources
```

## 🛠️ Development

For contributors working on the R package:

```r
devtools::load_all()
devtools::test()
devtools::check()
```

Changes that affect tree manipulation or rendering should preserve topology, branch lengths, stable node identities, and associated metadata.

## 🤝 Contributing

Bug reports, reproducible examples, documentation improvements, and contributions are welcome through GitHub issues and pull requests. Please include a minimal example and the relevant R or browser environment when reporting a problem.

## 📄 License

See [`LICENSE.md`](LICENSE.md) for the project license and [`inst/COPYRIGHTS`](inst/COPYRIGHTS) for applicable third-party notices.

---

*TaiJiTree is under active development. Function coverage and supported options continue to evolve across the R package and TaiJiTree studio.*
