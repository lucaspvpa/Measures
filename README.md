# Association measures and independence tests for gene regulatory networks

Code and data for the paper

> **Comparative Analysis of Association Measures and Tests of Independence in Inference of Gene Regulatory Networks**.
> *Scientific Reports* (under review).

Thirty-nine association measures and nine independence tests are compared on simulated data and on two DREAM5 networks
(*E. coli* and *in silico*). For every target gene, the candidate transcription factors (TFs) are ranked by each
measure, and the regulations of the gold standard found among the top *n* candidates are counted.

## Contents

```
analysis/            pipeline for the DREAM5 networks, numbered in running order
  common/            shared functions (paths, data, statistics, ILP, plots)
measures/
  python/            measures available in Python
  R/                 measures available in R
synthetic/           simulated data: generation, measures, scores and power
  data/              simulated dataset (zip)
data/                DREAM5 expression matrices, TF lists and gold standards (zip)
results/             tables and figures of the paper
pyproject.toml       Python packages, with the exact versions in uv.lock
rproject.toml        R packages, with the exact versions in rv.lock
install_packages.R   installs the R packages without rv
*.tar.gz             R packages not available elsewhere (nlcor, rankPatterns)
```

## Requirements

- [uv](https://docs.astral.sh/uv/), which installs Python 3.10 and the package versions of `uv.lock`
- R 4.6 and [rv](https://github.com/A2-ai/rv) 0.23.3, which installs the package versions of `rv.lock` into the project
  folder (only to recompute the measures implemented in R)

```
uv sync
rv sync
```

On Windows, add the folders of `rv.exe` and of R (`bin`) to the PATH. In PowerShell, type `rv.exe` in place of `rv`, which
there is an alias of another command.

Without uv, use Python 3.10 and `pip install -r requirements.txt`, and drop `uv run` from the commands below. Without rv,
run `Rscript install_packages.R` and replace `rv run` with `Rscript`.

The CRAN packages come from a snapshot of 1 December 2026 and the GitHub packages from fixed commits:

| Source | Packages |
| --- | --- |
| CRAN | acepack, Ball, correlation, DescTools, FORD, ggplot2, KernSmooth, lancor, minerva, princurve, qad, RDM, Taba, testforDEP, wdm, writexl, XICOR |
| CRAN archive | GiniDecompLY, HHG (required by aLDG), independence |
| GitHub | [aLDG](https://github.com/JINJINT/aLDG), [canova](https://github.com/liyistat/canova), [rcd](https://github.com/liyi-1989/rcd) |
| This repository | nlcor 2.3, by Chitta Ranjan and Devleena Banerjee (its GitHub repository no longer exists), and rankPatterns 1.0, by Y. X. Rachel Wang and Jane W. Liang |

Several packages are compiled from source: on Windows, install
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) first.

## Data

The DREAM5 networks come from [Synapse syn2787209](https://www.synapse.org/#!Synapse:syn2787209) (Marbach et al.,
*Nature Methods* 9, 796–804, 2012). The files used by the pipeline are in `data/`; see [data/README.md](data/README.md).
The simulated dataset is described in [synthetic/data/README.md](synthetic/data/README.md).

## Results

`results/` holds the tables and figures reported in the paper, and no script changes it. `results/extra/` has additional
figures that are not in the paper, mostly of the *in silico* network. The first script to run copies the tables to
`output/`, where everything recomputed is written; compare the two folders to check a run. Set the environment variables
`GRN_DATA` and `GRN_RESULTS` to use other folders in place of `data/` and `output/`.

## Running

Run the commands from the root of the repository. `--network` is `ecoli` or `insilico`. Times are approximate, for a
10-core desktop.

### 1. DREAM5 scores

```
uv run python analysis/00_prepare_data.py --network ecoli --discretize
uv run python measures/python/run_network.py --network ecoli
uv run python measures/python/run_network.py --network ecoli --pvalues
rv run measures/R/run_network.R --network ecoli
rv run measures/R/run_network.R --network ecoli --pvalues
```

Repeat with `--network insilico`; the `--pvalues` steps are needed only for *E. coli*. Computing every score takes from
minutes (Pearson) to days (HHG, KMERF, MGC, RMD, empirical likelihood). Measures can be given by name, and `--tfs`,
`--targets` and `--pairs` restrict the run to the first ones:

```
uv run python measures/python/run_network.py --network ecoli --tfs 2 --targets 5 --output check HHG
rv run measures/R/run_network.R --network ecoli --tfs 2 --targets 5 --output check Blomqvist gini
```

### 2. DREAM5 analysis

| Step | Script | Output | Time |
| --- | --- | --- | --- |
| Ranks of the gold-standard pairs | `01_unify_results.py` | | 5 min |
| Choice of top *n* | `02_topn_kneedle.py` | Fig. 1 | < 1 min |
| MRR, coverage, AUROC, AUPRC | `03_performance.py` | Figs. 4, 12; Table 3 | 4 min |
| Minimal subset of measures | `04_ilp.py` | Fig. 11; Supplementary 5 | 1 min |
| Cross-validation of λ | `05_cross_validation.py` | Fig. 2 | hours; `--plot-only` only redraws it |
| Sensitivity to *n* | `06_sensitivity.py` | Table 2 | 1 min |
| CLR significance | `07_clr.py` | Figs. 5, 6, 13, 14; Tables 7, 8 | 10 min |
| Recovered and missed regulations | `08_network_figure.py` (*E. coli*) | Fig. 7 | 3 min |
| Detections per regulation | `09_unique_detections.py` | Figs. 3, 8, 15 | < 1 min |
| Similarity between measures | `10_similarity.py` | Figs. 9, 10 | 10 min |
| Comparison of the networks | `11_compare_networks.py` (both) | Tables 4–6 | < 1 min |
| GO annotation | `12_go_annotation.py` (*E. coli*) | | 1 min |
| GO enrichment | `13_go_enrichment.py` (*E. coli*) | Figs. 16–18; Supplementary 6 | < 1 min |
| Taxonomy | `14_taxonomy.py` | Fig. 19 | < 1 min |
| Timeline | `15_timeline.py` | Fig. 20 | < 1 min |
| Workflow | `16_workflow.py` | Fig. 21 | < 1 min |
| Regulations found by all measures | `17_supplementary_scatter.py` | Supplementary 3 | 1 min |
| Substitutions in the ILP subset | `18_substitutions.py` (both) | `comparison/substitutions.csv`, `metric_correlation.csv` | < 1 min |
| Borda consensus | `19_consensus.py` | `consensus.csv` | 6 min |

Scripts 00–07, 09, 10, 17 and 19 take `--network`:

```
uv run python analysis/01_unify_results.py --network ecoli
uv run python analysis/01_unify_results.py --network insilico
```

The others take no argument. Run all steps up to 10 for both networks before scripts 11 and 18. Scripts 01, 03, 05–07
and 19 need the score matrices or files derived from them; the rest run from the tables of the paper, once
`00_prepare_data.py` has been run.

### 3. Simulated data

```
uv run python synthetic/run_measures.py --n 50
rv run synthetic/run_measures.R --n 50
uv run python synthetic/summarize.py
uv run python synthetic/plot_power.py
```

Repeat the first two commands for `--n 100` and `--n 1000`. They take from minutes (n = 50, simple measures) to days
(n = 1,000, KMERF). To check a few replicates only (delete `data/synthetic` before running `summarize.py`):

```
uv run python synthetic/run_measures.py --n 50 --replicates 3 --functions linear exponential
rv run synthetic/run_measures.R --n 50 --replicates 3 --functions linear,exponential Blomqvist gini
```

`summarize.py` writes the mean scores (Supplementary 1), the power at α = 0.01 and Table 1; without newly computed
scores, it rebuilds Table 1 from the mean scores of the paper. `plot_power.py` draws the power curves
(Supplementary 2). `generate.py --n 50` simulates a new dataset with a fixed seed; the dataset of the paper is the one
in `synthetic/data`.

## Reproducibility

The lock files fix the package versions and every script uses fixed seeds, so repeated runs in the same environment give the same values. Deterministic measures
reproduce the published scores to machine precision. Some of the published scores were computed without a seed, and
recomputing them gives slightly different values: RDC, Linfoot, aLDG, Chatterjee's ξ with ties, g-correlation, copula
statistic, KMERF and permutation p-values. CAGC fits its curve iteratively, and a few pairs change slightly with the
version of R or princurve.

## License

Code under the [MIT license](LICENSE). The DREAM5 data belong to their authors.

## Contact

Please open an issue in this repository.
