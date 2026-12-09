# Data

## DREAM5 networks

| File | Content |
| --- | --- |
| `ecoli/dream5_ecoli.zip` | Network 3 (*E. coli*): 805 arrays, 4,511 genes, 334 candidate TFs |
| `insilico/dream5_insilico.zip` | Network 1 (*in silico*): 805 arrays, 1,643 genes, 195 candidate TFs |
| `*/negatives.tsv` | Balanced sample of negative pairs used in the CLR analysis (`07_clr.py --sample-negatives` redraws it) |

Each archive holds the expression matrix, transcription factor list, gene identifiers, chip features and gold
standard of the DREAM5 network inference challenge, as distributed at
[Synapse syn2787209](https://www.synapse.org/#!Synapse:syn2787209). Please cite:

> Marbach D, Costello JC, Küffner R, et al. Wisdom of crowds for robust gene network inference.
> *Nature Methods* 9, 796–804 (2012). https://doi.org/10.1038/nmeth.2016

`analysis/00_prepare_data.py` unpacks them into `raw/` and writes, in `ecoli/` and `insilico/`:
`expression.tsv`, `gold_standard.tsv`, `targets.txt` and (with `--discretize`) `expression_discrete.tsv`.

## Score matrices

The measure scripts write one TF × target matrix per measure to `<network>/scores/Result_<measure>.xlsx`, with the
p-values in `Result_<measure>_significance.xlsx`. They take about 1.1 GB for both networks and are not versioned.
Permutation p-values computed only for the gold-standard regulations go to `<network>/pairs/`.

## Gene Ontology

`ecoli/go_sources.zip` holds the files used in the paper: the EcoCyc annotation (GO Consortium, generated on 5 January
2026), the ontology (release of 26 July 2026) and the UniProt identifiers (release 2026_04).
`analysis/12_go_annotation.py` unpacks them into `go/`.
