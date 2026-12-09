import pandas as pd
from dataset import RAW, RESULTS, SIZES, TARGETS
from functions import FUNCTIONS

from common.measures import LABELS

ALPHA = 0.01
NOISE = dict(zip(TARGETS, (0, 0.3, 0.65, 1.0, 1.65)))
SCORE_LEVELS = (0, 0.3, 0.65, 1.0)
G_CORRELATION = "gcorrelation"
UNDEFINED = {("Correlation_principal_curve", 100, "exponential", 0): 0.0}


def collect(folder, reduce):
    parts = []
    for n in SIZES:
        for path in sorted((RAW / f"n{n}" / folder).glob("*.csv")):
            table = pd.read_csv(path).reindex(columns=["function", *TARGETS])
            values = reduce(table).groupby(table.function).mean().reindex(list(FUNCTIONS)).rename(columns=NOISE)
            values = values.rename_axis("function").reset_index().melt("function", var_name="noise", value_name="value")
            parts.append(values.assign(measure=path.stem, n=n))
    table = pd.concat(parts)[["measure", "n", "function", "noise", "value"]]
    for key, value in UNDEFINED.items():
        table.loc[(table[["measure", "n", "function", "noise"]] == key).all(axis=1), "value"] = value
    return table


def score_table(means):
    values = means[means.noise.isin(SCORE_LEVELS)].copy()
    rescaled = values.measure == G_CORRELATION
    values.loc[rescaled, "value"] = (values.value[rescaled] - 0.5) / 0.5
    wide = values.pivot_table(index=["measure", "n", "noise"], columns="function", values="value")
    score = wide.drop(columns="random").mean(axis=1) - wide.random
    table = score.groupby(["measure", "n"]).mean().unstack()
    table["average"] = table.mean(axis=1)
    table.insert(0, "name", [LABELS[m] for m in table.index])
    return table.sort_values("average", ascending=False)


def main():
    RESULTS.mkdir(parents=True, exist_ok=True)
    if RAW.exists():
        collect("measure", lambda t: t[TARGETS].abs()).to_csv(RESULTS / "mean_scores.csv", index=False)
        collect("test", lambda t: (t[TARGETS] <= ALPHA).astype(float)).to_csv(RESULTS / "power.csv", index=False)
    table = score_table(pd.read_csv(RESULTS / "mean_scores.csv"))
    table.to_csv(RESULTS / "table1.csv")
    print(table.round(2).to_string(index=False))


if __name__ == "__main__":
    main()
