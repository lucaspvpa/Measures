import gzip
import re
import zipfile
from collections import defaultdict

import pandas as pd

from common.config import DATA, NETWORKS

GO = DATA / "go"
ROOTS = {"GO:0008150", "GO:0003674", "GO:0005575"}
ASPECTS = {"biological_process": "BP", "molecular_function": "MF", "cellular_component": "CC"}


def extract_sources():
    with zipfile.ZipFile(DATA / "ecoli" / "go_sources.zip") as archive:
        archive.extractall(GO)


def read_ontology():
    terms, replacement, obsolete = {}, {}, set()
    for stanza in (GO / "go-basic.obo").read_text(encoding="utf-8").split("\n\n"):
        if not stanza.lstrip().startswith("[Term]"):
            continue
        fields = defaultdict(list)
        for line in stanza.strip().splitlines()[1:]:
            key, _, value = line.partition(": ")
            fields[key].append(value.split(" ! ")[0].strip())
        term = fields["id"][0]
        parents = {v.split()[0] for v in fields["is_a"]}
        parents |= {v.split()[1] for v in fields["relationship"] if v.startswith("part_of ")}
        terms[term] = (fields["name"][0], ASPECTS[fields["namespace"][0]], parents)
        replacement |= {alternative: term for alternative in fields["alt_id"]}
        if fields["is_obsolete"] == ["true"]:
            obsolete.add(term)
            if fields["replaced_by"]:
                replacement[term] = fields["replaced_by"][0]
    return terms, replacement, obsolete


def read_annotations():
    columns = ["db", "id", "symbol", "qualifier", "term", "type"]
    with gzip.open(GO / "ecocyc.gaf.gz", "rt", encoding="utf-8") as handle:
        rows = [line.rstrip("\n").split("\t") for line in handle if not line.startswith("!")]
    return pd.DataFrame([[r[i] for i in (0, 1, 2, 3, 4, 11)] for r in rows if len(r) >= 15], columns=columns)


class UniProt:
    def __init__(self):
        table = pd.read_csv(GO / "uniprot_K12_MG1655_reviewed.tsv.gz", sep="\t", dtype=str).fillna("")
        self.primary, self.synonym, self.locus = defaultdict(set), defaultdict(set), {}
        for accession, primary, synonyms, loci, *_ in table.itertuples(index=False):
            if primary:
                self.primary[primary.lower()].add(accession)
            for name in synonyms.split():
                self.synonym[name.lower()].add(accession)
            self.locus |= {locus: accession for locus in loci.split() if re.fullmatch(r"b\d{4}", locus)}

    def find(self, name):
        for source, index in (("primary", self.primary), ("synonym", self.synonym)):
            matches = index.get(name.lower(), ())
            if matches:
                return (next(iter(matches)), source) if len(matches) == 1 else (None, "ambiguous")
        return None, "unmapped"


def map_genes(uniprot):
    genes = pd.read_csv(DATA / "raw" / "net3_gene_ids.tsv", sep="\t", dtype=str, header=0, names=["id", "name"])
    genes = genes[~genes.name.str.startswith("decoy")].copy()
    genes["accession"], genes["source"] = zip(*genes.name.map(uniprot.find))
    duplicated = genes.accession.notna() & genes.duplicated("accession", keep=False)
    genes.loc[duplicated & (genes.source == "synonym"), "accession"] = None
    return genes.dropna(subset="accession")


def map_annotations(annotations, uniprot):
    kept = annotations[(annotations.type == "protein") & annotations.db.isin(["UniProtKB", "EcoCyc"])]
    accessions = {}
    for db, identifier, symbol in kept[["db", "id", "symbol"]].drop_duplicates(["db", "id"]).itertuples(index=False):
        if db == "UniProtKB":
            accessions[db, identifier] = identifier.split("-")[0]
            continue
        accession, _ = uniprot.find(symbol)
        locus = re.match(r"B\d{4}(?=-)", identifier)
        if accession is None and locus:
            accession = uniprot.locus.get(locus.group().lower())
        accessions[db, identifier] = accession
    kept = kept.assign(accession=[accessions[key] for key in zip(kept.db, kept.id)])
    return kept[kept.accession.notna() & ~kept.qualifier.str.contains("NOT")]


def ancestors(term, terms, cache):
    if term not in cache:
        cache[term] = {term}.union(*(ancestors(p, terms, cache) for p in terms[term][2] if p in terms))
    return cache[term]


def main():
    extract_sources()
    terms, replacement, obsolete = read_ontology()
    uniprot = UniProt()
    genes = map_genes(uniprot)
    annotations = map_annotations(read_annotations(), uniprot)
    for _ in range(2):
        annotations["term"] = annotations.term.map(lambda t: replacement.get(t, t))
    annotations = annotations[annotations.term.isin(terms) & ~annotations.term.isin(obsolete)]
    annotations = annotations.merge(genes[["id", "accession"]], on="accession", suffixes=("_source", ""))

    cache, pairs = {}, set()
    for gene, term in annotations[["id", "term"]].drop_duplicates().itertuples(index=False):
        for ancestor in ancestors(term, terms, cache) - ROOTS:
            if terms[ancestor][1] == terms[term][1]:
                pairs.add((ancestor, gene))
    table = pd.DataFrame(sorted(pairs), columns=["term", "gene"])
    table["name"] = table.term.map(lambda t: terms[t][0])
    table["aspect"] = table.term.map(lambda t: terms[t][1])
    table.to_csv(NETWORKS["ecoli"].results / "go_annotation.tsv.gz", sep="\t", index=False)
    print(
        f"{len(genes)} genes mapped, {table.gene.nunique()} annotated, {table.term.nunique()} terms, {len(table)} pairs"
    )


if __name__ == "__main__":
    main()
