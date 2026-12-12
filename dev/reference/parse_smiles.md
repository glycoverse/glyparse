# Parse Glycan SMILES

Parse supported glycan SMILES into a
[`glyrepr::glycan_structure()`](https://glycoverse.github.io/glyrepr/reference/glycan_structure.html)
using native R/C++ code. No chemical toolkit, network request, or
database lookup is required at runtime.

## Usage

``` r
parse_smiles(x, on_failure = "error", progress = FALSE)
```

## Arguments

- x:

  A character vector of GlyCAM IUPAC strings. NA values are allowed and
  will be returned as NA structures.

- on_failure:

  How to handle parsing failures. `"error"` aborts when a structure
  cannot be parsed. `"na"` returns `NA` at invalid positions.

- progress:

  Whether to show a progress bar while parsing.

## Value

A
[`glyrepr::glycan_structure()`](https://glycoverse.github.io/glyrepr/reference/glycan_structure.html)
object.

## Details

The parser reads the atom/bond graph, identifies sugar carbon backbones,
computes tetrahedral configurations from the SMILES neighbor order, and
constructs WURCS residue and linkage descriptors. These descriptors use
the same native residue mappings as
[`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md).
Different atom traversals, branch orders, and ring labels do not change
the result.

Supported inputs are connected tree glycans with unbranched, saturated
carbon backbones of 5–9 atoms and five- or six-membered sugar rings, or
a reducing-end alditol (including terminal-deoxy alditols). Supported
chemistry includes the monosaccharides recognized by
[`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
within this scope, such as hexoses, pentoses, deoxy sugars, hexosamines,
uronic acids, and sialic acids. Supported substituents include amino, N-
and O-methyl/acetyl/glycolyl, neutral sulfate/phosphate groups, and
supported carboxyl derivatives such as methyl esters and amides.
Glycosidic bridges must be O-linked with at least one anomeric endpoint.

Tetrahedral `@` and `@` tags are interpreted relative to their
neighbors, including ring closures. Missing stereochemistry is never
inferred from common sugar identities or a database accession. An
unknown configuration is retained where the `glyrepr` vocabulary can
express it; otherwise the input fails. For non-reducing glycans with
anomeric-to-anomeric bonds, a deterministic root is chosen from the
labeled residue graph. It may differ from a WURCS file's conventional
root without changing the glycan. Alditol carbon chains are numbered
deterministically using amino positions, parent-sugar configuration, and
the complete attached chemistry. Symmetric alditols can therefore have
reflected attachment positions relative to a source WURCS, while
describing the same molecule. Only a root alditol is supported: non-root
alditols fail rather than losing their reduced state.

This is not a general-purpose SMILES reader. Unsupported syntax or
chemistry fails rather than being silently removed: examples include
charges, isotopes, separate explicit hydrogen atoms, aromatic atoms,
stereochemical classes other than tetrahedral `@`/`@`, disconnected
salts, aglycones, open-chain sugars other than supported alditols, non-O
glycosidic bonds, non-anomeric inter-residue bridges, cyclic residue
graphs, and unrecognized modifications. Only neutral C, N, O, S, and P
atoms are accepted. Limits are 10,000 atoms and 52 residues per input.
SMILES are not detected by
[`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md);
call this function explicitly.

## See also

[`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)

## Examples

``` r
# Beta-D-glucose, GlyGen G71142DF / PubChem 64689
glucose <- "C([C@H]1[C@H]([C@H]([C@H]([C@H](O1)O)O)O)O)O"
parse_smiles(glucose)
#> <glycan_structure[1]>
#> [1] L-Tal(b1-
#> # Unique structures: 1
parse_smiles(c(glucose, NA, "not SMILES"), on_failure = "na")
#> <glycan_structure[3]>
#> [1] L-Tal(b1-
#> [2] NA
#> [3] NA
#> # Unique structures: 1
```
