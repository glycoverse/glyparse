# Changelog

## glyparse (development version)

- New
  [`parse_smiles()`](https://glycoverse.github.io/glyparse/dev/reference/parse_smiles.md)
  function to parse glycan SMILES sequences.
  ([\#63](https://github.com/glycoverse/glyparse/issues/63))

- [`parse_strucgp_struc()`](https://glycoverse.github.io/glyparse/dev/reference/parse_strucgp_struc.md)
  rejects unmatched depth markers and malformed content instead of
  silently turning truncated input into valid structures.
  ([\#60](https://github.com/glycoverse/glyparse/issues/60))

- [`parse_pglyco_struc()`](https://glycoverse.github.io/glyparse/dev/reference/parse_pglyco_struc.md)
  and
  [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  reject structures with unclosed pGlyco branches instead of silently
  accepting truncated input.
  ([\#59](https://github.com/glycoverse/glyparse/issues/59))

- [`parse_iupac_short()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_short.md)
  now preserves the base monosaccharide’s donor carbon for modified
  residues, such as C2 for `Neu5Ac9Ac` and `Fru6S`, instead of
  incorrectly defaulting to C1.

## glyparse 1.0.1

CRAN release: 2026-10-31

- Fix a potential issue of the C++ code detected by memory sanitizers on
  M1 mac.

## glyparse 1.0.0

CRAN release: 2026-10-30

### Breaking changes

- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md),
  [`parse_kcf()`](https://glycoverse.github.io/glyparse/dev/reference/parse_kcf.md),
  [`parse_linucs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_linucs.md),
  [`parse_pglyco_struc()`](https://glycoverse.github.io/glyparse/dev/reference/parse_pglyco_struc.md),
  [`parse_strucgp_struc()`](https://glycoverse.github.io/glyparse/dev/reference/parse_strucgp_struc.md),
  and
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  always validate parsed structures. Their `validate` argument is
  deprecated and warns when supplied; remove it from calls.

### Minor improvements and bug fixes

- Most format parsers, IUPAC converters, and automatic format detection
  now use native code for faster batch processing. Installing from
  source requires a C++17 compiler and glyrepr \>= 1.2.0.
  ([\#54](https://github.com/glycoverse/glyparse/issues/54),
  [\#55](https://github.com/glycoverse/glyparse/issues/55))
- Large native parsing and normalization batches use up to two CPU
  workers. Set `options(glyparse.threads = 1L)` for serial decoding or
  choose up to 64 workers; see
  [`?glyparse_options`](https://glycoverse.github.io/glyparse/dev/reference/glyparse_options.md).
  ([\#55](https://github.com/glycoverse/glyparse/issues/55))
- [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  processes each detected format in a batch while preserving input
  order, names, missing values, and failure handling.
  ([\#54](https://github.com/glycoverse/glyparse/issues/54))
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  and
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  parse large batches faster and report repeated non-root alditol
  warnings once per batch.
  ([\#55](https://github.com/glycoverse/glyparse/issues/55))
- IUPAC parsers and their
  [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  paths now show parsing progress during structure construction when
  `progress = TRUE`.
  ([\#56](https://github.com/glycoverse/glyparse/issues/56))

## glyparse 0.8.1

CRAN release: 2026-08-28

### New features

- Graph-based parsers gain a `validate` argument to skip graph
  validation for trusted inputs.
  ([\#36](https://github.com/glycoverse/glyparse/issues/36))
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now supports floating glycan substructures represented by `UND`
  sections, uses implicit floating parts when every main-tree node is a
  candidate parent, and excludes explicit candidates whose acceptor
  positions are already occupied.
  ([\#40](https://github.com/glycoverse/glyparse/issues/40))
- New
  [`parse_gwb()`](https://glycoverse.github.io/glyparse/dev/reference/parse_gwb.md)
  parses GlycoWorkbench (GWB/GWS) sequences, including branches,
  substituents, furanose and configured residues, reducing-end alditols,
  and uncertain antennae.
  [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  now detects these sequences.
  ([\#48](https://github.com/glycoverse/glyparse/issues/48))
- [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now supports floating monosaccharides and subtrees, including implicit
  all-main attachment domains and filtered explicit candidate parents.
  It also recognizes generic nonulosonic acids and sialic acids with
  unknown ring closure.
  ([\#40](https://github.com/glycoverse/glyparse/issues/40))

### Minor improvements and bug fixes

- Parsers now preserve explicit furanose forms as `glyrepr`
  monosaccharide names such as `Galf`, `GlcfNAc`, and `Neuf5Ac` across
  IUPAC, GlyCAM IUPAC, GlycoCT, WURCS, LINUCS, Linear Code, and KCF
  inputs. ([\#41](https://github.com/glycoverse/glyparse/issues/41))
- Parsers now preserve unusual monosaccharide configurations using
  `glyrepr` names such as `D-Fuc`, `L-Gul`, and `D-Fucf`, while
  unprefixed names retain their natural configurations.
  ([\#43](https://github.com/glycoverse/glyparse/issues/43),
  [\#44](https://github.com/glycoverse/glyparse/issues/44))
- [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  and all format-specific parsers now preserve generic and concrete
  residues mixed within a glycan and across parsed vectors.
  ([\#50](https://github.com/glycoverse/glyparse/issues/50))
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  and
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now preserve declared floating candidate-parent domains in global
  floating-parent structures: GlycoCT `UND` parents remain restricted to
  the main graph, while WURCS parents may target other floating
  components.
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  and
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now preserve floating substituents with unresolved parent residues,
  including their chemistry, carbon positions, and candidate parents.
  ([\#45](https://github.com/glycoverse/glyparse/issues/45))
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  and
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now recognize the `xylHex` encoding of fucose.
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md),
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md),
  [`parse_iupac_compact()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_compact.md),
  [`parse_iupac_condensed()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_condensed.md),
  [`parse_linucs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_linucs.md),
  and
  [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  now preserve alditol reducing ends in parsed structures.
  ([\#46](https://github.com/glycoverse/glyparse/issues/46))
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now normalizes symmetric `Man-ol` acceptor positions so equivalent
  GlycoCT linkages parse consistently.
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now preserves repeated and alternative-position substituents,
  distinguishes N-acetyl and N-glycolyl from acetyl, maps generic `HexA`
  and `HexN` residues, and rejects unrepresentable non-alditol
  open-chain residues explicitly.
  ([\#47](https://github.com/glycoverse/glyparse/issues/47))
- [`parse_iupac_extended()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_extended.md)
  now accepts abbreviated generic reducing ends such as `?-Hex`,
  `?-HexNAc`, and `?-HexN`, as well as slash-ambiguous acceptor
  positions such as `4/?`.
- [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now accepts direct phosphate and alternative-position substituent
  encodings, preserves generic-root anomer positions, and orients
  ambiguous linkages using alditol-aware donor semantics.
  ([\#47](https://github.com/glycoverse/glyparse/issues/47))
- Parser functions now batch vector normalization and structure
  construction, improving performance for repeated and distinct inputs.
  ([\#36](https://github.com/glycoverse/glyparse/issues/36))
- [`parse_glycam_iupac()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycam_iupac.md)
  now parses large input vectors about five times faster.
  ([\#49](https://github.com/glycoverse/glyparse/issues/49))
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  and
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now reuse indexed residue matching and cached classification to
  improve parsing performance.
  ([\#37](https://github.com/glycoverse/glyparse/issues/37))

## glyparse 0.7.1

CRAN release: 2026-07-08

### Minor improvements and bug fixes

- Parser output now uses `glyrepr`’s public structure constructor,
  preventing tidyverse joins on parsed structures from failing with
  `glyrepr` 0.13.0.
  ([\#33](https://github.com/glycoverse/glyparse/issues/33))

## glyparse 0.7.0

CRAN release: 2026-07-06

### New features

- [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  now detects GlyCAM IUPAC, IUPAC-compact, KCF, and LINUCS structures
  and routes them to the corresponding parser
  ([\#26](https://github.com/glycoverse/glyparse/issues/26),
  [\#28](https://github.com/glycoverse/glyparse/issues/28),
  [\#30](https://github.com/glycoverse/glyparse/issues/30),
  [\#31](https://github.com/glycoverse/glyparse/issues/31)).
- Parser functions gain a `progress` argument for opt-in progress bars
  when parsing large inputs
  ([\#29](https://github.com/glycoverse/glyparse/issues/29)).
- New
  [`parse_glycam_iupac()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycam_iupac.md)
  parses GlyCAM IUPAC structures
  ([\#25](https://github.com/glycoverse/glyparse/issues/25),
  [\#27](https://github.com/glycoverse/glyparse/issues/27)).
- New
  [`parse_iupac_compact()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_compact.md)
  parses IUPAC-compact structures
  ([\#28](https://github.com/glycoverse/glyparse/issues/28)).
- New
  [`parse_kcf()`](https://glycoverse.github.io/glyparse/dev/reference/parse_kcf.md)
  parses KCF structures
  ([\#30](https://github.com/glycoverse/glyparse/issues/30)).
- New
  [`parse_linucs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_linucs.md)
  parses LINUCS structures
  ([\#31](https://github.com/glycoverse/glyparse/issues/31)).

### Minor improvements and bug fixes

- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now accepts space-separated GlycoCT records, such as records stored in
  CSV exports
  ([\#24](https://github.com/glycoverse/glyparse/issues/24)).
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now parses GlycoCT alditol residues as regular reducing-end glycans
  with unknown anomer configurations
  ([\#22](https://github.com/glycoverse/glyparse/issues/22)).
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now supports generic GlycoCT `HEX`, N-acetylated `HEX`, deoxy-`HEX`,
  and sialic acid descriptors, including direct `n-sulfate` substituents
  on amino sugars
  ([\#24](https://github.com/glycoverse/glyparse/issues/24)).
- [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now parses WURCS alditol residues as regular reducing-end glycans with
  unknown anomer configurations
  ([\#21](https://github.com/glycoverse/glyparse/issues/21)).
- [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now supports additional generic residue descriptors, ambiguous sialic
  acid descriptors, and uppercase residue IDs for large structures
  ([\#23](https://github.com/glycoverse/glyparse/issues/23)).

## glyparse 0.6.1

CRAN release: 2026-06-20

### Minor improvements and bug fixes

- [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now supports ambiguous `u` residues and unknown ring closure residues
  (`?` ring position).
- [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now correctly handles WURCS N-sulfate substituent codes
  (`*NSO/3=O/3=O`).
- [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  now preserves unknown reducing-end ring positions and matches amino
  sugars with unknown ring bounds.

## glyparse 0.6.0

CRAN release: 2026-04-29

### New features

- Add a `on_failure` parameter to all parser functions. When
  `on_failure = "error"`, the parser will throw an error when it
  encounters an unparsable string. When `on_failure = "na"`, the parser
  will return NA for unparsable strings. The default is “error”, for
  backwards compatibility.

## glyparse 0.5.7

CRAN release: 2026-03-14

### Minor improvements and bug fixes

- [`parse_iupac_extended()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_extended.md)
  now accepts input with plain text equivalents (“alpha”, “beta”,
  “-\>”). ([\#10](https://github.com/glycoverse/glyparse/issues/10))

## glyparse 0.5.6

CRAN release: 2026-02-24

### Minor improvements and bug fixes

- Parser functions are now significantly faster (10-30x) for large
  inputs.
- Replaced deprecated
  [`dplyr::case_match()`](https://dplyr.tidyverse.org/reference/case_match.html)
  with
  [`dplyr::recode_values()`](https://dplyr.tidyverse.org/reference/recode-and-replace-values.html)
  in parsers to prevent warnings.

## glyparse 0.5.5

CRAN release: 2026-02-04

### Minor improvements and bug fixes

- All parser functions now preserve names of input character vectors.
- All parser functions now supports NA values in the input character
  vectors.

## glyparse 0.5.4

CRAN release: 2026-01-27

### Minor improvements and fixes

- Adapt to glyrepr 0.10.0.

## glyparse 0.5.3

CRAN release: 2025-11-04

### Minor improvements and fixes

- Prepare for release on CRAN.

## glyparse 0.5.2

### Minor improvements and fixes

- glyaprse now depends on the CRAN version of glyrepr.

## glyparse 0.5.1

### Minor improvements and fixes

- [`parse_iupac_extended()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_extended.md)
  and
  [`parse_iupac_short()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_short.md)
  now support generic monosaccharides, e.g. “Hex”, “HexNAc”, “HexN”.

## glyparse 0.5.0

### New features

- Add
  [`parse_linear_code()`](https://glycoverse.github.io/glyparse/dev/reference/parse_linear_code.md)
  to parse Linear Code strings.
- [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  now supports Linear Code strings.

### Minor improvements and fixes

- Revise the documentations of all parsers to be more accurate about
  return value type.

## glyparse 0.4.5

### Minor improvements and fixes

- Fix the bug that linkages like “1→3/4” cannot be parsed by
  [`parse_iupac_extended()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_extended.md).
- Fix the bug that linkages like “b1-a3\|a4” cannot be parsed by
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md).
- Fix the bug that linkages like “a3/4” cannot be parsed by
  [`parse_iupac_short()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_short.md).
- Fix the bug that linkages like “3:3o(3\|6+1)4d” cannot be parsed by
  [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md).

## glyparse 0.4.4

### Minor improvements and bug fixes

- Update dependencies to depend on release versions of glycoverse
  packages.

## glyparse 0.4.3

### Minor improvements and fixes

- Fix bugs introduced by the breaking changes in `glyrepr` v0.7.0.

## glyparse 0.4.2

### Minor improvements and fixes

- Fix some incorrect structure strings in vignettes.

## glyparse 0.4.1

### Minor improvements and fixes

- Fix some incorrect structure strings in tests and documentations.
- Remove some legacy documentations.

## glyparse 0.4.0

### Breaking changes

- [`parse_iupac_condensed()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_condensed.md)
  and
  [`parse_iupac_short()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_short.md)
  now require the reducing-end monosaccharide to have anomer
  information. For example, “Neu5Ac(a2-” and “Neu5Aca-” are valid, but
  “Neu5Ac” is not.

## glyparse 0.3.1

### Minor improvements and fixes

- [`parse_pglyco_struc()`](https://glycoverse.github.io/glyparse/dev/reference/parse_pglyco_struc.md)
  now support “aH” and “pH” monosaccharides.

## glyparse 0.3.0

### New features

- Add
  [`auto_parse()`](https://glycoverse.github.io/glyparse/dev/reference/auto_parse.md)
  to automatically detect and parse different glycan structure string
  formats.

### Minor improvements and fixes

- Better error messages. Before:

  ``` r
  > parse_iupac_condensed("bad_glycan")
  ```

      Error in `purrr::map()` at glyparse/R/struc-parser-wrapper.R:13:3:
      ℹ In index: 1.
      Caused by error in `value[[3L]]()`:
      ! Could not parse IUPAC-condensed string: {.val {x}}
      ℹ Invalid characters or format in IUPAC-condensed string
      Run `rlang::last_trace()` to see where the error occurred.

  Now:

  ``` r
  > parse_iupac_condensed("bad_glycan")
  ```

      Error in `parse_iupac_condensed()`:
      ! Can't parse: "bad_glycan"
      Run `rlang::last_trace()` to see where the error occurred.

## glyparse 0.2.1

### Minor improvements and fixes

- Update README.
- A “Get Started” vignette is added.

## glyparse 0.2.0

### Major improvements

- Add
  [`parse_glycoct()`](https://glycoverse.github.io/glyparse/dev/reference/parse_glycoct.md)
  to parse glycans in GlycoCT format.

## glyparse 0.1.2

### Minor improvements

- [`parse_iupac_short()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_short.md),
  [`parse_iupac_extended()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_extended.md),
  [`parse_iupac_condensed()`](https://glycoverse.github.io/glyparse/dev/reference/parse_iupac_condensed.md),
  [`parse_wurcs()`](https://glycoverse.github.io/glyparse/dev/reference/parse_wurcs.md)
  now support multiple substituents on the same monosaccharide, to align
  with the updates in `glyrepr` v0.5.0.
