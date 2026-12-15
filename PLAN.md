# fortsheet delivery plan

fortsheet depends on [fortstd](https://github.com/lazy-fortran/fortstd),
[fortooxml](https://github.com/lazy-fortran/fortooxml) and
[fortnum](https://github.com/lazy-fortran/fortnum). Its operations are reachable
through the Fortran API, the C interface, the `fortoffice` command and MCP
tools with the names and arguments of
[helpy](https://github.com/sloppy-org/helpy)'s `sheet_*` tools.

## S1: cells and CSV

- [ ] Sparse cell store with values, formulas and formats.
- [ ] CSV read and write.

Acceptance: CSV files generated with quoting, embedded line breaks and UTF-8
round-trip unchanged.

## S2: formulas

- [ ] Formula parser for the formula syntax stored in xlsx (ECMA-376 Part 1,
      section 18.17) with A1 references.
- [ ] Dependency graph with recalculation of only the affected cells, in
      parallel where independent.
- [ ] Arithmetic, logical, text, lookup and statistical functions, with
      numerics from fortnum.

Acceptance: for generated sheets, the values agree with LibreOffice's, read
headless as a reference in tests only.

## S3: xlsx

Depends on fortooxml X4.

- [ ] xlsx read and write through fortooxml, cell edits patched without loss.
- [ ] `read_range`, `set_range`, `set_formulas`, `recalc` with helpy's output.

Acceptance: changing one cell of a generated workbook changes only that cell
and the cached values of its dependents, and LibreOffice reads the new values.
