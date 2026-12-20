# fortsheet

Spreadsheets in Fortran: cells, formulas and recalculation, read from and
written to CSV and xlsx. xlsx goes through
[fortooxml](https://github.com/lazy-fortran/fortooxml), so styles and parts that
fortsheet does not touch stay byte-identical. Numerical functions come from
[fortnum](https://github.com/lazy-fortran/fortnum). fortsheet has no UI.
[fortoffice](https://github.com/lazy-fortran/fortoffice)'s sheet kind shows it.

It reads and writes CSV and calculates formulas (arithmetic, comparisons,
texts, logic, lookups, statistics) as Excel and LibreOffice do, again only for
the cells an edit affects. xlsx follows; [PLAN.md](PLAN.md) gives the order.

fortsheet is MIT licensed ([LICENSE](LICENSE)).
