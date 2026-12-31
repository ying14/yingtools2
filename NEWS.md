# yingtools2 (development version)

* `scale_fill_taxonomy()` and `scale_color_taxonomy()` get the data and taxon column from the plot for all geoms, e.g.
  `geom_point() + scale_color_taxonomy("Bacterial Taxa")`. Add the scale after the geom if the data or `aes()` are within
  the geom. `data` is still needed if the plot data does not have the taxonomy columns.
* `guide_taxonomy()`:
    * The legend now looks the same for all geoms: a strip of colors with no gaps. This changes legends for geoms such as
      `geom_col()` and `geom_point()`; use `key.type="layer"` for the previous behavior.
    * `brackets` draws labelled brackets around groups, e.g. `brackets=list("Clostridia"=c("Lachnospiraceae (family)",
      "Oscillospiraceae (family)","Eubacteriales (order)"))`. By default, they are next to the colors, with text along the
      bracket. Use `bracket.position="labels"` to place them next to the labels, and `bracket.text` (`"vertical"` or
      `"horizontal"`) for the text direction.
    * `downwards=TRUE` now rotates the title and labels, and uses one row by default. Anything specified in `theme()` is kept.
    * `position` works (e.g. `position="bottom"`). Before, it always gave an error.
* Taxonomy fill and color scales can be used in the same plot, with one shared legend.
* `geom_taxonomy()` fixes:
    * With `show.ribbon=TRUE`, a sample with no reads is shown as an empty bar. Before, all of its values were missing.
    * A plot with no data is drawn as an empty panel, instead of giving an error.
    * Clearer errors if `y` is not a number (use `coord_flip()` for horizontal bars), and for fitted labels in polar coordinates.
* `phy.collapse.bins()` fixes:
    * Criteria can use `min.pctseqs` and `min.numseqs`. Before, these always gave an error.
    * Clear error if `level` is not between 1 and the number of ranks.
* `get.taxonomy.colordata()` shows the invalid colors in its error message.
* `info()` and `compare()` work for factors. Before, they gave an error.
* `as.phylo.formula2()` works if the taxonomy columns are factors.
* `phy.ordinate()` with `method="CAP"` works after the logistf package has been loaded.
* `list.all.exported.functions()` works if an installed package uses `import(pkg, except=...)`. Before, it gave an error.
* `timeit()` works when R is not interactive, e.g. in `Rscript` or knitted documents.
* Help examples can be run as is; many needed packages that were not loaded, or had mistakes.

# yingtools2 0.0.2.1

* `pretty_power10()` no longer labels some powers of 10 one too low (e.g. 10^8 shown as 10^7). This happened
  when floating point error left a break just under the power, as on `log_epsilon_trans()` axes.
* `phy.collapse.bins()` fixes:
    * Criteria that evaluate to `NA` now mean "don't collapse". Before, criteria such as `Genus!="Blautia"` could
      merge unrelated taxa into one unnamed bin.
    * phyloseq output keeps all samples, in their original order. Before, samples with no reads were dropped, and
      samples were reordered.
    * In data frame input, a sample with zero reads no longer causes all taxa to be collapsed together.
    * Samples with no reads now give a warning. For phyloseq input, they also now count toward `pct.detectable`,
      `mean.pctseqs` and other stats, so results can differ if you have such samples (e.g. after subsetting taxa).
* `scale_fill_taxonomy()` can be used without `data` and `fill` in plots with `geom_taxonomy()`, which are then taken from
  that layer, e.g. `geom_taxonomy() + scale_fill_taxonomy("Bacterial Taxa",tax.palette=pal)`. If `tax.palette` is also
  left out, the one from `geom_taxonomy()` is used.
* `scale_fill_taxonomy()` and `scale_color_taxonomy()` now have `name` as the first argument, like other ggplot2 scales.
  Before, an unnamed title gave an error.
* `geom_taxonomy()` stacks taxa in the order of the fill scale. The plot data no longer needs taxonomy columns if
  `scale_fill_taxonomy(data=)` is specified. Plots with more than one `geom_taxonomy()` layer, and fill columns where a value
  belongs to more than one palette group (e.g. `Genus="unclassified"`), no longer give an error.

# yingtools2 0.0.2.0

Start of the cleanup toward a public release.

## phyloseq dplyr verbs

* `mutate()` and `filter()` on phyloseq objects now route and evaluate each expression one at a time,
  so later expressions can use columns created earlier in the same call
  (e.g. `mutate(g2=paste(Genus,"x"), g3=paste(g2,"y"))`).
* A `mutate()` expression with no variables (e.g. `mutate(Genus="x")`) now goes to whichever table
  already has that column.
* Expressions that can't be routed to `sample_data` or `tax_table` (e.g. a constant, or
  `str_glue("{x}")`, whose variables are inside a string) still warn and run on `sample_data`, as before.
  Use `mutate_sample_data()` / `mutate_tax_table()` (or the `filter_` versions) to skip the warning.
* `filter_tax_table()` now reports how many samples are left with 0 reads (they are kept unless
  `prune_unused_samples=TRUE`).

## Deprecated and superseded functions

* `stcox()`, `univariate.stcox()`, `logistic()`, `univariate.logistic()`, `createSurvivalFrame()`,
  `survival.frame.atrisk.table()`, `survival.frame.info()`, `geom_kaplanmeier()`, `geom_logrank()`,
  `make.table()`, `select2()`, `occurs.within()`, `regex.widget0()`, `gg.axis.limits()`, `pca.plot()`,
  `lefse.prep()`, `str_extract_all_quotes()` and `get.yt.palette()` are deprecated. They still work, but
  warn (via lifecycle) and name the replacement where there is one.
* `tax.plot()`, `get.tax.palette()`, `get.tax.legend()` and `get.yt.palette2()` are superseded by
  `geom_taxonomy()` / `scale_fill_taxonomy()`. They no longer warn on every call.

## Dependencies

* yingtools2 no longer depends on plyr; the last `plyr::adply()` calls (in `stcox()` and `logistic()`)
  were replaced with equivalent code that gives identical results.
* `DESCRIPTION` now declares every package the code uses. Packages needed only by a few functions
  (dbplyr, devtools, gert, knitr, lazyeval, oneliner, readr, Rtsne, umap) are in Suggests, and those
  functions ask to install them if missing. piggyback is no longer imported.

## New functions

* `pushover_send()` sends a phone notification through the Pushover API (for example when a long
  analysis finishes). Credentials come from the `PUSHOVER_APP_TOKEN` and `PUSHOVER_USER_KEY` environment
  variables. Needs the `httr2` package (Suggests).

## Package metadata

* `DESCRIPTION` uses `Authors@R` (with ORCID) and adds `URL` and `BugReports`.
* Added `CITATION.cff`, so GitHub shows a "Cite this repository" button.
* `DESCRIPTION` declares `Encoding: UTF-8`.

## Documentation

* Help pages for `custom_full_join()` and `%c%` are back (a stray roxygen block and a wrong `@rdname`
  had stopped them being built). `%c%` is now documented with `compare()`, and `get.tax.legend()` with
  `get.tax.palette()`.
* `get_taxonomy_info()` documents its arguments and return value; `scale_fill_taxonomy()` documents `...`.
* Fixed broken links and empty sections that made `devtools::document()` warn.

## Removed

* Old copies of functions are no longer part of the package: `compareOLD()`, `compareOLD.info()`,
  `dt.OLD()`, `cox.old()`, `old3.phy.collapse.bins()`, `inner_join_replace_old()` and the other
  `*_join_replace_old()` functions, and the UPARSE/mothur readers `read.otu.table()`,
  `read.tree.uparse()`, `read.mothur.taxfile()` and `read.uparse.data()`. Their code is kept for
  reference in `attic/` in the GitHub repository.
* Also removed (broken or unused): `custom_inner_join()` (errored on every call), `custom_left_join()`,
  `custom_right_join()` and `get_gitdir_info()` (always errored; use `check_github_projects_status()`).
  `custom_full_join()` stays, since `left_join_replace()` and friends use it.
