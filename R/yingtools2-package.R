#' @keywords internal
"_PACKAGE"


#' Useful R Functions by Ying
#'
#' Ying's assorted collection of R functions. Primarily useful for manipulation, analysis, and plotting of data, particularly microbiome data.
#'
#' To install/update this package, run: \code{devtools::install_github("ying14/yingtools2")}
#'
#' @author
#' Ying Taur
#'
#' Maintainer: Ying Taur
#' @name yingtools2
#' @rawNamespace import(dplyr, except=recode)
#' @import tidyr
#' @import tibble
#' @import ggplot2
#' @import forcats
#' @import stringr
#' @import phyloseq
#' @import cli
#' @import shiny
#' @rawNamespace import(purrr, except=c(invoke,splice,as_function,`%@%`))
#' @rawNamespace import(rlang, except=c(invoke,flatten,flatten_raw,flatten_dbl,flatten_chr,flatten_lgl,flatten_int,splice))
#' @import grid
#' @importFrom lubridate is.Date is.POSIXct is.POSIXlt is.POSIXt
#' @importFrom scales percent trans_new pvalue rescale
#' @importFrom reshape2 dcast melt
#' @importFrom gridExtra arrangeGrob grid.arrange arrangeGrob marrangeGrob
#' @importFrom lifecycle deprecated
#' @importFrom methods as is new setGeneric setMethod
#' @importFrom stats as.dist as.formula dist fisher.test glm kruskal.test median model.matrix prcomp quantile setNames var wilcox.test
#' @importFrom utils adist combn getFromNamespace getParseData head installed.packages object.size packageVersion write.table
#' @importFrom grDevices col2rgb colorRampPalette colors dev.off hcl png rgb
#' @importFrom graphics text
NULL


#' Pipe operator
#'
#' @importFrom magrittr %>%
#' @name %>%
#' @rdname pipe
#' @export
NULL

