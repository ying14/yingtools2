# need this for get.otu.melt to work in package.
# This tells data.table that you as a package developer have designed your code to intentionally
# rely on data.table functionality even though it may not be obvious from inspecting your NAMESPACE file.
.datatable.aware = TRUE

# phyloseq manipulation ---------------------------------------------------

#' Extract Phyloseq sample_data
#'
#' Returns [sample_data][phyloseq::sample_data-class] component from phyloseq object, as a data frame.
#'
#' This basically is similar to the function [phyloseq::sample_data()], but does a few extra things.
#' 1. Converts to a data frame
#' 2. The sample name is stored in a column called `sample`. ([`phyloseq`][`phyloseq::phyloseq-class`] normally stores as a row name)
#' 3. Calculates number of sequences and alpha diversity metrics, if desired.
#'
#' This function is the opposite of [set.samp()], which converts the data frame back into a [sample_data][phyloseq::sample_data-class].
#' Note that if the [`phyloseq`][`phyloseq::phyloseq-class`] object does not contain [sample_data][phyloseq::sample_data-class], a data frame containing a single column, `sample`, is returned.
#' @param phy phyloseq object containing [sample_data][phyloseq::sample_data-class]
#' @param stats logical, whether or not to include summary statistics of samples. Stores `nseqs`, and diversity metrics.
#' @param measures diversity measures to calculate, if stats is `TRUE.` Default: `c("Observed","InvSimpson","Shannon")`
#' @return Data frame containing [sample_data][phyloseq::sample_data-class] data.
#' @examples
#' get.samp(cid.phy)
#' @export
get.samp <- function(phy,
                     stats=FALSE,
                     measures=c("Observed","InvSimpson","Shannon")) {
  requireNamespace("phyloseq",quietly=TRUE)
  if (is.null(sample_data(phy,FALSE)) | is(phy,"otu_table")) {
    #if no sample_data, return single data frame with sample column
    sdata <- tibble(sample=phyloseq::sample_names(phy))
  } else {
    if ("sample" %in% phyloseq::sample_variables(phy)) {stop("YTError: phyloseq sample_data already contains the reserved variable name \"sample\"")}
    sdata <- phyloseq::sample_data(phy) %>% data.frame(stringsAsFactors=FALSE) %>% rownames_to_column("sample") %>% as_tibble()
  }

  if (stats) {
    sdata.newcols <- tibble(nseqs=unname(phyloseq::sample_sums(phy)))
    stat.data <- phyloseq::estimate_richness(phy,measures=measures) %>% as_tibble()
    sdata.newcols <- cbind(sdata.newcols,stat.data)
    names.exist <- intersect(names(sdata.newcols),names(sdata))
    values.all.equal <- map_lgl(names.exist,~{
      all(sdata.newcols[[.x]]==sdata[[.x]],na.rm=TRUE)
    })
    names.exist.and.different <- names.exist[!values.all.equal]
    if (length(names.exist.and.different)>0) {
      # warning("YTWarning: sample data contains columns which will be overwritten with values that look different: ",paste(names.exist.and.different,collapse=", "))
      cli_warn("YTWarning: sample data contains columns which will be overwritten with values that look different: {.var {col_blue(names.exist.and.different)}}")
    }
    sdata <- sdata %>% select(-all_of(names.exist)) %>% cbind(sdata.newcols) %>% as_tibble()
  }
  return(sdata)
}


#' Convert data frame to phyloseq sample_data
#'
#' Use this on data with sample info. The opposite of function get.samp. Make sure it contains variable "sample"
#' @param sdata Data frame to be converted back to [sample_data][phyloseq::sample_data-class]
#' @return formatted [sample_data][phyloseq::sample_data-class].
#' @export
set.samp <- function(sdata) {
  requireNamespace(c("phyloseq"),quietly=TRUE)
  if (!("sample" %in% names(sdata))) {
    cli::cli_abort("YTError: {.pkg sample} not found in data!")
  }
  if (ncol(sdata)==1) {
    return(NULL)
  }
  ss <- sdata %>% column_to_rownames("sample") %>%
    data.frame(stringsAsFactors=FALSE) %>% phyloseq::sample_data()
  return(ss)
}

#' Extract Phyloseq tax_table
#'
#' Creates data.frame from [tax_table][phyloseq::taxonomyTable-class], storing the rownames as variable "otu". The opposite of set.tax function.
#'
#' @param phy phyloseq object containing tax_data
#' @return Dataframe containing tax data
#' @export
get.tax <- function(phy) {
  requireNamespace(c("phyloseq"),quietly=TRUE)
  if (is.null(tax_table(phy,errorIfNULL = FALSE)) | is(phy,"otu_table")) {
    #if no tax_table, return single data frame with otu column
    tdata <- tibble(otu=phyloseq::taxa_names(phy))
  } else {
    tdata <- phyloseq::tax_table(phy) %>% data.frame(stringsAsFactors=FALSE) %>% rownames_to_column("otu") %>% as_tibble()
  }
  return(tdata)
}


#' Convert data frame to phyloseq tax_table
#'
#' Use this on data.frames with tax data. The opposite of get.tax function. Make sure it contains the variable "otu".
#' @param tdata dataframe to be converted back to [tax_table][phyloseq::taxonomyTable-class].
#' @return formatted [tax_table][phyloseq::taxonomyTable-class].
#' @export
set.tax <- function(tdata) {
  requireNamespace(c("phyloseq"),quietly=TRUE)
  if (!("otu" %in% names(tdata))) {
    cli::cli_abort("YTError: {.pkg otu} not found in data!")
  }
  if (ncol(tdata)==1) {
    return(NULL)
  }
  tt <- tdata %>% column_to_rownames("otu") %>%
    as.matrix() %>% phyloseq::tax_table()
  return(tt)
}





#' Extract Phyloseq otu_table
#'
#' Creates data.frame from otu_table, storing the rownames as variable "otu". The opposite of set.tax function.
#'
#' @param phy phyloseq object containing otu_data
#' @param as.matrix if `TRUE`, return matrix (instead of data frame with otu as column)
#' @return Dataframe containing otu table
#' @export
get.otu <- function(phy,as.matrix=TRUE) {
  requireNamespace("phyloseq",quietly=TRUE)

  if (phyloseq::taxa_are_rows(phy)) {
    otu <- phyloseq::otu_table(phy) %>% as("matrix")
  } else {
    otu <- phyloseq::otu_table(phy) %>% t() %>% as("matrix")
  }
  if (as.matrix) {
    return(otu)
  } else {
    # otu.df <- otu %>% data.frame(stringsAsFactors=FALSE,check.names = FALSE) %>% rownames_to_column("otu") %>% as_tibble()
    otu.df <- otu %>% as_tibble(rownames="otu")
    return(otu.df)
  }
}


#' Convert OTU table to phyloseq otu_table
#'
#' Use this on data.frames with tax data. The opposite of get.tax function. Make sure it contains the variable "otu".
#' @param odata otu table (matrix or dataframe with 'otu' column) to be converted back to otu_table.
#' @return formatted [tax_table][phyloseq::taxonomyTable-class].
#' @export
set.otu <- function(odata,taxa_are_rows=TRUE) {
  requireNamespace("phyloseq",quietly=TRUE)
  if (is.data.frame(odata)) {
    if (!("otu" %in% colnames(odata))) {
      cli_abort("YTError: got a data frame without {.var otu} as a column!")
    }
    odata <- odata %>% column_to_rownames("otu") %>% as.matrix()
  }
  odata %>% phyloseq::otu_table(taxa_are_rows=taxa_are_rows)
}



#' Check if phyloseq has refseq
#'
#' @param phy phyloseq object to be checked
#' @return Returns `TRUE` if phyloseq object has a refseq component
#' @export
#' @examples
#' phy.has.refseq(cid.phy)
phy.has.refseq <- function(phy) {
  ref <- refseq(phy,errorIfNULL=FALSE)
  !is.null(ref)
}

#' Use refseq as taxa names for a phyloseq
#'
#' Sets `taxa_names(phy)` to be `refseq(phy)`, if it exists.
#' @param phy phyloseq object to be modified
#'
#' @return modified phyloseq, with `refseq()` as `taxa_names()`.
#' @export
#' @examples
#' library(phyloseq)
#' new.phy <- phy.use.refseq.as.taxanames(cid.phy)
#' head(taxa_names(cid.phy),3)
#' head(taxa_names(new.phy),3)
phy.use.refseq.as.taxanames <- function(phy) {
  if (!phy.has.refseq(phy)) {
    cli::cli_abort("YTError: phyloseq object does not contain refseq() data")
  }
  ref <- refseq(phy) %>% as.character() %>% unname()
  taxa_names(phy) <- ref
  return(phy)
}


#' Convert Phyloseq to Melted OTU x Sample Data
#'
#' Creates OTU+Sample-level data, using phyloseq object (ID=otu+sample)
#'
#' Essentially gives back the OTU table, in melted form, such that each row represents a certain OTU for a certain sample.
#' Adds sample and taxonomy table data as columns. Uses the following reserved varnames: otu, sample, numseqs, pctseqs.
#' Note that phyloseq has a similar function, [phyloseq::psmelt()], but that takes longer.
#' The `get.otu.melt()` now works by performing operations via data table, making it about 30x faster than before.
#'
#' @param phy phyloseq object containing sample data
#' @param filter.zero Logical, whether or not to remove zero abundances. Default `TRUE`.
#' @param tax_data Logical, whether or not to join with `tax_data`. Default `TRUE`.
#' @param sample_data Logical, whether or not to join with [sample_data][phyloseq::sample_data-class]. Default `TRUE`.
#'
#' @return Data frame melted OTU data
#' @export
#' @examples
#' library(phyloseq)
#' get.otu.melt(cid.phy)
get.otu.melt <- function(phy,filter.zero=TRUE,sample_data=TRUE,tax_data=TRUE) {
  requireNamespace(c("phyloseq","data.table"),quietly=TRUE)
  # supports "naked" otu_table as `phy` input.
  otutab = as(phyloseq::otu_table(phy), "matrix")
  if (!phyloseq::taxa_are_rows(phy)) {
    otutab <- t(otutab)
  }
  if (filter.zero) {
    otutab[otutab==0] <- NA_real_
  }
  otudt = data.table::data.table(otutab, keep.rownames = TRUE)
  data.table::setnames(otudt, "rn", "otu")
  # Enforce character otu key
  # note that .datatable.aware = TRUE needs to be set for this to work well.
  otudt[, otuchar:=as.character(otu)]
  otudt[, otu := NULL]
  data.table::setnames(otudt, "otuchar", "otu")
  # Melt count table
  mdt = data.table::melt.data.table(otudt, id.vars = "otu", variable.name = "sample", variable.factor=FALSE, value.name = "numseqs", na.rm = filter.zero)
  # if (filter.zero) {
  #   # Remove zeroes, NAs
  #   mdt <- mdt[numseqs > 0][!is.na(numseqs)]
  # } else {
  #   mdt <- mdt[!is.na(numseqs)]
  # }
  # Calculate relative abundance
  mdt[, pctseqs := numseqs / sum(numseqs), by = sample]
  if(tax_data & !is.null(phyloseq::tax_table(phy, errorIfNULL=FALSE))) {
    # If there is a tax_table, join with it. Otherwise, skip this join.
    taxdt = data.table::data.table(as(phyloseq::tax_table(phy, errorIfNULL = TRUE), "matrix"), keep.rownames = TRUE)
    data.table::setnames(taxdt, "rn", "otu")
    # Enforce character otu key
    taxdt[, otuchar := as.character(otu)]
    taxdt[, otu := NULL]
    data.table::setnames(taxdt, "otuchar", "otu")
    # Join with tax table
    data.table::setkey(taxdt, "otu")
    data.table::setkey(mdt, "otu")
    mdt <- taxdt[mdt]
  }
  if (sample_data & !is.null(phyloseq::sample_data(phy, errorIfNULL = FALSE))) {
    # If there is a sample_data, join with it.
    sampledt = data.table::data.table(as(phyloseq::sample_data(phy, errorIfNULL = TRUE), "data.frame"),keep.rownames=TRUE)
    data.table::setnames(sampledt, "rn", "sample")
    # Enforce character sample key
    sampledt[, samplechar := as.character(sample)]
    sampledt[, sample := NULL]
    data.table::setnames(sampledt, "samplechar", "sample")
    # Join with tax table
    data.table::setkey(sampledt, "sample")
    data.table::setkey(mdt, "sample")
    mdt <- sampledt[mdt]
  }
  mdt <- mdt %>% as_tibble() %>% select(sample,otu,everything())
  return(mdt)
}



#' Convert melted OTU table to phyloseq object
#'
#' @param otu.melt table of taxa x sample abundances, similar to output of `get.otu.melt`
#' @param sample_id sample ID variable. Default `"sample"`.
#' @param taxa_id taxa/OTU ID variable. Default `"otu"`.
#' @param abundance_var abundance variable, used to fill [phyloseq::otu_table()]. Default `"numseqs"`.
#' @param tax_ranks vector of taxonomic ranks to be included in [tax_table][phyloseq::taxonomyTable-class].
#' Default `TRUE` (include tax vars, and try to determine which ones)
#' `FALSE` no tax vars, or a character vector specifying col names to be included.
#' @param sample_vars whether to include sample variables in the data.
#' Can be `TRUE` (include sample vars, and try to determine which ones),
#' `FALSE` no sample vars, or a character vector specifying col names to be included.
#' @return phyloseq object, generated from the `otu.melt` data.
#' @export
#' @examples
#' library(phyloseq)
#' phy <- cid.phy
#' ranks <- rank_names(phy)
#' otu <- get.otu.melt(cid.phy)
#' phy2 <- get.phyloseq.from.melt(otu,tax_ranks=ranks)
#' phy
#' phy2
get.phyloseq.from.melt <- function(otu.melt,
                                   tax_ranks=TRUE,
                                   sample_vars=TRUE,
                                   sample_id="sample",abundance_var="numseqs",taxa_id="otu") {
  # declare.args(otu.melt=get.otu.melt(cid.phy), tax_ranks=rank_names(cid.phy), get.phyloseq.from.melt)
  requireNamespace("phyloseq",quietly=TRUE)
  rows.are.distinct <- is.distinct(otu.melt, !!sym(taxa_id), !!sym(sample_id))
  if (!rows.are.distinct) {
    # stop(str_glue("YTError: rows are not distinct across (sample_id x taxa_id)!"))
    cli_abort("YTError: rows are not distinct across (sample_id x taxa_id)!")
  }
  otu <- otu.melt %>%
    transmute(otu=as.character(!!sym(taxa_id)),
              sample=as.character(!!sym(sample_id)),
              numseqs=!!sym(abundance_var)) %>%
    pivot_wider(id_cols=otu,names_from=sample,values_from=numseqs,values_fill=0)
  phy <- set.otu(otu)

  # browser()
  if (isTRUE(tax_ranks)) { #logical and true
    # determine tax vars
    # message("Attempting to determine tax vars...\n")
    cli_inform("Attempting to determine tax vars...")
    if (is.character(sample_vars)) {
      svars <- sample_vars
    } else {
      svars <- NULL
    }
    vars.to.check <- names(otu.melt)[map_lgl(otu.melt,~is.character(.x) | is.factor(.x))] %>%
      setdiff(c(taxa_id,abundance_var,svars))

    distinct_tax_vars <- otu.melt %>%
      test_if_nonvarying_by_group(id_vars=all_of(taxa_id),test_vars=all_of(vars.to.check)) %>%
      {names(.)[.]} %>% setdiff(taxa_id)
    tax_ranks <- distinct_tax_vars
  } else if (isFALSE(tax_ranks) | is.null(tax_ranks))  {
    #no sample variables
    tax_ranks <- NULL
  } else if (is.character(tax_ranks)) {
    # sample_vars are specified do nothing
    tax_ranks <- setdiff(tax_ranks,taxa_id)
  } else {
    cli_abort("YTError: sample_vars should be a character or logical!")
  }

  if (isTRUE(sample_vars)) { #logical and true
    # determine sample  vars
    cli_inform("Attempting to determine sample vars...")
    vars.to.check <-setdiff(names(otu.melt),c(taxa_id,sample_id,tax_ranks,abundance_var))
    distinct_sample_vars <- otu.melt %>%
      test_if_nonvarying_by_group(id_vars=all_of(sample_id),test_vars=all_of(vars.to.check)) %>%
      {names(.)[.]} %>% setdiff(sample_id)
    sample_vars <- distinct_sample_vars
  } else if (isFALSE(sample_vars) | is.null(sample_vars))  {
    #no sample variables
    sample_vars <- NULL
  } else if (is.character(sample_vars)) {
    # sample_vars are specified do nothing
    sample_vars <- setdiff(sample_vars,sample_id)
  } else {
    cli_abort("YTError: sample_vars should be a character or logical!")
  }
  if (length(tax_ranks)>0) {
    tax <- otu.melt %>% select(otu=!!sym(taxa_id),!!!syms(tax_ranks)) %>% distinct()
    if (anyDuplicated(tax$otu)!=0) {cli_abort("YTError: tax_ranks are not distinct over taxa_id!")}
    phy <- merge_phyloseq(phy,set.tax(tax))
  }

  if (length(sample_vars)>0) {
    samp <- otu.melt %>% select(sample=!!sym(sample_id),!!!syms(sample_vars)) %>% distinct()
    if (anyDuplicated(samp$sample)!=0) {cli_abort("YTError: sample vars are not distinct over sample!")}
    phy <- merge_phyloseq(phy,set.samp(samp))
  }

  leftover.vars <- setdiff(names(otu.melt),c(abundance_var,sample_id,taxa_id,tax_ranks,sample_vars))
  # message(str_glue("sample vars: [{sample_id}]; {paste(sample_vars,collapse=\", \")}"))
  # message(str_glue("tax vars: [{taxa_id}]; {paste(tax_ranks,collapse=\", \")}"))
  # message(str_glue("abundance var: [{abundance_var}]"))
  # if (length(leftover.vars)>0) {
  #   message(str_glue("(vars not used: {paste(leftover.vars,collapse=\", \")})"))
  # }
  samp_var_text <- c(col_green(sample_id),col_blue(sample_vars))
  tax_var_text <- c(col_green(taxa_id),col_blue(tax_ranks))
  abundance_var_text <- col_green(abundance_var)
  leftover_vars_text <- col_grey(leftover.vars)
  cli_alert_info("sample vars: {samp_var_text}")
  cli_alert_info("tax vars: {tax_var_text}")
  cli_alert_info("abundance var: {abundance_var_text}")
  if (length(leftover.vars)>0) {
    cli_alert_info("(vars not used: {leftover_vars_text})")
  }
  return(phy)
}




#' Calculate Abundance from Phyloseq
#'
#' Given a [`phyloseq`][`phyloseq::phyloseq-class`], calculate relative abundance for each sample.
#' `get.abundance` returns data frame with values, `add.abundance` returns phyloseq with values stored in `sample_data`
#' @param phy [`phyloseq`][`phyloseq::phyloseq-class`] object to be analyzed
#' @param ... one or more named taxonomic expressions defining the abundances to be calculated.
#' The expression should use variables from  `tax_table()` and evaluate to logical, to indicate which taxa are to be counted.
#' @param denom an expression specifying the denominator.
#' If there is no denominator, use `denom=NULL` (the default)
#' To calculate relative abundance, use `denom=TRUE`.
#' @return a data frame containing sample identifier and abundance columns
#'
#' @examples
#' library(phyloseq)
#' get.abundance(cid.phy,
#'               entero.nseqs=Genus=="Enterococcus",
#'               proteo.nseqs=Phylum=="Proteobacteria",
#'               denom=TRUE)
#' get.abundance(cid.phy,
#'               entero.pct=Genus=="Enterococcus",
#'               proteo.pct=Phylum=="Proteobacteria",
#'               denom=TRUE)
#' get.abundance(cid.phy,
#'               bact.firm.ratio=Phylum=="Bacteroidetes",
#'               denom=Phylum=="Firmicutes")
#' @export
get.abundance <- function(phy, ..., denom=NULL) {
  requireNamespace("phyloseq",quietly=TRUE)
  vars <- quos(...)
  altnames <- vars %>% map_chr(~paste0("abundance_",as_label(.x))) %>% make.names(unique=TRUE)
  varnames <- names(vars) %>% na_if("") %>% coalesce(altnames)
  denom <- enquo(denom)

  t <- get.tax(phy)
  # otu <- otu_table(phy,taxa_are_rows=FALSE)
  otu <- get.otu(phy)
  if (quo_is_null(denom)) {
    denominator <- 1
  } else {
    select.otus.denom <- t %>% mutate(.dcriteria=!!denom,
                                      .dcriteria=!is.na(.dcriteria) & .dcriteria) %>% pull(.dcriteria)
    denominator <- otu[select.otus.denom,,drop=FALSE] %>% apply(2,sum)
    n.zero.denoms <- sum(denominator==0)
    if (n.zero.denoms>0) {
      warning("YTWarning: ",n.zero.denoms," samples have denominator of zero (may get NaN or Inf values).")
    }
  }
  s <- tibble(sample=sample_names(phy))
  for (i in 1:length(vars)) {
    var <- vars[[i]]
    varname <- varnames[i]
    select.otus <- t %>% mutate(.criteria=!!var,
                                .criteria=!is.na(.criteria) & .criteria) %>% pull(.criteria)
    tax.sums <- otu[select.otus,,drop=FALSE] %>% apply(2,sum)
    abundance <- tax.sums / denominator
    s <- s %>% mutate(!!varname:=unname(abundance))
  }
  return(s)
}



#' @rdname get.abundance
#' @export
add.abundance <- function(phy, ... , denom=NULL) {
  quolist <- quos(...)
  denom <- enquo(denom)
  s <- get.abundance(phy, !!!quolist,denom=!!denom)
  sample_data(phy) <- get.samp(phy) %>% inner_join_replace(s,by="sample") %>% set.samp()
  return(phy)
}






# internal, used for dplyr phyloseq commands
# return TRUE if expression is for sample_data,
#        FALSE if expression for tax_table
# default is for sample_data (with a warning), when the expression has no table vars
# newvar: name of the column being created (mutate), used when the expression itself has no table vars.
eval_phyloseq_expr <- function(expr,phy,error=TRUE,newvar=NULL) {
  # eval.phyloseq.expr <- function(expr) {
  expr_label <- as_label(expr)
  vars.used <- all.vars(expr)
  if (is.null(sample_variables(phy,FALSE))) {
    samp.vars <- "sample"
  } else {
    samp.vars <- c(sample_variables(phy),"sample")
  }
  if (is.null(tax_table(phy,FALSE))) {
    taxa.vars <- "otu"
  } else {
    taxa.vars <- c(rank_names(phy),"otu")
  }

  has.samp.vars <- any(vars.used %in% samp.vars)
  has.taxa.vars <- any(vars.used %in% taxa.vars)
  if (has.samp.vars && has.taxa.vars) {
    if (error) {
      # stop(str_glue("YTError: confusing expression with vars in both tax_table and sample_data: {expr_label}"))
      cli_abort("YTError: confusing expression with vars in both tax_table and sample_data: {.code {expr_label}}")
    } else {
      return(NA)
    }
  }
  if (!has.samp.vars && !has.taxa.vars) {
    # e.g. mutate(Genus="x"): no vars in the expression, but the new column already exists in one table
    newvar <- setdiff(newvar,"")
    if (length(newvar)==1) {
      newvar.in.samp <- newvar %in% samp.vars
      newvar.in.taxa <- newvar %in% taxa.vars
      if (newvar.in.samp && !newvar.in.taxa) {
        return(TRUE) # do samp
      }
      if (newvar.in.taxa && !newvar.in.samp) {
        return(FALSE) # do taxa
      }
    }
    if (error) {
      # deliberate: e.g. str_glue("{x}") hides its vars inside a string, so default to sample_data rather than fail
      cli_warn("YTWarning: confusing expression with no vars in tax_table or sample_data: {.code {expr_label}} (will perform on sample_data)")
      return(TRUE) # do samp
    } else {
      return(NA)
    }
  }
  if (has.samp.vars && !has.taxa.vars) {
    return(TRUE) # do samp
  }
  if (!has.samp.vars && has.taxa.vars) {
    return(FALSE) # do taxa
  }
}


# internal, Convert list of quosures to a label
get_quolist_label <- function(quolist) {
  qnames <- names(quolist)
  qvalues <- quolist %>% map_chr(as_label)
  lbl <- ifelse(qnames=="",qvalues,paste(qnames,"=",qvalues)) %>%
    paste(collapse=", ")
  return(lbl)
}



#' Mutate/Filter/Select for phyloseq object
#'
#' Manipulate `phyloseq` object using `dplyr`-style commands.
#' Operations can be performed on either `sample_data` or `tax_table`,
#' and will automatically determine which one to modify.
#'
#' In `mutate()`, `filter()` and `select()`, each expression's variables are examined, to see if they should be done in `sample_data` or `tax_table`.
#' If an expression contains variables belonging to both, it will raise an error.
#' If an expression does not contain variables that can be ascribed (e.g. a constant like `batch="b1"`, or
#' `str_glue("{x}")`, whose variables are hidden inside a string), it will raise a warning and run the expression on `sample_data`,
#' unless (in `mutate`) the new column already exists in one of the tables, in which case it goes to that table.
#' To skip this step (and the warning), use the explicit versions (`mutate_sample_data()`, `mutate_tax_table()`, `filter_sample_data()`,
#' `filter_tax_table()`, `select_sample_data()`, `select_tax_table()`).
#'
#' `mutate` and `filter` evaluate each expression in `...` one at a time, so a column created by one expression can be used by the next.
#' `select` evaluates `...` as a whole.
#'
#' Filtering samples removes taxa that are no longer present (`prune_unused_taxa=TRUE`). Filtering taxa keeps
#' samples even if they are left with zero reads (`prune_unused_samples=FALSE`), and reports how many there are.
#'
#' @param phy phylseq object to be modified
#' @param ... expressions to be performed in `mutate`/`filter`/`select`.
#' @param verbose whether or not to display info (default `FALSE`)
#'
#' @rdname mutate.phyloseq
#' @export
#' @examples
#' library(tidyverse)
#' cid.phy %>%
#'   mutate(sample_id=paste("Sample",Patient_ID),
#'          genus=paste(Genus,"(Genus)")) %>%
#'   filter(day>=0,
#'          Consistency=="liquid") %>%
#'   select(-taxon,-Genus)
#'
#' # constants can't be routed: this warns and goes to sample_data
#' cid.phy %>% mutate(batch="b1")
#' # the explicit version does the same without the warning
#' cid.phy %>% mutate_sample_data(batch="b1")
mutate.phyloseq <- function(phy, ..., verbose=FALSE) {
  commands <- quos(...)
  for (i in seq_along(commands)) {
    expr <- commands[i]
    # route against the current phy, so columns created by earlier expressions are recognized
    use.samp <- eval_phyloseq_expr(expr[[1]],phy,newvar=names(expr))
    if (use.samp) {
      phy <- phy %>% mutate_sample_data(!!!expr,verbose=verbose)
    } else {
      phy <- phy %>% mutate_tax_table(!!!expr,verbose=verbose)
    }
  }
  return(phy)
}
#' @rdname mutate.phyloseq
#' @export
mutate_sample_data <- function(phy, ..., verbose = FALSE) {
  samp <- get.samp(phy) %>% mutate(...)
  if (verbose) {
    lbl <- get_quolist_label(quos(...))
    cli_text(col_blue("mutate (sample_data)"),": {lbl}")
  }
  if (!identical(sample_names(phy),samp$sample)) {
    cli_text("Note, sample_names() were altered")
    sample_names(phy) <- samp$sample
  }
  if (ncol(samp)>1) {
    sample_data(phy) <- samp %>% set.samp()
  }
  return(phy)
}
#' @rdname mutate.phyloseq
#' @export
mutate_tax_table <- function(phy, ..., verbose = FALSE) {
  if (verbose) {
    lbl <- get_quolist_label(quos(...))
    cli_text(col_blue("mutate (tax_table)"),": {lbl}")
  }
  tax <- get.tax(phy) %>% mutate(...)
  if (!identical(taxa_names(phy),tax$otu)) {
    cli_text("Note, taxa_names() were altered")
    taxa_names(phy) <- tax$otu
  }
  if (ncol(tax)>1) {
    tax_table(phy) <- tax %>% set.tax()
  }
  return(phy)
}



#' @rdname mutate.phyloseq
#' @param prune_unused_taxa whether or not to remove unused taxa after sample filtering. Default is `TRUE`
#' @param prune_unused_samples whether or not to remove unused samples after taxa filtering. Default is `FALSE`
#' @export
filter.phyloseq <- function(phy, ..., prune_unused_taxa=TRUE,prune_unused_samples=FALSE,verbose=FALSE) {
  criteria <- quos(...)
  for (i in seq_along(criteria)) {
    expr <- criteria[i]
    use.samp <- eval_phyloseq_expr(expr[[1]],phy)
    if (use.samp) {
      phy <- phy %>% filter_sample_data(!!!expr,verbose=verbose,prune_unused_taxa=prune_unused_taxa)
    } else {
      phy <- phy %>% filter_tax_table(!!!expr,verbose=verbose,prune_unused_samples=prune_unused_samples)
    }
  }
  return(phy)
}
#' @rdname mutate.phyloseq
#' @export
filter_sample_data <- function(phy, ..., prune_unused_taxa=TRUE, verbose=FALSE) {
  ssub <- phy %>% get.samp() %>% filter(...)
  n.samps.old <- nsamples(phy)
  n.samps.new <- nrow(ssub)
  if (verbose) {
    lbl <- get_quolist_label(quos(...))
    cli::cli_text(col_blue("filter (sample_data)")," ({n.samps.old} to {n.samps.new} sample{?s}): {lbl}")
  }
  phy <- prune_samples(ssub$sample,phy)
  if (prune_unused_taxa) {
    phy <- phy %>% prune_unused_taxa(verbose=verbose)
  }
  return(phy)
}

#' @rdname mutate.phyloseq
#' @export
filter_tax_table <- function(phy, ..., prune_unused_samples=FALSE, verbose=FALSE) {
  tsub <- phy %>% get.tax() %>% filter(...)
  n.taxa.old <- ntaxa(phy)
  n.taxa.new <- nrow(tsub)
  if (verbose) {
    lbl <- get_quolist_label(quos(...))
    cli::cli_text(col_blue("filter (tax_table)")," ({n.taxa.old} to {n.taxa.new}) taxa: {lbl}")
  }
  phy <- prune_taxa(tsub$otu,phy)
  n.zero <- sum(sample_sums(phy)==0)
  if (prune_unused_samples) {
    cli_text("Removing unused samples...")
    phy <- phy %>% prune_samples(sample_sums(.)>0,.)
  } else if (n.zero>0) {
    # samples are kept on purpose (so they stay visible with zero reads); just report it
    cli_alert_info("{n.zero} sample{?s} now {?has/have} 0 reads (kept; use {.code prune_unused_samples=TRUE} to drop).")
  }
  return(phy)
}

#' @rdname mutate.phyloseq
#' @export
select.phyloseq <- function(phy, ..., verbose=FALSE) {
  # commands <- exprs(Sample_ID,day,taxon,starts_with("C"))
  commands <- quos(...)
  samp.vars <- c(sample_variables(phy,errorIfNULL = FALSE),"sample")
  taxa.vars <- c(rank_names(phy,errorIfNULL = FALSE),"otu")
  uses.sample.vars <- map_lgl(commands,~eval_phyloseq_expr(.x,phy,error=FALSE))
  if (length(uses.sample.vars)==0) {
    #zero selects
    cli_abort("YTError: no select variables specified")
  }
  has.tax <- any(!uses.sample.vars,na.rm=TRUE)
  has.samp <- any(uses.sample.vars,na.rm=TRUE)
  if (has.tax && !has.samp) {
    # tax
    phy <- phy %>% select_tax_table(..., verbose=verbose)
    return(phy)
  } else if (has.samp && !has.tax) {
    # samp
    phy <- phy %>% select_sample_data(..., verbose=verbose)
    return(phy)
  } else {
    # can't tell
    cli_abort("YTError: confusing selection expression, I can't tell whether it refers to `tax_table` or `sample_data`")
  }
}
#' @rdname mutate.phyloseq
#' @export
select_tax_table <- function(phy, ..., verbose=FALSE) {
  tax <- get.tax(phy)
  pos <- tidyselect::eval_select(expr(c(...)),tax)
  if (!("otu" %in% names(pos))) {
    otu.pos <- tidyselect::eval_select(expr(otu),tax)
    pos <- c(pos,otu.pos)
  }
  newtax <- set_names(tax[pos], names(pos))
  if (verbose) {
    lbl <- get_quolist_label(quos(...))
    cli_text(col_blue("select (tax_table)"),": {lbl}",col_grey(" ({ncol(tax)-1} to {ncol(newtax)-1} tax column{?s})"))
  }
  tax_table(phy) <- newtax %>% set.tax()
  return(phy)
}
#' @rdname mutate.phyloseq
#' @export
select_sample_data <- function(phy, ..., verbose=FALSE) {
  samp <- get.samp(phy)
  pos <- tidyselect::eval_select(expr(c(...)),samp)
  if (!("sample" %in% names(pos))) {
    sample.pos <- tidyselect::eval_select(expr(sample),samp)
    pos <- c(pos,sample.pos)
  }
  newsamp <- set_names(samp[pos], names(pos))
  if (verbose) {
    lbl <- get_quolist_label(quos(...))
    cli_text(col_blue("select (sample_data)"),": {lbl}",col_grey(" ({ncol(samp)-1} to {ncol(newsamp)-1} sample column{?s})"))
  }
  sample_data(phy) <- newsamp %>% set.samp()
  return(phy)
}




#' Add a Summary Column to `tax_table()` or `sample_data()`
#'
#' Modifies phyloseq object to contain a summary column to
#' one of the tables.
#' `summarize_tax_table()` adds a column to `tax_table()`,
#' `summarize_sample_data()` adds a column to `sample_data()`
#'
#' This is convenience function which is essentially running
#' `get.otu.melt() %>% group_by() %>% summarize(...)`,
#' and then adding results to the table.
#' @param phy phyloseq to be modified
#' @param ... name-value statements that would go into `dplyr::summarize()`
#' @param filter.zero whether or not to remove zero abundances (passed to [get.otu.melt()]).
#' @return modified phyloseq
#' @rdname summarize_tax_table
#' @export
#' @examples
#' phy.calcs <- cid.phy %>%
#'   summarize_tax_table(
#'     ever.dominated=any(pctseqs>0.3),
#'     n.samples.detectable=sum(numseqs>0)
#'   ) %>%
#'   summarize_sample_data(
#'     enterodom30=sum(pctseqs[Genus=="Enterococcus"])>0.3,
#'     predominant.taxa=taxon[which.max(numseqs)]
#'   )
summarize_tax_table <- function(phy, ... , filter.zero=FALSE) {
  otu <- phy %>% get.otu.melt(filter.zero = filter.zero)
  taxdata <- otu %>%
    group_by(otu) %>%
    summarize(..., .groups="drop")
  oldtax <- phy %>% get.tax()
  newtax <- oldtax %>% inner_join(taxdata,by="otu")
  newvars <- setdiff(names(newtax),names(oldtax))
  cli::cli_alert("Created new tax vars: {.pkg {newvars}}")
  non.char.vars <- names(taxdata)[!map_lgl(taxdata,is.character)]
  if (length(non.char.vars)>0) {
    cli::cli_alert("Note that non-character vars will be converted.")
  }
  phyloseq::tax_table(phy) <- newtax %>% set.tax()
  return(phy)
}


#' @rdname summarize_tax_table
#' @export
summarize_sample_data <- function(phy, ... , filter.zero=FALSE) {
  otu <- phy %>% get.otu.melt(filter.zero = filter.zero)
  sampdata <- otu %>%
    group_by(sample) %>%
    summarize(..., .groups="drop")
  oldsamp <- phy %>% get.samp()
  newsamp <- oldsamp %>% inner_join(sampdata,by="sample")
  newvars <- setdiff(names(newsamp),names(oldsamp))
  cli::cli_alert("Created new sample vars: {.pkg {newvars}}")
  phyloseq::sample_data(phy) <- newsamp %>% set.samp()
  return(phy)
}



#' Check if taxonomy levels are distinct.
#'
#' @param data tax data to be tested. Can be a [`phyloseq`][`phyloseq::phyloseq-class`], tax table (from [get.tax()]), or otu-melt table (from [get.otu.melt()]).
#' @param taxranks character vector of tax levels to be tested.
#'
#' @return logical indicating whether or not taxonomy levels are distinct.
#' @export
taxonomy_is_distinct <- function(data,taxranks=c("Superkingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species")) {
  if (length(taxranks)<2) {
    stop("YTError: taxranks should be at least length 2")
  }
  if (is(data,"phyloseq")) {
    data <- get.tax(data)
  }
  data <- data %>% select(!!!syms(taxranks)) %>% distinct()

  full.taxonomy <- map_dfr(1:length(taxranks),~{
    lvl <- taxranks[.x]
    all.lvl <- taxranks[1:.x]
    data %>% select(!!!syms(all.lvl)) %>%
      distinct() %>%
      transmute(taxonomy=paste(!!!syms(all.lvl),sep="|"),
                taxon=!!sym(lvl))
  },.id="rank")
  taxa.are.distinct <- anyDuplicated(full.taxonomy$taxon)==0
  return(taxa.are.distinct)
}


#' @rdname make_taxonomy_distinct
#' @export
make_taxonomy_distinct <- function(x,...) UseMethod("make_taxonomy_distinct")

#' Make taxonomy distinct
#'
#' Modifies (if necessary) the data frame or [tax_table][phyloseq::taxonomyTable-class] of [`phyloseq`][`phyloseq::phyloseq-class`] object such that each rank level is a distinct identifier.
#'
#' Sometimes there are two taxonomy naming issues that can cause issues or confusion:
#'
#' 1. Two or more distinct taxonomies can have the same duplicate names at the lowest level, e.g. Genus=Ileibacterium can
#' either have Family=`"Erysipelotrichaceae" `or Family=`"Clostridiales Family XIII. Incertae Sedis"`.
#'
#' 2. The same name is used for 2 different levels, e.g. `"Actinobacteria"` is both a Phylum and a Class
#'
#' This will handle by adding `"#1", "#2", ...` to the name in the event of #1, and adds rank for #2.
#' @param phy [`phyloseq`][`phyloseq::phyloseq-class`] object
#'
#' @return modified data frame or [`phyloseq`][`phyloseq::phyloseq-class`] object with corrected names.
#' @rdname make_taxonomy_distinct
#' @export
#' @examples
#' d.phy <- make_taxonomy_distinct(cid.phy)
#' get.tax(d.phy)
make_taxonomy_distinct.phyloseq <- function(phy,add.rank=FALSE) {
  tax <- get.tax(phy)
  ranks <- rank_names(phy)
  tax <- make_taxonomy_distinct.data.frame(tax,taxranks=ranks,add.rank=add.rank)
  tax_table(phy) <- tax %>% set.tax()
  return(phy)
}

#' @param data data to be modified
#' @param taxranks vector of column names to be checked and modified.
#' @param add.rank logical, whether to add rank to taxon names: e.g. `Enterococcus` would be renamed to `Enterococcus (Genus)`. Default is `FALSE`
#'
#' @rdname make_taxonomy_distinct
#' @export
make_taxonomy_distinct.data.frame <- function(data,taxranks=c("Superkingdom","Phylum","Class","Order","Family","Genus","Species"),
                                              add.rank=FALSE) {
  for (level in seq_along(taxranks)[-1]) {
    taxlevel <- taxranks[level]
    parentlevels <- taxranks[1:level-1]
    data <- data %>%
      group_by(!!sym(taxlevel)) %>%
      mutate(
        parentlevels=paste(!!!syms(parentlevels),sep="|"),
        parent.rank=dense_rank(parentlevels),
        parents.ndistinct=max(parent.rank),
        !!taxlevel:=ifelse(parents.ndistinct>1,
                           paste0(!!sym(taxlevel)," #",parent.rank),
                           !!sym(taxlevel))) %>%
      select(-parentlevels,-parent.rank,-parents.ndistinct) %>%
      ungroup()
    if (add.rank) {
      data <- data %>%
        mutate(!!taxlevel:=paste0(!!sym(taxlevel)," (",taxlevel,")"))
    }
  }
  return(data)
}






#' Get Information on Taxonomy Lineage
#'
#' For each taxonomy level, calculate statistics across samples. Also provides grouping
#' variable, for levels that are essentially equivalent.
#' @param phy phyloseq object.
#' @param pct.cutoff a taxon is grouped with its parent when it makes up, on average, at least this fraction of the parent's reads. Default is `0.99`.
#'
#' @return a data frame with one row per taxon at each level, with abundance and detection statistics and a `grouper` column for levels that are essentially equivalent.
#' @export
#'
get_taxonomy_info <- function(phy,pct.cutoff=0.99) {
  # phy <- phy1.lefse
  ranks <- rank_names(phy)
  otuall <- seq_along(ranks) %>% map(~{
    lvls <- ranks[1:.x]
    otu <- phy.collapse(phy,taxranks=lvls) %>%
      get.otu.melt(filter.zero=FALSE,sample_data=FALSE) %>%
      mutate(level=.x,
             taxonomy=paste(!!!syms(lvls),sep="|"),
             parent.taxonomy=NA_character_)
    if (.x>1) {
      parent.lvls <- lvls[-length(lvls)]
      otu <- otu %>% mutate(parent.taxonomy=paste(!!!syms(parent.lvls),sep="|"))
    }
    return(otu)
  }) %>% bind_rows()
  parent <- otuall %>% select(sample,parent.taxonomy=taxonomy,parent.numseqs=numseqs)
  otuall2 <- otuall %>%
    left_join(parent,by=c("sample","parent.taxonomy")) %>%
    mutate(matches.parent=numseqs==parent.numseqs,
           pct.of.parent=numseqs/parent.numseqs) %>%
    group_by(level,taxonomy,parent.taxonomy) %>%
    summarize(#pct.matches.parent=mean(matches.parent),
      mean.pct.of.parent=mean(pct.of.parent[!is.nan(pct.of.parent)]),
      min.pct.of.parent=min(pct.of.parent[!is.nan(pct.of.parent)]),
      max.pct.of.parent=max(pct.of.parent[!is.nan(pct.of.parent)]),
      n.detect=sum(numseqs>0),
      pct.detect=mean(numseqs>0),
      mean.pct=mean(pctseqs),
      min.pct=min(pctseqs),
      max.pct=max(pctseqs),
      min.nseqs=min(numseqs),
      max.nseqs=max(numseqs),
      .groups="drop")
  otuall3 <- otuall2 %>%
    mutate(grouper=row_number())

  for (lvl in length(ranks):1) {
    pairs <- otuall3 %>%
      filter(level==lvl,
             mean.pct.of.parent>=pct.cutoff) %>%
      select(parent.taxonomy,grouper)
    otuall3$grouper[match(pairs$parent.taxonomy,otuall3$taxonomy)] <- pairs$grouper

  }
  final <- otuall3 %>% select(-parent.taxonomy,)
  return(final)
}


#' Collapse Phyloseq Into Taxonomy
#'
#' In a [`phyloseq`][`phyloseq::phyloseq-class`] object, combine OTUs of the same taxonomic classification.
#'
#' Similar to [phyloseq::tax_glom()], but with the following differences:
#' 1. it performs much faster,
#' 2. requires all tax levels to be specified (instead of assuming all ranks to the left of the tax-level)
#' 3. the new OTU names will specify old OTU names separated by `'|'`
#'
#' @param phy A phylsoeq object.
#' @param taxranks tax levels to collapse by. Default is `c("Superkingdom","Phylum","Class","Order","Family","Genus","Species")`.
#' @param keep_otu whether to collapse otu. If `TRUE`, only levels will be removed.
#' @param short_taxa_names How to name the collapsed OTUs. If `TRUE`, use name of first OTU plus number of OTUs being collapsed. If `FALSE`, paste the OTU names together.
#' @return A [`phyloseq`][`phyloseq::phyloseq-class`] object with OTUs collapsed.
#' @export
#' @examples
#' library(phyloseq)
#' cid.phy.family <- phy.collapse(cid.phy,taxranks=c("Kingdom", "Phylum", "Class", "Order", "Family"))
#' cid.phy
#' cid.phy.family
phy.collapse <- function(phy,taxranks=rank_names(phy),keep_otu=FALSE,short_taxa_names=TRUE) {
  # declare.args(phy=cid.phy,phy.collapse)

  # phy=phy1;taxranks=c("Superkingdom","Phylum","Class","Order","Family","Genus","Species")
  requireNamespace(c("phyloseq","data.table"),quietly=TRUE)
  if (keep_otu) {
    newphy <- phy
    tax_table(newphy) <- get.tax(newphy) %>% select(otu,!!!syms(taxranks)) %>% set.tax()
    return(newphy)
  }
  otudt <- phyloseq::otu_table(phy) %>% as("matrix") %>% data.table::data.table()
  taxdt = as(phyloseq::tax_table(phy,errorIfNULL=TRUE),"matrix") %>% data.table::data.table() %>% .[,taxranks,with=FALSE]
  # indices_ <- taxdt %>% group_by(!!!taxranks) %>% group_indices()
  indices_ <- taxdt[, .group:=.GRP, by=taxranks]$.group
  taxdt[, .group := NULL]

  new.otudt <- otudt[,lapply(.SD,sum),by=indices_]
  new.taxdt <- taxdt[,lapply(.SD,first),by=indices_]
  otu.names <- data.table::data.table(otu=taxa_names(phy))
  otu.names <- otu.names[,lapply(.SD,function(x) {
    # x <- x[order(as.numeric(str_extract(x,"[0-9]+")))]
    if (short_taxa_names) {
      paste0(x[1],"_ntaxa=",length(x))
    } else {
      paste(x,collapse="|")
    }
  }),by=indices_] %>% pull(otu)
  otu.rep <- data.table::data.table(otu=taxa_names(phy))
  otu.rep <- otu.rep[,lapply(.SD,function(x) {
    rep <- x[order(as.numeric(str_extract(x,"[0-9]+")))[1]]
    rep
  }),by=indices_] %>% .[["otu"]]
  new.otudt <- new.otudt[,"indices_":=NULL] %>% as.matrix()
  new.taxdt <- new.taxdt[,"indices_":=NULL] %>% as.matrix()
  row.names(new.otudt) <- otu.names
  row.names(new.taxdt) <- otu.names

  new.otu <- new.otudt %>% phyloseq::otu_table(taxa_are_rows=TRUE)
  new.tax <- new.taxdt %>% phyloseq::tax_table()
  samp <- phyloseq::sample_data(phy,errorIfNULL=FALSE)
  tree <- phyloseq::phy_tree(phy,errorIfNULL=FALSE)
  if (!is.null(tree)) {
    tree <- phyloseq::prune_taxa(otu.rep,tree)
    taxa_names(tree) <- unname(setNames(otu.names,otu.rep)[taxa_names(tree)])
  }
  seqs <- phyloseq::refseq(phy,errorIfNULL=FALSE)
  if (!is.null(seqs)) {
    seqs <- phyloseq::prune_taxa(otu.rep,seqs)
    taxa_names(seqs) <- unname(setNames(otu.names,otu.rep)[taxa_names(seqs)])
  }
  new.phy <- phyloseq::merge_phyloseq(new.otu,new.tax,samp,tree,seqs)
  return(new.phy)
}



phy.collapse.base <- function(otudt, taxdt, taxranks, level,
                              criteria, fillin.levels, return.tax.assignments,
                              nsamps = data.table::uniqueN(otudt$sample)) {
  # declare.args(    otudt=get.otu.melt(cid.phy,sample_data=FALSE,tax_data=FALSE) %>% as.data.table(),    taxdt=get.tax(cid.phy) %>% as.data.table(),    taxranks=rank_names(cid.phy),    criteria=quo(max.pctseqs<=0.001 | pct.detectable<=0.005),    level=7,    fillin.levels=FALSE,    yingtools2:::phy.collapse.base)
  requireNamespace("data.table", quietly = TRUE)
  criteria <- enquo(criteria)
  otudt <- data.table::as.data.table(otudt)
  taxdt <- data.table::as.data.table(taxdt)
  # nsamps includes samples with no reads, which may have no rows in otudt
  n.zero <- nsamps - data.table::uniqueN(otudt$sample[which(otudt$numseqs > 0)])
  if (n.zero > 0) {
    cli_warn(c("YTWarning: {n.zero} sample{?s} {?has/have} no reads.",
               "i" = "They are kept, and count toward the criteria (e.g. {.code pct.detectable}). Remove them first if that is not intended."))
  }
  if (!is.numeric(level) || length(level) != 1 || !level %in% seq_along(taxranks)) {
    cli_abort("YTError: {.arg level} should be a whole number from 1 to {length(taxranks)} (the number of taxonomic ranks), not {.val {level}}")
  }
  allranks <- c(taxranks, "strain")
  subscript <- function(x, i) {
    paste(x, i, sep = "_")
  }
  taxdt <- taxdt[, `:=`(strain, otu)]
  allcalcs <- exprs(
    n.detectable = sum(numseqs > 0),
    pct.detectable = sum(numseqs > 0) / ..nsamps,
    mean.pctseqs = sum(pctseqs) / ..nsamps,
    median.pctseqs = median(c(pctseqs, rep(0, length.out = ..nsamps - .N))),
    max.pctseqs = max(pctseqs), min.pctseqs = if (..nsamps == .N) min(pctseqs) else 0,
    total.numseqs = sum(numseqs), max.numseqs = max(numseqs),
    min.numseqs = if (..nsamps == .N) as.numeric(min(numseqs)) else 0,
    n.samps = ..nsamps
  )
  # named vector, if an expression in allcalcs depends on another.
  depends <- allcalcs %>% imap(~ all.vars(.x) %>%
    intersect(names(allcalcs)) %>%
    c(.y))
  # examine criteria and list items that are needed from allcalcs/depends.
  calcvars <- depends[all.vars(criteria)] %>%
    unname() %>%
    simplify()
  # the subset of allcalcs
  calcs <- allcalcs[names(allcalcs) %in% calcvars]
  make.tax <- function(ss, i) {
    by1 <- allranks
    by2 <- subscript(allranks, "new")
    collapse_var <- subscript("collapse", i)
    rank <- length(allranks) + 1 - i
    parent.groups <- by1[1:(rank - 1)]
    parent <- sym(parent.groups[length(parent.groups)])
    new.tax.var.exprs <- seq_along(by1) %>%
      setNames(by2) %>%
      map(~ {
        cur.rank <- sym(by1[.x])
        if (.x < rank) {
          expr(!!cur.rank)
        } else if (.x == rank) {
          expr(ifelse(!!sym(collapse_var), paste("<miscellaneous>", !!parent), !!cur.rank))
        } else {
          expr(ifelse(!!sym(collapse_var), NA_character_, !!cur.rank))
        }
      })
    crank <- length(allranks) + 1 - i
    calcs <- c(calcs, exprs(current.level = crank))
    tt <- inject(
      ss
      [, .(!!!calcs), by = by1]
      # NA criteria (e.g. Genus!="x" once Genus is collapsed) means don't collapse
      [, `:=`((collapse_var), coalesce(!!quo_squash(criteria), FALSE))]
      [, `:=`(n.collapse = sum(!!sym(collapse_var)), nrows = .N), by = parent.groups]
      [, `:=`((collapse_var), !!sym(collapse_var) & (n.collapse > 1) & (!is.na(!!parent)))]
      [, `:=`(!!!new.tax.var.exprs)]
      [, c(collapse_var, by1, by2), with = FALSE]
    )
    return(tt)
  }
  make.otu <- function(ss, tt, i) {
    by1 <- allranks
    by2 <- subscript(allranks, "new")
    ss %>%
      merge(tt, by = by1) %>%
      .[, .(pctseqs = sum(pctseqs), numseqs = sum(numseqs)), by = c("sample", by2)]
  }
  ss <- taxdt %>% merge(otudt, by = "otu")
  taxmap.raw <- taxdt %>% data.table::setnames(old = allranks, new = subscript(allranks, 1))
  trace <- c()
  for (i in 1:level) {
    tt <- make.tax(ss, i)
    ss <- make.otu(ss, tt, i)
    by1 <- subscript(allranks, i)
    by2 <- subscript(allranks, i + 1)
    by.new <- subscript(allranks, "new")
    taxmap.raw <- tt %>%
      data.table::setnames(old = allranks, new = by1) %>%
      data.table::setnames(old = by.new, new = by2) %>%
      data.table::merge.data.table(taxmap.raw, all.y = TRUE, by = by1)
    trace <- c(trace, nrow(tt))
    ss <- ss %>% data.table::setnames(old = by.new, new = allranks)
  }
  by.tax <- subscript(allranks, i + 1) %>%
    setNames(allranks) %>%
    map(~ expr(!!sym(.x)))
  taxmap <- inject(taxmap.raw[, .(otu, !!!by.tax)])
  if (return.tax.assignments) {
    oldvars <- subscript(allranks, 1)
    newvars <- subscript(allranks, i + 1)
    taxmap.summary <- taxmap.raw %>%
      mutate(new_taxonomy = paste(!!!syms(newvars), sep = "|"), old_taxonomy = paste(!!!syms(oldvars), sep = "|")) %>%
      group_by(new_taxonomy) %>%
      summarize(n.taxa = n(), old_taxonomy = paste(old_taxonomy, collapse = "\n"), .groups = "drop")
    message("Returning tax mapping summary.")
    return(taxmap.summary)
  }
  new.tax.otu <- inject(data.table::merge.data.table(otudt, taxmap, all.x = TRUE, by = "otu")[, .(numseqs = sum(numseqs), pctseqs = sum(pctseqs)), by = c("sample", allranks)][, `:=`(otu, paste(!!!syms(allranks), sep = "|"))])
  if (fillin.levels) {
    for (i in seq_along(taxranks)[-1]) {
      var <- taxranks[i]
      allvars <- taxranks[i:1]
      inject(new.tax.otu[, `:=`((var), coalesce(!!!syms(allvars)))])
    }
  }
  new.tax <- new.tax.otu[, c("otu", taxranks), with = FALSE] %>% unique()
  new.otu <- new.tax.otu[, c("otu", "sample", "numseqs", "pctseqs"), with = FALSE]
  trace <- c(trace, nrow(new.tax)) %>% setNames(rev(allranks)[1:(level + 1)])
  # message(str_glue("Evaluated across levels: {paste(names(trace),collapse=', ')} ({length(trace)-1} rounds)"))
  # message(str_glue("Number of taxa: {paste(trace,collapse=' -> ')} (final number of taxa)"))
  cli_alert_info("Evaluated across levels: {col_blue(names(trace))} ({length(trace)-1} rounds)")
  cli_alert_info("Number of taxa: {paste(col_blue(trace),collapse=' -> ')} (final number of taxa)")
  list(tax = new.tax, otu = new.otu)
}


#' @rdname phy.collapse.bins
#' @export
phy.collapse.bins <- function(x,...) UseMethod("phy.collapse.bins")


#' Collapse phyloseq or otu.melt data into smaller tax bins
#'
#' Collapse [`phyloseq`][`phyloseq::phyloseq-class`] object into smaller bins, using specified criteria based on the data.
#' Examines the data at each level (e.g. otu, Species, Genus, Family, and so on), and
#' collapses into its parent taxon if they meet specified criteria. Additionally, collapsing is performed only if
#' there are at least 2 or more taxa being combined, and only if the parent taxon is not `NA`.
#'
#' The binning criteria can be defined multiple ways. These variables are available for criteria, for each taxon:
#'
#'   * `n.detectable` number of samples where taxa abundance is above 0.
#'
#'   * `pct.detectable` percent of samples where taxa abundance is above 0.
#'
#'   * `mean.pctseqs` mean relative abundance for a taxon.
#'
#'   * `median.pctseqs` median relative abundance for a taxon.
#'
#'   * `max.pctseqs` highest relative abundance of sequences for a taxon (across all samples)
#'
#'   * `min.pctseqs` lowest relative abundance of sequences for a taxon (across all samples)
#'
#'   * `total.numseqs` total number of sequences for a taxon (across all samples)
#'
#'   * `max.numseqs` highest number of sequences for a taxon (across all samples)
#'
#'   * `min.numseqs` lowest number of sequences for a taxon (across all samples)
#'
#'   * `n.samps` total number of samples (regardless of abundance)
#'
#'   * `n.rows` total number of rows for a taxon
#'
#'   * `current.level` current level being evaluated
#'
#' Taxonomic ranks can also be used in the criteria, for example to protect a group from being collapsed. Use `%in%` for this
#' (`!Genus %in% "Blautia"`) instead of `!=`. Once a taxon is collapsed past a rank, that rank is `NA`, and
#' if the criteria are `NA`, it is not collapsed any further.
#'
#' Samples with no reads count toward the number of samples (`n.samps`, `pct.detectable`, `mean.pctseqs`, and so on), with a
#' warning. This makes sense if the data was subsetted to certain taxa, but samples that failed sequencing should be removed first.
#' Note that data frames can only count samples that have rows in the data; by default, [get.otu.melt()] removes rows
#' with zero reads (use `filter.zero=FALSE` to keep them).
#'
#' The phylogenetic tree and reference sequences, if any, are not included in the result.
#'
#' @param phy [`phyloseq`][`phyloseq::phyloseq-class`] object to be collapsed
#' @param level number of tax levels to evaluate and collapse by, starting with `otu` and moving up. For instance, `level=4` means collapse at `otu`, `Species`, `Genus`, `Family`.
#' @param fillin.levels Whether or not to fill in `NA` values with the collapsed taxa name. Default is `FALSE`.
#' @param criteria an expression that evaluates to TRUE/FALSE, whether to collapse at a particular level. Create this using calculated stats for each taxa (see Details)
#' @return [`phyloseq`][`phyloseq::phyloseq-class`] object or data frame (depending on what was supplied), representing the data, after criteria-based taxonomic binning.
#'
#' @examples
#' library(tidyverse)
#' # original phyloseq
#' cid.phy
#'
#' # after default binning
#' phy.collapse.bins(cid.phy)
#'
#' # customized binning: for 4 levels (otu,taxon,Genus,Family),
#' # collapse taxon if mean relative abundance < 0.001,
#' # and if detectable in more than 2 samples.
#' phy.collapse.bins(cid.phy,
#'                   level = 4,
#'                   criteria = mean.pctseqs < 0.001 & n.detectable <= 2)
#'
#' # customized binning: for 6 levels (otu,taxon,Genus,Family,Order,Class),
#' # collapse taxon if median relative abundance < 0.0005, and preserve Actinobacteria.
#' phy.collapse.bins(cid.phy,
#'                   level=6,
#'                   criteria = median.pctseqs < 0.0005 & Phylum!="Actinobacteria")
#'
#' @rdname phy.collapse.bins
#' @export
phy.collapse.bins.phyloseq <- function(phy,
                                       level=length(rank_names(phy)),
                                       fillin.levels=FALSE,
                                       criteria=max.pctseqs<=0.001 | pct.detectable<=0.005,
                                       return.tax.assignments=FALSE) {
  # phy=cid.phy;criteria <- quo(max.pctseqs<=0.001 | pct.detectable<=0.005);level=7;fillin.levels=FALSE
  # declare.args(phy=cid.phy,yingtools2:::phy.collapse.bins.phyloseq)
  requireNamespace(c("phyloseq","data.table"),quietly=TRUE)
  criteria <- enquo(criteria)
  phy <- suppressMessages(prune_unused_taxa(phy))
  taxranks <- rank_names(phy)
  otudt <- get.otu.melt(phy,sample_data=FALSE,tax_data=FALSE) %>% data.table::as.data.table()
  taxdt <- get.tax(phy) %>% data.table::as.data.table()
  objset <- phy.collapse.base(otudt=otudt,taxdt=taxdt,taxranks=taxranks,level=level,
                              criteria=!!criteria,fillin.levels=fillin.levels,
                              return.tax.assignments=return.tax.assignments,
                              nsamps=nsamples(phy))
  if (return.tax.assignments) {
    return(objset)
  }
  new.tax <- objset$tax %>% as_tibble()
  # factor + drop: keep all samples (even if no reads), in the original order
  new.otu <- objset$otu %>%
    mutate(sample=factor(sample,levels=sample_names(phy))) %>%
    data.table::dcast.data.table(formula=otu ~ sample,value.var="numseqs",fill=0,drop=c(TRUE,FALSE)) %>%
    as_tibble()
  # new.otu <- new.otu %>% as_tibble() %>% pivot_wider(id_cols=otu,names_from=sample,values_from=numseqs,values_fn = sum,values_fill=0)
  new.phy <- phyloseq(set.otu(new.otu),set.tax(new.tax),sample_data(phy,errorIfNULL=FALSE))
  return(new.phy)
}

#' @param data data frame, formatted as [get.otu.melt()] data. Note, it must have columns `otu`, `sample`, `numseqs`, `pctseqs`, and all values in `taxranks`.
#' @param taxranks character vector of taxonomic ranks in `data`.
#' @param sample_vars whether to include sample variables in the data.
#' Can be `TRUE` (include sample vars, and try to determine which ones),
#' `FALSE` no sample vars, or a character vector specifying col names in `data` to be included.
#' @param sample_id name of sample column identifier. Default is `"sample"`.
#' @param taxa_id name of taxon column identifier. Default is `"otu"`.
#' @param abundance_var name of the abundance column, which is typically absolute abundance, but can be relative abundance. Default is `numseqs`.
#' @param return.tax.assignments return a table showing taxonomy re-assignments, in detail. Use this to understand what was collapsed. Default is `FALSE`.
#' @rdname phy.collapse.bins
#' @examples
#' # You can also enter the data in long form (rows=sample*taxa, such as that produced by get.otu.melt()).
#' otu <- get.otu.melt(cid.phy)
#' otu.bin <- phy.collapse.bins(otu,
#'                              taxranks = c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "taxon"),
#'                              sample_vars = c("Sample_ID", "Patient_ID", "day", "day.old", "Consistency"),
#'                              level = 5,
#'                              criteria = mean.pctseqs < 0.001 & n.detectable <= 2)
#' n_distinct(otu$otu)
#' n_distinct(otu.bin$otu)
#' @export
phy.collapse.bins.data.frame <- function(data,
                                         taxranks=c("Superkingdom","Phylum","Class","Order","Family","Genus","Species"),
                                         level=length(taxranks),
                                         fillin.levels=FALSE,
                                         sample_id=sample,
                                         taxa_id=otu,
                                         abundance_var=numseqs,
                                         criteria=max.pctseqs<=0.001 | pct.detectable<=0.005,
                                         sample_vars=TRUE,
                                         return.tax.assignments=FALSE) {
  requireNamespace("data.table",quietly=TRUE)
  # declare.args(data=get.otu.melt(cid.phy), taxranks <- rank_names(cid.phy), criteria=quo(max.pctseqs<=0.001 | pct.detectable<=0.005), yingtools2:::phy.collapse.bins.data.frame)
  criteria <- enquo(criteria)
  sample_id <- ensym(sample_id)
  taxa_id <- ensym(taxa_id)
  abundance_var <- ensym(abundance_var)

  needvars <- c(taxa_id, sample_id, abundance_var, taxranks)
  if (!all(needvars %in% names(data))) {

    # stop(str_glue("YTError: vars not found in data: {paste(setdiff(needvars,names(data)),collapse=',')}"))
    cli_abort("YTError: vars not found in data: {col_blue(setdiff(needvars,names(data)))}")
  }
  data <- data %>% rename(sample=!!sample_id,otu=!!taxa_id,numseqs=!!abundance_var)
  rows.are.distinct <- is.distinct(data,otu,sample)
  if (!rows.are.distinct) {
    stop(str_glue("YTError: rows are not distinct across (sample_id x taxa_id)!"))
  }
  taxdt <- data %>% select(otu,!!!syms(taxranks)) %>% data.table::as.data.table() %>% unique()

  if (isTRUE(sample_vars)) { #logical and true
    cli_inform("Attempting to determine sample vars...")
    vars.to.check <- setdiff(names(data),c("otu","numseqs",taxranks))
    distinct_sample_vars <- data %>%
      test_if_nonvarying_by_group(id_vars=sample, test_vars=all_of(vars.to.check)) %>%
      {names(.)[.]} %>% setdiff("sample")
    sample_vars <- distinct_sample_vars
  } else if (isFALSE(sample_vars))  {
    #no sample variables
    sample_vars <- c()
  } else if (is.character(sample_vars)) {
    # sample_vars are specified do nothing
    sample_vars <- setdiff(sample_vars,"sample")
  } else {
    cli_abort("YTError: sample_vars should be a character or logical!")
  }
  # otudt <- data %>% select(otu,sample,numseqs,pctseqs) %>% data.table::as.data.table()
  otudt <- data %>% select(otu, sample, numseqs) %>%
    group_by(sample) %>%
    # avoid 0/0 in samples with no reads
    mutate(pctseqs=ifelse(numseqs==0,0,numseqs/sum(numseqs))) %>%
    ungroup() %>%
    data.table::as.data.table()
  # sampdt <- samp %>% data.table::as.data.table()
  objset <- phy.collapse.base(otudt=otudt,taxdt=taxdt,taxranks=taxranks,level=level,
                              criteria=!!criteria,fillin.levels=fillin.levels,
                              return.tax.assignments=return.tax.assignments)
  if (return.tax.assignments) {
    return(objset)
  }
  new.otudt <- objset$otu
  new.taxdt <- objset$tax
  new.dt <- new.otudt %>%
    data.table::merge.data.table(new.taxdt, by="otu",all.x = TRUE)
  if (length(sample_vars)>0) {
    sampdt <- data %>% select(sample,!!!syms(sample_vars)) %>% distinct() %>%
      data.table::as.data.table()
    if (anyDuplicated(sampdt$sample)>0) {
      stop("YTError: sample data with selected sample vars is not unique!")
    }
    new.dt <- new.dt %>%
      data.table::merge.data.table(sampdt,by="sample",all.x = TRUE)
  }
  new.data <- new.dt %>%
    as_tibble() %>%
    rename(!!sample_id:=sample,!!taxa_id:=otu,!!abundance_var:=numseqs)
  # new.data <- new.otu %>% left_join(new.tax,by="otu") %>% left_join(samp,by="sample") %>% rename(!!sym(taxa_id):=otu,!!sym(sample_id):=sample)
  return(new.data)
}



#' Transform phyloseq data to relative abundances
#'
#' Convenience function that simply runs `phyloseq::transform_sample_counts(phy, function(x) x / sum(x) )`
#' @param phy phyloseq object to be transformed
#'
#' @return phyloseq with relative abundances
#' @export
#'
#' @examples
#' library(tidyverse)
#' otu <- cid.phy %>%
#'   phy.calc.relative.abundance() %>%
#'   filter(Phylum=="Proteobacteria",
#'          Patient_ID=="318",prune_unused_taxa = FALSE) %>%
#'   get.otu.melt()
#' ggplot(otu,aes(x=sample,y=numseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy(width = 0.7, show.ribbon = TRUE)
phy.calc.relative.abundance <- function(phy) {
  phyloseq::transform_sample_counts(phy, function(x) x / sum(x) )
}




#' Prune Unused Taxa from a phyloseq object
#'
#' In a [`phyloseq`][`phyloseq::phyloseq-class`] object, remove any taxa that are not used in the samples.
#' Consider using this after subsetting the samples.
#' @param phy [`phyloseq`][`phyloseq::phyloseq-class`] object
#' @return a [`phyloseq`][`phyloseq::phyloseq-class`] object, with empty taxa removed.
#' @export
#' @examples
#' library(phyloseq)
#' physub <- cid.phy %>%
#'   subset_samples(Patient_ID=="301")
#' physub.clean <- prune_unused_taxa(physub)
#' physub
#' physub.clean
prune_unused_taxa <- function(phy,verbose=FALSE) {
  requireNamespace("phyloseq",quietly=TRUE)
  keep <- taxa_sums(phy)>0
  if (verbose) {
    cli_text("Prune unused taxa: {length(keep)} to {sum(keep)} taxa")
  }
  prune_taxa(keep,phy)
}





#' Combine phyloseq objects into one
#'
#' Similar to [phyloseq::merge_phyloseq()], but with different behavior and verbosity.
#'
#' `phy.combine()` and [phyloseq::merge_phyloseq()] have many similarities:
#' 1. Both functions combine phyloseq objects, with the ability to have shared taxa and shared samples across phyloseqs,
#' using `taxa_names()` and `sample_names()` as scaffold.
#' 2. If there is a mismatch in terms of columns in `tax_table()` or `sample_data()`, both functions
#' try to keep the data by inserting `NA` values.
#'
#' However, there are a few important differences:
#' 1. When merging `otu_table()`, if both phyloseqs have overlapping sample-taxon fields,
#' [phyloseq::merge_phyloseq()] will add abundances together;
#' whereas `phy.combine()` will make sure every duplicated field is identifical in value, and then use that value.
#' 2. When merging `sample_data()` or `tax_table()`, if the phyloseqs do not match in terms of a particular value,
#' [phyloseq::merge_phyloseq()] will just use the value from the first phyloseq, whereas
#' `phy.combine()` will throw an error.
#' 3. If `sample_data()`, `tax_table()`, or `refseq()` only appears in one phyloseq and not the other,
#' [phyloseq::merge_phyloseq()] will remove any taxa or sample that is not represented fully.
#' `phy.combine()` will warn and then insert `NA` blanks for `sample_data()` and `tax_table()`, and
#' remove for `refseq()`.
#' 4. If there is a `phy_tree()` present in either phyloseq object, [phyloseq::merge_phyloseq()] will fail completely;
#' `phy.combine()` will remove and issue warning.
#' 5. `phy.combine()` will issues warnings if the two phyloseq objects do not have any shared taxa.
#'
#' @param x first phyloseq object
#' @param y second phyloseq object
#'
#' @return Merged phyloseq
#' @export
#'
#' @examples
#' library(tidyverse)
#' library(phyloseq)
#' # distinct samples with some taxa overlap (most straightforward)
#' # warns if there is phylo tree
#' phy1 <- cid.phy %>% filter(sample %in% sample[1:4])
#' phy2 <- cid.phy %>% filter(sample %in% sample[5:8])
#' phy.combine(phy1,phy2)
#'
#' # overlapping samples (combines and checks overlap, issues warning)
#' phy1 <- cid.phy %>% filter(sample %in% sample[1:6])
#' phy2 <- cid.phy %>% filter(sample %in% sample[4:9])
#' phy.combine(phy1,phy2)
#'
#' # incomplete columns in x or y (issues warning)
#' phy1 <- cid.phy %>% filter(sample %in% sample[1:4]) %>%
#'   select_tax_table(-Kingdom)
#' phy2 <- cid.phy %>% filter(sample %in% sample[5:8]) %>%
#'   select_sample_data(-Consistency)
#' phy.combine(phy1,phy2)
#'
#' # completely missing sample_data, tax_table, refseq (issues warning)
#' phy1 <- cid.phy %>% filter(sample %in% sample[1:4]) %>%
#'   phyloseq(otu_table(.),phy_tree(.))
#' phy2 <- cid.phy %>% filter(sample %in% sample[5:8])
#' phy.combine(phy1,phy2)
phy.combine <- function(x,y) {
  # otu_table
  otu.x <- get.otu(x,as.matrix=FALSE)
  otu.y <- get.otu(y,as.matrix=FALSE)
  otu.xy <- full_join_replace(otu.x,otu.y,by="otu",conflict="error")
  otu.xy[is.na(otu.xy)] <- 0
  # tax_table
  tax.x <- get.tax(x)
  tax.y <- get.tax(y)
  tax.xy <- full_join_replace(tax.x,tax.y,by="otu",conflict="error")
  # sample_data
  samp.x <- get.samp(x)
  samp.y <- get.samp(y)
  samp.xy <- full_join_replace(samp.x,samp.y,by="sample",conflict="error")
  # tree
  has.tree.x <- !is.null(phy_tree(x,errorIfNULL=FALSE))
  has.tree.y <- !is.null(phy_tree(y,errorIfNULL=FALSE))
  # refseq
  refseq.x <- refseq(x,errorIfNULL=FALSE)
  refseq.y <- refseq(y,errorIfNULL=FALSE)
  has.refseq.x <- !is.null(refseq.x)
  has.refseq.y <- !is.null(refseq.y)
  if (has.refseq.x && has.refseq.y) {
    refseq.df.x <- tibble(otu=taxa_names(x),refseq=unname(as.character(refseq.x)))
    refseq.df.y <- tibble(otu=taxa_names(y),refseq=unname(as.character(refseq.y)))
    refseq.df.xy <- full_join_replace(refseq.df.x,refseq.df.y,by="otu",conflict="error")
    refseq.xy <- refseq.df.xy$refseq %>% setNames(refseq.df.xy$otu) %>% as("DNAStringSet")
  } else {
    refseq.xy <- NULL
  }
  xy <- phyloseq(set.otu(otu.xy),set.tax(tax.xy),set.samp(samp.xy),refseq.xy)

  # info section
  otu.xy.overlap <- intersect(taxa_names(x),taxa_names(y))
  has.otu.xy.overlap <- !is_empty(otu.xy.overlap)
  samp.xy.overlap <- intersect(sample_names(x),sample_names(y))
  has.samp.xy.overlap <- !is_empty(samp.xy.overlap)
  rank.x <- rank_names(x,errorIfNULL=FALSE)
  rank.y <- rank_names(y,errorIfNULL=FALSE)
  rank.x.only <- setdiff(rank.x,rank.y)
  rank.y.only <- setdiff(rank.y,rank.x)
  sampvar.x.only <- setdiff(sample_variables(x,errorIfNULL=FALSE),sample_variables(y,errorIfNULL=FALSE))
  sampvar.y.only <- setdiff(sample_variables(y,errorIfNULL=FALSE),sample_variables(x,errorIfNULL=FALSE))


  cli::cli_alert_info("{.pkg {ntaxa(xy)} taxa}: x={ntaxa(x)}; y={ntaxa(y)}; {length(otu.xy.overlap)} overlap")
  cli::cli_alert_info("{.pkg {nsamples(xy)} samples}: x={nsamples(x)}; y={nsamples(y)}; {length(samp.xy.overlap)} overlap")
  cli::cli_alert_info("{.pkg {length(rank_names(xy,errorIfNULL=FALSE))} tax ranks}: x={length(rank.x)}; y={length(rank.y)}")
  cli::cli_alert_info("{.pkg {length(sample_variables(xy,errorIfNULL=FALSE))} sample vars}: x={length(sample_variables(x,errorIfNULL=FALSE))}; y={length(sample_variables(y,errorIfNULL=FALSE))}")
  cli::cli_alert_info("{.pkg phylo}: x={has.tree.x}; y={has.tree.y}")
  cli::cli_alert_info("{.pkg refseq}: x={has.refseq.x}; y={has.refseq.y}")

  if (!has.otu.xy.overlap) {
    cli::cli_warn("No overlapping {.pkg taxa} between x and y. Consider making taxa more combinable, if necessary.")
    refseq.xy.overlap <- intersect(refseq.df.x$refseq,refseq.df.y$refseq)
    if (length(refseq.xy.overlap)>0) {
      cli::cli_warn("Refseq values do overlap; could consider using refseq as taxa names:
                    phy.combine(phy.use.refseq.as.taxanames(x),phy.use.refseq.as.taxanames(y))")
    }
  }
  if (has.samp.xy.overlap) {
    if (has.otu.xy.overlap) {
      # samples overlap, otu overlap
      cli::cli_warn("Overlapping {.pkg samples} between x and y. Taxa from each will be combined; overlapping taxa were checked for consistency.")
    } else {
      # samples overlap, no otu overlap
      cli::cli_warn("Overlapping {.pkg samples} between x and y. Taxa from each will be combined.")
    }
  }
  if (!is_empty(rank.x.only)) {
    cli::cli_warn("YTWarning: in tax_table(), {.pkg {cli::ansi_collapse(rank.x.only,trunc=5)}} {?appears/appear} in x and not y. Missing values will be filled in with NA.")
  }
  if (!is_empty(rank.y.only)) {
    cli::cli_warn("YTWarning: in tax_table(), {.pkg {cli::ansi_collapse(rank.y.only,trunc=5)}} {?appears/appear} in y and not x. Missing values will be filled in with NA.")
  }
  if (!is_empty(sampvar.x.only)) {
    cli::cli_warn("YTWarning: in sample_data(), {.pkg {cli::ansi_collapse(sampvar.x.only,trunc=5)}} {?appears/appear} in x and not y. Missing values will be filled in with NA.")
  }
  if (!is_empty(sampvar.y.only)) {
    cli::cli_warn("YTWarning: in sample_data(), {.pkg {cli::ansi_collapse(sampvar.y.only,trunc=5)}} {?appears/appear} in y and not x. Missing values will be filled in with NA.")
  }
  if (has.tree.x || has.tree.y) {
    cli::cli_warn("YTWarning: phylogenetic trees will not be included; these should be re-created manually if necessary.")
  }
  if (has.refseq.x!=has.refseq.y) {
    cli::cli_warn("YTWarning: cannot include refseq data if it only appears in one phy object.")
  }
  return(xy)
}



# distance metric methods -------------------------------------------------





#' Convert Distance Matrix to Pairwise Distances
#'
#' This is the inverse function of [get.dist()]
#' @param dist distance matrix to be converted
#' @param diag whether or not to include diagonal
#'
#' @return data frame comtaining pairwise distances
#' @export
#'
#' @examples
#' get.pairwise(dist(mtcars))
get.pairwise <- function(dist) {
  # mat <- as.matrix(dist,diag=TRUE)
  mat <- as.matrix(dist)

  rows <- rownames(mat)
  xy <- mat %>% as.data.frame() %>%
    rownames_to_column("sample1") %>%
    pivot_longer(cols=-sample1,names_to="sample2",values_to="dist") %>%
    mutate(sample1=factor(sample1,levels=rows),
           sample2=factor(sample2,levels=rows)) %>%
    filter(as.numeric(sample1)<=as.numeric(sample2))
  xy
}




#' Convert pairwise distance table to distance matrix
#'
#' This is the inverse function of [get.pairwise()]
#'
#' @param pw a data frame of pairwise distances.
#' @param sample1 column name (bare) of 1st sample column
#' @param sample2 column name (bare) of 2nd sample column
#' @param dist column name (bare) of distance column
#'
#' @return corresponding distance matrix
#' @export
#'
#' @examples
#' pw <- get.pairwise(dist(mtcars))
#' get.dist(pw)
get.dist <- function(pw,sample1=sample1,sample2=sample2,dist=dist) {
  sample1 <- enquo(sample1)
  sample2 <- enquo(sample2)
  dist <- enquo(dist)

  s1 <- pw %>% pull(!!sample1)
  s2 <- pw %>% pull(!!sample2)

  # check if pairwise dists are well-formed
  n.samps <- n_distinct(s1)
  has.all.pairwise.combos <- length(s1)==length(s2) &&
    setequal(s1,s2) &&
    anyDuplicated(select(pw,sample1,sample2))==0 &&
    nrow(pw)==choose(n.samps,2)+n.samps
  if (!has.all.pairwise.combos) {
    cli_abort("YTError: the sample1 and sample2 columns don't look like pairwise combinations")
  }

  mat <- pw %>% pivot_wider(id_cols=!!sample2,names_from=!!sample1,values_from=!!dist) %>%
    column_to_rownames("sample2") %>%
    as.matrix()
  as.dist(mat,diag=TRUE)
}


#' View Distance Metric
#'
#' Usethis to quicklyview a distance metric.
#' @param dist distance metric to be viewed
#' @param show.numbers whether or not to show values.
#'
#' @return a ggplot of the distance matrix
#' @export
#'
#' @examples
#' view.distance.matrix(dist(mtcars))
view.distance.matrix <- function(dist,show.numbers=FALSE) {
  pairwise <- get.pairwise(dist) %>%
    mutate(sample2=fct_rev(sample2))
  ggplot(pairwise,aes(x=sample1,y=sample2,label=pretty_number(dist),fill=dist)) +
    geom_tile(color="black") +
    {if (show.numbers) geom_text(color="yellow") else NULL} +
    expand_limits(fill=c(0,1)) +
    scale_x_discrete(position = "top") +
    theme(axis.text.x=element_text(angle=90,hjust=0))
}




#' Perform taxonomic unfolding on phyloseq data
#'
#' Taxonomic unfolding refers to converting all taxonomic levels into separate taxa rows in the OTU table.
#' Primarily used for making a distance metric more "taxonomy-aware".
#' Used by [calc.distance()] when `unfold=TRUE`.
#'
#' Basically the operation runs [phy.collapse()] at each tax level of `phy`, then binds them all together
#' in a single OTU table with taxa features at every level.
#' Note that sample counts will be elevated and will no longer reflect the sequencing depth.
#' @param phy phyloseq to be unfolded
#' @param verbose whether or not to print progress
#' @return a modified phyloseq object
#' @export
#'
phy.unfold.taxranks <- function(phy,verbose=TRUE) {
  # samp <- sample_data(phy)
  # phy <- phyloseq(otu_table(phy),tax_table(phy))
  # phy <- yingtools2:::make_taxonomy_distinct.phyloseq(phy,add.rank=TRUE)
  ranks <- rank_names(phy)
  # list of phyloseqs
  phy.levels <- ranks %>% seq_along() %>%
    map(~ranks[1:.x]) %>% map(~{
      phy_ <- phy.collapse(phy,taxranks=.x)
      t <- get.tax(phy_) %>%
        mutate(newotu=paste(!!!syms(.x),sep="|"))
      taxa_names(phy_) <- t$newotu
      return(phy_)
    }) %>%
    setNames(ranks) %>% c(list("asv"=phy))
  # all.levels <- names(phy.levels) # all ranks including 'asv'
  all.tax <- phy.levels %>% map(get.tax) %>% list_rbind()
  all.otu <- phy.levels %>% map(get.otu,as.matrix=FALSE) %>% list_rbind()
  if (anyDuplicated(all.tax$otu)!=0) {
    stop("YTError: There were duplicated taxa names when unfolding!")
  }
  phy.unfold <- phyloseq(set.otu(all.otu),set.tax(all.tax),sample_data(phy))
  n.taxa <- phy.levels %>% map_int(ntaxa) %>% rev()
  n.taxa.text <- n.taxa %>% cli::col_blue() %>% paste(collapse=" + ") %>% paste0(" = ",cli::col_blue(nrow(all.tax))," taxa")
  if (verbose) {
    # message(str_glue("Created new unfolded phyloseq:\n{n.taxa.text}"))
    cli::cli_alert_info("Created new unfolded phyloseq:\n{n.taxa.text}")
  }
  return(phy.unfold)
}






#' Use phyloseq taxonomy table as phylo tree
#'
#' Creates a tree from taxonomy (using [as.phylo.formula()]), and uses that as the phyloseq object's
#' [phyloseq::phy_tree()] element.
#' @param phy phyloseq object to be modified (should contain [phyloseq::tax_table()] element)
#' @param collapse.singles argument passed on to [as.phylo.formula()]. Default is `TRUE`. Note that this is necessary for
#' making sure number of nodes in the tree does not exceed number of tips; turns out to be a problem if you are using
#' this to calculate Unifrac distances in [calc.distance()]
#' @return a modified phyloseq object
#' @export
#'
#' @examples
#' phy.use.tax.tree(cid.phy)
phy.use.tax.tree <- function(phy, collapse.singles=TRUE) {
  form <- as.formula(paste("~",paste(c(rank_names(phy),"otu"),collapse="/")))
  tax <- get.tax(phy)
  tax.tree <- as.phylo.formula2(form,data=tax,collapse.singles=collapse.singles)
  phy_tree(phy) <- tax.tree
  return(phy)
}



#' Calculate distance matrix at all taxonomic levels and take weighted average
#'
#'
#' @param phy phyloseq data
#' @param method distance metric method. Passed to [calc.distance()]
#' @param weights vector of weights to be used when averaging distances.
#' A value should be provided for each taxonomic level, plus one for OTU-level.
#' Default (`NULL`) is higher levels are weighted higher, and top level is 0.
#' For example, for 8 levels (`Superkingdom`, `Phylum`, `Class`, `Order`, `Family`, `Genus`, `Species`, `otu`),
#' the weights would be `c(0,7,6,5,4,3,2,1)`
#' @param verbose whether or not to display progress info while calculating.
#'
#' @return a distance matrix representing the averaged distances from `phy`
#' @export
#'
calc.mean.distance <- function(phy,method,weights=NULL,verbose=TRUE) {
  # method="horn"
  # weights <- c(0,7,6,5,4,3,2,1)
  if (is.null(weights)) {
    weights <- c(0,length(rank_names(phy)):1)
  }
  if (length(weights)!=length(rank_names(phy))+1) {
    stop("YTError: length of weights should be equal to number of ranks + 1!")
  }
  phy <- phyloseq(otu_table(phy),tax_table(phy))
  ranks <- rank_names(phy)
  # list of phyloseqs
  phy.levels <- ranks %>% seq_along() %>%
    map(~ranks[1:.x]) %>% map(~phy.collapse(phy,taxranks=.x)) %>%
    setNames(ranks) %>% c(list("asv"=phy))
  all.levels <- names(phy.levels) # all ranks including 'asv'

  if (verbose) {
    weight.text <- str_glue("{all.levels}:{weights}",.sep="x") %>% paste(collapse=", ")
    message(str_glue("Weights to be assigned: {weight.text}"))
  }
  # calculate the distance matrix (metric=method) for each level.
  # this is a list of distance matrices.
  if (is.character(method)) {
    dist.levels <- phy.levels %>% map(~distance(.x,method=method))
  } else if (is_function(method) | is_formula(method)) {
    fun <- as_mapper(method)
    dist.levels <- phy.levels %>% map(fun)
  }
  # run get.pairwise() to get a list of pairwise distances.
  wts <- tibble(taxlevel=all.levels,weight=weights)
  pairwise.all <- dist.levels %>%
    map(get.pairwise) %>%
    list_rbind(names_to = "taxlevel") %>%
    left_join(wts,by="taxlevel")
  pairwise.calcdist <- pairwise.all %>% group_by(sample1,sample2) %>%
    summarize(dist=sum(dist*weight)/sum(weight),
              .groups="drop")
  taxdist <- get.dist(pairwise.calcdist)
  taxdist
}






#' Calculate Distance
#'
#' Calculates distance matrix from phyloseq object.
#'
#' This is a modification of [phyloseq::distance()], where modifications to the data can be done, using arguments or prefixes in the method.
#' @param phy Phyloseq object from which to calculate the distance matrix
#' @param method Character string or `purrr`-style function corresponding to the type of distance to be calculated.
#' If character string, can be any of those listed in [phyloseq::distanceMethodList], where prefixes can be added to indicate additional operations.
#' @param rarefy if `TRUE`, will rarefy to even depth ([phyloseq::rarefy_even_depth()])
#' @param pct if `TRUE`, will substitute relative abundances (`phyloseq::transform_sample_counts(phy, function(x) x / sum(x) )`)
#' @param taxtree if `TRUE`, will substitute a taxonomy-based tree ([phy.use.tax.tree()])
#' @param unfold if `TRUE`, will perform unfolding operation on the taxonomy structure ([phy.unfold.taxranks()])
#' @param mean if `TRUE`, will calculate distance after collapsing at each taxonomic level and obtaining the weighted average ([calc.mean.distance()])
#' @param verbose Whether to display work messages. Default is `TRUE`
#' @return a computed distance matrix
#' @export
#'
#' @examples
#' library(tidyverse)
#' library(phyloseq)
#' phy <- cid.phy %>% filter(sample %in% sample[1:5])
#' calc.distance(phy,"bray")
#' calc.distance(phy,"pct.bray")
#' calc.distance(phy,"bray",pct=TRUE)
#' calc.distance(phy,"horn")
#' calc.distance(phy,"horn",unfold=TRUE)
#' calc.distance(phy,"unfold.horn")
#' calc.distance(phy,"horn",mean=TRUE)
#' calc.distance(phy,"mean.horn")
#' calc.distance(phy,"unifrac")
#' calc.distance(phy,"unifrac",rarefy=TRUE)
#' calc.distance(phy,"unifrac",taxtree=TRUE,rarefy=TRUE)
#' calc.distance(phy,"rarefy.unifrac")
#' calc.distance(phy,"taxtree.pct.rarefy.unifrac")
#' calc.distance(phy,~distance(.x,"bray"))
#' calc.distance(phy,~distance(.x,"bray"),pct=TRUE)
#' calc.distance(phy,~phyloseq::UniFrac(.x))
#'
#' ## These are equivalent:
#'
#' # calculate relative abundances, and compute Bray-Curtis
#' phy %>% calc.distance("pct.bray")
#' phy %>% calc.distance("bray",pct=TRUE)
#' phy %>% transform_sample_counts(function(x) x / sum(x)) %>%
#'   calc.distance("bray")
#'
#' # rarefy data, and compute Unifrac
#' set.seed(1)
#' phy %>% calc.distance("unifrac",rarefy=TRUE)
#' set.seed(1)
#' phy %>% rarefy_even_depth() %>% calc.distance("unifrac")
#'
#' # weighted mean tax-horn
#' phy %>% calc.distance("mean.horn")
#' phy %>% calc.mean.distance("horn")
#'
#' # unfold ranks and calculate horn
#' phy %>% calc.distance("unfold.horn")
#' phy %>% phy.unfold.taxranks() %>% calc.distance("horn")
calc.distance <- function(phy, method,
                           rarefy=FALSE,
                           pct=FALSE,
                           taxtree=FALSE,
                           unfold=FALSE,
                           mean=FALSE,
                           verbose=TRUE) {

  if (is.character(method)) {
    # method="taxtree.pct.horn"
    # method="horn"

    parts <- str_split_1(method,"\\.")
    prefix <- parts[-length(parts)]
    method <- parts[length(parts)]

    known.methods <- unlist(phyloseq::distanceMethodList)
    if (!(method %in% known.methods)) {
      stop(str_glue("YTError: unrecognized method: {method}"))
    }
    known.prefixes <- c("rarefy","pct","taxtree","unfold","mean")
    unrecognized.prefix <- setdiff(prefix,known.prefixes)
    if (length(unrecognized.prefix)>0) {
      stop(str_glue("YTError: recognized prefixes: {paste(unrecognized.prefix,collapse=', ')}"))
    }
    if (length(prefix)>0) {
      if ("rarefy" %in% prefix) {
        rarefy <- TRUE
      }
      if ("pct" %in% prefix) {
        pct <- TRUE
      }
      if ("taxtree" %in% prefix) {
        taxtree <- TRUE
      }
      if ("unfold" %in% prefix) {
        unfold <- TRUE
      }
      if ("mean" %in% prefix) {
        mean <- TRUE
      }
    }
  }
  if (unfold & mean) {
    stop("YTError: args unfold and mean shouldn't both be TRUE")
  }
  if (is.character(method) && method=="unifrac" && !rarefy) {
    warning("YTWarning: for unifrac, consider setting rarefy=TRUE")
  }
  if (is.character(method) && method %in% c("bray","euclidean") && !pct) {
    warning("YTWarning: for {method}, consider using relative abundances (pct=TRUE)")
  }
  if (rarefy) {
    phy <- rarefy_even_depth(phy)
  }
  if (pct) {
    phy <- transform_sample_counts(phy, function(x) x / sum(x) )
  }
  if (unfold) {
    phy <- phy.unfold.taxranks(phy,verbose=FALSE)
  }
  if (taxtree) {
    phy <- phy.use.tax.tree(phy)
  }
  if (verbose) {
    message(str_glue("calculating {as_label(method)} with settings:\nrarefy={rarefy}, pct={pct}, taxtree={taxtree}, unfold={unfold}, mean={mean}"))
  }

  if (mean) {
    # recursively calls calc.distance
    dist <- calc.mean.distance(phy, method=~calc.distance(.x, method=method, rarefy=FALSE, pct=FALSE, taxtree=FALSE, unfold=FALSE, mean=FALSE, verbose=FALSE))
  } else {
    # calc distance
    if (is.character(method)) {
      dist <- distance(physeq=phy, method=method)
    } else if (is_function(method) | is_formula(method)) {
      fun <- as_mapper(method)
      dist <- fun(phy)
    }
  }
  return(dist)
}



#' Ordination on Phyloseq
#'
#' Calculates ordination data. This is sort of a modified version of [phyloseq::ordinate()], with some additional
#' methods such as `tsne` and `umap`, and other tweaks.
#'
#' @details
#' Ordination methods that use a distance matrix:
#' * `NMDS`: (passed to [vegan::metaMDS()] through [phyloseq::ordinate()])
#' * `PCoA/MDS`: (passed to [ape::pcoa()] through [phyloseq::ordinate()])
#' * `CAP`: requires `formula` parameter, and only uses distance from [vegan::vegdist()] (passed to [vegan::capscale()]).
#' * `tsne`: try tuning the `perplexity` parameter, typically `5-50` (passed to [Rtsne::Rtsne()])
#'
#' Ordination methods with no distance matrix:
#' * `RDA`: (passed to [vegan::rda()] through [phyloseq::ordinate()])
#' * `CCA`: (passed to [vegan::cca()] through [phyloseq::ordinate()])
#' * `DCA`: (passed to [phyloseq::decorana()] through [phyloseq::ordinate()])
#' * `DPCoA`: (passed to [phyloseq::DPCoA()] through [phyloseq::ordinate()])
#' * `umap`: (passed to [umap::umap()])
#'
#'
#' A few notes on these methods:
#' * `PCoA/MDS` generally works with any distance measure.
#' * `NMDS` uses rank order and has fewer assumptions about distributions.
#' * `RDA` is equivalent to `PCA`, if there are no explanatory variables.
#' It uses Euclidean distances and assumes linear distances, so probably
#' not appropriate for community level data.
#' * `CCA` and `DCA` have assumptions that usually do not apply to community level data.
#'
#' @param phy Phyloseq data to be calculated
#' @param method Ordination method, passed to [phyloseq::ordinate()]. But can also be `umap` or `tsne`.
#' @param distance Character string passed to [calc.distance()], or distance object. Note that not all ordination methods need distance.
#' @param ... Additional arguments passed to ordination methods.
#'
#' @return a list containing data and ordination object
#' @export
#'
#' @examples
#' library(tidyverse)
#' library(patchwork)
#' library(rlang)
#' phy <- cid.phy %>%
#'   filter(otu %in% otu[1:20],prune_unused_samples = TRUE)
#' ord.list <- list(
#'   RDA=phy.ordinate(phy,method="RDA"),
#'   CCA=phy.ordinate(phy,method="CCA"),
#'   DCA=phy.ordinate(phy,method="DCA"),
#'   DPCoA=phy.ordinate(phy,method="DPCoA"),
#'   umap=phy.ordinate(phy,method="umap"),
#'   NMDS=phy.ordinate(phy,method="NMDS",distance="unfold.horn"),
#'   PCoA=phy.ordinate(phy,method="PCoA",distance="unfold.horn"),
#'   tsne=phy.ordinate(phy,method="tsne",distance="unfold.horn"),
#'   CAP=phy.ordinate(phy,method="CAP",distance="bray",formula=~Consistency)
#' )
#' glist <- ord.list %>% imap(~{
#'   ggplot(.x$data,aes(x=axis1,y=axis2,color=Consistency)) +
#'     geom_point() + theme(aspect.ratio=1) + ggtitle(.y)
#' })
#' inject(wrap_plots(!!!glist))
phy.ordinate <- function(phy,method,distance=NULL,...) {

  no.dist.methods <- c("RDA","CCA","DCA","DPCoA","umap")
  dist.methods <- c("NMDS","PCoA","MDS","tsne")
  special.cap.method <- "CAP"
  all.methods <- c(no.dist.methods, dist.methods, special.cap.method)
  if (method %in% dist.methods) {
    # c("NMDS","PCoA","MDS","tsne")
    ############## needs dist ################
    if (is(distance,"dist")) {
      dist <- distance
    } else if (is.character(distance)) {
      dist <- calc.distance(phy,method=distance)
    } else if (is.null(distance)) {
      cli::cli_abort("YTError: method {.pkg {method}} requires a distance")
    } else {
      cli::cli_abort("YTError: method {.pkg {method}} requires a distance but it is unrecognized.")
    }

    if (method=="NMDS") {
      ord <- ordinate(physeq=phy,method=method,distance=dist, ...)
      cli::cli_alert_info("YTNote: method='NMDS' uses Monte Carlo, so consider using set.seed()")
      orddata <- ord$points %>%
        as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"MDS","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method %in% c("MDS","PCoA")) {
      ord <- ordinate(physeq=phy,method=method,distance=dist, ...)
      orddata <- ord$vectors %>%
        as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"Axis\\.","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method=="tsne") {
      rlang::check_installed("Rtsne")
      tsne <- Rtsne::Rtsne(dist, is_distance = TRUE, ...)
      tsnedata <- data.frame(tsne$Y) %>%
        rename_with(.fn=~str_replace(.x,"X","axis")) %>%
        bind_cols(get.samp(phy))
      ordlist <- list(data=tsnedata,obj=tsne)
    } else {
      cli::cli_abort("YTError: this should never happen!")
    }
  } else if (method %in% no.dist.methods) {
    # c("RDA","CCA","DCA","DPCoA","umap")
    ############## does not need dist ################
    if (!is.null(distance)) {
      cli::cli_alert_warning("YTWarning: ignoring distance; it is not used for method {cli::col_blue(method)}")
    }
    if (method=="DCA") {
      ord <- ordinate(physeq=phy,method=method,distance=dist, ...)
      orddata <- ord$rproj %>% as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"DCA","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method=="CCA") {
      ord <- ordinate(physeq=phy,method=method,distance=dist, ...)
      orddata <- ord$CA$u %>% as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"CA","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method=="RDA") {
      ord <- ordinate(physeq=phy,method=method,distance=dist, ...)
      orddata <- ord$CA$u %>% as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"PC","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method=="CAP") {
      # needs formula
      # similar to RDA but with any distance
      ord <- ordinate(physeq=phy,method=method,distance=dist,...)
      orddata <- ord$CA$u %>% as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"PC","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method=="DPCoA") {
      # need phytree, distance doesn't matter???
      if (is.null(phy_tree(phy,errorIfNULL=FALSE))) {
        cli::cli_abort("YTError: the ordination method {method} needs a phy_tree() component")
      }
      ord <- ordinate(physeq=phy,method=method,distance=dist, ...)
      orddata <- ord$li %>% as.data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"Axis","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=orddata,obj=ord)
      return(ordlist)
    } else if (method=="umap") {
      otu <- get.otu(phy, as.matrix = TRUE) %>% t()
      rlang::check_installed("umap")
      umap <- umap::umap(otu, ...)
      umapdata <- umap$layout %>%
        data.frame() %>%
        rownames_to_column("sample") %>%
        rename_with(.fn=~str_replace(.x,"X","axis")) %>%
        left_join(get.samp(phy),by="sample")
      ordlist <- list(data=umapdata,obj=umap)
      return(ordlist)
    } else {
      cli::cli_abort("YTError: this should never happen!")
    }
  } else if (method %in% special.cap.method) {
    opts <- list(...)
    has.formula <- any(map_lgl(opts,is_formula))
    dist.is.good <- is.character(distance) && (distance %in% phyloseq::distanceMethodList$vegdist)
    if (!has.formula) {
      cli::cli_abort("YTError: method {.pkg {method}} needs a formula specified")
    }
    if (!dist.is.good) {
      cli::cli_abort("YTError: method {.pkg {method}} uses distance (character form) to be passed to vegan.
                     Acceptable values include: {phyloseq::distanceMethodList$vegdist}")
    }
    # phyloseq::ordinate() builds this formula by pasting text, which fails if formula.tools is loaded (e.g. by logistf).
    # So, call vegan directly.
    is.f <- map_lgl(opts,is_formula)
    f <- opts[[which(is.f)[1]]]
    f.env <- rlang::env(rlang::f_env(f),OTU=t(get.otu(phy,as.matrix=TRUE)))
    ord <- rlang::inject(vegan::capscale(formula=rlang::new_formula(quote(OTU),rlang::f_rhs(f),env=f.env),
                                         data=data.frame(phyloseq::sample_data(phy)),
                                         distance=distance,!!!opts[!is.f]))
    orddata <- ord$CA$u %>% as.data.frame() %>%
      rownames_to_column("sample") %>%
      rename_with(.fn=~str_replace(.x,"MDS","axis")) %>%
      left_join(get.samp(phy),by="sample")
    ordlist <- list(data=orddata,obj=ord)
    return(ordlist)
  } else {
    cli::cli_abort("YTError: unrecognized method. Should be one of: {cli::col_blue(all.methods)}")
  }
}




#' Prepare data for ggtree plot
#'
#' Prepares for ggtree plot by calculating things and making them available.
#' @param phy phyloseq as source of the data
#' @param ggtree ggtree object to be used. If not specified, one is created from phyloseq using options `layout` and `...` parameters.
#' @param layout layout of ggtree, passed to [ggtree::ggtree()]
#' @param ... other options, passed to [ggtree::ggtree()]
#' @param sortby sort data by a column in `sample_data()`. This affects order of concentric circles, if plotting heatmap.
#' @param xmin.tip how far out will the lowest tip be, relative to the furthest tip? Default is `0.6`.
#' @param xring.range relative to the furthest tip, across what range will the sample data appear? Default is `c(1.05,1.4)`.
#' @return A list of objects for ggtree plotting. Includes `otu`, `tax`, `samp`, `gd`, `ggtree`, `xdict`, `ydict`,
#' which contain plotting information.
#' @export
#'
#' @examples
#' library(tidyverse)
#' library(phyloseq)
#' library(ggtree)
#' phy <- cid.phy %>%
#'   filter(Patient_ID==172) %>%
#'   mutate_sample_data(daylabel=str_glue("day {day}"))
#' gg <- phy.prepare.ggtree(phy,sortby=day)
#' gg$ggtree +
#'   geom_tile(data=gg$otu,aes(x=x,y=y,fill=otu,alpha=pctseqs),color="gray") +
#'   geom_point(data=gg$tax,aes(x=x,y=y)) +
#'   geom_segment(data=gg$tax,aes(x=x,xend=gg$x.ring.min,y=y,yend=y),color="gray",linetype="dotted") +
#'   geom_text(data=gg$samp,aes(x=x,y=0,label=daylabel),angle=-90) +
#'   geom_text(data=gg$tax,aes(x=gg$x.ring.max,y=y,label=Genus,hjust=hjust,angle=angle),color="dark gray") +
#'   scale_alpha_continuous(trans=log_epsilon_trans()) +
#'   scale_fill_taxonomy(data=gg$otu,fill=otu)
phy.prepare.ggtree <- function(phy,
                               layout="circular",
                               ... ,
                               ggtree=NULL,
                               sortby=sample,
                               xmin.tip=0.6,
                               radius.range=c(1.05,1.4)) {
  ## definitions:
  # y: from ggtree$data, y-axis or angle in polar. Ranges from 1 to ntaxa(phy)
  # angle - 0 to 360 degrees (meaningful version of y, useful in polar circular/fan layouts)

  # x: from ggtree$data, x-axis or radius in polar. Corresponds to phylo tree distance
  # radius - scaled version of x, radius=0 is center, radius=1 is furthest tip
  # sample: from sample_names(phy)
  # iring: index from 1:nsamples(phy).
  # x.ring: the x location of each sample/iring.

  requireNamespace("ggtree", quietly = TRUE)
  sortby <- enquo(sortby)

  if (xmin.tip<0 || xmin.tip>1) { # error check
    cli::cli_abort("YTError: xmin.tip is supposed to be between 0 and 1.")
  }
  if (quo_is_null(sortby)) {
    sortby <- expr(sample)
  }

  if (is.null(ggtree)) {
    # if no ggtree specified, make it with layout and ...
    tr <- phy_tree(phy)
    gt <- ggtree::ggtree(tr, layout=layout, ...) %<+% get.tax(phy)
  } else {
    # if ggtree specified, make sure it matches
    ggtree.taxa <- ggtree$data %>% filter(isTip) %>% pull(label)
    if (!setequal(ggtree.taxa,taxa_names(phy))) {
      cli::cli_abort("YTError: ggtree and phy do not match!")
    }
    # warn if args were used, if ggtree already specified
    args <- list(...)
    if (!missing(layout) || length(args)>0) {
      cli::cli_warn("YTWarning: ggtree was specified, ignoring {.pkg layout} and {.pkg ...} parameters")
    }
    # if rank names not included, add them.
    if (!(any(rank_names(phy) %in% names(ggtree$data)))) {
      gt <- ggtree %<+% get.tax(phy)
    } else {
      gt <- ggtree
    }
  }

  # extract values from ggtree object
  layout <- gt$plot_env$layout
  open.angle <- gt$plot_env$open.angle # usually 0, unless layout="fan"
  range.y <- range(gt$data$y)
  x.tips.range <- gt$data %>% filter(isTip) %>% pull(x) %>% range()
  # fixed values
  arc <- 360 - open.angle
  y.angle.ratio <- arc/(diff(range.y) + 1)
  xx.tips.target <- c(xmin.tip,1)
  layouts.no.angle <- c("rectangular","dendrogram","ellipse","roundrect")
  layouts.angle <- c("circular","inward_circular","fan")

  ## helper functions
  y_to_angle <- function(y) {
    if (layout %in% layouts.angle) {
      # in ggtree, this is handled by ggtree:::calculate_angle() and ggtree:::add_angle_slanted()
      angle <- y * y.angle.ratio
    } else if (layout %in% layouts.no.angle) {
      angle <- rep_along(y,0)
    } else { # e.g. slanted
      cli::cli_abort("YTError: don't know layout={layout}")
    }
    return(angle)
  }
  angle_to_y <- function(angle) {
    if (!(layout %in% layouts.angle)) {
      cli::cli_warn("YTWarning: using angle_to_y, but angle is only relevant in layouts circular, inward_circular, and fan.")
    }
    y <- angle / y.angle.ratio
    return(y)
  }
  text_angle <- function(y) {
    angle <- y_to_angle(y)
    ifelse(is.between(angle,90,270),angle+180,angle)
  }
  text_hjust <- function(y) {
    angle <- y_to_angle(y)
    ifelse(is.between(angle,90,270),1,0)
  }
  radius_to_x <- function(radius) {
    scales::rescale(radius,from=xx.tips.target,to=x.tips.range)
  }
  x_to_radius <- function(x) {
    scales::rescale(x,from=x.tips.range,to=xx.tips.target)
  }
  otu_to_y <- function(otu) {
    if (!all(otu %in% tax$otu)) {
      cli::cli_abort("YTError: not all otus are part of phy")
    }
    return(tax$y[match(otu,tax$otu)])
  }
  # adjust ggtree
  x.zero <- radius_to_x(0) # pass this to expand_limits()
  ggtree <- gt + expand_limits(x=x.zero)
  gd <- gt$data %>%
    mutate(otu=label,
           angle=text_angle(y),
           hjust=text_hjust(y))
  tax <- gd %>% filter(isTip) %>%
    mutate(ymin=y-0.5,
           ymax=y+0.5)

  add_xtile <- function(data,tile.range=radius.range,sortby=sample) {

    sortby <- enquo(sortby)

    x.range <- radius_to_x(tile.range)
    sample.lvls <- data %>% arrange(!!sortby) %>% pull(sample) %>% unique()
    i.lvls <- seq_along(sample.lvls)
    i.lim <- c(0.5,length(sample.lvls)+0.5)
    x <- scales::rescale(i.lvls,from=i.lim,to=x.range)
    xmin <- scales::rescale(i.lvls-0.5,from=i.lim,to=x.range)
    xmax <- scales::rescale(i.lvls+0.5,from=i.lim,to=x.range)
    newdata <- data %>%
      mutate(x=x[match(data$sample,sample.lvls)],
             xmin=xmin[match(data$sample,sample.lvls)],
             xmax=xmax[match(data$sample,sample.lvls)])
  }
  samp <- get.samp(phy) %>% add_xtile(sortby=!!sortby)
  x.ring.min <- min(samp$xmin)
  x.ring.max <- max(samp$xmax)
  y.min <- min(tax$ymin)
  y.max <- max(tax$ymax)
  xdict <- samp %>% select(sample,x,xmin,xmax)
  ydict <- tax %>% select(otu,y,ymin,ymax)
  add_xbar <- function(data,xbar=pctseqs) {
    xbar <- enquo(xbar)
    tr <- log_epsilon_trans(0.001)
    bar.range <- c(0,1)
    from <- tr$transform(bar.range)
    newdata <- data %>%
      group_by(xmin,xmax) %>%
      mutate(xx=tr$transform(!!xbar),
             xbar=scales::rescale(xx,from=from,to=c(xmin[1],xmax[1]))) %>%
      ungroup()
    return(newdata)
  }
  otu <- phy %>%
    get.otu.melt(filter.zero=FALSE) %>%
    select(-any_of(c("x","xmin","xmax","y","ymin","ymax"))) %>%
    left_join(xdict,by="sample") %>%
    left_join(ydict,by="otu") %>%
    add_xbar()

  list(
    ggtree=ggtree,
    gd=gd,
    tax=tax,
    samp=samp,
    otu=otu,
    xdict=xdict,
    ydict=ydict,
    x.ring.min=x.ring.min,
    x.ring.max=x.ring.max,
    y.min=y.min,
    y.max=y.max,
    text_angle=text_angle,
    text_hjust=text_hjust,
    y_to_angle=y_to_angle,
    angle_to_y=angle_to_y,
    radius_to_x=radius_to_x,
    x_to_radius=x_to_radius
  )
}






#' Calculate pairwise distances
#'
#' For a given list of pairwise sample comparisons, calculate distance using [calc.distance()].
#'
#' This is similar to running [calc.distance()], converting to pairwise form using [get.pairwise()].
#' However, this is useful if only a handful of pairwise comparisons are needed, and calculation of the entire distance matrix
#' would take too long. If that is the case, it will call [calc.distance()] for each individual comparison.
#' My testing suggests that individual pairwise calculation is about 130x slower. So if is the number of pairwise comparisons
#' is less than 1/130th of the size of the distance matrix, it will do individual calculation, otherwise it will calculate the whole matrix together.
#' @param sample1 1st vector of sample names to be compared
#' @param sample2 2nd vector of sample names to be compared
#' @param method distance metric method. Passed to [calc.distance()]
#' @param phy phyloseq object containing data for samples listed in `sample1` and `sample2`.
#' @param rarefy if `TRUE`, will rarefy to even depth ([phyloseq::rarefy_even_depth()])
#' @param pct if `TRUE`, will substitute relative abundances (`phyloseq::transform_sample_counts(phy, function(x) x / sum(x) )`)
#' @param taxtree if `TRUE`, will substitute a taxonomy-based tree ([phy.use.tax.tree()])
#' @param unfold if `TRUE`, will perform unfolding operation on the taxonomy structure ([phy.unfold.taxranks()])
#' @param mean if `TRUE`, will calculate distance after collapsing at each taxonomic level and obtaining the weighted average ([calc.mean.distance()])
#' @return a vector of calculated distances
#' @export
#'
#' @examples
#' library(tidyverse)
#' # let's we only need the following pairwise comparisons:
#' pairs <- tribble(
#'   ~sample1, ~sample2,
#'   "162B",   "157C",
#'   "153B",   "175B",
#'   "197C",   "1047",
#'   "120C",   "188B",
#'   "1081",   "112E",
#'   "228C",   "172F",
#'   "121D",   "226B",
#'   "162E",   "220B",
#'   "1013",   "172E",
#'   "1048",   "155B"
#' )
#' # method 1
#' pw1 <- calc.distance(cid.phy,method="pct.bray") %>%
#'   get.pairwise() %>%
#'   inner_join(pairs,by=c("sample1","sample2"))
#' # method 2 (~65X faster)
#' pw2 <- pairs %>%
#'   mutate(dist=calc.pairwise(sample1,sample2,
#'                             method="pct.bray",
#'                             phy=cid.phy))
calc.pairwise <- function(sample1, sample2, method, phy,
                          rarefy=FALSE,
                          pct=FALSE,
                          taxtree=FALSE,
                          unfold=FALSE,
                          mean=FALSE,
                          verbose=FALSE) {

  samps <- c(sample1,sample2) %>% as.character() %>% unique()
  nsamps <- length(samps)
  npairs <- length(sample1)
  pct.all.combos <- choose(nsamps,2) / npairs
  # assuming distance calc is ~130x faster than pairwise, determine fastest method.
  if (pct.all.combos>=130) {
    if (verbose) {
      cli::cli_alert_info("npairs={npairs} from nsamps={nsamps}, calculating individually...")
    }
    dist <- map2_dbl(sample1,sample2,~calc.pairwise(.x,.y,
                                                    method=method,phy=phy,
                                                    rarefy=rarefy,pct=pct,
                                                    taxtree=taxtree,unfold=unfold,
                                                    mean=mean,verbose=FALSE),.progress=TRUE)
    return(dist)
  } else {
    if (verbose) {
      cli::cli_alert_info("npairs={npairs} from nsamps={nsamps}, calculating together...")
    }
    # message("calculating via entire distance matrix")
    # do distance calcs
    physub <- prune_samples(samps,phy) %>% prune_unused_taxa(verbose = FALSE)
    dist1 <- calc.distance(physub,method=method,
                           rarefy=rarefy,pct=pct,
                           taxtree=taxtree,unfold=unfold,mean=mean)
    pw1 <- dist1 %>% get.pairwise()
    pw2 <- pw1 %>% select(sample1=sample2,sample2=sample1,dist) %>%
      filter(sample1!=sample2)
    pw <- bind_rows(pw1,pw2)
    t <- tibble(sample1=sample1,sample2=sample2) %>%
      left_join(pw,by=c("sample1","sample2"))
    return(t$dist)
  }

}


# stacked taxplot functions -----------------------------------------------


#' draw_key_polygon_close
#'
#' Same as [ggplot2::draw_key_polygon()], but with zero gap width.
#' Used in [guide_gengrob.taxonomy()].
#' @export
draw_key_polygon_close <- function(data, params, size) {
  if (is.null(data$linewidth)) {
    data$linewidth <- 0.5
  }
  lwd <- min(data$linewidth, min(size) / 4)
  grid::rectGrob(
    # width = unit(1, "npc") - unit(lwd, "mm"),
    width = unit(1, "npc"),
    height = unit(1,"npc") - unit(lwd, "mm"),
    gp = gpar(col = data$colour %||% NA,
              fill = alpha(data$fill %||% "grey20", data$alpha),
              lty = data$linetype %||% 1,
              lwd = lwd * .pt,
              linejoin = params$linejoin %||% "mitre",
              lineend = params$lineend %||% "butt"))
}





#' Stacked Taxonomy Bar
#'
#' Creates stacked taxonomy barplots.
#'
#' This geom is similar to [ggplot2::geom_col()], where you can draw stacked barplots.
#' However there are a few additional capabilities:
#' 1. You can specify the aesthetic `label` to write text labels inside the bars.
#' The text labels can be further tweaked using aesthetics (`fontsize`, `fontcolour`, `fontface`, `fontalpha`),
#' or other parameters (`fit.text`, `reflow`, `contrast`, `label.split`, `parse`, `check_overlap`)
#' 2. If Y-axis is transformed, the total Y bar height will be correct.
#' In [ggplot2::geom_col()], stacking of individual transformed Y values often leads to strange results.
#' Here, the transformed Y totals for each bar is calculated and plotted.
#' Fill colors occupy the barspace proportionally.
#' 3. If a fill scale is not specified, [scale_fill_taxonomy()] is added. Taxa are stacked in the order of the palette.
#' @eval ggplot2:::rd_aesthetics("geom", "taxonomy")
#' @inheritParams ggplot2::layer
#' @inheritParams ggplot2::geom_col
#' @inheritParams ggplot2::geom_text
#' @param tax.palette a list of formulas used to assign colors. Each element should take the form: `"<label>" = <true/false expression> ~ <color vector>`. See [scale_fill_taxonomy()] for examples and details.
#' @param width Bar width. By default, set to 0.95.
#' @param show.ribbon whether or not to display transition lines in the background. Default is `FALSE`.
#' @param ribbon.alpha alpha value of the ribbon. Default is `0.25`.
#' @param fit.text whether or not the tax labels will be auto-fitted. `TRUE`: use [ggfittext::geom_fit_text()] (the default); `FALSE`: use [ggplot2::geom_text()].
#' @param reflow Whether or not to reflow the text. Default is `FALSE`. Only applies if `fit.text=TRUE`.
#' @param contrast Whether or not to vary font color based on background fill. Default is `FALSE`. Only applies if `fit.text=TRUE`.
#' @param label.split whether to split label into two lines, using [str_split_equal_parts()]
#' @param label.pct.cutoff cutoff abundance by which to label abundances. Default is 0.3. Only applies if `fit.text=FALSE`.
#' @param parse The same argument used in [geom_text()]. Only applies if `fit.text=FALSE`.
#' @param check_overlap The same argument used in [geom_text()]. This is only applicable if if `fit.text=FALSE`.
#' @export
#'
#' @examples
#' library(tidyverse)
#' otu <- cid.phy %>%
#'   get.otu.melt() %>%
#'   filter(Patient_ID=="179")
#'
#' # by sample
#' ggplot(data=otu,aes(x=sample,y=pctseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy()
#'
#' # by day
#' ggplot(data=otu,aes(x=day,y=pctseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy(width=2)
#'
#' # absolute abundance
#' ggplot(data=otu,aes(x=day,y=numseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy(width=2)
#'
#' # absolute abundance
#' ggplot(data=otu,aes(x=day,y=numseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy(width=2) +
#'   scale_y_continuous(trans=log_epsilon_trans(100))
#'
#' # if Y is transformed, colors are distributed proportionally
#' # (i.e. does not get messed up)
#' ggplot(data=otu,aes(x=day,y=numseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy(width=2) +
#'   scale_y_continuous(trans=log_epsilon_trans(100))
#'
#' # show ribbon transitions
#' ggplot(data=otu,aes(x=day,y=pctseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy(width=2, show.ribbon = TRUE)
#'
#' # highlight a taxon of interest
#' ggplot(data=otu,aes(x=day,y=pctseqs,fill=otu,label=Genus,
#'                     color=Genus=="Blautia")) +
#'   geom_taxonomy(width=2,linewidth=2) +
#'   scale_colour_manual(values=c("TRUE"="red","FALSE"="transparent"))
#' # sample-level formatting
#' ggplot(data=otu) +
#'   geom_taxonomy(aes(x=sample,y=pctseqs,fill=otu,label=Genus,
#'                     sample.linetype=Consistency,
#'                     sample.linewidth=Consistency,
#'                     sample.colour=Consistency)) +
#'   scale_colour_manual(aesthetics="sample.colour",
#'                       values=c("formed stool"="red",
#'                                "semi-formed"="blue")) +
#'   scale_linetype_manual(aesthetics="sample.linetype",
#'                         values=c("formed stool"="longdash",
#'                                  "semi-formed"="dotted")) +
#'   scale_linewidth_manual(aesthetics="sample.linewidth",
#'                          values=c("formed stool"=1.5,"semi-formed"=3))
geom_taxonomy <- function(mapping = NULL, data = NULL,
                          stat = StatTaxonomy,
                          position = "stack",
                          ...,
                          label.pct.cutoff=0.3,
                          label.split=FALSE,
                          # width = 0.95,
                          na.rm = FALSE,
                          parse = FALSE,
                          tax.palette = bacterial.palette,
                          drop = FALSE,
                          fit.text = TRUE,
                          reflow = FALSE,
                          contrast = FALSE,
                          check_overlap = FALSE,
                          show.ribbon = FALSE,
                          ribbon.alpha = 0.35,
                          show.legend = NA,
                          inherit.aes = TRUE) {
  if (!fit.text & contrast) {
    warning("YTWarning: you specified fit.text=FALSE and contrast=TRUE. Ignoring contrast.")
  }
  if (!fit.text & reflow) {
    warning("YTWarning: you specified fit.text=FALSE and reflow=TRUE. Ignoring reflow.")
  }
  if (fit.text & check_overlap) {
    warning("YTWarning: you specified fit.text=TRUE and check_overlap=TRUE. Ignoring check_overlap")
  }
  layer(data = data, mapping = mapping,
        stat = stat,
        geom = GeomTaxonomy,
        position = position, show.legend = show.legend,
        inherit.aes = inherit.aes,
        layer_class = LayerTaxonomy,
        params = list(parse = parse,
                      fit.text = fit.text,
                      reflow = reflow,
                      contrast = contrast,
                      check_overlap = check_overlap,
                      show.ribbon = show.ribbon,
                      ribbon.alpha = ribbon.alpha,
                      label.pct.cutoff = label.pct.cutoff,
                      label.split = label.split,
                      tax.palette = tax.palette,
                      drop = drop,
                      na.rm = na.rm, ...))
}


#' GeomTaxonomy
#'
#' The ggproto object for stacked taxonomy.
#' @export
GeomTaxonomy <- ggproto("GeomTaxonomy", GeomCol,
                        required_aes = c("x", "y"),
                        default_aes = aes(label = NA,
                                          colour = NA,
                                          fill = "grey35",
                                          linewidth = 0.5,
                                          linetype = 1,
                                          alpha = NA,
                                          width = 0.95,
                                          sample.colour = "black",
                                          sample.linewidth = 0.5,
                                          sample.linetype = 1,
                                          fontcolour = "black",
                                          fontsize = 3.88,
                                          angle = -90,
                                          hjust = 0.5,
                                          vjust = 0.5,
                                          fontalpha = NA,
                                          family = "",
                                          fontface = 1,
                                          lineheight = 0.75),
                        extra_params = c("tax.palette","drop","na.rm"),
                        draw_key = draw_key_polygon_close,
                        draw_panel = function(data, panel_params, coord,
                                              lineend = "butt",
                                              linejoin = "mitre",
                                              parse = FALSE,
                                              na.rm = FALSE,
                                              fit.text = FALSE,
                                              reflow = FALSE,
                                              contrast = FALSE,
                                              check_overlap = FALSE,
                                              show.ribbon = FALSE,
                                              ribbon.alpha = 0.35,
                                              label.pct.cutoff = 0.3,
                                              label.split = FALSE) {
                          # sample
                          if (!all(is.na(data$sample.colour))) {
                            data_sample <- data %>% group_by(PANEL,x) %>%
                              assert_grouping_vars(test_vars=c(sample.colour,
                                                               sample.linewidth,
                                                               sample.linetype),
                                                   stopIfTRUE = TRUE) %>%
                              group_by(xmin,xmax,
                                       sample.colour,
                                       sample.linewidth,
                                       sample.linetype,.add=TRUE) %>%
                              summarize(ymin=min(ymin),
                                        ymax=max(ymax),
                                        .groups="drop") %>%
                              transmute(
                                x,ymin,ymax,xmin,xmax,PANEL,
                                y=ymax,
                                group=-1,flipped_aes=FALSE,
                                colour=sample.colour,
                                fill=NA,
                                linewidth=sample.linewidth,
                                linetype=sample.linetype,
                                alpha=1)
                            grob_sample <- GeomRect$draw_panel(data=data_sample,panel_params,coord,
                                                               lineend = "butt", linejoin = "mitre")
                          } else {
                            grob_sample <- grid::nullGrob()
                          }
                          # ribbon
                          if (show.ribbon) {
                            data_ribbon <- bind_rows(mutate(data,x=xmin),mutate(data,x=xmax)) %>%
                              arrange(x,group) %>%
                              transmute(fill,x,ymin,ymax,group,PANEL,y,
                                        flipped_aes=FALSE,colour=NA,
                                        linewidth=0.5,linetype=1,alpha=ribbon.alpha)
                            groups <- split(data_ribbon, factor(data_ribbon$group))
                            grobs <- lapply(groups, function(group) {
                              GeomRibbon$draw_group(group, panel_params, coord, lineend = "butt",
                                                    linejoin = "round", linemitre = 10, na.rm = FALSE, flipped_aes = FALSE,
                                                    outline.type = "both")
                            })
                            grob_ribbon <- gTree(children = inject(gList(!!!grobs)))
                          } else {
                            grob_ribbon <- grid::nullGrob()
                          }
                          # draw col
                          data_col <- data %>%
                            transmute(x,y,colour=NA_character_,fill,linewidth,linetype,alpha,
                                      xmin,xmax,ymin,ymax)
                          grob_col <- GeomCol$draw_panel(data = data_col,
                                                         panel_params = panel_params,
                                                         coord = coord, lineend = lineend,
                                                         linejoin = linejoin)
                          data_col_edge <- data %>%
                            transmute(x,y,colour,fill=NA_character_,
                                      linewidth,linetype,alpha,
                                      xmin,xmax,ymin,ymax)
                          grob_col_edge <- GeomCol$draw_panel(data = data_col_edge,
                                                              panel_params = panel_params,
                                                              coord = coord,
                                                              lineend = lineend,
                                                              linejoin = linejoin)
                          # draw text
                          if (label.split) {
                            data <- data %>% mutate(label=str_split_equal_parts(label))
                          }
                          if (all(is.na(data$label))) {
                            grob_text <- grid::nullGrob()
                          } else if (fit.text) {
                            if (inherits(coord,c("CoordPolar","CoordRadial"))) {
                              cli_abort(c("YTError: in {.fn geom_taxonomy}, fitted labels do not work with polar coordinates.",
                                          "i" = "Use {.code fit.text=FALSE}, or remove the {.field label} aesthetic."))
                            }
                            fontsize_factor <- 11/3.88 # to convert fontsizes of geom_fit_text
                            data_fittext <- data %>%
                              # to save time: if size is small, label is NA.
                              # probably could be better here.
                              # mutate(label=ifelse(ymax-ymin>=0.01,label,NA_character_)) %>%
                              transmute(fill, x, y, label, PANEL, group,
                                        xmin, xmax, ymin, ymax,
                                        angle, family,
                                        fontface, lineheight,
                                        size=fontsize * fontsize_factor,
                                        alpha=fontalpha,
                                        colour=fontcolour)
                            # hjust/vjust are not aesthetics, get rid of them
                            # flipped_aes/linewidth/linetype not applicable
                            min.size <- min(data_fittext$size,na.rm=TRUE)
                            # similar to ggfittext:::GeomFitText$draw_panel()
                            grob_text <- taxfittextGrob(
                              data=data_fittext,
                              panel_scales=panel_params,
                              coord=coord,
                              padding.x = grid::unit(0, "mm"),
                              padding.y = grid::unit(0, "mm"),
                              min.size = min.size,
                              reflow = reflow,
                              contrast = contrast,
                              grow = FALSE,
                              hjust = NULL, vjust = NULL, fullheight = NULL,
                              width = NULL, height = NULL, formatter = NULL,
                              place = "centre", outside = FALSE)
                          } else {
                            # regular geom_text
                            data_text <- data %>%
                              filter(ymax-ymin>=label.pct.cutoff) %>%
                              mutate(y = (ymin + ymax) / 2,
                                     colour = fontcolour,
                                     size = fontsize,
                                     alpha = fontalpha)


                            if (nrow(data_text)>0) {
                              grob_text <- GeomText$draw_panel(data = data_text,
                                                               panel_params = panel_params,
                                                               coord = coord,
                                                               parse = parse,
                                                               na.rm = na.rm,
                                                               check_overlap = check_overlap)
                            } else {
                              grob_text <- nullGrob()
                            }
                          }
                          grid::gTree("taxonomy_grob",
                                      children = grid::gList(grob_ribbon,
                                                             grob_col,
                                                             grob_sample,
                                                             grob_col_edge,
                                                             grob_text))
                        }
)



#' Interactive stacked taxonomy bar
#'
#' Interactive version of [geom_taxonomy()].
#' @param ... arguments passed to [geom_taxonomy()], plus any of the interactive parameters
#'
#' @export
#'
#' @examples
#' library(tidyverse)
#' library(ggiraph)
#' otu <- get.otu.melt(cid.phy) %>% filter(Patient_ID=="179")
#' g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy_interactive(aes(tooltip=Genus))
#' girafe(ggobj=g)
geom_taxonomy_interactive <- function(...) {
  ggiraph:::layer_interactive(geom_taxonomy, ...)
}

#' @export
GeomInteractiveTaxonomy <- ggproto("GeomInteractiveTaxonomy",yingtools2:::GeomTaxonomy,
                                   default_aes = ggiraph:::add_default_interactive_aes(yingtools2:::GeomTaxonomy),
                                   parameters = ggiraph:::interactive_geom_parameters,
                                   draw_key = ggiraph:::interactive_geom_draw_key,
                                   draw_panel = function(self, data, panel_params,
                                                         coord,
                                                         # lineend = "butt", linejoin = "mitre",
                                                         # parse = FALSE, check_overlap = FALSE,
                                                         ..., .ipar = ggiraph:::IPAR_NAMES) {
                                     grob1 <- yingtools2:::GeomTaxonomy$draw_panel(data=data,
                                                                                   panel_params=panel_params,
                                                                                   coord=coord,
                                                                                   # lineend = lineend, linejoin = linejoin, parse = parse, check_overlap = check_overlap,
                                                                                   ...)
                                     idata <- data %>% mutate(alpha=0.01)
                                     grob2 <- ggiraph:::GeomInteractiveRect$draw_panel(data=idata,
                                                                                       panel_params=panel_params,
                                                                                       coord=coord,
                                                                                       # lineend = lineend, linejoin = linejoin,
                                                                                       .ipar=.ipar)

                                     # grob2
                                     grid::gTree("interactive_timeline_grob", children = grid::gList(grob1,grob2))
                                   }
)


#' taxfittextGrob
#'
#' called by: `GeomTaxonomy::draw_panel()` for fitted tax labels
#' modified version of `ggfittext:::GeomFitText$draw_panel()`
#' @export
taxfittextGrob <- function(data, panel_scales, coord,
                           padding.x = grid::unit(1, "mm"),
                           padding.y = grid::unit(1, "mm"),
                           min.size = 4, grow = FALSE, reflow = FALSE,
                           hjust = NULL, vjust = NULL,
                           fullheight = NULL, width = NULL, height = NULL, formatter = NULL,
                           contrast = FALSE, place = "centre", outside = FALSE) {
  is_polar <- "CoordPolar" %in% class(coord)
  if (!is_polar) {
    data <- coord$transform(data, panel_scales)
  }
  else if (is_polar) {
    if (is.null(data$x))
      data$x <- 1
    if (is.null(data$y))
      data$y <- 1
    data <- coord$transform(data, panel_scales)
    if (!is.null(data$xmin))
      data$xmin <- ggplot2:::theta_rescale(coord, data$xmin, panel_scales)
    if (!is.null(data$xmax))
      data$xmax <- ggplot2:::theta_rescale(coord, data$xmax, panel_scales)
    if (!is.null(data$ymin))
      data$ymin <- ggplot2:::r_rescale(coord, data$ymin, panel_scales$r.range)
    if (!is.null(data$ymax))
      data$ymax <- ggplot2:::r_rescale(coord, data$ymax, panel_scales$r.range)
  }

  if (contrast && ("fill" %in% names(data))) {
    complement <- as.character(shades::complement(shades::shade(data$colour)))
    data$colour <- ifelse(shades::lightness(data$fill) < 50, complement, data$colour)
  }
  if (place %in% c("middle", "center")) {
    place <- "centre"
  }
  gt <- grid::gTree(data = data, padding.x = padding.x, padding.y = padding.y,
                    place = place, outside = outside, min.size = min.size,
                    grow = grow, reflow = reflow, hjust = hjust, vjust = vjust,
                    fullheight = fullheight, width = width, height = height,
                    contrast = contrast, cl = ifelse(is_polar, "fittexttreepolar", "taxfittexttree"))
  gt$name <- grid::grobName(gt, "geom_fit_text")
  gt
}


#' makeContent.taxfittexttree
#'
#' called by: `GeomTaxonomy::draw_panel()` > [taxfittextGrob()] for fitted tax labels
#' modified version of `ggfittext:::makeContent.fittexttree()`.
#' To save time rendering the labels, remove rows where height  is less than `unit(1,"char")`.
#' @export
makeContent.taxfittexttree <- function(x) {
  min.height <- unit(1,"char") %>% convertUnit(unitTo="npc",valueOnly = TRUE)
  x$data <- x$data %>% filter(!is.na(label),ymax-ymin>=min.height)
  if (nrow(x$data)>0) {
    ggfittext:::makeContent.fittexttree(x)
  } else {
    nullGrob()
  }
}




#' StatTaxonomy
#'
#' The stat object for taxonomy data. This allows for transformed Y-axis.
#'
#' If `show.ribbon=TRUE`, it also ensures that `group` does not vary by `x`, and that there
#' is exactly one row for every sample (`x`) and `group`.
#' @export
StatTaxonomy <- ggproto("StatTaxonomy",Stat,
                        required_aes = c("x", "y"),
                        compute_panel = function(self, data, scales, show.ribbon = FALSE) {
                          # Y-transformed abundances do not stack correctly.
                          # this is a trick to alter abundances such that they display to
                          # the correct total abundance.
                          inv <- scales$y$trans$inverse
                          trans <- scales$y$trans$transform
                          newdata <- data %>% mutate(reads=inv(y))
                          if (show.ribbon) {
                            group.vars <- names(data) %>% setdiff(c("x","y","group","PANEL"))
                            newdata <- newdata %>%
                              group_by(PANEL,x,!!!syms(group.vars)) %>%
                              summarize(reads=sum(reads),.groups="drop") %>%
                              complete(nesting(x,PANEL),nesting(!!!syms(group.vars)),fill=list(reads=0)) %>%
                              group_by(!!!syms(group.vars)) %>%
                              mutate(group=cur_group_id()) %>%
                              ungroup()
                          }
                          newdata <- newdata %>%
                            group_by(x,PANEL) %>%
                            mutate(totalreads=sum(reads),
                                   # avoid 0/0 in samples with no reads
                                   y=ifelse(totalreads==0,0,trans(totalreads)*reads/totalreads)) %>%
                            ungroup() %>%
                            select(all_of(names(data)))
                          return(newdata)
                        })


#' LayerTaxonomy
#'
#' The Layer object for [geom_taxonomy()].
#'
#' A custom layer is needed because the palette uses taxonomy columns that are not aesthetics (e.g. `Phylum`), and
#' only the layer has access to the original data and the scales. Three things are done here:
#' 1. `setup_layer()`: if a fill scale is not specified, [scale_fill_taxonomy()] is added. If
#' [scale_fill_taxonomy()] was specified without `data`, it gets the data and fill column from this layer.
#' 2. `compute_aesthetics()`: the fill column is converted to a factor, in the order of the
#' scale's palette, so that taxa are stacked in the correct order.
#' 3. `compute_statistic()`: checks that y is numeric.
#' @export
LayerTaxonomy <- ggproto("LayerTaxonomy",ggplot2:::Layer,
                         setup_layer = function(self, data, plot) {
                           # parent determines computed_mapping
                           data <- ggproto_parent(ggplot2:::Layer, self)$setup_layer(data, plot)
                           fill <- self$computed_mapping$fill
                           if (is.null(fill)) {
                             return(data)
                           }
                           tax.palette <- self$geom_params$tax.palette
                           # note that plot is a copy made by ggplot_build(), so modifying scales here
                           # does not affect the original plot.
                           if (is.null(plot$scales$get_scales("fill")) && !is.null(tax.palette)) {
                             plot$scales$add(scale_fill_taxonomy(drop=self$geom_params$drop))
                           }
                           scale <- plot$scales$get_scales("fill")
                           if (inherits(scale,"ScaleTaxonomy") && scale$data.from.layer) {
                             scale$tax.palette <- scale$tax.palette %||% tax.palette %||% bacterial.palette
                             scale$add_taxonomy(data, unitvar=get_fill_column(fill))
                           }
                           data
                         },
                         compute_aesthetics = function(self, data, plot) {
                           # done here and not in setup_layer(), because it would change the order of facets.
                           fill <- self$computed_mapping$fill
                           scale <- plot$scales$get_scales("fill")
                           if (!is.null(fill) && inherits(scale,"ScaleTaxonomy")) {
                             fill <- get_fill_column(fill)
                             data <- data %>% mutate(!!fill:=scale$order_taxa(!!fill))
                           }
                           ggproto_parent(ggplot2:::Layer, self)$compute_aesthetics(data, plot)
                         },
                         compute_statistic = function(self, data, layout) {
                           # check here, because ggplot2 turns errors within the stat into warnings.
                           if (nrow(data) > 0 && layout$panel_scales_y[[1]]$is_discrete()) {
                             cli_abort(c("YTError: in {.fn geom_taxonomy}, y should be a number (abundance).",
                                         "i" = "For horizontal bars, use {.code aes(x=sample,y=pctseqs)} and add {.fn coord_flip}."))
                           }
                           ggproto_parent(ggplot2:::Layer, self)$compute_statistic(data, layout)
                         })


# used within LayerTaxonomy. Get the column from the fill mapping, as a symbol.
get_fill_column <- function(fill) {
  if (!rlang::quo_is_symbol(fill)) {
    cli_abort("YTError: in {.fn geom_taxonomy}, fill should be a column name, not {.code {as_label(fill)}}")
  }
  rlang::quo_get_expr(fill)
}


#' Taxonomy color scales
#'
#' Discrete scales for taxonomy.
#'
#' This is modified from [ggplot2::scale_fill_manual()]. It runs [get.taxonomy.colordata()] to obtain colors.
#'
#' Usually you can leave out `data` and `fill`/`color`, and they will be determined from the plot. In that case, add the scale after
#' the geoms, if `data` or `aes()` are specified within the geom (not needed for [geom_taxonomy()]). Specify `data` if the plot data
#' does not have the taxonomy columns used in `tax.palette`.
#'
#' The legend shows a strip of colors for each group in the palette, and looks the same for all geoms. See [guide_taxonomy()] to customize it.
#' @inheritParams get.taxonomy.colordata
#' @param name title of the legend.
#' @param ... other arguments passed to `taxonomy_scale()`, such as `limits`, `expand` or `position`.
#' @param aesthetics The names of the aesthetics that this scale works with. Default is `"fill"`
#' @param guide legend specification. Default is [guide_taxonomy()]. Use its arguments to customize the legend, e.g.
#' `guide=guide_taxonomy(brackets=...)` for labelled brackets around groups, `downwards=TRUE` for a rotated legend, or
#' `ncol` for the number of columns.
#' @param drop Should unused factor levels be omitted from the scale? The default, `FALSE`, shows all groups in `tax.palette`, so that the legend is the same across plots; `TRUE` only shows the groups and colors that appear in the data.
#' @param data tax table to be used for determining colors (passed to [get.taxonomy.colordata()]). This
#' might be the same data used to generate the ggplot (but can be different). If not specified, the data from the plot is used.
#' @param tax.palette list of expressions as criteria for the palette (passed to [get.taxonomy.colordata()]). Default is `bacterial.palette`. If
#' neither `data` nor `tax.palette` are specified, the `tax.palette` from [geom_taxonomy()] is used.
#' @param fill the (bare unquoted) column of taxons by which colors will be assigned. This should typically be
#' the same as what you specify for `aes(fill=xxxxx)`, or at least contain the same values.
#' Default is `Species` (passed as `unitvar` to [get.taxonomy.colordata()]). Not used if `data` is not specified.
#' @param na.value The aesthetic value to use for missing (`NA`) values
#' @examples
#' library(tidyverse)
#' library(phyloseq)
#'
#' # abundance plot for a single sample
#' otu <- prune_samples("179A",cid.phy) %>%
#'   phy.collapse.bins(level=2) %>%
#'   get.otu.melt() %>%
#'   arrange(Kingdom,Phylum,Class,Order,Family,Genus,taxon) %>%
#'   mutate(otu=fct_inorder(otu))
#'
#' # stacked bar
#' ggplot(otu,aes(x=sample,y=pctseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy() +
#'   scale_fill_taxonomy("Bacterial Taxa")
#'
#' # works with other geoms, and the legend is the same
#' g <- ggplot(otu,aes(x=otu,y=pctseqs,fill=otu)) +
#'   geom_col() +
#'   scale_y_continuous(trans=log_epsilon_trans(0.01)) +
#'   theme(axis.text.x=element_blank())
#' g + scale_fill_taxonomy("Bacterial Taxa")
#'
#' ggplot(otu,aes(x=otu,y=pctseqs,color=otu)) +
#'   geom_point(size=5) +
#'   scale_y_continuous(trans=log_epsilon_trans(0.01)) +
#'   theme(axis.text.x=element_blank()) +
#'   scale_color_taxonomy("Bacterial Taxa")
#'
#' # specify data, if the plot data does not have taxonomy columns
#' otu %>% select(otu,pctseqs) %>%
#'   ggplot(aes(x=otu,y=pctseqs,fill=otu)) +
#'   geom_col() +
#'   scale_fill_taxonomy(data=otu,fill=otu)
#'
#' # only show groups and colors in the data
#' g + scale_fill_taxonomy(drop=TRUE)
#'
#' # use a different palette
#' pal <- list("Bacteroidetes (phylum)"=Phylum %in% c("Bacteroidetes", "Bacteroidota") ~ shades("#51AB9B", variation = 0.25),
#'             "Clostridiales (order)"=Order %in% c("Clostridiales", "Eubacteriales") ~ shades("#9C854E", variation = 0.25),
#'             "Other Bacteria"=TRUE ~ shades("gray", variation = 0.25))
#' g + scale_fill_taxonomy(tax.palette=pal)
#'
#' # legend on top, in 3 columns
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(ncol=3)) +
#'   theme(legend.position="top",
#'         legend.key.size=unit(0.75,"lines"))
#'
#' # brackets around groups
#' clades <- list("Clostridia"=c("Lachnospiraceae (family)","Oscillospiraceae (family)","Eubacteriales (order)"),
#'                "Bacilli"=c("Enterococcus (genus)","Streptococcus (genus)","Staphylococcus (genus)","Lactobacillus (genus)"))
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(brackets=clades))
#'
#' # legend with colors going downwards
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(downwards=TRUE,brackets=clades)) +
#'   theme(legend.key.size=unit(0.8,"lines"))
#' @export
scale_fill_taxonomy <- function(name = waiver(),
                                ...,
                                data = NULL,
                                tax.palette = bacterial.palette,
                                fill = Species,
                                aesthetics = "fill",
                                guide = guide_taxonomy(),
                                drop = FALSE,
                                na.value = "grey50") {
  fill <- ensym(fill)
  if (is.null(data) && missing(tax.palette)) {
    # use tax.palette from geom_taxonomy
    tax.palette <- NULL
  }
  taxonomy_scale(aesthetic=aesthetics, name=name,
                 data=data, tax.palette=tax.palette, unitvar=!!fill,
                 ..., guide = guide, drop = drop, na.value = na.value)
}



#' @rdname scale_fill_taxonomy
#' @export
scale_color_taxonomy <- function(name = waiver(),
                                 ...,
                                 data = NULL,
                                 tax.palette = bacterial.palette,
                                 color = Species,
                                 aesthetics = "colour",
                                 guide = guide_taxonomy(),
                                 drop = FALSE,
                                 na.value = "grey50") {
  color <- ensym(color)
  if (is.null(data) && missing(tax.palette)) {
    # use tax.palette from geom_taxonomy
    tax.palette <- NULL
  }
  taxonomy_scale(aesthetic=aesthetics, name=name,
                 data=data, tax.palette=tax.palette, unitvar=!!color,
                 ..., guide = guide, drop = drop, na.value = na.value)
}



#' Taxonomy scale constructor
#'
#' Similar to `ggplot2:::discrete_scale()`. If `data=NULL`, colors are determined later, when
#' [geom_taxonomy()] provides the data.
#' @export
taxonomy_scale <- function(aesthetic,
                           data = NULL, tax.palette, unitvar,
                           guide=guide_taxonomy(),
                           drop = FALSE,
                           na.value="grey50",
                           na.translate=TRUE,
                           expand=waiver(),
                           name=waiver(),
                           position="left",
                           limits = NULL) {
  unitvar <- ensym(unitvar)
  if (!is.function(limits) && (length(limits) > 0) && !(is.character(limits) || is.factor(limits))) {
    cli::cli_warn(c("Continuous limits supplied to discrete scale.",
                    i = "Did you mean {.code limits = factor(...)} or {.fn scale_*_continuous}?"))
  }
  position <- arg_match0(position, c("left", "right", "top", "bottom"))
  scale <- ggproto(NULL, ScaleTaxonomy,
                   call = match.call(),
                   aesthetics = standardise_aes_names(aesthetic),
                   range = scales::DiscreteRange$new(),
                   limits = limits,
                   na.value = na.value,
                   na.translate = na.translate,
                   expand = expand,
                   name = name,
                   drop = drop,
                   guide = guide,
                   tax.palette = tax.palette,
                   data.from.layer = is.null(data),
                   position = position)
  if (!is.null(data)) {
    scale$add_taxonomy(data, unitvar=unitvar)
  }
  return(scale)
}


#' ScaleTaxonomy
#'
#' The Scale object for [scale_fill_taxonomy()] and [scale_color_taxonomy()].
#'
#' This is a discrete scale that can be created without data. Colors, breaks, and labels are determined when
#' `add_taxonomy()` is run, either right away (if `data` was specified), or when the plot is built, using data
#' from [LayerTaxonomy] or `plot.sources`.
#' @export
ScaleTaxonomy <- ggproto("ScaleTaxonomy",ScaleDiscrete,
                         scale_name = "manual",
                         tax.palette = NULL,
                         # output of get.taxonomy.colordata()
                         tax.colors = NULL,
                         # TRUE if data was not specified, and should come from the plot
                         data.from.layer = FALSE,
                         # list of data and unitvar for each layer, from ggplot_add.ScaleTaxonomy()
                         plot.sources = NULL,
                         palette = function(n) {
                           cli_abort(c("YTError: taxonomy scale needs data to determine colors.",
                                       "i" = "Specify {.arg data} (e.g. {.code scale_fill_taxonomy(data=otu,fill=otu)}), or add the scale after the geom that has the data."))
                         },
                         add_taxonomy = function(self, data, unitvar) {
                           tax.colors <- get.taxonomy.colordata(data=data, tax.palette=self$tax.palette, unitvar=!!unitvar)
                           if (!is.null(self$tax.colors)) {
                             # more than one geom_taxonomy() layer: add taxa not already there
                             tax.colors <- list(self$tax.colors,tax.colors) %>%
                               map(~mutate(.x,unit=as.character(unit))) %>%
                               bind_rows() %>%
                               distinct(name,color,unit,.keep_all=TRUE)
                           }
                           values <- setNames(tax.colors$color,tax.colors$unit)
                           self$tax.colors <- tax.colors
                           self$breaks <- tax.colors$unit
                           self$labels <- tax.colors$name
                           self$palette <- function(n) {
                             if (n > length(values)) {
                               cli::cli_abort("Insufficient values in manual scale. {n} needed but only {length(values)} provided.")
                             }
                             values
                           }
                         },
                         train = function(self, x, ...) {
                           if (self$data.from.layer) {
                             self$add_plot_sources()
                           }
                           ggproto_parent(ScaleDiscrete, self)$train(x, ...)
                         },
                         add_plot_sources = function(self) {
                           self$tax.palette <- self$tax.palette %||% bacterial.palette
                           vars <- self$tax.palette %>% map(~all.vars(rlang::f_lhs(.x))) %>% unlist()
                           has.vars <- self$plot.sources %>% map_lgl(~all(vars %in% names(.x$data)))
                           sources <- self$plot.sources[has.vars]
                           if (length(sources) == 0 && is.null(self$tax.colors)) {
                             # no layer has the columns: let add_taxonomy() give the error
                             sources <- head(self$plot.sources, 1)
                           }
                           # run once
                           self$plot.sources <- NULL
                           walk(sources, ~self$add_taxonomy(.x$data, unitvar=.x$unitvar))
                         },
                         order_taxa = function(self, x) {
                           # convert to factor, sorted by palette group, then by taxon.
                           taxa <- tibble(unit=unique(x)) %>%
                             filter(!is.na(unit)) %>%
                             mutate(name=self$tax.colors$name[match(unit,self$tax.colors$unit)]) %>%
                             arrange(name,unit)
                           factor(x,levels=taxa$unit)
                         })



#' Add taxonomy scale to a plot
#'
#' If [scale_fill_taxonomy()] or [scale_color_taxonomy()] is used without `data`, this looks for the data and column in
#' the plot. They are saved within the scale, and used when the plot is built.
#' @param object the taxonomy scale
#' @param plot the ggplot object
#' @param ... not used
#' @keywords internal
#' @export
ggplot_add.ScaleTaxonomy <- function(object, plot, ...) {
  if (object$data.from.layer) {
    # copy, so that the scale can be added to other plots
    object <- object$clone()
    aes <- object$aesthetics[1]
    plot.mapping <- as.list(plot$mapping)
    layers <- plot$layers %>% unname() %>% map(~{
      inherited <- if (isTRUE(.x$inherit.aes)) plot.mapping else list()
      list(data=.x$layer_data(plot$data),
           var=as.list(.x$mapping)[[aes]] %||% inherited[[aes]])
    })
    object$plot.sources <- c(layers,list(list(data=plot$data,var=plot.mapping[[aes]]))) %>%
      keep(~is.data.frame(.x$data) && rlang::is_quosure(.x$var) && rlang::quo_is_symbol(.x$var)) %>%
      map(~list(data=.x$data,unitvar=rlang::quo_get_expr(.x$var))) %>%
      keep(~as_label(.x$unitvar) %in% names(.x$data)) %>%
      unique()
  }
  plot$scales$add(object)
  plot
}


#' GuideTaxonomy
#'
#' `ggproto` method for tax legend.
#' Used by [scale_fill_taxonomy()] and [scale_color_taxonomy()] to make custom legend.
#'
#' This is modified from `ggplot2::GuideLegend`, and modifies these functions:
#' `train()`, `get_layer_key()`, `setup_params()`, `setup_elements()`, `build_decor()` and `assemble_drawing()`.
#'
#' @export
GuideTaxonomy <- ggproto("GuideTaxonomy",GuideLegend,
                         params = list(
                           title = waiver(),
                           theme = NULL,
                           # General
                           override.aes = list(),
                           nrow = NULL,
                           ncol = NULL,
                           reverse = FALSE,
                           order = 0,
                           name  = "taxlegend",
                           hash  = character(),
                           position = NULL,
                           direction = NULL,
                           override.tax.palette = NULL,
                           downwards = FALSE,
                           brackets = NULL,
                           bracket.position = "colors",
                           bracket.text = NULL,
                           # not named key.type, because params$key would partially match it if key is NULL
                           glyph.type = "strip"
                         ),
                         train = function(self, params = self$params, scale, aesthetic = NULL, ...) {
                           # train() prepares data for legend.
                           # 1. runs parent: Guide$train().
                           # 2. newparams$key will contain legend data, which contains legend data.
                           #    (can read from tax.palette, if drop=FALSE)
                           # 3. Group newparams$key by label and form list-cols for fill/color.
                           newparams <- ggproto_parent(Guide, self)$train(params, scale, aesthetic, ...)
                           if (is.null(newparams)) {
                             # no data, so no legend
                             return(newparams)
                           }
                           if (!is.null(newparams$override.tax.palette)) {
                             pal <- newparams$override.tax.palette
                           } else if (!scale$drop) {
                             pal <- scale$tax.palette
                           } else {
                             pal <- NULL
                           }
                           if (!is.null(pal)) {
                             full.key <- pal %>% imap_dfr(~{
                               tibble(!!sym(aesthetic):=!!f_rhs(.x),.label=.y)
                             }) %>%
                               mutate(.label=fct_inorder(.label),
                                      .value=NA_character_)
                             old.key <- newparams$key
                             extra.colors <- old.key %>% anti_join(full.key,by=aesthetic)
                             if (nrow(extra.colors)>0) {
                               warning("YTWarning: some colors are not represented in the legend being used!")
                             }
                             newparams$key <- full.key
                           }
                           # all possible labels, used to check brackets
                           newparams$all.labels <- c(names(pal),names(scale$tax.palette),as.character(newparams$key$.label))
                           # group values by label, and make list-cols of colors
                           if (!is.null(newparams$key)) {
                             newkey <- newparams$key %>% distinct() %>%
                               group_by(.label) %>%
                               summarize(!!newparams$aesthetic := list(unique(!!sym(newparams$aesthetic))),
                                         .value=list(.value),
                                         .groups = "drop") %>%
                               as.data.frame(stringsAsFactors=FALSE)
                             newparams$key <- newkey
                           }
                           return(newparams)
                         },
                         get_layer_key = function(params, layers, data, theme = NULL) {
                           # runs parent, which gets the legend key from each layer.
                           # if key.type="strip", replace with a strip of colors, regardless of geom.
                           params <- GuideLegend$get_layer_key(params, layers, data, theme)
                           if (params$glyph.type == "strip" && length(params$decor) > 0) {
                             decor <- params$decor[[1]]
                             key <- decor$data
                             if (is.null(key$fill) || !("fill" %in% params$aesthetic)) {
                               # e.g. geom_point: colors become the fill
                               key$fill <- params$key[[params$aesthetic]]
                               key$colour <- NA
                               key$linewidth <- 0.5
                               key$linetype <- 1
                             } else if (length(params$aesthetic) > 1) {
                               # fill and color legends were merged: show fill only
                               key$colour <- NA
                             }
                             key$.draw <- params$decor %>% map(~.x$data$.draw %||% TRUE) %>% reduce(`|`)
                             params$decor <- list(list(draw_key=draw_key_polygon_close, data=key, params=decor$params))
                           }
                           params
                         },
                         setup_params = function(params) {
                           if (params$downwards && is.null(params$nrow) && is.null(params$ncol)) {
                             params$nrow <- 1
                           }
                           GuideLegend$setup_params(params)
                         },
                         build_decor = function(decor, grobs, elements, params) {
                           # descendant of GuideLegend$build_decor.
                           # 1. Runs slightly differently for compatability with ggplot2 v3.5 vs. v4.0
                           # 2. As it iterates through rows of decor$data, instead of running
                           #    draw_key() on each row, unnest the fill/color listcols and
                           #    draw a row of colors.
                           if (packageVersion("ggplot2")<"4.0.0") {
                             # useful for ggplot2 v3.5
                             grobs <- GuideTaxonomy_build_decor_ggplot35(decor, grobs, elements, params)
                             return(grobs)
                           }
                           # code for ggplot2 v.4.0.0
                           # modified to unnest listcols and draw row of colors.
                           key_size <- c(elements$width_cm, elements$height_cm)
                           just <- elements$key_just
                           idx <- seq_len(params$n_breaks)
                           key_glyphs <- lapply(idx, function(i) {
                             glyph <- lapply(decor, function(dec) {
                               data <- vctrs::vec_slice(dec$data, i)
                               if (!(data$.draw %||% TRUE)) {
                                 return(zeroGrob())
                               }
                               ###########
                               dlist <- data %>%
                                 unnest(any_of(c("fill","colour"))) %>%
                                 rowwise() %>% group_split()
                               grlist <- dlist %>% map(~{
                                 .x <- as.data.frame(.x) # this prevents warning about size=NULL
                                 key <- dec$draw_key(.x, dec$params, key_size)
                                 ggplot2:::set_key_size(key, .x$linewidth, .x$size, key_size/10)
                               })
                               if (params$downwards) {
                                 gr <- gridExtra::arrangeGrob(grobs = grlist, ncol = 1, padding = unit(3, "line"))
                               } else {
                                 gr <- gridExtra::arrangeGrob(grobs = grlist, nrow = 1, padding = unit(3, "line"))
                               }
                               gr
                               ###########
                               # key <- dec$draw_key(data, dec$params, key_size * 10)
                               # ggplot2:::set_key_size(key, data$linewidth, data$size, key_size)
                               ###########
                             })
                             width <- vapply(glyph, ggplot2:::get_attr, which = "width", default = 0, numeric(1))
                             width <- max(width, 0, key_size[1], na.rm = TRUE)
                             height <- vapply(glyph, ggplot2:::get_attr, which = "height", default = 0, numeric(1))
                             height <- max(height, 0, key_size[2], na.rm = TRUE)
                             vp <- NULL
                             if (!is.null(just)) {
                               vp <- viewport(x = just[1],
                                              y = just[2],
                                              just = just,
                                              width = unit(width, "cm"),
                                              height = unit(height, "cm"))
                             }
                             grob <- grid::gTree(children = inject(grid::gList(elements$key, !!!glyph)), vp = vp)
                             attr(grob, "width") <- width
                             attr(grob, "height") <- height
                             grob
                           })
                           key_glyphs

                         },
                         setup_elements = function(params, elements, theme) {

                           # setup_elements
                           # 1. if downwards=TRUE, rotate the legend.
                           # 2. runs parent: GuideLegend$setup_elements().
                           # 3. muliply key_width by 3, to fit the color row.
                           if (params$downwards) {
                             theme <- theme_legend_downwards(theme)
                           }
                           elems <- GuideLegend$setup_elements(params,elements,theme)
                           # elems$key_height <- elems$key_height * 3
                           if (params$downwards) {
                             elems$key_height <- elems$key_height * 3
                           } else {
                             elems$key_width <- elems$key_width * 3
                           }
                           elems
                         },
                         assemble_drawing = function(self, grobs, layout, sizes, params, elements) {
                           gt <- ggproto_parent(GuideLegend, self)$assemble_drawing(grobs, layout, sizes, params, elements)
                           if (length(params$brackets) > 0) {
                             gt <- add_legend_brackets(gt, params, elements)
                           }
                           gt
                         }
)


# used within GuideTaxonomy$setup_elements, if downwards=TRUE.
# rotates the title and labels, but does not change anything already specified in the theme.
theme_legend_downwards <- function(theme) {
  defaults <- list(legend.byrow=TRUE,
                   legend.title.position="right",
                   legend.text.position="bottom",
                   legend.key.spacing.x=unit(0,"lines"),
                   legend.key.spacing.y=unit(0.5,"lines"))
  not.specified <- names(defaults) %>% keep(~is.null(theme[[.x]]))
  theme <- theme + inject(ggplot2::theme(!!!defaults[not.specified]))
  if (theme$legend.title.position %in% c("left","right") && is.null(theme$legend.title$angle)) {
    theme <- theme + ggplot2::theme(legend.title=element_text(angle=-90))
  }
  if (theme$legend.text.position %in% c("top","bottom") && is.null(theme$legend.text$angle)) {
    theme <- theme + ggplot2::theme(legend.text=element_text(angle=-90,
                                                             hjust=theme$legend.text$hjust %||% 0,
                                                             vjust=theme$legend.text$vjust %||% 0.5))
  }
  theme
}


# used within GuideTaxonomy$assemble_drawing. Adds brackets to the legend gtable, on the outer side of the colors or labels.
# A bracket is split if its groups are not next to each other, e.g. if they are in different columns.
add_legend_brackets <- function(gt, params, elements) {
  brackets <- params$brackets
  unknown <- setdiff(unlist(brackets),params$all.labels)
  if (length(unknown) > 0) {
    cli_abort(c("YTError: {.arg brackets} has groups that are not in the legend: {.val {unknown}}",
                "i" = "The groups are: {.val {unique(params$all.labels)}}"))
  }
  by.colors <- params$bracket.position == "colors"
  side <- elements$text_position
  if (by.colors) {
    # opposite side of the labels
    side <- switch(side,right="left",left="right",bottom="top",top="bottom")
  }
  # vertical bracket, covering rows. otherwise, it is horizontal and covers columns.
  vertical <- side %in% c("left","right")
  # by default, text is parallel to the bracket.
  parallel <- is.null(params$bracket.text) || (params$bracket.text == "vertical") == vertical
  # line=column (or row) containing the labels, at=position within the line.
  # label grobs (and color grobs) are in the same order as key.
  pattern <- if (by.colors) "^key-" else "^label-"
  labels <- gt$layout[grepl(pattern,gt$layout$name),] %>% as_tibble() %>%
    mutate(.label=as.character(params$key$.label),
           line=if (vertical) l else t,
           at=if (vertical) t else l) %>%
    group_by(line) %>%
    mutate(order=rank(at)) %>%
    ungroup()
  pieces <- brackets %>% imap_dfr(~{
    labels %>%
      filter(.label %in% .x) %>%
      arrange(line,at) %>%
      group_by(line) %>%
      mutate(run=cumsum(c(TRUE,diff(order)!=1))) %>%
      group_by(line,run) %>%
      summarize(from=min(at),to=max(at),.groups="drop") %>%
      mutate(bracket=.y)
  })
  if (nrow(pieces) == 0) {
    return(gt)
  }
  byrow <- isTRUE(elements$byrow)
  if (byrow == vertical && anyDuplicated(pieces$bracket) > 0) {
    cli_warn(c("YTWarning: legend brackets are split, because neighboring groups are not in the same {if (vertical) 'column' else 'row'}.",
               "i" = "Consider {.code theme(legend.byrow={!byrow})}."))
  }
  text <- elements$text
  gp <- gpar(fontsize=text$size,fontfamily=text$family,fontface=text$face,col=text$colour,lineheight=text$lineheight)
  pieces$grob <- pieces$bracket %>% map(~legendBracketGrob(.x,side=side,gp=gp,parallel=parallel))
  # start with last line, so that adding a column (or row) does not shift the other lines.
  for (i in sort(unique(pieces$line),decreasing=TRUE)) {
    sub <- pieces %>% filter(line==i)
    size <- sub$grob %>% map_dbl(~.x$size) %>% max() %>% unit("cm")
    pos <- if (side %in% c("right","bottom")) i else i-1
    name <- paste("bracket",sub$bracket,sep="-")
    if (vertical) {
      gt <- gtable::gtable_add_cols(gt,size,pos=pos)
      gt <- gtable::gtable_add_grob(gt,sub$grob,t=sub$from,b=sub$to,l=pos+1,clip="off",name=name)
    } else {
      gt <- gtable::gtable_add_rows(gt,size,pos=pos)
      gt <- gtable::gtable_add_grob(gt,sub$grob,l=sub$from,r=sub$to,t=pos+1,clip="off",name=name)
    }
  }
  gt
}


# used within add_legend_brackets. Draws a bracket with label, that fills the space along its length.
# grob$size is the thickness in cm, including the label. parallel=whether text runs along the bracket.
legendBracketGrob <- function(label, side, gp = gpar(), parallel = FALSE) {
  gap <- 0.12 # space before bracket and before label
  tip <- 0.15 # length of bracket tips
  inset <- 0.08 # so that neighboring brackets don't touch
  text <- textGrob(label,gp=gp)
  thickness <- if (parallel) {
    convertHeight(grobHeight(text)+grobDescent(text),"cm",valueOnly=TRUE)
  } else {
    convertWidth(grobWidth(text),"cm",valueOnly=TRUE)
  }
  size <- thickness + 3*gap + tip
  # across=distance from the legend colors or labels, along=direction of the bracket
  across <- unit(c(gap,gap+tip,gap+tip,gap),"cm")
  along <- unit.c(unit(inset,"cm"),unit(inset,"cm"),unit(1,"npc")-unit(inset,"cm"),unit(1,"npc")-unit(inset,"cm"))
  # if parallel, text is centered on this point
  text.across <- unit(2*gap+tip+if (parallel) thickness/2 else 0,"cm")
  # measure from the opposite side. y goes upwards, so this applies to bottom and not top.
  if (side %in% c("left","bottom")) {
    across <- unit(1,"npc") - across
    text.across <- unit(1,"npc") - text.across
  }
  line.gp <- gpar(col=gp$col)
  if (side %in% c("left","right")) {
    line <- linesGrob(x=across,y=along,gp=line.gp)
    text <- if (parallel) {
      textGrob(label,x=text.across,y=0.5,rot=90,gp=gp)
    } else {
      textGrob(label,x=text.across,y=0.5,hjust=if (side=="right") 0 else 1,vjust=0.5,gp=gp)
    }
  } else {
    line <- linesGrob(x=along,y=across,gp=line.gp)
    text <- if (parallel) {
      textGrob(label,x=0.5,y=text.across,gp=gp)
    } else {
      textGrob(label,x=0.5,y=text.across,rot=-90,hjust=if (side=="bottom") 0 else 1,vjust=0.5,gp=gp)
    }
  }
  gTree(children=gList(line,text),size=size,cl="legendbracket")
}


# used within GuideTaxonomy$build_decor.
# used only if ggplot2 version is v3.5.
GuideTaxonomy_build_decor_ggplot35 <- function(decor, grobs, elements, params) {
  cli::cli_alert("YTNote: GuideTaxonomy: switching to ggplot2 v3.5 code")
  key_size <- c(elements$width_cm, elements$height_cm) * 10
  draw <- function(i) {
    bg <- elements$key
    keys <- lapply(decor, function(g) {
      data <- vctrs::vec_slice(g$data, i)
      if (data$.draw %||% TRUE) {

        dlist <- data %>%
          unnest(any_of(c("fill","colour"))) %>%
          rowwise() %>%
          group_split()
        grlist <- dlist %>% map(~{
          .x <- as.data.frame(.x)
          key <- g$draw_key(.x, g$params, key_size)
          ggplot2:::set_key_size(key, .x$linewidth, .x$size, key_size/10)
        })
        gr <- gridExtra::arrangeGrob(grobs = grlist, nrow = 1, padding = unit(3, "line"))
        gr
      }
      else {
        ggplot2::zeroGrob()
      }
    })
    c(list(bg), keys)
  }
  grlist <- unlist(lapply(seq_len(params$n_breaks), draw), FALSE)
  grlist
}



#' Taxonomy Guide
#'
#' Used by [scale_fill_taxonomy()] to create a custom taxonomy legend.
#' Adapted from [ggplot2::guide_legend()].
#'
#' @param override.tax.palette Use tax palette, overriding data
#' @param downwards Arrange colors downwards instead of left to right. The title and labels are rotated, and
#' groups are placed in one row, unless specified otherwise in `theme()`, `nrow` or `ncol`. Default is `FALSE`.
#' @param brackets named list, used to draw labelled brackets around groups. Names are the bracket labels, and values are the
#' groups to be included, spelled as in the legend, e.g. `list("Clostridia"=c("Lachnospiraceae (family)","Eubacteriales (order)"))`.
#' A bracket is split if its groups are not next to each other, or if they are in different columns.
#' @param bracket.position whether brackets are next to the `"colors"` (the default) or the `"labels"`.
#' @param bracket.text direction of the bracket text, `"vertical"` or `"horizontal"`. By default, text runs along the bracket: vertical,
#' or horizontal if `downwards=TRUE`. Long text may not fit along a bracket with few groups; in that case, use the other direction.
#' @param key.type `"strip"`: show colors as a strip of rectangles with no gaps, regardless of geom (the default).
#' `"layer"`: use the key specified by the geom, such as points for [ggplot2::geom_point()].
#' @inheritParams ggplot2::guide_legend
#' @param ... other arguments, including older arguments of [ggplot2::guide_legend()] such as `keywidth`.
#' @examples
#' library(tidyverse)
#' otu <- get.otu.melt(cid.phy) %>% filter(Patient_ID=="179")
#' g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu,label=Genus)) +
#'   geom_taxonomy()
#'
#' # draw brackets
#' clades <- list("Clostridia"=c("Lachnospiraceae (family)","Oscillospiraceae (family)","Eubacteriales (order)"),
#'                "Bacilli"=c("Enterococcus (genus)","Streptococcus (genus)","Staphylococcus (genus)","Lactobacillus (genus)"))
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(brackets=clades))
#'
#' # brackets next to the labels, with horizontal text
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(brackets=clades,bracket.position="labels",bracket.text="horizontal"))
#'
#' # colors going downwards
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(downwards=TRUE,brackets=clades)) +
#'   theme(legend.position="bottom")
#'
#' # show a simpler palette in the legend (warns if colors are inconsistent)
#' pal <- list("Bacteroidetes (phylum)"=Phylum %in% c("Bacteroidetes", "Bacteroidota") ~ shades("#51AB9B", variation = 0.25),
#'             "Other Bacteria"=TRUE ~ shades("gray", variation = 0.25))
#' g + scale_fill_taxonomy("Bacterial Taxa",guide=guide_taxonomy(override.tax.palette=pal))
#' @export
guide_taxonomy <- function(title = waiver(),
                           override.tax.palette = NULL,
                           downwards=FALSE,
                           theme = NULL,
                           position = NULL,
                           direction = NULL,
                           override.aes = list(),
                           nrow = NULL,
                           ncol = NULL,
                           reverse = FALSE,
                           order = 0,
                           brackets = NULL,
                           bracket.position = c("colors","labels"),
                           bracket.text = NULL,
                           key.type = c("strip","layer"),
                           ...) {
  # modified from guide_legend
  key.type <- match.arg(key.type)
  bracket.position <- match.arg(bracket.position)
  if (!is.null(bracket.text)) {
    bracket.text <- arg_match0(bracket.text, c("vertical", "horizontal"))
  }
  if (!is.null(brackets) && !(is.list(brackets) && rlang::is_named(brackets) && all(map_lgl(brackets,is.character)))) {
    cli_abort("YTError: {.arg brackets} should be a named list of groups, e.g. {.code list(\"Clostridia\"=c(\"Lachnospiraceae (family)\",\"Eubacteriales (order)\"))}")
  }

  if (packageVersion("ggplot2")<"3.5.0") {
    return(guide_taxonomy_ggplot34(override.tax.palette=override.tax.palette,...))
  }

  theme <- ggplot2:::deprecated_guide_args(theme, ...)
  if (!is.null(position)) {
    position <- arg_match0(position, c("top", "right", "bottom", "left", "inside"))
  }
  new_guide(title = title,
            theme = theme, direction = direction,
            override.aes = ggplot2:::rename_aes(override.aes),
            override.tax.palette = override.tax.palette,
            downwards=downwards,
            brackets = brackets,
            bracket.position = bracket.position,
            bracket.text = bracket.text,
            glyph.type = key.type,
            nrow = nrow,
            ncol = ncol, reverse = reverse, order = order, position = position,
            available_aes = "any", name = "taxonomy", super = GuideTaxonomy)
}





# used only if ggplot2 version is v3.4.
guide_taxonomy_ggplot34 <- function(title = waiver(),
                              override.tax.palette = NULL,
                              title.position = NULL, title.theme = NULL,
                              title.hjust = NULL, title.vjust = NULL, label = TRUE, label.position = NULL,
                              label.theme = NULL, label.hjust = NULL, label.vjust = NULL,
                              keywidth = 3,
                              keyheight = NULL, direction = NULL, default.unit = "line",
                              override.aes = list(), nrow = NULL, ncol = NULL, byrow = FALSE,
                              reverse = FALSE, order = 0, ...) {
  cli::cli_alert("YTNote: guide_taxonomy: switching to ggplot2 v3.4 code")
  # modified from guide_legend
  if (!is.null(keywidth) && !is.unit(keywidth)) {
    keywidth <- unit(keywidth, default.unit)
  }
  if (!is.null(keyheight) && !is.unit(keyheight)) {
    keyheight <- unit(keyheight, default.unit)
  }
  structure(
    list2(
      title = title, title.position = title.position,
      title.theme = title.theme, title.hjust = title.hjust,
      title.vjust = title.vjust, label = label, label.position = label.position,
      label.theme = label.theme, label.hjust = label.hjust,
      label.vjust = label.vjust, keywidth = keywidth, keyheight = keyheight,
      direction = direction, override.aes = ggplot2:::rename_aes(override.aes),
      nrow = nrow, ncol = ncol, byrow = byrow, reverse = reverse,
      order = order, available_aes = c("any"),
      override.tax.palette=override.tax.palette,
      ..., name = "taxonomy"
    ),
    class = c("guide", "taxonomy")
  )
}





#' guide_train.taxonomy (OLD)
#'
#' Adopted from `ggplot2:::guide_train.legend`, but converts items to list-col colors.
#' Called by name, by [guide_taxonomy()].
guide_train.taxonomy <- function(guide, scale, aesthetic = NULL) {
  cli::cli_alert("YTNote: guide_train.taxonomy: switching to ggplot2 v3.4 code")
  guide <- ggplot2:::guide_train.legend(guide, scale, aesthetic)

  if (!is.null(guide$override.tax.palette)) {
    pal <- guide$override.tax.palette
  } else if (!scale$drop) {
    pal <- scale$tax.palette
  } else  {
    pal <- NULL
  }

  if (!is.null(pal)) {
    full.key <- pal %>% imap_dfr(~{
      tibble(!!sym(aesthetic):=!!f_rhs(.x),.label=.y)
    }) %>%
      mutate(.label=fct_inorder(.label))
    old.key <- guide$key
    extra.colors <- old.key %>% anti_join(full.key,by=aesthetic)
    if (nrow(extra.colors)>0) {
      warning("YTWarning: some colors are not represented in the legend being used!")
    }
    guide$key <- full.key
  }
  ##### the legend table is converted to list-cols colors. ######
  if (!is.null(guide$key)) {
    guide$key <- guide$key %>%
      distinct() %>%
      group_by(.label) %>%
      summarize(!!aesthetic := list(!!sym(aesthetic)), .groups = "drop") %>%
      # summarize(fill = list(fill),.groups="drop") %>%
      as.data.frame(stringsAsFactors=FALSE)
  }
  ##############################################################
  return(guide)
}

#' guide_geom.taxonomy (OLD)
#'
#' Called by name, by [guide_taxonomy()].
#' @export
guide_geom.taxonomy <- function(...) {
  cli::cli_alert("YTNote: guide_geom.taxonomy: switching to ggplot2 v3.4 code")
  ggplot2:::guide_geom.legend(...)
  # if (packageVersion("ggplot2")<"3.5.0") {
  #   ggplot2:::guide_geom.legend(...)
  # }
}



#' guide_gengrob.taxonomy (OLD)
#'
#' Called by name, by [guide_taxonomy()].
guide_gengrob.taxonomy <- function(guide, theme) {
  cli::cli_alert("YTNote: guide_gengrob.taxonomy: switching to ggplot2 v3.4 code")
  # ggplot2:::guide_gengrob.legend(guide,theme)
  label.position <- guide$label.position %||% "right"
  if (!label.position %in% c("top", "bottom", "left", "right")) {
    cli::cli_abort("label position {.var {label.position}} is invalid")
  }
  nbreak <- nrow(guide$key)
  title.theme <- guide$title.theme %||% calc_element("legend.title", theme)
  title.hjust <- guide$title.hjust %||% theme$legend.title.align %||% title.theme$hjust %||% 0
  title.vjust <- guide$title.vjust %||% title.theme$vjust %||% 0.5
  grob.title <- ggplot2:::ggname("guide.title", element_grob(title.theme, label = guide$title, hjust = title.hjust, vjust = title.vjust, margin_x = TRUE, margin_y = TRUE))
  title_width <- ggplot2:::width_cm(grob.title)
  title_height <- ggplot2:::height_cm(grob.title)
  title_fontsize <- title.theme$size %||% calc_element("legend.title", theme)$size %||% calc_element("text", theme)$size %||% 11
  hgap <- ggplot2:::width_cm(theme$legend.spacing.x %||% (0.5 * unit(title_fontsize, "pt")))
  vgap <- ggplot2:::height_cm(theme$legend.spacing.y %||% (0.5 * unit(title_fontsize, "pt")))
  label.theme <- guide$label.theme %||% calc_element("legend.text", theme)
  if (!guide$label || is.null(guide$key$.label)) {
    grob.labels <- rep(list(zeroGrob()), nrow(guide$key))
  } else {
    just_defaults <- ggplot2:::label_just_defaults.legend(guide$direction, label.position)
    if (just_defaults$hjust == 0 && any(is.expression(guide$key$.label))) {
      just_defaults$hjust <- 1
    }
    if (is.null(guide$label.theme$hjust) && is.null(theme$legend.text$hjust)) {
      label.theme$hjust <- NULL
    }
    if (is.null(guide$label.theme$vjust) && is.null(theme$legend.text$vjust)) {
      label.theme$vjust <- NULL
    }
    hjust <- guide$label.hjust %||% theme$legend.text.align %||%
      label.theme$hjust %||% just_defaults$hjust
    vjust <- guide$label.vjust %||% label.theme$vjust %||%
      just_defaults$vjust
    grob.labels <- lapply(guide$key$.label, function(label, ...) {
      g <- element_grob(element = label.theme, label = label, hjust = hjust, vjust = vjust, margin_x = TRUE, margin_y = TRUE)
      ggplot2:::ggname("guide.label", g)
    })
  }
  label_widths <- ggplot2:::width_cm(grob.labels)
  label_heights <- ggplot2:::height_cm(grob.labels)
  key_width <- ggplot2:::width_cm(guide$keywidth %||% theme$legend.key.width %||% theme$legend.key.size)
  key_height <- ggplot2:::height_cm(guide$keyheight %||% theme$legend.key.height %||% theme$legend.key.size)
  key_size <- lapply(guide$geoms, function(g) g$data$size / 10)
  key_size_mat <- inject(cbind(!!!key_size))
  if (nrow(key_size_mat) == 0 || ncol(key_size_mat) == 0) {
    key_size_mat <- matrix(0, ncol = 1, nrow = nbreak)
  }
  key_sizes <- apply(key_size_mat, 1, max)
  if (!is.null(guide$nrow) && !is.null(guide$ncol) && guide$nrow *
      guide$ncol < nbreak) {
    cli::cli_abort("{.arg nrow} * {.arg ncol} needs to be larger than the number of breaks ({nbreak})")
  }
  if (is.null(guide$nrow) && is.null(guide$ncol)) {
    if (guide$direction == "horizontal") {
      guide$nrow <- ceiling(nbreak / 5)
    } else {
      guide$ncol <- ceiling(nbreak / 20)
    }
  }
  legend.nrow <- guide$nrow %||% ceiling(nbreak / guide$ncol)
  legend.ncol <- guide$ncol %||% ceiling(nbreak / guide$nrow)
  key_sizes <- matrix(c(key_sizes, rep(0, legend.nrow * legend.ncol - nbreak)), legend.nrow, legend.ncol, byrow = guide$byrow)
  key_widths <- pmax(key_width, apply(key_sizes, 2, max))
  key_heights <- pmax(key_height, apply(key_sizes, 1, max))
  label_widths <- apply(matrix(c(label_widths, rep(0, legend.nrow * legend.ncol - nbreak)), legend.nrow, legend.ncol, byrow = guide$byrow), 2, max)
  label_heights <- apply(matrix(c(label_heights, rep(0, legend.nrow * legend.ncol - nbreak)), legend.nrow, legend.ncol, byrow = guide$byrow), 1, max)
  if (guide$byrow) {
    vps <- ggplot2:::data_frame0(R = ceiling(seq(nbreak) / legend.ncol), C = (seq(nbreak) - 1) %% legend.ncol + 1)
  } else {
    vps <- ggplot2:::mat_2_df(arrayInd(seq(nbreak), dim(key_sizes)), c("R", "C"))
  }
  if (guide$byrow == TRUE) {
    switch(label.position,
           top = {
             kl_widths <- pmax(label_widths, key_widths)
             kl_heights <- utils::head(ggplot2:::interleave(label_heights, vgap, key_heights, vgap), -1)
             vps <- transform(vps, key.row = R * 4 - 1, key.col = C, label.row = R * 4 - 3, label.col = C)
           },
           bottom = {
             kl_widths <- pmax(label_widths, key_widths)
             kl_heights <- utils::head(ggplot2:::interleave(key_heights, vgap, label_heights, vgap), -1)
             vps <- transform(vps, key.row = R * 4 - 3, key.col = C, label.row = R * 4 - 1, label.col = C)
           },
           left = {
             kl_widths <- utils::head(ggplot2:::interleave(label_widths, hgap, key_widths, hgap), -1)
             kl_heights <- utils::head(ggplot2:::interleave(pmax(label_heights, key_heights), vgap), -1)
             vps <- transform(vps, key.row = R * 2 - 1, key.col = C * 4 - 1, label.row = R * 2 - 1, label.col = C * 4 - 3)
           },
           right = {
             kl_widths <- utils::head(ggplot2:::interleave(key_widths, hgap, label_widths, hgap), -1)
             kl_heights <- utils::head(ggplot2:::interleave(pmax(label_heights, key_heights), vgap), -1)
             vps <- transform(vps, key.row = R * 2 - 1, key.col = C * 4 - 3, label.row = R * 2 - 1, label.col = C * 4 - 1)
           }
    )
  } else {
    switch(label.position,
           top = {
             kl_widths <- utils::head(ggplot2:::interleave(pmax(label_widths, key_widths), hgap), -1)
             kl_heights <- utils::head(ggplot2:::interleave(label_heights, vgap, key_heights, vgap), -1)
             vps <- transform(vps, key.row = R * 4 - 1, key.col = C * 2 - 1, label.row = R * 4 - 3, label.col = C * 2 - 1)
           },
           bottom = {
             kl_widths <- utils::head(ggplot2:::interleave(pmax(label_widths, key_widths), hgap), -1)
             kl_heights <- utils::head(ggplot2:::interleave(key_heights, vgap, label_heights, vgap), -1)
             vps <- transform(vps, key.row = R * 4 - 3, key.col = C * 2 - 1, label.row = R * 4 - 1, label.col = C * 2 - 1)
           },
           left = {
             kl_widths <- utils::head(ggplot2:::interleave(label_widths, hgap, key_widths, hgap), -1)
             kl_heights <- pmax(key_heights, label_heights)
             vps <- transform(vps, key.row = R, key.col = C * 4 - 1, label.row = R, label.col = C * 4 - 3)
           },
           right = {
             kl_widths <- utils::head(ggplot2:::interleave(key_widths, hgap, label_widths, hgap), -1)
             kl_heights <- pmax(key_heights, label_heights)
             vps <- transform(vps, key.row = R, key.col = C * 4 - 3, label.row = R, label.col = C * 4 - 1)
           }
    )
  }
  switch(guide$title.position,
         top = {
           widths <- c(kl_widths, max(0, title_width - sum(kl_widths)))
           heights <- c(title_height, vgap, kl_heights)
           vps <- transform(vps, key.row = key.row + 2, key.col = key.col, label.row = label.row + 2, label.col = label.col)
           vps.title.row <- 1
           vps.title.col <- 1:length(widths)
         },
         bottom = {
           widths <- c(kl_widths, max(0, title_width - sum(kl_widths)))
           heights <- c(kl_heights, vgap, title_height)
           vps <- transform(vps, key.row = key.row, key.col = key.col, label.row = label.row, label.col = label.col)
           vps.title.row <- length(heights)
           vps.title.col <- 1:length(widths)
         },
         left = {
           widths <- c(title_width, hgap, kl_widths)
           heights <- c(kl_heights, max(0, title_height - sum(kl_heights)))
           vps <- transform(vps, key.row = key.row, key.col = key.col + 2, label.row = label.row, label.col = label.col + 2)
           vps.title.row <- 1:length(heights)
           vps.title.col <- 1
         },
         right = {
           widths <- c(kl_widths, hgap, title_width)
           heights <- c(kl_heights, max(0, title_height - sum(kl_heights)))
           vps <- transform(vps, key.row = key.row, key.col = key.col, label.row = label.row, label.col = label.col)
           vps.title.row <- 1:length(heights)
           vps.title.col <- length(widths)
         }
  )
  key_size <- c(key_width, key_height) * 10
  draw_key <- function(i) {
    bg <- element_render(theme, "legend.key")
    ####### this section of draw_key is re-written to take on list col of colors. #######
    # keys <- lapply(guide$geoms, function(g) {
    #   g$draw_key(g$data[i, , drop = FALSE], g$params, key_size)
    # })
    keys <- lapply(guide$geoms, function(g) {
      dlist <- g$data[i, , drop = FALSE] %>%
        unnest(any_of(c("fill","colour"))) %>%
        rowwise() %>%
        group_split()
      grlist <- dlist %>% map(~ {
        # this is to avoid the gap between colors.
        # g$draw_key(.x, g$params, key_size)
        draw_key_polygon_close(.x, g$params, key_size)
      })
      gridExtra::arrangeGrob(grobs = grlist, nrow = 1, padding = unit(3, "line"))
    })
    ####################################################################################
    c(list(bg), keys)
  }
  grob.keys <- unlist(lapply(seq_len(nbreak), draw_key), recursive = FALSE)
  grob.background <- element_render(theme, "legend.background")
  ngeom <- length(guide$geoms) + 1
  kcols <- rep(vps$key.col, each = ngeom)
  krows <- rep(vps$key.row, each = ngeom)
  padding <- convertUnit(theme$legend.margin %||% margin(), "cm", valueOnly = TRUE)
  widths <- c(padding[4], widths, padding[2])
  heights <- c(padding[1], heights, padding[3])
  gt <- gtable::gtable(widths = unit(widths, "cm"), heights = unit(heights, "cm"))
  gt <- gtable::gtable_add_grob(gt, grob.background, name = "background", clip = "off", t = 1, r = -1, b = -1, l = 1)
  gt <- gtable::gtable_add_grob(gt, ggplot2:::justify_grobs(grob.title, hjust = title.hjust, vjust = title.vjust, int_angle = title.theme$angle, debug = title.theme$debug), name = "title", clip = "off", t = 1 + min(vps.title.row), r = 1 + max(vps.title.col), b = 1 + max(vps.title.row), l = 1 + min(vps.title.col))
  gt <- gtable::gtable_add_grob(gt, grob.keys, name = paste("key", krows, kcols, c("bg", seq(ngeom - 1)), sep = "-"), clip = "off", t = 1 + krows, r = 1 + kcols, b = 1 + krows, l = 1 + kcols)
  # add grob labels
  gt <- gtable::gtable_add_grob(gt, ggplot2:::justify_grobs(grob.labels, hjust = hjust, vjust = vjust, int_angle = label.theme$angle, debug = label.theme$debug),
                                name = paste("label", vps$label.row, vps$label.col, sep = "-"),
                                clip = "off", t = 1 + vps$label.row, r = 1 + vps$label.col,
                                b = 1 + vps$label.row, l = 1 + vps$label.col
  )
  gt
}




#' Scale for sample.colour
#'
#' In [geom_taxonomy()], used as default scale for aesthetic `sample.colour`. Same as [ggplot2::scale_colour_hue()].
#'
#' If `sample.colour` is specified as an aesthetic, the layer will search for a default scale by name
#' (`ggplot2:::Layer$compute_aesthetics` > `ggplot2:::scales_add_defaults` > `ggplot2:::find_scale`).
#' @export
scale_sample.colour_discrete <- function(..., aesthetics="sample.colour") {
  scale_colour_hue(aesthetics=aesthetics, ...)
}
#' #' @export
#' scale_sample.linetype_discrete <- function(..., aesthetics="sample.linetype") {
#'   discrete_scale(aesthetics=aesthetics, ...)
#' }
#' #' @export
#' scale_sample.linewidth_discrete <- function(..., aesthetics="sample.linewidth") {
#'   discrete_scale(aesthetics=aesthetics, ...)
#' }
#' #' @export
#' scale_sample.colour_manual <- function(..., aesthetics="sample.colour") {
#'   scale_colour_manual(aesthetics=aesthetics, ...)
#' }




#' Calculate taxonomy colors
#'
#' Generates taxonomy colors, suitable for plotting.
#'
#' Used in [scale_fill_taxonomy()] to generate taxonomy colors.
#' @param data taxonomic data, can be [`phyloseq`][`phyloseq::phyloseq-class`], [get.otu.melt()] data frame, or [get.tax()] data frame.
#' @param unitvar the granular column (bare unquoted) by which colors will be assigned. Default is `Species`.
#' Sometimes you might want to switch to another granular identifer, such as `otu`. Depending on the situation.
#' @param tax.palette a list of formulas used to assign colors. Each element should take the form: `"<label>" = <true/false expression> ~ <color vector>`. See examples and details.
#' @return a data frame with color values, where columns include `unit`=the distinct column ID for coloring (`unitvar`),
#' `name`=taxonomic label, `color`=assigned color. If a color was not used, it is included as a row in which `unit = NA`.
#' @export
get.taxonomy.colordata <- function(data, unitvar = Species,
                                   tax.palette = bacterial.palette) {
  # data=phy1;unitvar="Species";tax.palette=yt.palette2
  requireNamespace("phyloseq", quietly = TRUE)
  unitvar <- ensym(unitvar)
  if (is(data, "phyloseq") | is(data, "taxonomyTable")) {
    data <- get.tax(data)
  }
  if (!(is.list(tax.palette) && all(map_lgl(tax.palette, is_formula)))) {
    stop("YTError: tax.palette needs to be a list of formulas!")
  }
  vars.needed <- tax.palette %>%
    map(~{
      rlang::f_lhs(.x) %>% all.vars()
    }) %>%
    simplify() %>%
    c(as_label(unitvar)) %>%
    unique() %>%
    as.character()
  if (!all(vars.needed %in% names(data))) {
    missing.vars <- setdiff(vars.needed, names(data))
    stop("YTError: the tax.palette has vars that were not found in data: ", paste(missing.vars, collapse = ","))
  }
  tax <- data %>%
    select(!!!syms(vars.needed)) %>%
    unique() %>%
    assert_grouping_vars(id_vars = !!unitvar, stopIfTRUE = FALSE)
  is_color <- function(x) {
    iscolor <- grepl("^#[0-9A-Fa-f]{6}([0-9A-Fa-f]{2})?$", x) |
      (x %in% c(colors(), as.character(1:8), "transparent")) |
      is.na(x)
    return(all(iscolor))
  }
  # exp=tax.palette[[1]]
  color.list <- map(tax.palette, function(exp) {
    colors <- rlang::f_rhs(exp) %>% rlang::eval_tidy()
    if (!is_color(colors)) {
      stop("YTError: not a valid color set: ", paste(colors, collapse = ", "))
    }
    criteria <- rlang::f_lhs(exp)
    # message(criteria)
    color.yes.no <- tax %>%
      mutate(
        criteria = !!criteria,
        criteria = criteria & !is.na(criteria)
      ) %>%
      pull(criteria)
    # x.color <- character()
    x.color <- rep(NA_character_, length.out = nrow(tax))
    # x.color[color.yes.no] <- rep(colors, length.out = sum(color.yes.no))
    tax_integers <- tax[color.yes.no, , drop = FALSE] %>% pull(!!unitvar) %>%
      as.character() %>% digest::digest2int()
    tax_index <- (tax_integers %% length(colors)) + 1
    hash_mapped_colors <- colors[tax_index]
    x.color[color.yes.no] <- hash_mapped_colors
    return(x.color)
  }) %>% do.call(coalesce, .)
  tax$color <- color.list
  tax.headers <- tax.palette %>%
    map_dfr(~ {
      tibble(color = eval_tidy(rlang::f_rhs(.x)))
    }, .id = "name") %>%
    mutate(name = fct_inorder(name))

  if (anyDuplicated(tax.headers$color)) {
    stop("YTError: colors are duplicated in the palette!")
  }
  tax.table <- tax.headers %>%
    left_join(tax, by = "color") %>%
    rename(unit = !!unitvar)
  return(tax.table)
}






#' YT Palette 2
#'
#' The old customary palette for Bacteria.
#' @export
yt.palette2 <- exprs(
  "Bacteroidetes (phylum)"=Phylum == "Bacteroidetes" ~ shades("#51AB9B", variation = 0.25),
  "Lachnospiraceae (family)"=Family == "Lachnospiraceae" ~ shades("#EC9B96", variation = 0.25),
  "Ruminococcaceae (family)"=Family == "Ruminococcaceae" ~ shades("#9AAE73", variation = 0.25),
  "Clostridiales (order)"=Order == "Clostridiales" ~ shades("#9C854E", variation = 0.25),
  "Actinobacteria (phylum)"=Phylum == "Actinobacteria" ~ shades("#A77097", variation = 0.25),
  "Enterococcus (genus)"=Genus == "Enterococcus" ~ "#129246",
  "Streptococcus (genus)"=Genus == "Streptococcus" ~ "#9FB846",
  "Staphylococcus (genus)"=Genus == "Staphylococcus" ~ "#f1eb25",
  "Lactobacillus (genus)"=Genus == "Lactobacillus" ~ "#3b51a3",
  "Proteobacteria (phylum)"=Phylum == "Proteobacteria" ~ shades("red", variation = 0.4),
  "Other Bacteria"=TRUE ~ shades("gray", variation = 0.25)
)


#' YT Palette 3
#'
#' The customary palette for Bacteria.
#'
#' Slightly different than [yt.palette2]; now everything cycles through shades.
#' Also accomodates the name changes of Bacteroidetes to Bacteroidota,  Clostridiales to Eubacteriales, Ruminococcaceae to Oscillospiraceae
#'
#'
#' ```{r}
#' #| echo: false
#' show.tax.legend(yt.palette3)
#' #taxlegend3 <- get.tax.legend(tax.palette = yt.palette3, fontsize = 5)
#' #grid::grid.newpage()
#' #grid::grid.draw(taxlegend3)
#' ```
#' @export
yt.palette3 <- exprs(
  "Bacteroidota/Bacteroidetes (phylum)" = Phylum %in% c("Bacteroidetes","Bacteroidota") ~ shades("#51AB9B", variation = 0.25),
  "Lachnospiraceae (family)" = Family=="Lachnospiraceae" ~ shades("#EC9B96", variation = 0.25),
  "Oscillospiraceae/Ruminococcaceae (family)"  = Family %in% c("Ruminococcaceae","Oscillospiraceae") ~ shades("#9AAE73", variation = 0.25),
  "Eubacteriales/Clostridiales (order)" = Order %in% c("Clostridiales","Eubacteriales") ~ shades("#9C854E", variation = 0.25),
  "Actinomycetota/Actinobacteria (phylum)" = Phylum %in% c("Actinobacteria","Actinomycetota") ~ shades("#A77097", variation = 0.25),
  "Enterococcus (genus)" = Genus=="Enterococcus" ~ shades("#129246", variation = 0.15),
  "Streptococcus (genus)" = Genus=="Streptococcus" ~ shades("#9FB846", variation = 0.15),
  "Staphylococcus (genus)"  = Genus=="Staphylococcus" ~ shades("#f1eb25", variation = 0.15),
  "Lactobacillus (genus)" = Genus=="Lactobacillus" ~ shades("#3b51a3", variation = 0.15),
  "Proteobacteria (phylum)" = Phylum %in% c("Proteobacteria","Pseudomonadota") ~ shades("red", variation = 0.4),
  "Other Bacteria" = TRUE ~ shades("gray", variation=0.25)
)



#' Bacterial Palette
#'
#' The customary palette for Fungi. This is the one used by Thierry Rolling.
#'
#' ```{r}
#' #| echo: false
#' show.tax.legend(bacterial.palette)
#' ```
#' @export
bacterial.palette <- exprs(
  "Bacteroidota (phylum)" = Phylum %in% c("Bacteroidetes","Bacteroidota") ~ shades("#51AB9B", variation = 0.25),
  "Lachnospiraceae (family)" = Family=="Lachnospiraceae" ~ shades("#EC9B96", variation = 0.25),
  "Oscillospiraceae (family)"  = Family %in% c("Ruminococcaceae","Oscillospiraceae") ~ shades("#9AAE73", variation = 0.25),
  "Eubacteriales (order)" = Order %in% c("Clostridiales","Eubacteriales") ~ shades("#9C854E", variation = 0.25),
  "Actinomycetota (phylum)" = Phylum %in% c("Actinobacteria","Actinomycetota") ~ shades("#A77097", variation = 0.25),
  "Enterococcus (genus)" = Genus=="Enterococcus" ~ shades("#129246", variation = 0.15),
  "Streptococcus (genus)" = Genus=="Streptococcus" ~ shades("#9FB846", variation = 0.15),
  "Staphylococcus (genus)"  = Genus=="Staphylococcus" ~ shades("#f1eb25", variation = 0.15),
  "Lactobacillus (genus)" = Genus=="Lactobacillus" ~ shades("#3b51a3", variation = 0.15),
  "Pseudomonadota (phylum)" = Phylum %in% c("Proteobacteria","Pseudomonadota") ~ shades("red", variation = 0.4),
  "Other Bacteria" = TRUE ~ shades("gray", variation=0.25)
)



#' Fungal Palette
#'
#' The customary palette for Fungi. This is the one used by Thierry Rolling.
#' @export
fungal.palette <- exprs(
  "Saccharomyces cerevisiae (species)" = Species == "Saccharomyces cerevisiae" ~  "#DA8686",
  "Saccharomycetales (order)" = Order == "Saccharomycetales" ~ shades("#F0C3C3", variation = 0.4),
  "Candida (genus)" = Genus == "Candida" & Family == "Debaryomycetaceae" ~ shades("#DE0000", ncolor=6,variation = 0.6),
  "Aspergillus (genus)" = Genus == "Aspergillus" ~ shades("#3F8D3D", variation = 0.4),
  "Miscellaneous molds" = Class %in% c("Arthoniomycetes","Coniocybomycetes","Dothideomycetes",
                                       "Eurotiomycetes","Geoglossomycetes","Laboulbeniomycetes",
                                       "Lecanoromycetes","Leotiomycetes","Lichinomycetes","Orbiliomycetes",
                                       "Pezizomycetes","Sordariomycetes","Xylonomycetes") ~ shades("#ADDADA",variation=0.4),
  "Malassezia (genus)" = Genus == "Malassezia" ~ shades("#8A3030", variation = 0.6),
  "Basidiomycota (phylum)" = Phylum == "Basidiomycota" ~ shades("#C48C66", variation = 0.4),
  "Other" = TRUE ~ shades("gray", variation=0.25)
)




#' The color scheme used in CID manuscript ([https://academic.oup.com/cid/article/55/7/905/428203]).
#' @author Ying Taur
#' @export
cid.colors <- c("Enterococcus"="#129246","Streptococcus"="#a89e6a","Blautia"="#f69ea0",
                "Bacteroides"="#2dbfc2","Lactobacillus"="#3b51a3","Dorea"="#a9853e",
                "Staphylococcus"="#f1eb25","Coprobacillus"="#b53572",
                "unclassified_Firmicutes"="#79449a","unclassified_Lachnospiraceae"="#afd7db",
                "Roseburia"="#9ba744","Parabacteroides"="#329982","Coprococcus"="#663939",
                "Spracetigenium"="#72b443","Veillonella"="#653f99","Lactococcus"="#51a546",
                "Granulicatella"="#a5a7aa","Proteobacteria"="#ed2024","Other Bacteroidetes"="#963695",
                "Other Firmicutes"="#929497","Other Bacteria"="#6d6e70")

#' Show Tax Legend
#'
#' Use this to preview the tax palette.
#' @param palette palette (list of expressions) to be viewed
#' @export
#' @examples
#' show.tax.legend(bacterial.palette)
#' show.tax.legend(fungal.palette)
show.tax.legend <- function(palette) {

  vars.needed <- palette %>%
    map(~{
      rlang::f_lhs(.x) %>% all.vars()
    }) %>%
    simplify() %>%
    c("otu") %>%
    unique() %>%
    as.character()
  df <- rep(list("xxx"),length.out=length(vars.needed)) %>%
    setNames(vars.needed) %>% as_tibble() %>%
    bind_cols(tibble(sample="xxx",pctseqs=1))
  g <- ggplot(df,aes(x=sample,y=pctseqs,fill=otu)) +
    geom_taxonomy(tax.palette = palette)

  gt <- gtable::as.gtable(g)
  is.guide <- grepl("guide-box",gt$layout$name)
  is.empty <- map_lgl(gt$grobs,~inherits(.,"zeroGrob"))
  is.legend <- which(is.guide & !is.empty)
  if (length(is.legend)!=1) {
    cli::cli_abort("YTError: unable to find legend")
  }
  legend.grob <- gt$grobs[[is.legend]]
  grid.newpage()
  grid.draw(legend.grob)
}


# tree drawing/manipulation functions --------------------------------------------------


#' Highlight a clade in ggtree
#'
#' @param gdata a data frame from a ggtree object.
#' @param var the variable to be matched (unquoted).
#' @param value the value that `var` needed for inclusion in the clade to be highlighted.
#' @param criteria an expression that evaluates to logical, can use as an alternative (or in addition to) var/value,
#' @param ymin the min value of y in the clade.
#' @param ymax the max value of y in the clade.
#' @param label A `glue` expression for the clade label. Default is `"{value\n({var})"}`
#' @param fill.color the clade fill color (default is `NA`, no fill)
#' @param line.color the color of the outline around the clade (default `"dark gray"`)
#' @param alpha the alpha value of the fill color (default 1)
#' @param xmax the x depth at which the edge of the clade is drawn (optional)
#' @param xscalar if `xmax` is not specified, the x depth can be specified as a scaled factor of maximum x of all clade tips. Default is `1.5`
#' @param fill.in whether to fill all gaps in the clade (default is `FALSE`)
#' @param font.size font size of the text (default is 4)
#'
#' @export
#'
#' @examples
#' library(ape)
#' library(tidyverse)
#' library(phyloseq)
#' library(ggtree)
#' phy.genus <- cid.phy %>% phy.collapse(taxranks=c("Kingdom","Phylum","Class","Order","Family","Genus"))
#' tr <- phy_tree(phy.genus)
#' gt <- ggtree(tr) %<+% get.tax(phy.genus)
#' gd <- gt$data %>% mutate(Phylum=fct_lump_n(Phylum,4))
#' gt + geom_point2(data=gd,aes(subset=isTip,color=Phylum))
#' gt + geom_point2(data=gd,aes(subset=isTip,color=Phylum)) +
#'   hilight.clade(gt,Phylum,"Actinobacteria",ymin=101,ymax=155,fill.color="purple",alpha=0.1) +
#'   hilight.clade(gd,Phylum,"Bacteroidetes",ymin=300,ymax=328,fill.color="light blue",alpha=0.3)
hilight.clade <- function(gdata, var=NULL, value=NULL,
                          criteria=NULL,
                          ymin=-Inf,ymax=Inf,
                          label="{value}\n({var})",
                          fill.color=NA,line.color="dark gray",
                          alpha=1,
                          title.offset=c(0,0),
                          xmax=NULL,xscalar=1.5,fill.in=FALSE,font.size=4) {
  requireNamespace(c("ggtree","glue"),quietly=TRUE)
  if (is(gdata,"ggtree")) {
    gdata <- gdata$data
  }
  if (!is.data.frame(gdata)) {
    stop("YTError: gdata is not a data frame from ggtree!")
  }
  qvar <- enquo(var)
  var <- as_label(qvar)
  qvalue <- enquo(value)
  value <- eval_tidy(qvalue)
  criteria <- enquo(criteria)
  .ymin <- ymin
  .ymax <- ymax
  # if (!quo_is_null(qvar) && !quo_is_null(qvalue)) {
  if (!quo_is_null(qvar) && !quo_is_null(qvalue)) {
    var.value.criteria <- expr(!!qvar==!!qvalue)
  } else {
    var.value.criteria <- TRUE
  }
  if (quo_is_null(criteria)) {
    criteria <- TRUE
  }
  gdata <- gdata %>%
    mutate(.include=!!var.value.criteria & !!criteria & is.between(y,.ymin,.ymax) & isTip) %>%
    replace_na(list(.include=FALSE)) %>%
    arrange(y)
  if (sum(gdata$.include)==0) {
    warning(str_glue("YTWarning: no tips found for {var}={value}"))
    return(NULL)
  }
  ylow <- min(gdata$y[gdata$.include]) - 0.5
  yhigh <- max(gdata$y[gdata$.include]) + 0.5
  if (fill.in) {
    gdata <- gdata %>% dplyr::mutate(.include=isTip & is.between(y,ylow,yhigh))
  }
  gdata.sub <- gdata %>% filter(.include)
  ymid <- (yhigh+ylow)/2
  xmin1 <- dplyr::first(gdata.sub$x)
  xmin2 <- dplyr::last(gdata.sub$x)
  if (is.null(xmax)) {
    xmax <- max(gdata.sub$x) * xscalar
  }
  glabel <- glue::glue(label)
  rect.list <- list(geom_rect(data=gdata.sub,aes(xmin=x,xmax=xmax,ymin=y-0.5,ymax=y+0.5),alpha=alpha,fill=fill.color))
  segment.list <- list(
    annotate("segment",x=xmin1,xend=xmax,y=ylow,yend=ylow,color=line.color),
    annotate("segment",x=xmin2,xend=xmax,y=yhigh,yend=yhigh,color=line.color),
    annotate("segment",x=xmax,xend=xmax,y=ylow,yend=yhigh,color=line.color),
    annotate("text",x=xmax+title.offset[1],y=ymid+title.offset[2],
             label=glabel,lineheight=0.75,size=font.size))
  return(c(rect.list,segment.list))
}





#' Hilight a set of ggtree tips.
#'
#' geom_hilight(aes(isTip=isTip,var=Genus,value="Blautia"))
#' geom_hilight(aes(isTip=isTip,var=Genus,value="Blautia"),xend=2)
#' geom_hilight(aes(isTip=isTip,var=Genus,value="Blautia"),xadd=1.5)
#' @param oligo.file oligo file to be read. If oligo.file is a directory, all oligo files (*.oligos) will be read in.
#' @return Returns a data frame containing oligo information
#' @author Ying Taur
#' @export
geom_hilight <- function(mapping = NULL, data = NULL,
                         stat = "identity", position = "identity", ...,
                         na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {

  layer(data = data, mapping = mapping, stat = stat, geom = GeomHilight,
        position = position, show.legend = show.legend, inherit.aes = inherit.aes,
        params = list( na.rm = na.rm, ...)
  )
}

#' @export
GeomHilight <- ggplot2::ggproto("GeomHilight", ggplot2::Geom,
  default_aes = ggplot2::aes(
    label = NA,
    colour = "black",
    fill = "light blue",
    xend = NA,
    xadd = NA,
    linesize = 0.5,
    linetype = 1, lineheight = 1.2,
    alpha = NA,
    size = 3.88,
    angle = 0, hjust = 0.5, vjust = 0.5, family = "", fontface = 1
  ),
  required_aes = c("x", "y"),
  setup_data = function(data, params) {
    data %>% filter(isTip, var == value)
  },
  draw_group = function(data, panel_scales, coord) {
    linesize <- data$linesize[1]
    topdata <- data[which.max(data$y), , drop = FALSE]
    bottomdata <- data[which.min(data$y), , drop = FALSE]
    xend <- data$xend[1]
    xadd <- data$xadd[1]
    label <- data$label[1]
    if (is.na(label)) {
      label <- data$value[1]
    }
    if (is.na(xend) & is.na(xadd)) {
      xend <- max(data$x, na.rm = TRUE)
      xadd <- 0.5
    } else if (is.na(xend) & !is.na(xadd)) {
      xend <- max(data$x)
    } else if (!is.na(xend) & is.na(xadd)) {
      xadd <- 0
    } else if (!is.na(xend) & !is.na(xadd)) {
      warning("YTWarning: both xend and xadd were specified, only one should be specified")
    } else {
      stop("YTError: should not happen, look for code issues")
    }
    xend <- xend + xadd
    xtop <- topdata$x
    ytop <- topdata$y + 0.5
    xbottom <- bottomdata$x
    ybottom <- bottomdata$y - 0.5
    rect_data <- data.frame(
      xmin = data$x,
      xmax = xend,
      ymin = data$y - 0.5,
      ymax = data$y + 0.5,
      colour = NA, data[1, , drop = FALSE], row.names = NULL
    )
    text_data <- data.frame(
      x = xend, y = (ytop + ybottom) / 2, label = label,
      data[1, , drop = FALSE], row.names = NULL
    )
    line_data <- data.frame(
      x = c(xend, xtop, xbottom), y = c(ytop, ytop, ybottom),
      xend = c(xend, xend, xend), yend = c(ybottom, ytop, ybottom),
      size = linesize,
      data[1, , drop = FALSE], row.names = NULL
    )
    gList(
      GeomRect$draw_panel(rect_data, panel_scales, coord),
      GeomText$draw_panel(text_data, panel_scales, coord),
      GeomSegment$draw_panel(line_data, panel_scales, coord)
    )
  }
  # draw_key = GeomRect$draw_key
)


#' Modify Angle for Text on Circular ggtree
#'
#' @param angle numeric vector of angles taken from ggtree data
#' @param hjust logical indicating whether to output the corresponding hjust parameter.
#' @param right logical indicating whether label should be at right angle to the tip being labelled.
#' @return new calculated angle or hjust aesthetic
#' @export
fan.angle <- function(angle,hjust=FALSE,right=FALSE) {
  angle <- angle %% 360
  top.side <- angle>=0 & angle<180
  right.side <- angle<=90 | angle>270
  if (right) {
    if (hjust) {
      rep(0.5,length(angle))
    } else {
      ifelse(top.side,angle-90,angle+90)
    }
  } else {
    if (hjust) {
      ifelse(right.side,0,1)
    } else {
      ifelse(right.side,angle,angle+180)
    }
  }
}




#' Conversion from Taxonomy Variables to Phylogenetic Trees (YT converted)
#'
#' Used to convert taxonomy table into a phylo object for plotting. A revised version of ape::as.phylo.formula.
#' Modified from a version from Liam J. Revell, University of Massachusetts, ([http://blog.phytools.org/2016/03/asphyloformula-in-which-given-taxonomic.html])
#'
#' Here are the changes:
#' (1) Corrected branch lengths. The original ape::as.phylo.formula does not work well because it uses ape::read.tree to read in data,
#' which can only read Newick trees without singleton branches. This uses read.newick instead, which can handle the singleton branches.
#' (2) Single branches are not automatically collapsed. This is so you can plot all levels of taxonomy.
#' (3) All nodes are labeled.
#' @param x a right-side formula describing the taxonomic relationship: ~C1/C2/.../Cn.
#' @param data the data.frame where to look for the variables (default to environment).
#' @param collapse.singles whether or not to collapse singleton nodes. Default is FALSE.
#' @param ... further arguments to be passed from other methods.
#' @return An object of class phylo.
#' @examples
#' library(tidyverse)
#' library(ggtree)
#' t <- tribble(
#'   ~Superkingdom,  ~Phylum,          ~Class,                ~Order,               ~Family,               ~Genus,                   ~Species,
#'   "Bacteria",     "Firmicutes",     "Bacilli",             "Lactobacillales",    "Enterococcaceae",     "Enterococcus",           "Enterococcus faecium",
#'   "Bacteria",     "Firmicutes",     "Bacilli",             "Lactobacillales",    "Streptococcaceae",    "Streptococcus",          "Streptococcus salivarius",
#'   "Bacteria",     "Firmicutes",     "Erysipelotrichia",    "Erysipelotrichales", "Erysipelotrichaceae", "Erysipelatoclostridium", "Erysipelatoclostridium ramosum",
#'   "Bacteria",     "Firmicutes",     "Erysipelotrichia",    "Erysipelotrichales", "Erysipelotrichaceae", "Erysipelatoclostridium", "Erysipelatoclostridium ramosum",
#'   "Bacteria",     "Firmicutes",     "Erysipelotrichia",    "Erysipelotrichales", NA_character_,         NA_character_,            NA_character_,
#'   "Bacteria",     "Proteobacteria", "Gammaproteobacteria", "Enterobacterales",   "Enterobacteriaceae",  "Escherichia",            "Escherichia coli",
#'   "Bacteria",     "Actinobacteria", NA_character_,         NA_character_,        NA_character_,         NA_character_,            NA_character_)
#' phy <- as.phylo.formula2(~Superkingdom/Phylum/Class/Order/Family/Genus/Species,data=t)
#' gt <- ggtree(phy,layout="rectangular")
#' gt + geom_text(aes(label=label))
#'
#' #levels are not same level.
#' library(ape)
#' data(carnivora)
#' t1 <- as.phylo.formula(~SuperFamily/Family/Genus/Species, data=carnivora)
#' par(lend=2)
#' plot(t1,edge.width=2,cex=0.6,no.margin=TRUE)
#' #this is correct.
#' t2 <- as.phylo.formula2(~SuperFamily/Family/Genus/Species, data=carnivora)
#' par(lend=2)
#' plot(t2,edge.width=2,cex=0.6,no.margin=TRUE)
#' @author Ying Taur
#' @export
as.phylo.formula2 <- function (x, data = parent.frame(), collapse.singles=FALSE, distinct.tree=TRUE, full.taxonomy.only=FALSE, ...){
  requireNamespace("phytools",quietly=TRUE)
  err <- "Formula must be of the kind \"~A1/A2/.../An\"."
  if (length(x) != 2)
    stop(err)
  if (x[[1]] != "~")
    stop(err)
  f <- x[[2]]
  taxo <- list() #list of vectors, from species->phylum
  while (length(f) == 3) {
    if (f[[1]] != "/")
      stop(err)
    taxo[[deparse(f[[3]])]] <- data[[deparse(f[[3]])]]
    if (length(f) > 1)
      f <- f[[2]]
  }
  taxo[[deparse(f)]] <- data[[deparse(f)]]
  taxnames <- taxo %>% map(~unique(as.character(.[!is.na(.)]))) %>% unlist(use.names=FALSE)
  nodenames <- seq_along(taxnames) %>% paste0("v",.) %>% as.character()
  taxo <- taxo %>% map(~nodenames[match(.,taxnames)])
  taxo.data <- as.data.frame(taxo) #tax data from species>kingdom
  if (distinct.tree) {
    taxo.data <- taxo.data %>% distinct()
  }
  if (full.taxonomy.only) {
    taxo.data <- taxo.data[!is.na(taxo.data[,1]),]
  }
  # leaves.names <- as.character(taxo.data[, 1]) #species
  # taxo.data[, 1] <- 1:nrow(taxo.data) #replace species with node numbers
  f.rec <- function(subtaxo) {
    u <- ncol(subtaxo) #number of ranks
    all.na <- apply(subtaxo,1,function(x) all(is.na(x)))
    subtaxo <- subtaxo[!all.na,,drop=FALSE]
    if (nrow(subtaxo)==0) {
      return(NULL)
    }
    levels <- unique(subtaxo[, u]) #last column (bacteria,...,genus)
    if (u == 1) {
      if (length(levels) != nrow(subtaxo))
        warning("Error, leaves names are not unique.")
      return(as.character(subtaxo[, 1]))
    }
    t <- character(length(levels))
    for (l in 1:length(levels)) { #for each taxon of the level
      #l=1
      x <- f.rec(subtaxo[subtaxo[, u] == levels[l], ][1:(u - 1)]) #subset of taxo.data for that level.
      if (is.null(x)) {
        t[l] <- levels[l]
      } else {
        t[l] <- paste("(", paste(x,collapse=","), ")",levels[l], sep = "")
      }
    }
    return(t)
  }
  string <- paste("(", paste(f.rec(taxo.data), collapse = ","),");", sep = "")
  phy <- phytools::read.newick(text = string) ## so that singles will be read without error
  phy$edge.length <- rep(1,nrow(phy$edge))
  if (collapse.singles) {
    phy <- ape::collapse.singles(phy)
  }
  phy$tip.label <- phy$tip.label %>% map_chr(~taxnames[match(.,nodenames)])
  phy$node.label <- phy$node.label %>% map_chr(~coalesce(taxnames[match(.,nodenames)],.))
  return(phy)
}






# lefse functions ---------------------------------------------------------


#' LDA Effect Size
#'
#' Given a [`phyloseq`][`phyloseq::phyloseq-class`] object and class variable, perform LDA Effect Size analysis.
#' @param phy the [`phyloseq`][`phyloseq::phyloseq-class`] object containing the data
#' @param class set which variable use as class
#' @param subclass set which variable use as subclass (default is no subclass)
#' @param anova.alpha set the alpha value for the Kruskal-Wallis test (default 0.05)
#' @param wilcoxon.alpha set the alpha value for the Wilcoxon test (default 0.05)
#' @param lda.cutoff set the threshold on the absolute value of the logarithmic LDA score (default 2.0)
#' @param wilcoxon.within.subclass set whether perform the wilcoxon test only among the subclasses with the same name (default FALSE)
#' @param one.against.one (for multiclass tasks) set whether the test is performed in a
#' one-against-one (TRUE - more strict) or in a one-against-all setting (FALSE - less strict) (default FALSE)
#' @param n_boots set the number of bootstrap iteration for LDA (default 30). Set to NULL to skip bootstrapping altogether.
#' @param min_c minimum number of samples per subclass for performing wilcoxon test (default 10)
#' @param f_boots set the subsampling fraction value for each bootstrap iteration (default 0.67)
#' @param mult.test.correction set the multiple testing correction options. 0 no correction (more strict, default),
#' 1 correction for independent comparisons, 2 correction for dependent comparison
#' @return a table containing features tested and results.
#' @examples
#' library(tidyverse)
#' library(phyloseq)
#' library(ggtree)
#' phy <- cid.phy %>%
#'   mutate(time2=ifelse(day>1,"late","early"),
#'          time3=cut2(day,lower=c(0,10),lvls=c("early","mid","late"))) %>%
#'   phy.collapse(c("Kingdom", "Phylum", "Class", "Order"))
#'
#'
#' lda1 <- lda.effect(phy,class="time2")
#' lda.plot(lda1)
#' lda.clado(lda1)
#'
#' lda2 <- lda.effect(phy,class="time3")
#' lda.plot(lda2)
#' lda.clado(lda2)
#' @export
lda.effect <- function(phy,class,subclass=NULL,
                       subject=NULL,
                       anova.alpha = 0.05,
                       wilcoxon.alpha = 0.05,
                       lda.cutoff = 2,
                       wilcoxon.within.subclass = FALSE,
                       one.against.one = FALSE,
                       n_boots = 30,
                       min_c = 10,
                       f_boots = 0.67,
                       mult.test.correction = 0) {

  requireNamespace(c("phyloseq","progress","MASS","purrr"),quietly=TRUE)
  if (!(mult.test.correction %in% c(0,1,2))) {stop("YTError: mult.test.correction should 0, 1, or 2.")}
  ranks <- phyloseq::rank_names(phy)
  if (is.null(subclass)) {
    # add a meaningless non-varying subclass as placeholder, if it is not specified
    subclass <- paste0(class,"_subclass")
    phyloseq::sample_data(phy)[[subclass]] <- phyloseq::sample_data(phy)[[class]]
  }
  s0 <- get.samp(phy)
  s <- s0 %>%
    mutate(across(any_of(c(class,subclass)),as.character))
  phyloseq::sample_data(phy) <- s %>% set.samp()

  # calculate totalseqs... need to recalculate pctseqs to avoid floating point errors.
  otu <- get.otu.melt(phy,filter.zero=FALSE) %>%
    add_count(sample,wt=numseqs,name="totalseqs")
  # create data for all tax levels for analysis
  otul <- lapply(1:length(ranks),function(x) {
    lvls <- ranks[1:x]
    vars <- c("sample","totalseqs",class,subclass,lvls)
    otu %>%
      group_by(!!!syms(vars)) %>%
      summarize(numseqs=sum(numseqs),.groups="drop") %>%
      mutate(taxonomy_=paste(!!!syms(lvls),sep="|"),rank=x)
  }) %>% bind_rows() %>%
    mutate(pctseqs=1000000*numseqs/totalseqs)

  class.levels <- unique(otu[[class]]) %>% as.character()
  subclass.levels <- unique(otu[[subclass]]) %>% as.character()

  n.features <- n_distinct(otul$taxonomy_)
  #create class and subclass comparisons. these can be inner joined to otul to get the correct comparison.
  class.comparisons <- combn(class.levels,2,simplify=FALSE) %>%
    purrr::imap_dfr(~tibble(!!class:=.x,class=.x,class.list=list(.x),class.id=.y,group.number=1:2,class.desc=paste(.x,collapse=" vs. ")))
  subclass.comparisons <- cross2(subclass.levels,subclass.levels) %>% simplify_all() %>%
    purrr::imap_dfr(~tibble(!!subclass:=.x,subclass=.x,subclass.list=list(.x),subclass.id=.y,group.number=1:2,subclass.desc=paste(.x,collapse=" vs. ")))
  if (wilcoxon.within.subclass) {
    subclass.comparisons <- subclass.comparisons %>%
      group_by(subclass.id) %>%
      filter(n_distinct(subclass)==1) %>%
      ungroup()
  }
  #determine all possible class/subclass combinations
  s.levels <- s %>% count(!!sym(class),!!sym(subclass)) %>%
    group_by(!!sym(class)) %>%
    mutate(n.sublevels=n()) %>%
    ungroup()
  all.comparisons <- inner_join(class.comparisons,subclass.comparisons,by="group.number") %>%
    inner_join(s.levels,by=c(class,subclass)) %>%
    group_by(class.id,subclass.id) %>%
    filter(n()==2) %>%
    mutate(all.id=cur_group_id(),
           wilcoxon.alpha.corrected=case_when(
             mult.test.correction == 0 ~ wilcoxon.alpha,
             mult.test.correction == 1 ~ 1-(1-wilcoxon.alpha)^(n.sublevels[1]*n.sublevels[2]),
             mult.test.correction == 2 ~ wilcoxon.alpha * n.sublevels[1] * n.sublevels[2]
           )) %>%
    ungroup()

  cli::cli_alert_info("class: {class} ({length(class.levels)} values)\nsubclass: {subclass} ({length(subclass.levels)} values)\nclass/subclass comparisons per tax level: {n_distinct(all.comparisons$all.id)}\nlevels: {n.features} taxonomic features (across {length(ranks)} levels: {paste(ranks,collapse='|')})")



  pb <- progress::progress_bar$new(total = n.features)
  pb$message(str_glue("Performing KW and W subclass testing ({n.features} tax features)"))

  results <- otul %>%
    group_by(taxonomy_,rank,!!!syms(ranks)) %>%
    group_modify(function(x,...) {
      # x <- otul %>% filter(taxonomy_=="Bacteria|Acidobacteria|Acidobacteria_Gp11")
      pb$tick()
      # kruskal test (class)
      kw <- kruskal.test(x[["pctseqs"]],as.factor(x[[class]]))
      kw.summary <- tibble(kw.pvalue=kw$p.value) %>%
        mutate(kw.pass=!is.na(kw.pvalue) & (kw.pvalue<anova.alpha),
               kw.info=if_else(kw.pass,NA_character_,"KW: non-signif"))
      # wilcoxon test overall (class/subclass)
      if (!kw.summary$kw.pass) {
        w.summary <- tibble(w.pass=NA,w.info=NA_character_)
      } else { # do the wilcox subclass testing
        w <- x %>% inner_join(all.comparisons,by=c(class,subclass)) %>%
          group_by(all.id,class.list,class.id,class.desc,subclass.list,subclass.id,subclass.desc,wilcoxon.alpha.corrected) %>%
          group_modify(function(y,...) {
            # y <- x %>% inner_join(all.comparisons,by=c(class,subclass)) %>% filter(all.id==first(all.id)) %>% mutate(pctseqs=0)
            if (n_distinct(y$pctseqs)==1) {
              return(tibble(w.pvalue=NA_real_,
                            direction=NA_character_,
                            small.size=NA,
                            all.same.value=TRUE))
            }
            wilcox <- suppressWarnings(wilcox.test(pctseqs ~ class, data=y))
            highest.median <- y %>% group_by(class) %>%
              summarize(median.pct=median(pctseqs),n=n(),.groups="drop") %>%
              arrange(desc(median.pct)) %>%
              summarize(highest=if_else(n_distinct(median.pct)==1,"[equal]",first(class)),
                        min.size=min(n))
            tbl <- tibble(w.pvalue=wilcox$p.value,
                          direction=highest.median$highest,
                          small.size=highest.median$min.size<min_c,
                          all.same.value=FALSE)
            return(tbl)
          }) %>%
          group_by(class.id,class.list,class.desc) %>%
          mutate(w.signif=!is.na(w.pvalue) & (w.pvalue<2*wilcoxon.alpha.corrected),
                 one.direction=(n_distinct(direction,na.rm=TRUE)==1),
                 equal.median=(n()>1) & direction=="[equal]",
                 subclass.pass=!all.same.value & (w.signif|small.size) & one.direction & !equal.median,
                 subclass.info=coalesce_indicators("all.same.value"=all.same.value,
                                                   "equal.medians"=equal.median,
                                                   "not.signif"=!w.signif & !small.size,
                                                   "different.direction"=!one.direction,
                                                   first.hit.only=TRUE)) %>%
          ungroup()

        w.class <- w %>%
          group_by(class.id,class.list,class.desc) %>%
          summarize(w.pass=all(subclass.pass,na.rm=TRUE),
                    w.info=list(subclass.info),
                    .groups="drop")

        if (one.against.one) { # one.against.one: pass if all class comparisons pass
          w.summary <- w.class %>%
            summarize(w.pass=all(w.pass,na.rm=TRUE),
                      w.info=paste(unique(sort(fct_infreq(unlist(w.info)))),collapse="|"))
        } else { # one.against.all: pass if all class comparisons within a certain class value pass.
          w.summary <- w.class %>%
            unnest(cols=class.list) %>%
            group_by(class.list) %>%
            summarize(w.num.passed=sum(w.pass,na.rm=TRUE),.groups="drop",
                      w.info=list(w.info)) %>%
            mutate(w.pass=w.num.passed>=length(class.levels)-1) %>%
            summarize(w.pass=any(w.pass,na.rm=TRUE),
                      w.info=paste2(unique(sort(fct_infreq(unlist(w.info)))),collapse="|"))
        }
        w.summary <- w.summary %>% mutate(w.info=str_c("W: ",w.info))
      }
      summary <- bind_cols(kw.summary,w.summary) %>%
        mutate(disc.feature=kw.pass & (w.pass | is.na(w.pass)))
      return(summary)
    }) %>% ungroup()

  tax.features <- results %>% filter(disc.feature) %>% pull(taxonomy_) %>% unique()
  direction <- otul %>%
    group_by(!!sym(class),taxonomy_) %>%
    summarize(pctseqs=mean(pctseqs),.groups="drop") %>%
    group_by(taxonomy_) %>%
    arrange(desc(pctseqs)) %>%
    summarize(direction=first(!!sym(class)),log.max=log10(first(pctseqs)),.groups="drop")

  calc.lda <- function(otudata,formula) {
    z <- suppressWarnings(MASS::lda(formula,data=otudata,tol=0.0000000001))
    w <- z$scaling[,1]
    names(w) <- gsub("`","",names(w))
    w.unit <- w/sqrt(sum(w^2))
    xy.matrix <- otudata %>% select(-!!(sym(class)),-sample) %>% as.matrix()
    LD <- xy.matrix %*% w.unit
    p <- class.levels
    effect.size <- abs(mean(LD[otudata[,class]==p[1]]) - mean(LD[otudata[,class]==p[2]]))
    scal <- w.unit * effect.size
    rres <- z$means
    colnames(rres) <- gsub("`","",colnames(rres))
    lenc <- length(colnames(rres))
    coeff <- if_else(!is.na(scal),scal,0)
    gm  <- apply(rres,2,function(x) abs(x[1]-x[2]))
    means <- (gm + coeff)*0.5
    means
  }
  if (length(tax.features)==0) {
    # message("No significant features found.")
    log.bootmeans <- tibble(taxonomy_=NA_character_,lda=NA_real_)
  } else {
    otu.d <- otul %>% filter(taxonomy_ %in% tax.features) %>%
      pivot_wider(id_cols=c(sample,!!sym(class)),names_from=taxonomy_,values_from=pctseqs)
    otu.d.rnorm <- otu.d %>% group_by(!!sym(class)) %>% mutate(across(all_of(tax.features),~{
      if (n_distinct(.)>length(.)*0.5) {
        new.pcts <- .
      } else {
        new.pcts <- purrr::map_dbl(.,~abs(.+rnorm(1,0,sd=pmax(.*0.05,0.01))))
      }
      new.pcts
    })) %>% ungroup()
    formula <- as.formula(paste0(class," ~ ",paste0("`",tax.features,"`",collapse=" + ")))
    if (!is.null(n_boots)) {
      pb <- progress::progress_bar$new(total = n_boots)
      pb$message(str_glue("Bootstrapping LDA effect sizes ({n_boots} samples)..."))
      lda.bootstrap <- purrr::map_dfr(1:n_boots,~{
        pb$tick()
        for (i in 1:1000) {
          sub_d <- otu.d.rnorm %>% sample_frac(size=f_boots,replace=TRUE)
          class.counts <- sub_d %>% count(!!sym(class))
          all.classes.present <- nrow(class.counts)==length(class.levels)
          all.counts.above.min <- all(class.counts$n>=min_c)
          if (all.classes.present & all.counts.above.min) {
            break
          }
        }
        calc.lda(sub_d,formula)
      })
      bootmeans <- lda.bootstrap %>% purrr::map(mean)
    } else {
      cli::cli_alert_info("Skipping bootstrap step.")
      bootmeans <- calc.lda(otu.d.rnorm,formula)
    }
    log.bootmeans <- bootmeans %>%
      purrr::map(~sign(.)*log10(1+abs(.))) %>%
      # take max across pairs map()
      purrr::map_dfr(~tibble(lda=.x),.id="taxonomy_")
    if (nrow(log.bootmeans)==0) {
      log.bootmeans <- tibble(taxonomy_=NA_character_,lda=NA_real_)
      cli::cli_alert_info("No features significant!")
    }
  }

  final <- results %>%
    left_join(log.bootmeans,by="taxonomy_") %>%
    left_join(direction,by="taxonomy_") %>%
    rowwise() %>%
    mutate(taxrank=purrr::map_chr(rank,~ranks[.]),
           taxrank=factor(taxrank,levels=rank_names(phy)),
           taxon_=c(!!!syms(ranks))[rank]) %>%
    ungroup() %>%
    mutate(taxon_=str_glue("{taxon_} ({taxrank})"),
           taxon_=make.unique(taxon_),lda=abs(lda),
           lda.pass=lda>lda.cutoff,
           lda.info=ifelse(lda.pass,NA_character_,"LDA: below cutoff"),
           pass=kw.pass & (is.na(w.pass) | w.pass) & (lda.pass & !is.na(lda.pass)),
           info=coalesce(kw.info,w.info,lda.info),
           info=paste2(ifelse(pass,"PASS","FAIL:"),info)) %>%
    select(-disc.feature,-kw.info,-lda.info,-w.info,-all_of(ranks)) %>%
    select(taxonomy=taxonomy_,taxon=taxon_,direction,lda,pass,kw.pass,w.pass,lda.pass,info,everything())

  cli::cli_alert("Number of significantly discriminative features: {length(tax.features)} ( {sum(results$kw.pass,na.rm=TRUE)} ) before internal wilcoxon
                   Number of discriminative features with abs LDA score > {lda.cutoff} : {sum(final$pass)}")

  # convert direction back to factor, if original variable was.
  final$direction <- refactor(final$direction,s0[[class]])
  return(final)
}


#' Plot LDA Results
#' @param lda lda table from `lda.effect()`
#' @param tax.label either "taxon" or "taxonomy"
#'
#' @return a ggplot of lda results
#' @export
lda.plot <- function(lda,tax.label="taxon") {
  two.direction <- n_distinct(lda$direction)==2
  ldaplot <- lda %>%
    filter(pass) %>%
    mutate(direction=as.factor(direction),
           negative=two.direction & as.numeric(direction)==2,
           sign=ifelse(negative,-1,1),
           hjust=ifelse(negative,0,1),
           lda=sign*lda,
           tax.label=!!sym(tax.label),
           tax.label=fct_reordern(tax.label,desc(negative),direction,lda))
  max.lda <- max(abs(ldaplot$lda))
  ggplot(ldaplot) +
    geom_col(aes(x=tax.label,y=lda,fill=direction)) +
    geom_text(aes(x=tax.label,y=0,label=tax.label,hjust=hjust)) +
    expand_limits(y=c(-max.lda,max.lda)) +
    coord_flip() +
    ggplot2::labs(x=NULL,
                  y="LDA score (log10)",
                  fill="Group") +
    theme(axis.text.y=element_blank(),
          axis.ticks.y=element_blank(),
          axis.title.y=element_blank(),
          legend.position="top")
}


#' Plot LDA Results in Cladogram
#'
#' @param lda lda table from [lda.effect()]
#' @param layout Either "cirular" or "rectangular"
#' @param check_overlap Only write clade labels if they do not overlap each other. Default is `TRUE`. This is passed to `geom_text`.
#' @param font.size Font size of clade labels. Default is 3.88.
#' @param clade.label.height Height of clade labels, relative to the size of the concentric tax levels. Default is 1 ()
#' @param pad Determines the spacing of surrounding clade labels.
#' @return ggplot of lda cladogram
#' @export
#'
lda.clado <- function(lda,layout="circular",pad=2,check_overlap=TRUE,
                      font.size=3.88,
                      clade.label.height=1) {
  # For each taxonomy, determine the individual level values. Make sure the values remain unique.
  #   E.g. for taxonomy = Bacteria|Bacteroidetes|Bacteroidia :
  #   Superkingdom = Bacteria
  #   Phylum = Bacteria|Bacteroidetes
  #   Class = Bacteria|Bacteroidetes|Bacteroidia
  #   Order/Family/Genus/Species = NA
  lda.tbl <- lda
  split <- str_split(lda.tbl$taxonomy,"\\|")
  max.n.levels <- split %>% map_int(length) %>% max()

  if (is.factor(lda$taxrank)) {
    lvls <- levels(lda$taxrank)
  } else {
    warning("YTWarning: taxrank is not a factor, rank levels may be missing")
    lvls <- lda %>% arrange(rank) %>% pull(taxrank) %>% unique()
  }
  if (max.n.levels!=length(lvls)) {
    stop(str_glue("YTError: taxonomy splits into {max.n.levels} levels, but {length(lvls)} were in taxrank. Consider converting taxrank to a factor containing all levels."))
  }
  for (i in 1:length(lvls)) {
    lvl <- lvls[i]
    lda.tbl[[lvl]] <- split %>% map_chr(~str_c(.[1:i],collapse="|"))
  }
  form <- as.formula(paste0("~",paste(lvls,collapse="/")))
  lefse.phy <- as.phylo.formula2(form,data=lda.tbl,full.taxonomy.only=FALSE)
  gt <- ggtree(lefse.phy,layout=layout)
  get.children.yrange <- function(node,gd) {
    hits <- gd$node[gd$parent==node]
    if (length(hits)==0 | node %in% hits) {
      return(gd$y[gd$node==node])
    } else {
      return(unlist(lapply(hits,get.children.yrange,gd)))
    }
  }
  if (!all(lda$taxonomy %in% gt$data$label)) {
    n.orphans <- setdiff(lda$taxonomy,gt$data$label) %>% length()
    n.total <- length(lda$taxonomy)
    stop(str_glue("YTError: not all taxonomy elements translated to phylo object! {n.orphans} out of {n.total} taxa not found."))
  }
  gd <- gt$data %>% left_join(lda,by=c("label"="taxonomy")) %>%
    mutate(y.range=lapply(node,get.children.yrange,cur_data()),
           ymin=map_dbl(y.range,min)-0.5,ymax=map_dbl(y.range,max)+0.5,ymid=(ymin+ymax)/2,
           xmin=x,
           # xmax=pad+2*length(lvls)-x,
           xmax=(1 + length(lvls)) + clade.label.height*(1 + length(lvls)-x),
           xtext=xmax-clade.label.height*0.5,
           short.label=map_chr(str_split(label,"\\|"),last)) %>%
    arrange(pass,desc(ymax-ymin))
  if (layout!="circular") {
    gd <- gd %>% mutate(angle.label=0)
  } else {
    gd <- gd %>%
      mutate(angle.label=scales::rescale(ymid,from=c(0,max(y)),to=c(0,360)),
             angle.label=if_else(is.between(angle.label,0,180),angle.label-90,angle.label+90))
  }
  gt +
    geom_point(data=gd,aes(size=log.max),color="dark gray",fill="gray",shape=21,alpha=0.75) +
    geom_rect(data=filter(gd,pass),aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax,fill=direction),color="dark gray",alpha=0.2) +
    # geom_fit_text(data=filter(gd,pass),aes(xmin=xmax-1,xmax=xmax,ymin=ymin,ymax=ymax,label=short.label,fill=direction),color="dark gray",alpha=0.2,min.size = 0) +
    geom_text(data=filter(gd,pass),aes(x=xtext,y=ymid,label=short.label,angle=angle.label),lineheight=0.75,check_overlap=check_overlap,size=font.size) +
    geom_point(data=filter(gd,pass),aes(fill=direction,size=log.max),shape=21,alpha=0.75) +
    scale_size_continuous("Max Abund (Log10)") +
    scale_fill_discrete("Group") +
    theme(legend.position="right")
}





# seq pipeline functions --------------------------------------------------




#' Read in tax file from blastn output
#'
#' This reads in the file created by the YT python script, blastn.py
#'
#' Chooses one taxonomy from the hits, also listing runner-up taxonomy.
#' * qseqid: Query Seq-id
#' * qgi: Query GI
#' * qacc: Query accesion
#' * qaccver: Query accesion.version
#' * qlen: Query sequence length
#' * sseqid: Subject Seq-id
#' * sallseqid: All subject Seq-id(s), separated by a ';'
#' * sgi: Subject GI
#' * sallgi: All subject GIs
#' * sacc: Subject accession
#' * saccver: Subject accession.version
#' * sallacc: All subject accessions
#' * slen: Subject sequence length
#' * qstart: Start of alignment in query
#' * qend: End of alignment in query
#' * sstart: Start of alignment in subject
#' * send: End of alignment in subject
#' * qseq: Aligned part of query sequence
#' * sseq: Aligned part of subject sequence
#' * evalue: Expect value. Describes the number of hits one can "expect" to see by chance when searching a database of a particular size.
#'   It decreases exponentially as the Score (S) of the match increases. Essentially, the E value describes the random background noise.
#'   For example, an E value of 1 assigned to a hit can be interpreted as meaning that in a database of the current size one might
#'   expect to see 1 match with a similar score simply by chance.
#' * bitscore: Bit score
#' * score: Raw score
#' * length: Alignment length
#' * pident: Percentage of identical matches
#' * nident: Number of identical matches
#' * mismatch: Number of mismatches
#' * positive: Number of positive-scoring matches
#' * gapopen: Number of gap openings
#' * gaps: Total number of gaps
#' * ppos: Percentage of positive-scoring matches
#' * frames: Query and subject frames separated by a '/'
#' * qframe: Query frame
#' * sframe: Subject frame
#' * btop: Blast traceback operations (BTOP)
#' * staxid: Subject Taxonomy ID
#' * ssciname: Subject Scientific Name
#' * scomname: Subject Common Name
#' * sblastname: Subject Blast Name
#' * sskingdom: Subject Super Kingdom
#' * staxids: unique Subject Taxonomy ID(s), separated by a ';' (in numerical order)
#' * sscinames: unique Subject Scientific Name(s), separated by a ';'
#' * scomnames: unique Subject Common Name(s), separated by a ';'
#' * sblastnames: unique Subject Blast Name(s), separated by a ';' (in alphabetical order)
#' * sskingdoms: unique Subject Super Kingdom(s), separated by a ';' (in alphabetical order)
#' * stitle: Subject Title
#' * salltitles: All Subject Title(s), separated by a '<>'
#' * sstrand: Subject Strand
#' * qcovs: Query Coverage Per Subject
#' * qcovhsp: Query Coverage Per HSP
#' * qcovus: Query Coverage Per Unique Subject (blastn only)
#'
#' @param tax Taxonomy data from blastn, either as the file or a data frame.
#' @param tax_table logical, if TRUE (default), will return a data frame of taxonomy, which can be directly converted to a phyloseq [tax_table][phyloseq::taxonomyTable-class] object. If FALSE, returns data frame with all hits and associated data.
#' @return Data from the blastn data file.
#' @author Ying Taur
#' @export
read.blastn.file <- function(tax.file,tax_table=TRUE) {
  rlang::check_installed("readr")
  # t <- data.table::fread(tax.file,colClasses=c("sallgi"="character","staxids"="character"),quote="") %>% tbl_df()
  t <- readr::read_tsv(tax.file,col_types=readr::cols(sallgi=readr::col_character(),staxids=readr::col_character()))
  ranklevels <- unlist(str_extract_all(t$taxonomy[1],middle.pattern("\\[","[a-z ]+","\\]")))
  ranklevels <- stringr::str_to_title(make.names(ranklevels))
  t <- t %>%
    mutate(taxonomy=gsub("\\[[a-z ]+\\]","",taxonomy),
           staxid=as.numeric(sapply(strsplit(staxids,split=";"),first)),
           otu=qseqid,    # otu=sub(";?$",";",qseqid),
           otu.number=as.numeric(str_extract(otu,"(?<=(OTU|ASV)_)[0-9]+"))) %>%
    separate(taxonomy,into=ranklevels,sep="\\|",remove=FALSE) %>%
    arrange(otu.number,otu,evalue,staxid) %>%
    group_by(otu) %>%
    # filter(!duplicated(taxonomy)) %>%
    mutate(evalue.rank=dense_rank(evalue)) %>%
    select(otu,Phylum,Family,Species,evalue,staxid,evalue.rank,pident,length,everything()) %>%
    ungroup()
  if (!tax_table) {
    return(t)
  } else {
    t <- t %>%
      group_by(otu) %>%
      # mutate(n.ties=sum(dense_rank(evalue)==1),blast.data=paste0(Species," (eval=",evalue,",pid=",pident,")",collapse=";")) %>%
      filter(row_number()==1) %>%
      ungroup() %>%
      select(otu,evalue,pident,!!!ranklevels)
    return(t)
  }
}





#' Read in oligos file.
#'
#' Reads in oligos file, listing pertinent information
#'
#' Oligos files are formatted for use in mothur. We are still using this format, despite the fact that
#' we no longer use mothur in our pipeline.
#' @param oligo.file oligo file to be read. If oligo.file is a directory, all oligo files (*.oligos) will be read in.
#' @param remove.commented logical indicating whether or not to remove commented lines (default TRUE)
#' @return Returns a data frame containing oligo information
#' @author Ying Taur
#' @export
read.oligos <- function(oligo.file,remove.commented=TRUE) {
  if (!file.exists(oligo.file)) {
    stop("YTError: file/directory not found: ",oligo.file)
  }
  if (dir.exists(oligo.file)) {
    oligo.files <- list.files(oligo.file,pattern="\\.oligos$",recursive=TRUE,full.names=TRUE)
    if (length(oligo.files)==0) {
      stop("YTError: no oligo files found in dir: ",oligo.file)
    }
    out <- bind_rows(lapply(oligo.files,read.oligos,remove.commented=remove.commented))
    return(out)
  }

  d <- tibble(line=scan(oligo.file,what=character(),sep="\n",quiet=TRUE)) %>%
    mutate(line=sub("[\t ]+$","",line),
           row=1:n(),
           info=recode2(line,c("^(primer|forward)\t"="primer",
                               "^#?barcode\t"="barcode",
                               "^#"="comment"),regexp=TRUE,else.value="error"))
  if (any(d$info=="error")) {
    stop("YTError: Did not understand one of the lines in the oligos file!\nFile: ",oligo.file,"\nLine: ",d$line[d$info=="error"][1])
  }

  p <- d %>% filter(info=="primer") %>%
    mutate(primer=sub("^(primer|forward)\t","",line))
  primer <- p$primer[1]
  b <- d %>% filter(info=="barcode") %>%
    mutate(line0=line,
           fields=str_split(line,"\t"),
           n.fields=sapply(fields,length),
           sample=sapply(fields,last),
           barcode.commented=substr(line,1,1)=="#",
           barcode=sapply(fields,function(x) paste(x[c(-1,-length(x))],collapse="\t")))
  if (!(all(b$n.fields==3)|all(b$n.fields==4))) {
    stop("YTError: barcode line did not contain 3 or 4 fields!")
  }
  # b <- b %>% select(-fields,-n.fields)
  cmt <- d %>% filter(info=="comment")
  pool <- sub("\\.oligos$","",basename(oligo.file),ignore.case=TRUE)
  if (is.na(pool)) {
    stop("YTError: Could not extract pool name from file!")
  }
  n.primers <- nrow(p)
  two.golay.barcodes <- all(grepl("[ACGT]{12}\t[ACGT]{12}",b$barcode))
  one.454.barcode <- all(grepl("[ACGT]{5,7}",b$barcode))
  if (n.primers==2 & two.golay.barcodes) {
    platform <- "miseq"
  } else if (n.primers==1 & one.454.barcode) {
    platform <- "454"
  } else {
    stop("YTError: Not sure what platform!")
  }

  out <- data.frame(b,primer,oligo.file,pool,platform,comment=paste(cmt$line,collapse="\n"),stringsAsFactors=FALSE) %>%
    select(pool,sample,primer,barcode,oligo.file,platform,barcode.commented,comment,row,line=line0)
  if (remove.commented) {
    out <- out %>% filter(!barcode.commented)
  }
  return(out)
}



