# Old versions of yingtools2 functions, kept for reference only.
# This folder is excluded from the package build (.Rbuildignore), so none of this is loaded or exported.
# Moved here from R/deprecated.R on 2026-12-07. Some of this code may no longer run.



#' Compare objects
#'
#' Compare two objects (vector or data frame), and displays a summary of similarities and differences.
#'
#' @param x object (vector or data frame) to be compared
#' @param y object (vector or data frame) to be compared
#' @param by variable(s) to join by and compare (for data frames only)
#' @return displays a report of the comparison, and invisibly returns a table of comparison details.
#' @examples
#' library(tidyverse)
#' vec <- stringr::sentences[1:100]
#' compare(vec,vec)
#' compare(vec,rev(vec))
#' compare(vec,rep(vec,2))
#' compare(rep(vec,2),vec)
#' compare(vec,rep(vec[1:10],2))
#' compare(vec,sample(vec,size=200,replace=TRUE))
#' compare(vec[1:50],vec[51:100])
#'
#' m <- mtcars %>% rownames_to_column("car")
#' m2 <- bind_rows(m,m)
#' m3 <- bind_rows(m,m,m)
#' m.sort <- m %>% arrange(mpg)
#' m.single <- m; m.single[4,4] <- 200
#' m.col <- m; m.col$disp <- 101
#' m.top <- m %>% slice(1:25)
#' m.bottom <- m %>% slice(10:n())
#' m.extracol <- m %>% mutate(mpg2=mpg+1,hp2=hp*100)
#' compare(m,m)
#' compare(m,m,by="car")
#' compare(m,m2,by="car")
#' compare(m2,m3,by="car")
#' compare(m,m,by="cyl")
#' compare(m,m.sort,by="car")
#' compare(m,m.single,by="car")
#' compare(m,m.single)
#' compare(m,m.col,by="car")
#' compare(m,m.top,by="car")
#' compare(m.top,m.bottom,by="car")
compareOLD <- function(x,...) {
  UseMethod("compareOLD",x)
}


#' @rdname compare
compareOLD.default <- function(x,y) {
  if (is.atomic(x) && is.atomic(y)) {
    compareOLD.character(as.character(x),as.character(y))
  } else {
    stop("YTError: not sure how to compare these.")
  }
}




#' @rdname compare
compareOLD.character <- function(x,y) {
  #using deparse1(substitute) because as_label doesn't seem to work in UseMethod situations, for some reason.
  x.name <- deparse1(substitute(x))
  y.name <- deparse1(substitute(y))
  x.type <- format(pillar::new_pillar_type(x))
  y.type <- format(pillar::new_pillar_type(y))

  i <- compareOLD.info.character(x,y)
  cli_text("X ",
           col_cyan("<{x.name}>"),
           x.type,
           " vs. ",
           "Y ",
           col_cyan("<{y.name}>"),
           y.type)

  if (i$x.is_distinct) {
    cli_text("X is distinct ",style_italic(col_grey("(N={i$x.len})")))
  } else {
    cli_text("X is non-distinct ",style_italic(col_grey("(N={i$x.len}, {i$x.n_distinct} distinct)")))
  }
  if (i$y.is_distinct) {
    cli_text("Y is distinct ",style_italic(col_grey("(N={i$y.len})")))
  } else {
    cli_text("Y is non-distinct ",style_italic(col_grey("(N={i$y.len}, {i$y.n_distinct} distinct)")))
  }
  report.sets <- FALSE


  if (i$xy.is_identical) {
    cli_text("X and Y are identical")
  } else if (i$xy.is_identical_but_difforder) {
    cli_text("X and Y are identical, but in different order")
  } else if (i$xy.is_setequal) {
    if (!i$x.is_distinct && i$y.is_distinct) {
      cli_text("X and Y are equal sets, where X has duplicates")
    } else if (i$x.is_distinct && !i$y.is_distinct) {
      cli_text("X and Y are equal sets, where Y has duplicates")
    } else if (!i$x.is_distinct && !i$y.is_distinct) {
      cli_text("X and Y are equal sets, but with different freqs")
    } else {
      cli_text("?????")
    }
  } else if (i$x.is_subset_of.y) {
    # cli_text("X is a subset of Y ",style_italic(col_grey("({x.ndistinct} out of {y.ndistinct})")))
    cli_text("X is a subset of Y")
    report.sets <- TRUE
  } else if (i$y.is_subset_of.x) {
    # cli_text("Y is a subset of X ",style_italic(col_grey("({y.ndistinct} out of {x.ndistinct})")))
    cli_text("Y is a subset of X")
    report.sets <- TRUE
  } else if (i$xy.has_nooverlap) {
    cli_text("X and Y do not overlap")
    report.sets <- TRUE
  } else {
    cli_text("X and Y partially overlap")
    report.sets <- TRUE
  }
  if (report.sets) {
    header <- c("X and Y",
                "X only",
                "Y only") %>% pillar::align()
    items <- list(x.and.y,x.not.y,y.not.x)
    show <- items %>% map_lgl(~length(.x)>0)
    counts <- items %>% map_int(length) %>% str_c("[",.,"]") %>%
      col_grey() %>% pillar::align()
    body <- items %>% map_chr(pillar:::format_glimpse_1)
    report <- str_c(header,counts,body,sep=" ") %>% ansi_strtrim()
    cat_line(report[show])
  }

  invisible(info)
}



#' @rdname compareOLD
compareOLD.data.frame <- function(x,y,by=NULL) {
  x.name <- deparse1(substitute(x))
  y.name <- deparse1(substitute(y))
  x.type <- format(pillar::new_pillar_type(x))
  y.type <- format(pillar::new_pillar_type(y))
  cli_text("X ",
           col_cyan("<{x.name}>"),
           x.type,
           " vs. ",
           "Y ",
           col_cyan("<{y.name}>"),
           y.type)
  # message(str_glue("X <{x.name}> vs. Y <{y.name}>"))

  xy.cols <- intersect(names(x),names(y))
  x.cols <- setdiff(names(x),names(y))
  y.cols <- setdiff(names(y),names(x))
  if (is.null(by)) {
    by <- xy.cols
  }
  by.x <- (names(by) %||% by) %>% if_else(.=="",by,.) %>% unname()  # similar to coalesce; if names(by) is NULL, then =by.
  by.y <- unname(by)
  # are by vars distinct?
  x.is.distinct <- x %>% is.distinct(!!!syms(by.x))
  y.is.distinct <- y %>% is.distinct(!!!syms(by.y))

  if (setequal(by.x,names(x))) {
    by.x.label <- str_glue("all {length(by.x)} vars")
  } else {
    by.x.label <- paste(by.x,collapse=",")
  }
  if (setequal(by.y,names(y))) {
    by.y.label <- str_glue("all {length(by.y)} vars")
  } else {
    by.y.label <- paste(by.y,collapse=",")
  }
  cli_text("-X: {pretty_number(nrow(x))} rows ({ifelse(x.is.distinct,'distinct','not distinct')} across {by.x.label})")
  cli_text("-Y: {pretty_number(nrow(y))} rows ({ifelse(y.is.distinct,'distinct','not distinct')} across {by.y.label})")
  # cols
  column.report <- "Columns: "
  if (length(x.cols)==0 && length(y.cols)==0) {
    column.report <- c(column.report, str_glue("-X and Y have same {length(xy.cols)} columns"))
  } else {
    if (length(x.cols)>0) {
      column.report <- c(column.report, str_glue("-X has {length(x.cols)} cols not in Y: {paste(x.cols,collapse=', ')}"))
    }
    if (length(y.cols)>0) {
      column.report <- c(column.report, str_glue("-Y has {length(y.cols)} cols not in X: {paste(y.cols,collapse=', ')}"))
    }
  }
  # message(paste(column.report,collapse="\n"))
  cat_line(column.report)


  if (length(by)==0) {
    cli_text("-No cols to compare.")
    return(invisible(NULL))
  }
  #compare x and y
  different.by <- by.x!=by.y
  if (any(different.by)) {
    #rename vars such that by.x==by.y
    old.x <- by.x[different.by]
    old.y <- by.y[different.by]
    new.xy <- paste(old.x,old.y,sep="___")
    x <- x %>% rename(!!!(set_names(syms(old.x),new.xy)))
    y <- y %>% rename(!!!(set_names(syms(old.y),new.xy)))
    by.x <- ifelse(different.by,new.xy,by.x)
    by.y <- ifelse(different.by,new.xy,by.y)
    if (!all(by.x==by.y)) {
      stop("YTError: by.x and by.y are different!")
    }
  }
  x.byvals <- x %>% transmute(x.vals=paste(!!!syms(by.x),sep="__")) %>% pull(x.vals)
  y.byvals <- y %>% transmute(y.vals=paste(!!!syms(by.y),sep="__")) %>% pull(y.vals)
  byvals.setequal <- setequal(x.byvals,y.byvals)
  byvals.xnoty <- setdiff(x.byvals,y.byvals)
  byvals.ynotx <- setdiff(y.byvals,x.byvals)
  byvals.y.subsetof.x <- length(byvals.xnoty)>0 && length(byvals.ynotx)==0
  byvals.x.subsetof.y <- length(byvals.ynotx)>0 && length(byvals.xnoty)==0
  byvals.samelength <- length(x.byvals)==length(y.byvals)
  byvals.identical.diff.order <- byvals.samelength && byvals.setequal && all(sort(x.byvals)==sort(y.byvals))
  byvals.identical <- byvals.samelength && byvals.setequal && all(x.byvals==y.byvals)
  byvals.relationship <- str_glue("{if_else(x.is.distinct,'1','many')}-to-{if_else(y.is.distinct,'1','many')}")

  cli_text("Joining:")
  if (byvals.setequal) {
    cli_text("-X and Y join completely, {byvals.relationship}")
  } else if (byvals.y.subsetof.x) {
    cli_text("-Y is a subset of X, {byvals.relationship}")
  } else if (byvals.x.subsetof.y) {
    cli_text("-X is a subset of Y, {byvals.relationship}")
  } else {
    cli_text("-X and Y partially overlap, {byvals.relationship}")
  }
  # recalculate in case of weirdness with col names
  compare.vars <- intersect(names(x),names(y))
  # add _x and _y to ends
  names(x) <- paste0(names(x),"_x")
  names(y) <- paste0(names(y),"_y")
  by.x <- paste0(by.x,"_x")
  by.y <- paste0(by.y,"_y")
  compare.x <- paste0(compare.vars,"_x")
  compare.y <- paste0(compare.vars,"_y")
  by <- set_names(by.y,by.x)
  if (length(intersect(names(x),names(y)))>0) {
    #should never happen
    stop("YTError: there's still name overlap after renaming!")
  }
  all <- full_join(x,y,by=by,keep=TRUE) %>%
    mutate(.status=case_when(
      !is.na(!!sym(by.x[1])) & !is.na(!!sym(by.y[1])) ~ "both X and Y rows",
      !is.na(!!sym(by.x[1])) & is.na(!!sym(by.y[1])) ~ "X only rows",
      is.na(!!sym(by.x[1])) & !is.na(!!sym(by.y[1])) ~ "Y only rows"
    ))
  diff <- map2(compare.x,compare.y,~{
    xx <- all[[.x]]
    yy <- all[[.y]]
    !is.same(xx,yy)
  }) %>% setNames(compare.vars) %>% as_tibble()
  alldiff <- all %>% select(.status) %>% cbind(diff)
  alldiff.summary <- alldiff %>%
    group_by(.status) %>%
    summarize(n.rows=n(),
              across(all_of(compare.vars),.fns = ~{
                diffcount <- sum(.x,na.rm=TRUE)
                ifelse(diffcount>0,diffcount,NA_integer_)
                # pct <- diffcount/n.rows
                # ifelse(pct>0,pct,NA_integer_)
              }),.groups="drop") %>%
    mutate(n.diffs=coalesce_values(!!!syms(compare.vars),omit.na=TRUE))

  alldiffs <- alldiff.summary %>% filter(.status=="both X and Y rows") %>% pull(n.diffs)
  n.compared.rows <- alldiff.summary %>% filter(.status=="both X and Y rows") %>% pull(n.rows)
  if (is.na(alldiffs)) {
    cli_text("-no mismatches")
  } else {
    cli_text("-mismatched values in col(s): {alldiffs}")
  }
  invisible(all)
}


#' Compare info
#'
#' Internal function for `compare()`.
#' @param x first object
#' @param y second object
#' @return list of values
compareOLD.info <- function(x,...) {
  UseMethod("compare.info",x)
}


#' @rdname compare.info
compareOLD.info.default <- function(x,y) {
  if (is.atomic(x) && is.atomic(y)) {
    compare.info.character(as.character(x),as.character(y))
  } else {
    stop("YTError: not sure how to compare these.")
  }
}









#' @rdname compare.info
compareOLD.info.character <- function(x,y) {
  i.vec <- compare_vector_info(x,y)
  i.set <- compare_set_info(x,y)
  i <- c(i.vec,i.set)
  return(i)
}


# set comparisons
compareOLD_set_info <- function(x,y) {
  xy.setdiff <- setdiff(x,y)
  xy.setdiff_len <- length(xy.setdiff)
  yx.setdiff <- setdiff(y,x)
  yx.setdiff_len <- length(yx.setdiff)
  xy.intersect <- intersect(x,y)
  xy.intersect_len <- length(xy.intersect)
  xy.is_setequal <- setequal(x,y)  #length(xy.setdiff)==0 && length(yx.setdiff)==0
  x.is_subset_of.y <- xy.setdiff_len==0 && yx.setdiff_len>0
  y.is_subset_of.x <- yx.setdiff_len==0 && xy.setdiff_len>0
  xy.has_nooverlap <- xy.intersect_len==0
  i <- list(
    xy.setdiff = xy.setdiff,
    xy.setdiff_len = xy.setdiff_len,
    yx.setdiff = yx.setdiff,
    yx.setdiff_len = yx.setdiff_len,
    xy.intersect = xy.intersect,
    xy.intersect_len = xy.intersect_len,
    xy.is_setequal = xy.is_setequal,
    x.is_subset_of.y = x.is_subset_of.y,
    y.is_subset_of.x = y.is_subset_of.x,
    xy.has_nooverlap = xy.has_nooverlap
  )
  return(i)
}

# regular vector compares
compareOLD_vector_info <- function(x,y) {
  x.len <- length(x)
  y.len <- length(y)
  x.n_distinct <- n_distinct(x)
  y.n_distinct <- n_distinct(y)
  x.is_distinct <- x.len==x.n_distinct
  y.is_distinct <- y.len==y.n_distinct
  xy.is_samelength <- x.len==y.len
  xy.is_identical <- xy.is_samelength && all.same(x,y)
  xy.is_identical_but_difforder <- xy.is_samelength && all.same(sort(x),sort(y))
  i <- list(
    x.len = x.len,
    y.len = y.len,
    x.n_distinct = x.n_distinct,
    y.n_distinct = y.n_distinct,
    x.is_distinct = x.is_distinct,
    y.is_distinct = y.is_distinct,
    xy.is_samelength = xy.is_samelength,
    xy.is_identical = xy.is_identical,
    xy.is_identical_but_difforder = xy.is_identical_but_difforder
  )
  return(i)
}



OLD.compare.character.OLD <- function(x,y) {
  #using deparse1(substitute) because as_label doesn't seem to work in UseMethod situations, for some reason.
  x.name <- deparse1(substitute(x))
  y.name <- deparse1(substitute(y))
  x.type <- format(pillar::new_pillar_type(x))
  y.type <- format(pillar::new_pillar_type(y))

  # are.equal <- function(v1,v2) {
  #   same <- (v1 == v2) | (is.na(v1) & is.na(v2))
  #   same[is.na(same)] <- FALSE
  #   return(same)
  # }

  x.length <- length(x)
  y.length <- length(y)
  x.ndistinct <- n_distinct(x)
  y.ndistinct <- n_distinct(y)
  x.is.distinct <- x.length==x.ndistinct
  y.is.distinct <- y.length==y.ndistinct
  xy.samelength <- x.length==y.length
  xy.identical <- xy.samelength && all.same(x,y)
  xy.identical.difforder <- xy.samelength && all.same(sort(x),sort(y))
  x.not.y <- setdiff(x,y)
  y.not.x <- setdiff(y,x)
  x.and.y <- intersect(x,y)
  setequal.xy <- length(x.not.y)==0 && length(y.not.x)==0
  x.subsetof.y <-length(x.not.y)==0 && length(y.not.x)>0
  y.subsetof.x <-length(y.not.x)==0 && length(x.not.y)>0
  xy.nooverlap <- length(x.and.y)==0

  cli_text("X ",
           col_cyan("<{x.name}>"),
           x.type,
           " vs. ",
           "Y ",
           col_cyan("<{y.name}>"),
           y.type)

  if (x.is.distinct) {
    cli_text("X is distinct ",style_italic(col_grey("(N={x.length})")))
  } else {
    cli_text("X is non-distinct ",style_italic(col_grey("(N={x.length}, {x.ndistinct} distinct)")))
  }
  if (y.is.distinct) {
    cli_text("Y is distinct ",style_italic(col_grey("(N={y.length})")))
  } else {
    cli_text("Y is non-distinct ",style_italic(col_grey("(N={y.length}, {y.ndistinct} distinct)")))
  }

  report.sets <- FALSE

  if (xy.identical) {
    cli_text("X and Y are identical")
  } else if (xy.identical.difforder) {
    cli_text("X and Y are identical, but in different order")
  } else if (setequal.xy) {
    if (!x.is.distinct && y.is.distinct) {
      cli_text("X and Y are equal sets, where X has duplicates")
    } else if (x.is.distinct && !y.is.distinct) {
      cli_text("X and Y are equal sets, where Y has duplicates")
    } else if (!x.is.distinct && !y.is.distinct) {
      cli_text("X and Y are equal sets, but with different freqs")
    } else {
      cli_text("?????")
    }
  } else if (x.subsetof.y) {
    # cli_text("X is a subset of Y ",style_italic(col_grey("({x.ndistinct} out of {y.ndistinct})")))
    cli_text("X is a subset of Y")
    report.sets <- TRUE
  } else if (y.subsetof.x) {
    # cli_text("Y is a subset of X ",style_italic(col_grey("({y.ndistinct} out of {x.ndistinct})")))
    cli_text("Y is a subset of X")
    report.sets <- TRUE
  } else if (xy.nooverlap) {
    cli_text("X and Y do not overlap")
    report.sets <- TRUE
  } else {
    # cli_text(str_glue("X and Y partially overlap: {length(x.not.y)} values both X and Y, {length(y.not.x)} values in Y only, {length(x.and.y)} values in X only"))
    cli_text("X and Y partially overlap")
    report.sets <- TRUE
  }
  if (report.sets) {
    header <- c("X and Y",
                "X only",
                "Y only") %>% pillar::align()
    items <- list(x.and.y,x.not.y,y.not.x)
    show <- items %>% map_lgl(~length(.x)>0)
    counts <- items %>% map_int(length) %>% str_c("[",.,"]") %>%
      col_grey() %>% pillar::align()
    body <- items %>% map_chr(pillar:::format_glimpse_1)
    report <- str_c(header,counts,body,sep=" ") %>% ansi_strtrim()
    cat_line(report[show])
  }

  tbl <- list(x.and.y=x.and.y,
              x.only=x.not.y,
              y.only=y.not.x)

  invisible(tbl)
}


#' Ying's DT view
#'
#' Use to peruse a data frame within RStudio. Utilizes `DT` package.
#'
#' If data frame is grouped (i.e. `group_by` in dplyr), the rows will be sorted and shaded by group.
#'
#' @param data dataframe to be viewed.
#' @param fontsize numeric controlling font size in the table, measured in px. Default is 11.
#' @param maxchars max number of characters before adding an ellipsis `...`. Default is 250.
#' @param whiteSpace CSS property sets how white space inside an element is handled. Default is "pre-wrap".
#' @param pageLength number of rows to display per page (Default `Inf`, show all rows)
#' @param maxrows numeric controlling max number of rows to display. The purpose is to prevent `DT` from handling excessively large data frames. Default is 1000.
#' @param rownames whether or not to show row names (passed directly to [DT::datatable()]).
#' @param class the CSS class(es) of the table (passed directly to [DT::datatable()]).
#' @param escape whether to escape HTML entities in the table (passed directly to [DT::datatable()]).
#'
#' @return A javascript-style datatable, which displays in the Rstudio viewer.
#' @examples
#' library(dplyr)
#' mtcars %>% dt()
#' mtcars %>% group_by(cyl) %>% dt()
#' @author Ying Taur
dt.OLD <- function(data,fontsize=14,pageLength=Inf,maxchars=250,maxrows=500,rownames=FALSE,escape=FALSE,class="compact cell-border stripe",whiteSpace="pre-wrap") {
  requireNamespace(c("DT","forcats"),quietly=TRUE)
  if (is_vector(data)) {
    data <- tibble(data=data)
  }
  fontsize <- paste0(fontsize,"px")
  n.cols <- ncol(data)
  index_col <- n.cols + rownames

  pal <- c("white","seashell","aliceblue")
  indices <- seq_along(pal)
  clrs.rgb <- paste0("rgb(",apply(col2rgb(pal),2,function(x) paste(x,collapse=",")),")")
  data$index_ <- data %>% group_indices() %>% factor() %>% forcats::fct_inorder() %>% as.numeric()
  data <- data %>% arrange(index_) %>%
    mutate(index_=((index_-1) %% length(pal)) + 1) %>%
    select(!!!groups(.),-index_,everything()) %>% ungroup()
  add <- function(l,...) {
    if (is.list(l)) {
      c(l,list(...))
    } else {
      c(l,...)
    }
  }
  plugins <- c()
  options <- list()
  columnDefs <- list()
  ## ellipsis
  plugins <- add(plugins,"ellipsis")
  columnDefs <- add(columnDefs,list(
    targets = 1:n.cols,
    render = DT::JS("$.fn.dataTable.render.ellipsis( ",maxchars," ,true, true)")
  ))
  ## header font size
  options <- add(options,initComplete=DT::JS(paste0("function(settings, json) {$(this.api().table().header()).css({'font-size':'",fontsize,"'});}")))
  options <- add(options,searchHighlight=TRUE)
  options <- add(options,paging=!is.infinite(pageLength),
                 pageLength=pmin(pageLength,maxrows))
  ## make index invisible
  columnDefs <- add(columnDefs,list(
    targets = index_col,
    visible = FALSE
  ))
  options <- add(options,columnDefs=columnDefs)
  output <- data %>%
    filter(row_number()<=maxrows) %>%
    # mutate(across(where(is.character),~str_replace_all(.,c("<"="&lt",">"="&gt","&"="&amp","\""="&quot","'"="&#39")))) %>%
    DT::datatable(plugins=plugins,class=class,options=options,escape=escape,rownames=rownames) %>%
    DT::formatStyle(0:length(data),fontSize=fontsize,lineHeight="95%",whiteSpace=whiteSpace)
  if (nrow(data)>0) {
    output <- output %>%
      DT::formatStyle("index_",target="row",backgroundColor=DT::styleEqual(indices,clrs.rgb))
  }
  return(output)
}


#' Locate, Extract, and Replace Multiple Substrings
#'
#' A set of modified functions for searching and replacing using regular expressions.
#' `str_locate_all_df()` locates position of regex hits,
#' `str_find_overlaps_df()` finds overlapping start/end times and deals with them.
#' `str_sub_all_df()` extracts the hits,
#' `str_sub_all_replace_df()` replaces new text.
#' These use some functions used for conversion or manipulation:
#' `str_locs2df()` converts location data (list of matrices, output of [stringr::str_locate_all()]) to data frame.
#' `str_df2locs()` converts data frame to location data.
#' `str_df2strlist()` converts a column in data frame to character list (output of [stringi::stri_sub_all()]).
#' `str_df2irange()` converts data frame to `IRanges` list.
#' `str_irange2df()` converts `IRanges` list to data frame.
#' `str_find_gaps_df()` returns the data frame representing all gaps.
#'
#' The functions are meant to make manipulations easier, by storing results in a data frame rather than list of matrices, etc.
#' `str_locate_all_df()` is equivalent to [stringr::str_locate_all()]
#' `str_sub_all_df()` is equivalent to [stringi::stri_sub_all()]
#' `str_sub_all_replace_df()` is equivalent to [stringi::stri_sub_all_replace()]
#'
#' @param string character vector to be searched/replaced
#' @param ... regular expression patterns to be searched.
#' Can alternatively supply locations... list of matrices, corresponding to output from [stringr::str_locate_all()].
#' Can be named, which will keep in a column (callled `group`) in data frame output.
#' @param df data frame containing location, plus/minus additional output.
#' Should contain columns: `i`, `start`, `end`, `group`, and may contain `var` and `newvar`.
#' @param var name of new column name to be added to `df` representing extracted substrings. Default is `"var"`.
#' @param newvar name of existing column name in `df` to be used as replacement. Default is `"newvar"`.
#' @param pad number of characters to pad each range by. Default is `0`
#' @examples
#' library(tidyverse)
#' text <- stringr::sentences[1:6]
#' re1 <- "birch|smooth|chicken"
#' re2 <- "lemons|punch"
#' re3 <- "the|mon|moo"
#' df <- str_locate_all_df(text,g1=re1,g2=re2,g3=re3) %>%
#'   str_find_overlaps_df(group_fun=~paste(.x,collapse="+")) %>%
#'   str_sub_all_df(text) %>%
#'   mutate(newvar=paste0("[##(",group,")",var,"##]"))
#' newtext <- str_sub_all_replace_df(text,df)
#' newtext
#' @rdname str_locate_all_df
str_locate_all_df <- function(string, ..., group_var="group",ignore_case=TRUE) {
  args <- list(...)
  n.args <- length(args)
  defaultnames <- paste0("group",seq_along(args))
  groupnames <- names(args) %||% defaultnames %>% na_if("") %>% coalesce(defaultnames)

  if (anyDuplicated(groupnames)) {
    cli::cli_abort("YTError: duplicate argument detected")
  }
  df <- map2(args,groupnames,function(x,name) {
    # check if arg is pattern or locs (list of matrices)
    if (is.character(x)) {
      locs <- str_locate_all(string,regex(x,ignore_case=ignore_case))
    } else if (is.list(x) && length(x)==length(string)) {
      locs <- x
    } else {
      cli::cli_abort("YTError: argument should be pattern or list(matrix)")
    }
    str_locs2df(locs) %>% mutate(!!group_var:=name)
  }) %>% list_rbind() %>% arrange(i,start)
  return(df)
}
#' @rdname str_locate_all_df
str_find_overlaps_df <- function(df,group_fun=NULL) {
  grouped_df <- df %>% group_by_time(start,end,i) %>%
    mutate(overlapping=n()>1 & n_distinct(group)>1)
  # do less if there is no overlap
  if (all(!grouped_df$overlapping)) {
    if (is.null(group_fun)) {
      df_final <- df %>% mutate(group=as.list(group))
    } else {
      df_final <- df
    }
    return(df_final)
  }
  df_single <- grouped_df %>% ungroup() %>%
    filter(!overlapping) %>%
    select(-index_,-overlapping)
  df_overlap <- grouped_df %>% filter(overlapping) %>%
    group_split() %>%
    map(function(data) {
      ir <- IRanges::IRanges(start=data$start,end=data$end)
      dj <- IRanges::disjoin(ir, with.revmap=TRUE)
      rm <- S4Vectors::mcols(dj)$revmap
      tibble(start=IRanges::start(dj),
             end=IRanges::end(dj),
             group=map(rm,~data$group[.x])) %>%
        mutate(i=data$i[1])
    }) %>% list_rbind()

  if (is.null(group_fun)) {
    df_single <- df_single %>% mutate(group=as.list(group))
  } else {
    df_overlap <- df_overlap %>%
      mutate(group=map_chr(group,group_fun))
  }
  df_final <- bind_rows(df_single,df_overlap) %>% arrange(i,start)
  return(df_final)
}
#' @rdname str_locate_all_df
str_sub_all_df <- function(df,string,var="var") {
  locs <- str_df2locs(df,string)
  hits <- stringi::stri_sub_all(string,locs)
  ord <- order(df$i,df$start)
  hits_vec <- list_c(hits)
  df[[var]] <- NA_character_
  df[[var]][ord] <- hits_vec
  return(df)
}
#' @rdname str_locate_all_df
str_sub_all_replace_df <- function(string,df,newvar="newvar") {
  locs <- str_df2locs(df,string)
  replace <- str_df2strlist(df,newvar,string)
  new <- stringi::stri_sub_all_replace(string,locs,replacement=replace)
  return(new)
}
#' @rdname str_locate_all_df
str_locs2df <- function(locs) {
  # this is faster than: locs %>% imap(~tibble(i=.y,start=.x[,1],end=.x[,2])) %>% list_rbind()
  index <- imap(unname(locs),~{rep_len(.y,length.out=nrow(.x))}) %>% list_c()
  stack <- do.call(rbind,locs)
  cbind(i=index,stack) %>% as_tibble()
}
#' @rdname str_locate_all_df
str_df2locs <- function(df,string) {
  df <- df %>% arrange(i,start)
  len <- length(string)
  locs <- replicate(len,matrix(integer(0),ncol=2,dimnames = list(NULL, c("start", "end"))))
  locs_from_df <- df %>% group_by(i) %>%
    group_split() %>%
    map(~{
      cbind(start=.x$start,end=.x$end)
    })
  ii <- df$i %>% unique()
  locs[ii] <- locs_from_df
  return(locs)
}
#' @rdname str_locate_all_df
str_df2strlist <- function(df,newvar="newvar",string) {
  df <- df %>% arrange(i,start)
  len <- length(string)

  ii <- df$i %>% unique()
  strfromdf <- split(df[[newvar]],df$i) %>% unname()
  newstrlist <- replicate(len,character(0))
  newstrlist[ii] <- strfromdf
  return(newstrlist)
}
#' @rdname str_locate_all_df
str_df2irange <- function(df,string) {
  n <- length(string)
  # tic("backbone")
  nil <- replicate(n,integer(0))
  ir_start <- df$start %>% split(df$i)
  ir_end <- df$end %>% split(df$i)
  ii <- df$i %>% unique()
  ir_start_all <- nil
  ir_end_all <- nil
  ir_start_all[ii] <- ir_start
  ir_end_all[ii] <- ir_end
  IRanges::IRangesList(start=ir_start_all,end=ir_end_all)
}
#' @rdname str_locate_all_df
str_irange2df <- function(irange) {
  df_start <- IRanges::start(irange)
  df_end <- IRanges::end(irange)
  df_n <- df_start %>% map_int(length)
  ii <- df_n %>% imap(~rep_len(.y,.x)) %>% list_c()
  tibble(i=ii,start=unlist(df_start),end=unlist(df_end))
}
#' @rdname str_locate_all_df
str_find_gaps_df <- function(df,string,pad=0) {
  str_len <- str_length(string)
  ir_hits <- df %>% str_df2irange(string)
  ir_inverted <- IRanges::gaps(ir_hits+pad,start=1,end=str_len)
  df_inverted <- str_irange2df(ir_inverted) %>%
    mutate(max=str_len[i],
           group=case_when(
             start==1 & end==max ~ "gap_all",
             start==1 & end!=max ~ "gap_start",
             start!=1 & end==max ~ "gap_end",
             start!=1 & end!=max ~ "gap_middle"
           )) %>% select(-max)
  return(df_inverted)
}



#' Highlight Text Using Regex
#'
#' Search a text vector and highlight the hits with HTML color.
#'
#' Note that overlapping regex hits will be colored by mixing the assigned colors together.
#' @param text the character vector to be searched.
#' @param ... regular expression patterns to be searched.
#' Can also supply list(matrix) of locations (output from [stringr::str_locate_all()])
#' Arguments can be named, in order to specify color.
#' If unnamed, default colors are supplied.
#' @param ignore_case Whether or not to ignore case. Default is `TRUE`
#' @param color_fun Function (purrr-style) that modifies pattern hits. Takes text and color as arguments.
#' Default is `~str_c("<b><font color=\"",.y,"\">",.x,"</font></b>")`.
#' @param gap_nchars Optional integer, truncate text around regex hits, by specified number of characters.
#' Default is `Inf` (no truncation).
#' @param return_df Optional, if `TRUE`, will return the data frame, rather than the replaced text.
#'
#' @return
#' Modified form of `text`, with all regex hits replaced.
#'
#' @examples
#' highlight_grep(sentences[1:3],"red"="the","blue"="background|planks","green"="depth|back|sheet")
highlight_grep.OLD <- function(text, ... ,
                               ignore_case=TRUE,
                               color_fun= ~str_c("<b><font color=\"",.y,"\">",.x,"</font></b>"),
                               gap_nchars=Inf,
                               return_df=FALSE) {
  requireNamespace("IRanges",quietly=TRUE)
  args <- list(...)
  color_fun <- as_mapper(color_fun)
  ellipsis <- "..."
  ellipsis_nchar <- str_length(ellipsis)
  ellipsis_fun <- function(text) {
    return(ellipsis)
  }
  mixcolorvec <- function(colors) {
    if (length(colors)==1) {return(colors)}
    rgbcolors <- col2rgb(colors)
    mix <- apply(rgbcolors,1,mean) / 255
    rlang::inject(rgb(!!!mix))
  }
  name2hex <- function(color) {
    rgb <- col2rgb(color)
    rgb(t(rgb), maxColorValue = 255)
  }
  # determine color ids
  n.patterns <- length(args)
  default.colors <- gg.colors(n.patterns)
  colors <- names(args) %||% default.colors %>% na_if("") %>% coalesce(default.colors) %>% map_chr(name2hex)
  names(args) <- colors
  # args <- args %>% map(~{regex(.x,ignore_case=ignore_case)})
  df <- rlang::inject(str_locate_all_df(text,!!!args,ignore_case=ignore_case))
  df_mixed <- df %>%
    str_find_overlaps_df(group_fun=mixcolorvec) %>%
    mutate(status="color")
  if (is.finite(gap_nchars)) {
    df_gaps <- str_find_gaps_df(df_mixed,text,pad=gap_nchars) %>%
      filter(end-start+1 >= ellipsis_nchar,
             # no gap_middle
             group %in% c("gap_start",
                          "gap_middle",
                          "gap_end","gap_all")) %>%
      mutate(status=group)
    df_all <- bind_rows(df_mixed,df_gaps) %>% arrange(i,start)
  } else {
    df_all <- df_mixed
  }
  df_replace <- df_all %>%
    str_sub_all_df(text) %>%
    mutate(newvar=pmap_chr(list(group,status,var),function(clr,sts,txt) {
      if (sts=="color") {
        new <- color_fun(txt,clr)
      } else {
        new <- ellipsis_fun(txt)
      }
      return(new)
    }))

  if (return_df) {
    return(df_replace)
  }
  newtext <- str_sub_all_replace_df(text,df_replace)
  return(newtext)
}




#' Regular Expression Widget
#'
#' A shiny widget designed to explore and design regular expressions.
#'
#' @param vec Character vector to be searched.
#' @param ... Optional arguments consisting of regex patterns to start with.
#' @param n_fields Number of regex fields to use. Default is 3.
#' @param ignore_case Whether or not to ignore case when searching. Default is `TRUE`.
#' @param condense_linebreaks Whether or not to convert line breaks into `\U00B6` character. Default is `TRUE`
#' @param fontsize Font size in px. Default is 14.
#' @param table_height Height of each table, in inches. Default is `3`. Can specify other units as character (e.g. `"250px"`)
#' @examples
#' \dontrun{
#' regex.widget(sentences[1:10],"the","background|planks","depth|back|sheet")
#' }
regex.widget.OLD <- function(vec, ... , n_fields=3,ignore_case=TRUE,condense_linebreaks=TRUE,fontsize=14,table_height=3) {
  args <- quos(..., .named=TRUE) %>% map(rlang::eval_tidy)
  # vec <- sentences[1:10];args=list("red"="the","blue"="background|planks","green"="depth|back|sheet"); table_height=3; fontsize=14;port=4567;n_fields=5;ignore_case=TRUE
  if (is.numeric(fontsize)) {
    fontsize <- paste0(fontsize,"px")
  }
  if (is.numeric(table_height)) {
    table_height <- paste0(table_height,"in")
  }
  total_fields <- pmax(n_fields,length(args)) # total number of regex fields
  n_extra_fields <- total_fields - length(args)
  field_letters <- LETTERS[1:total_fields] # A, B, C, D, ...
  # field_letters <- paste0("<b><font color=\"red\">",field_letters,"</font></b>")
  field_ids <- paste0("regex",field_letters) # regexA, regexB, regexC, regexD, ...
  field_patterns <- c(unname(args),rep("",length.out=n_extra_fields)) %>% setNames(field_ids) # starting field values
  field_colors <- gg.colors(total_fields) %>% setNames(field_ids)
  field_lbls <- paste("Regex",field_letters) # Regex A, Regex B, Regex C, Regex D
  field_letters_color <- paste0("<b><font color=\"",field_colors,"\">", field_letters, "</font></b>")
  if (!is.atomic(vec)) {
    stop("YTError: vec is not an atomic vector!")
  }
  vec <- vec[!is.na(vec)]
  # static combinations of regexes (list of named boolean vectors)
  # list(c(regexA=TRUE), c(regexA=TRUE,regexB=FALSE), c(regexD=TRUE,regexB=FALSE,regexC=FALSE), ...)
  regex_combos <- 1:total_fields %>%
    map(~c(TRUE,FALSE,NA)) %>%
    setNames(field_ids) %>%
    do.call(expand_grid,.) %>%
    as.list() %>%
    list_transpose() %>%
    # map(~{.x[!is.na(.x)]}) %>% # remove NA
    # map(~{.x[order(.x,decreasing=TRUE)]}) %>% # put TRUE first, then false
    {.[map_lgl(.,~all(is.na(.x)) | sum(.x,na.rm=TRUE)>0)]} %>% # at least one TRUE OR all
    {.[order(map_int(.,~sum(!is.na(.x))),-map_int(.,~(sum(.x,na.rm=TRUE))))]} # sort by nfields,
  # static labels for combos
  # A, B, C, D, A & B, A & C,
  combolabels <- regex_combos %>%
    map(~{.x[!is.na(.x)]}) %>% # remove NA
    map(~{.x[order(.x,decreasing=TRUE)]}) %>% # put TRUE first, then false
    map_chr(~{
      if (length(.x)==0) {
        return("All")
      }
      letters <- field_letters[match(names(.x),field_ids)]
      # letters <- field_letters_color[match(names(.x),field_ids)]
      sign <- ifelse(.x,"","!")
      paste0(sign,letters,collapse=" & ")
    })
  # static ids all combos: combo1, combo2, ...
  comboids <- paste0("combo",seq_along(regex_combos)) %>% setNames(combolabels)
  names(regex_combos) <- comboids
  # get default combo to start with
  nonempty_fields <- field_patterns[field_patterns!=""] %>% names()
  if (length(nonempty_fields)==0) {
    initial_selected_combos <- comboids["all"]
  } else {
    initial_selected_combos <- nonempty_fields %>%
      map_chr(function(field) {
        usethisone <- map_lgl(regex_combos,function(combo) {
          target <- field==names(combo)
          combo[target] & all(is.na(combo[!target]))
        }) %>% which()
        names(regex_combos)[usethisone]
      })
  }
  replace_linebreak_symbol <- function(text) {
    str_replace_all(text,"\r?\n","\U00B6")
  }
  app <- shinyApp(ui=fluidPage(
    #### UI controls ####
    tagList(
      fluidRow(
        column(7,div(uiOutput("regexes"),style="font-size:80%")),
        column(5,checkboxInput("grouphits","Trim text",FALSE),
               numericInput("padding",label="Padding",value=1,min=0,max=10,step=1),
               actionButton("go","Run"),
               selectizeInput("select",label="Show combos:",choices=comboids,selected=initial_selected_combos,multiple=TRUE))
      ),
      div(uiOutput("outtables"),style="font-size:100%")
    )
  ),server=function(input, output, session) {
    #### server function ####
    # render regex text fields
    output$regexes <- renderUI({
      pmap(list(field_ids,field_patterns,field_lbls,field_colors),
           function(id,pattern,lbl,color) {
             div(textInput(inputId=id,label=lbl,value=pattern,width="100%"),
                 style=paste0("color:",color))
           })
    })
    # single detect: list of reactive str_detect-vector for a single regex (depends on input$regexA,...)
    # named: regexA
    # proceed only if pattern!=""
    regex_detect_single <- field_ids %>%
      map(~{
        reactive({
          req(input[[.x]]!="")
          pat <- req(input[[.x]])
          str_locate_all(vec,pat)
        })
      }) %>% setNames(field_ids)
    # combo detect: for each combo: list of reactive str_detect-vectors for all regex combos (depends on regex_detect_single[]())
    # these are triggered by changes in regex_detect_single components
    combotables <- regex_combos %>%
      map(~{.x[!is.na(.x)]}) %>% # remove NA
      # map(~{.x[order(.x,decreasing=TRUE)]}) %>% # put TRUE first, then false
      imap(function(combo,id) {
        reactive({
          # list of component regex locs
          locs <- combo %>%
            imap(function(bool,var) {
              req(regex_detect_single[[var]]())
            })
          if (length(combo)==0) { # "all"
            keep <- rep_along(vec,TRUE)
          } else {
            keep <- map2(locs,combo,
                         function(loc,bool) {
                           detect <- map_int(loc,nrow)>0
                           if (bool) {detect}
                           else {!detect}
                         }) %>% pmap_lgl(all)
          }
          subtext <- vec[keep]
          sublocs <- locs %>% map(~{.x[keep]})
          names(sublocs) <- field_colors[names(sublocs)]

          if (any(keep) && length(locs)>0) {
            if (input$grouphits) {
              newtext <- rlang::inject(highlight_grep(subtext,!!!sublocs,gap_nchars = input$padding))
            } else {
              newtext <- rlang::inject(highlight_grep(subtext,!!!sublocs))
            }
          } else {
            newtext <- subtext
          }
          if (condense_linebreaks) {
            newtext <- replace_linebreak_symbol(newtext)
          }
          combolabel <- names(comboids)[match(id,comboids)] %>% paste("Combo: ",.)
          df <- tibble(text=newtext) %>%
            count(text) %>%
            arrange(desc(n)) %>%
            rename(!!combolabel:=text)
          return(df)
        })
      })
    # create reactive datatable, for all combos (id=comboid)
    for (id in comboids) {
      # for some reason this doesn't work:    output[[id]] <- DT::renderDataTable(tables[[id]]())
      combo_expr <- expr(
        output[[!!id]] <- DT::renderDataTable({
          df <- combotables[[!!id]]()
          DT::datatable(df,
                        escape=FALSE,
                        class="compact cell-border stripe",
                        selection = "none",
                        options=list(paging=FALSE,
                                     dom="t"),
                        rownames=FALSE) %>%
            DT::formatStyle(columns=names(df),fontSize=fontsize,whiteSpace="pre-wrap")
        })
      )
      eval(combo_expr)
    }
    # render all reactive datatables
    output$outtables <- renderUI({
      selected_combos <- input$select
      map(selected_combos,~{
        # combolabel <- names(comboids)[match(.x,comboids)]
        tagList(
          # h5(paste("Combo:",combolabel)),
          div(DT::dataTableOutput(.x,width="100%",height=table_height),style="font-size:100%")
          # font-family: "Arial" , style = "color: blue;"
        )
      })
    })

  })
  runGadget(app)
}

#' Generate tax legend 2
#'
#' `r lifecycle::badge("deprecated")`
get.tax.legend2 <- function(tax.palette=yt.palette3,fontsize=5,ncol=NULL,nrow=NULL) {
  warning("YTWarning: Please note that this function is deprecated, consider using geom_taxonomy / scale_fill_taxonomy")
  if (is.null(ncol) && is.null(nrow))  {
    ncol <- 1
  }
  glist <- imap(tax.palette,function(exp,label) {
    colors <- rlang::f_rhs(exp) %>% rlang::eval_tidy()
    criteria <- rlang::f_lhs(exp)
    d <- tibble(color=colors)
    divs <- seq(0,1,length.out=nrow(d)+1)
    d$xmin <- divs[-length(divs)]
    d$xmax <- divs[-1]
    ggplot() + expand_limits(x=-2) +
      geom_rect(data=d,aes(xmin=xmin,xmax=xmax,ymin=-0.5,ymax=0.5,fill=color)) +
      annotate("text",x=0,y=0,label=label,hjust=1,size=fontsize) +
      scale_fill_identity() + theme_void()
  })
  Reduce(`+`,glist) + plot_layout(ncol=ncol,nrow=nrow)
}



old3.phy.collapse.base <- function(otudt,taxdt,taxranks,level,criteria,fillin.levels) {
  # declare.args(    otudt=get.otu.melt(cid.phy,sample_data=FALSE,tax_data=FALSE) %>% as.data.table(),    taxdt=get.tax(cid.phy) %>% as.data.table(),    taxranks=rank_names(cid.phy),    criteria=quo(max.pctseqs<=0.001 | pct.detectable<=0.005),    level=7,    fillin.levels=FALSE,    yingtools2:::phy.collapse.base)
  requireNamespace("data.table",quietly=TRUE)
  criteria <- enquo(criteria)
  otudt <- data.table::as.data.table(otudt)  #make sure it's data.table
  taxdt <- data.table::as.data.table(taxdt)
  nsamps <- data.table::uniqueN(otudt$sample)
  allranks <- c(taxranks,"strain")
  subscript <- function(x,i) {
    paste(x,i,sep="_")
  }
  # taxdt[,strain:=otu] %>% setnames(allranks,subscript(allranks,1))
  taxdt <- taxdt[,strain:=otu] %>% data.table::setnames(allranks,subscript(allranks,1))
  # taxdt <- taxdt %>% mutate(strain=otu) %>% rename_with(.fn=~paste(.x,"1",sep="_"),.cols=all_of(allranks))

  # look at criteria, determine necessary calculations in make.tax
  allcalcs <- rlang::exprs(n.detectable = sum(numseqs > 0),
                           pct.detectable = sum(numseqs > 0)/..nsamps,   # pct.detectable=mean(pctseqs>0),
                           mean.pctseqs = sum(pctseqs)/..nsamps,
                           median.pctseqs = median(c(pctseqs, rep(0, length.out = ..nsamps - .N))), # median.pctseqs=median(pctseqs),
                           max.pctseqs = max(pctseqs),
                           min.pctseqs = fifelse(..nsamps == .N, min(pctseqs), 0),   # min.pctseqs=min(pctseqs),
                           total.numseqs = sum(numseqs),
                           max.numseqs = max(numseqs),
                           min.numseqs = fifelse(..nsamps == .N, min(numseqs), 0),   # min.numseqs=min(numseqs),
                           n.samps = ..nsamps)
  # allcalcs <- rlang::exprs(n.detectable=sum(numseqs>0),pct.detectable=sum(numseqs>0) / nsamps,mean.pctseqs=sum(pctseqs) / nsamps,median.pctseqs=median(c(pctseqs,rep(0,length.out=nsamps-n()))),max.pctseqs=max(pctseqs),min.pctseqs=ifelse(nsamps==n(),min(pctseqs),0),total.numseqs=sum(numseqs),max.numseqs=max(numseqs),min.numseqs=ifelse(nsamps==n(),min(numseqs),0),n.samps=nsamps,n.rows=nsamps)

  # some calcs depend on other lines, determine the dependencies
  depends <- allcalcs %>% imap(~all.vars(.x) %>% intersect(names(allcalcs)) %>% c(.y))
  calcvars <- depends[all.vars(criteria)] %>% unname() %>% simplify()
  # subset of allcalc that is needed
  calcs <- allcalcs[names(allcalcs) %in% calcvars]
  make.otu <- function(ss,tt,i) {
    by1 <- subscript(allranks,i)
    by2 <- subscript(allranks,i+1)
    # ss %>% inner_join(tt,by=by1) %>% group_by(!!!syms(by2),sample) %>% summarize(pctseqs=sum(pctseqs),numseqs=sum(numseqs),.groups="drop")
    ss %>%
      merge(tt,by=by1) %>%
      .[, .(pctseqs=sum(pctseqs),numseqs=sum(numseqs)), by=c("sample",by2)]
  }
  make.tax <- function(ss,i) {
    by1 <- subscript(allranks,i)
    by2 <- subscript(allranks,i+1)
    collapse_var <- subscript("collapse",i)
    rank <- length(allranks)+1-i
    parent.groups <- by1[1:(rank-1)]
    new.tax.var.exprs <- seq_along(by1) %>% setNames(by2) %>%
      map(~{
        if (.x<rank) {
          cur.rank <- sym(by1[.x])
          expr(!!cur.rank)
        } else if (.x==rank) {
          parent <- sym(by1[rank-1])
          expr(ifelse(!!sym(collapse_var),
                      paste("<miscellaneous>",!!parent),
                      !!sym(by1[.x])))
        } else {
          expr(ifelse(!!sym(collapse_var),
                      NA_character_,
                      !!sym(by1[.x])))
        }
      })
    # tt <- ss %>% group_by(!!!syms(by1)) %>% summarize(!!!calcs0, .groups="drop") %>% mutate(!!sym(collapse_var):=!!criteria, !!!new.tax.var.exprs) %>% group_by(!!!syms(parent.groups)) %>% mutate(n.collapse=sum(!!sym(collapse_var)), nrows=n()) %>% ungroup() %>% mutate(!!sym(collapse_var):=!!sym(collapse_var) & n.collapse>1) %>% select(!!sym(collapse_var),!!!syms(by1),!!!syms(by2))
    tt <- inject(
      ss                                                              # ss %>%
      [, .(!!!calcs), by = by1]                                       # group_by(!!!syms(by1)) %>% summarize(!!!calcs, .groups = "drop") %>%
      [, (collapse_var) := !!quo_squash(criteria)]                    # mutate(!!sym(collapse_var) := !!criteria) %>%
      [, `:=`(!!!new.tax.var.exprs)]                                  # mutate(!!!new.tax.var.exprs) %>%
      [, `:=`(n.collapse=sum(!!sym(collapse_var)),                    # group_by(!!!syms(parent.groups)) %>%
              nrows = .N), by=parent.groups]                          #   mutate(n.collapse = sum(!!sym(collapse_var)), nrows = n()) %>%
      [, (collapse_var) := !!sym(collapse_var) & n.collapse>1]        # mutate(!!sym(collapse_var) := !!sym(collapse_var) & n.collapse > 1) %>%
      [, c(collapse_var,by1,by2), with=FALSE]                         # select(!!sym(collapse_var), !!!syms(by1), !!!syms(by2))
    )
    return(tt)
  }
  # each iteration checks criteria and collapses one level

  # ss <- taxdt %>% inner_join(otudt,by="otu")
  ss <- taxdt %>% merge(otudt,by="otu")
  taxmap.raw <- taxdt
  trace <- c()
  for (i in 1:level) {
    # i=1
    # message(i)
    tt <- make.tax(ss,i)
    ss <- make.otu(ss,tt,i)
    byvar <- subscript(allranks,i)
    taxmap.raw <- taxmap.raw %>% data.table::merge.data.table(tt,all.x=TRUE, by=byvar)
    # taxmap.raw <- taxmap.raw %>% left_join(tt,by=byvar)
    trace <- c(trace,nrow(tt))
  }
  by.tax <- subscript(allranks,i+1) %>% setNames(allranks) %>% map(~expr(!!sym(.x)))
  # taxmap <- taxmap.raw %>% transmute(otu,!!!by.tax)
  taxmap <- inject(taxmap.raw[, .(otu,!!!by.tax)])

  # new.tax.otu <- otudt %>% left_join(taxmap,by="otu") %>% group_by(sample,!!!syms(allranks)) %>% summarize(numseqs=sum(numseqs), pctseqs=sum(pctseqs), .groups="drop") %>% mutate(otu=paste2(!!!syms(allranks),sep="|")) %>% arrange(otu)
  new.tax.otu <- inject(
    data.table::merge.data.table(otudt,taxmap, all.x=TRUE, by="otu")                     # left_join(taxmap,by="otu") %>%
    [, .(numseqs=sum(numseqs),                                  # group_by(sample,!!!syms(allranks)) %>%
         pctseqs=sum(pctseqs)), by=c("sample",allranks)]        #       summarize(numseqs=sum(numseqs),pctseqs=sum(pctseqs),.groups="drop") %>%
    [, otu:=paste2(!!!syms(allranks),sep="|")]                  # mutate(otu=paste2(!!!syms(allranks),sep="|"))
  )
  # new.tax.otu <- as_tibble(new.tax.otu)
  if (fillin.levels) {
    for (i in seq_along(taxranks)[-1]) {
      var <- taxranks[i]
      allvars <- taxranks[i:1]
      inject(new.tax.otu[, (var):=coalesce(!!!syms(allvars))])
      # new.tax.otu <- new.tax.otu %>% mutate(!!sym(var):=coalesce(!!!syms(allvars)))
    }
  }
  # new.tax <- new.tax.otu %>% select(otu,!!!syms(taxranks)) %>% unique()
  # tcols <- c("otu",taxranks)
  # new.tax <- new.tax.otu[, ..tcols] %>% unique()
  new.tax <- new.tax.otu[, c("otu",taxranks), with=FALSE] %>% unique()
  # new.otu <- new.tax.otu %>% select(otu,sample,numseqs,pctseqs)
  # ocols <- c("otu","sample","numseqs","pctseqs")
  # new.otu <- new.tax.otu[, ..ocols]
  new.otu <- new.tax.otu[, c("otu","sample","numseqs","pctseqs"), with=FALSE]
  trace <- c(trace,nrow(new.tax)) %>% setNames(rev(allranks)[1:(level+1)])
  message(str_glue("Evaluated across levels: {paste(names(trace),collapse=', ')} ({length(trace)-1} rounds)"))
  message(str_glue("Number of taxa: {paste(trace,collapse=' -> ')} (final number of taxa)"))
  # ntaxa.final <- nrow(new.tax)
  # message(str_glue("Collapsed taxa, {ntaxa.orig} to {ntaxa.final}"))
  list(tax=new.tax,otu=new.otu)
}


#' @rdname old3.phy.collapse.bins
old3.phy.collapse.bins <- function(x,...) UseMethod("old3.phy.collapse.bins")


#' Collapse phyloseq or otu.melt data into smaller tax bins
#'
#' Collapse [`phyloseq`][`phyloseq::phyloseq-class`] object into smaller bins, using specified criteria based on the data.
#' Examines the data at each level (e.g. otu, Species, Genus, Family, and so on), and at each level, collapses 2 or more taxa if they meet the specified criteria.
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
#'   * `n.rows`  total number of rows for a taxon
#'
#' @param phy [`phyloseq`][`phyloseq::phyloseq-class`] object to be collapsed
#' @param level number of tax levels to evaluate and collapse by, starting with `otu` and moving up. For instance, `level=4` means collapse at `otu`, `Species`, `Genus`, `Family`.
#' @param fillin.levels Whether or not to fill in `NA` values with the collapsed taxa name. Default is `FALSE`.
#' @param criteria an expression that evaluates to TRUE/FALSE, whether to collapse at a particular level. Create this using calculated stats for each taxa (see Details)
#' @return [`phyloseq`][`phyloseq::phyloseq-class`] object or data frame (depending on what was supplied), representing the data, after criteria-based taxonomic binning.
#'
#' @examples
#' # original phyloseq
#' cid.phy
#'
#' # after default binning
#' phy.collapse.bins(cid.phy)
#'
#' # customized binning
#' phy.collapse.bins(cid.phy, level = 5,
#'                   criteria = mean.pctseqs < 0.001 & n.detectable <= 2)
#' @rdname old3.phy.collapse.bins
old3.phy.collapse.bins.phyloseq <- function(phy,
                                       level=length(rank_names(phy)),
                                       fillin.levels=FALSE,
                                       criteria=max.pctseqs<=0.001 | pct.detectable<=0.005) {
  # phy=cid.phy;criteria <- quo(max.pctseqs<=0.001 | pct.detectable<=0.005);level=7;fillin.levels=FALSE
  # declare.args(phy=cid.phy,yingtools2:::phy.collapse.bins.phyloseq)
  requireNamespace(c("phyloseq","data.table"),quietly=TRUE)
  criteria <- enquo(criteria)
  phy <- suppressMessages(prune_unused_taxa(phy))
  taxranks <- rank_names(phy)
  otudt <- get.otu.melt(phy,sample_data=FALSE,tax_data=FALSE) %>% data.table::as.data.table()
  taxdt <- get.tax(phy) %>% data.table::as.data.table()
  objset <- old3.phy.collapse.base(otudt=otudt,taxdt=taxdt,taxranks=taxranks,level=level,criteria=!!criteria,fillin.levels=fillin.levels)
  new.tax <- objset$tax %>% as_tibble()
  new.otu <- objset$otu %>%
    data.table::dcast.data.table(formula=otu ~ sample,value.var="numseqs",fill=0) %>%
    as_tibble()
  # new.otu <- new.otu %>% as_tibble() %>% pivot_wider(id_cols=otu,names_from=sample,values_from=numseqs,values_fn = sum,values_fill=0)
  new.phy <- phyloseq(set.otu(new.otu),set.tax(new.tax),sample_data(phy))
  return(new.phy)
}







#' @param data data frame, formatted as [get.otu.melt()] data. Note, it must have columns `otu`, `sample`, `numseqs`, `pctseqs`, and all values in `taxranks`.
#' @param taxranks character vector of taxonomic ranks in `data`.
#' @param sample_vars whether to include sample variables in the data.
#' Can be `TRUE` (include sample vars, and try to determine which ones),
#' `FALSE` no sample vars, or a character vector specifying col names in `data` to be included.
#' @param sample_id name of sample column identifier. Default is `"sample"`.
#' @param taxa_id name of taxon column identifier. Default is `"otu"`.
#' @rdname old3.phy.collapse.bins
#' @examples
#' # You can also enter the data in long form (rows=sample*taxa, such as that produced by [get.otu.melt()]).
#' otu <- get.otu.melt(cid.phy)
#' otu.bin <- phy.collapse.bins(otu,
#'                              taxranks = c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "taxon"),
#'                              sample_vars = c("Sample_ID", "Patient_ID", "day", "day.old", "Consistency"),
#'                              level = 5,
#'                              criteria = mean.pctseqs < 0.001 & n.detectable <= 2)
#' n_distinct(otu$otu)
#' n_distinct(otu.bin$otu)
old3.phy.collapse.bins.data.frame <- function(data,
                                         taxranks=c("Superkingdom","Phylum","Class","Order","Family","Genus","Species"),
                                         level=length(taxranks),
                                         fillin.levels=FALSE,
                                         sample_id="sample",
                                         taxa_id="otu",
                                         abundance_var="numseqs",
                                         criteria=max.pctseqs<=0.001 | pct.detectable<=0.005,
                                         sample_vars=TRUE) {
  requireNamespace("data.table",quietly=TRUE)
  # declare.args(data=get.otu.melt(cid.phy), taxranks <- rank_names(cid.phy), criteria=quo(max.pctseqs<=0.001 | pct.detectable<=0.005), yingtools2:::phy.collapse.bins.data.frame)
  criteria <- enquo(criteria)
  needvars <- c(taxa_id, sample_id, abundance_var, taxranks)
  if (!all(needvars %in% names(data))) {
    stop(str_glue("YTError: vars not found in data: {paste(setdiff(needvars,names(data)),collapse=',')}"))
  }
  data <- data %>% rename(sample=!!sym(sample_id),otu=!!sym(taxa_id),numseqs=!!sym(abundance_var))
  rows.are.distinct <- is.distinct(data,otu,sample)
  if (!rows.are.distinct) {
    stop(str_glue("YTError: rows are not distinct across (sample_id x taxa_id)!"))
  }
  taxdt <- data %>% select(otu,!!!syms(taxranks)) %>% data.table::as.data.table() %>% unique()

  if (isTRUE(sample_vars)) { #logical and true
    message("Attempting to determine sample vars...\n")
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
    stop("YTError: sample_vars should be a character or logical!")
  }

  otudt <- data %>% select(otu,sample,numseqs,pctseqs) %>% data.table::as.data.table()
  # sampdt <- samp %>% data.table::as.data.table()
  objset <- old3.phy.collapse.base(otudt=otudt,taxdt=taxdt,taxranks=taxranks,level=level,criteria=!!criteria,fillin.levels=fillin.levels)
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
    rename(!!sym(sample_id):=sample,!!sym(taxa_id):=otu,!!sym(abundance_var):=numseqs)
  # new.data <- new.otu %>% left_join(new.tax,by="otu") %>% left_join(samp,by="sample") %>% rename(!!sym(taxa_id):=otu,!!sym(sample_id):=sample)
  return(new.data)
}





compareOLD.data.frame.OLD <- function(x,y,by=NULL) {

  # declare.args(x=d1,y=d1[,-1],yingtools2:::compare.data.frame)

  # x.name <- as_label(enquo(x))
  # y.name <- as_label(enquo(y))
  x.name <- deparse1(substitute(x))
  y.name <- deparse1(substitute(y))

  if (is.null(by)) {
    by <- intersect(names(x),names(y))
  }

  by.x <- names(by) %||% by
  by.y <- unname(by)
  x.is.distinct <- x %>% is.distinct(!!!syms(by.x))
  y.is.distinct <- y %>% is.distinct(!!!syms(by.y))
  if (all(by.x==by.y)) {
    by.x <- paste0(by.x,".x")
    by.y <- paste0(by.y,".y")
  }

  # both <- inner_join_replace(x,y,by=by,errorIfDifferent = FALSE)
  all <- full_join(x,y,by=by,keep=TRUE) %>%
    mutate(.status=case_when(
      !is.na(!!sym(by.x[1])) & !is.na(!!sym(by.y[1])) ~ str_glue("both {x.name}(x) and {y.name}(y)"),
      !is.na(!!sym(by.x[1])) & is.na(!!sym(by.y[1])) ~ str_glue("{x.name}(x) only"),
      is.na(!!sym(by.x[1])) & !is.na(!!sym(by.y[1])) ~ str_glue("{y.name}(y) only")
    ))
  x.vars0 <- str_extract_all(names(all),"(?<=^).+(?=\\.x$)") %>% unlist()
  y.vars0 <- str_extract_all(names(all),"(?<=^).+(?=\\.y$)") %>% unlist()
  overlap.vars <- intersect(x.vars0,y.vars0)

  for (var in overlap.vars) {
    var.x <- paste0(var,".x")
    var.y <- paste0(var,".y")
    diff <- all[[var.x]]!=all[[var.y]]
    diff <- !is.na(diff) & diff
  }

  diffs <- map(overlap.vars,~{
    var.x <- paste0(.x,".x")
    var.y <- paste0(.x,".y")
    diff <- all[[var.x]]!=all[[var.y]]
    diff <- !is.na(diff) & diff
    ifelse(diff,.x,NA_character_)
  }) %>% set_names(overlap.vars) %>%
    do.call(paste2,.)
  all$.diffs <- diffs

  message(str_glue("X <{x.name}> vs. Y <{y.name}>"))
  message(str_glue("X: {pretty_number(nrow(x))} rows ({ifelse(x.is.distinct,\"distinct\",\"not distinct\")})"))
  message(str_glue("Y: {pretty_number(nrow(y))} rows ({ifelse(y.is.distinct,\"distinct\",\"not distinct\")})"))
  all %>% count(.status,.diffs) %>% print()
  invisible(all)
}


test_if_nonvarying_by_group_OLD <- function(data,
                                            id_vars = all_of(group_vars(data)),
                                            test_vars = everything(),
                                            verbose = FALSE) {
  # data=get.otu.melt(cid.phy);id_vars=quo(sample);test_vars=quo(everything())


  id_vars <- enquo(id_vars)
  test_vars <- enquo(test_vars)
  id_vars_ts <- tidyselect::eval_select(id_vars, data=data)
  test_vars_ts <- tidyselect::eval_select(test_vars, data=data)
  test_vars_ts <- test_vars_ts[!(test_vars_ts %in% id_vars_ts)]
  id_var_names <- names(id_vars_ts)
  test_var_names <- names(test_vars_ts)
  if (length(id_vars)==0) {
    warning("YTWarning: no groups detected")
  }
  data.rootgroup <- setNames(rep_along(id_var_names,TRUE),id_var_names)

  # dt.testing <- data %>% ungroup() %>%
  #   as.data.table(key=id_var_names) %>%
  #   .[,group:=.GRP,by=id_var_names]
  # groups <- dt.testing[["group"]] %>% unique()
  # to.test <- test_var_names
  # test <- function(x) {
  #   uniqueN(x)==1
  # }
  #
  # for (i in groups) {
  #   # message(i)
  #   results <- dt.testing[group==i, lapply(.SD, test), .SDcols=to.test] %>% unlist()
  #   to.test <- names(results)[results]
  #   if (length(to.test)==0) {
  #     break
  #   }
  # }
  #whatever is left is non-varying.
  data.testing <- setNames(test_var_names %in% to.test,test_var_names)

  data.testing <- data %>% ungroup() %>% as.data.table(key=id_var_names) %>%
    .[, lapply(.SD, uniqueN), .SDcols=test_var_names, by=id_var_names] %>%
    .[, lapply(.SD, function(x) all(x==1)), .SDcols=test_var_names] %>%
    as_tibble() %>% unlist()

  # data.testing0 <- data %>% ungroup() %>% group_by(!!!syms(id_var_names)) %>%
  #   summarize(across(.cols=all_of(test_var_names), .fns=n_distinct), .groups="drop") %>%
  #   summarize(across(.cols=all_of(test_var_names), .fns=~all(.x==1))) %>% unlist()

  if (verbose) {
    test_var_names_cangroup <- names(data.testing)[data.testing]
    test_var_names_cannotgroup <- names(data.testing)[!data.testing]
    message(str_glue("* ID grouping var(s): {paste(id_var_names,collapse=',')}"))
    message(str_glue("* Additional nonvarying grouping vars: {paste(test_var_names_cangroup,collapse=',')}"))
    message(str_glue("* Varying non-grouping vars: {paste(test_var_names_cannotgroup,collapse=',')}"))
  }
  test <- c(data.rootgroup,data.testing)
  test
}


phy.collapse.base.old <- function(otu,tax,taxranks,level,criteria,fillin.levels) {

  # phy=cid.phy;criteria <- quo(max.pctseqs<=0.001 | pct.detectable<=0.005);level=7;fillin.levels=FALSE
  criteria <- enquo(criteria)
  # ntaxa.orig <- nrow(tax)
  nsamps <- n_distinct(otu$sample)
  allranks <- c(taxranks,"strain")
  tax <- tax %>% mutate(strain=otu) %>%
    rename_with(.fn=~paste(.x,"1",sep="_"),.cols=all_of(allranks))
  # look at criteria, determine necessary calculations in make.tax
  allcalcs <- rlang::exprs(n.detectable=sum(pctseqs>0),
                           pct.detectable=n.detectable / nsamps,  # pct.detectable=mean(pctseqs>0),
                           mean.pctseqs=sum(pctseqs) / nsamps,
                           median.pctseqs=median(c(pctseqs,rep(0,length.out=nsamps-n()))),  # median.pctseqs=median(pctseqs),
                           max.pctseqs=max(pctseqs),
                           min.pctseqs=ifelse(nsamps==n(),min(pctseqs),0),   # min.pctseqs=min(pctseqs),
                           total.numseqs=sum(numseqs),
                           max.numseqs=max(numseqs),
                           min.numseqs=ifelse(nsamps==n(),min(numseqs),0),  # min.numseqs=min(numseqs),
                           n.samps=nsamps,
                           n.rows=nsamps)
  # some calcs depend on other lines, determine the dependencies
  depends <- allcalcs %>% imap(~all.vars(.x) %>% intersect(names(allcalcs)) %>% c(.y))
  calcvars <- depends[all.vars(criteria)] %>% unname() %>% simplify()
  # subset of allcalc that is needed
  calcs <- allcalcs[names(allcalcs) %in% calcvars]

  make.otu <- function(ss,tt,level) {
    by1 <- paste(allranks,level,sep="_")
    by2 <- paste(allranks,level+1,sep="_")
    ss %>%
      inner_join(tt,by=by1) %>%
      group_by(!!!syms(by2),
               sample) %>%
      summarize(pctseqs=sum(pctseqs),
                numseqs=sum(numseqs),
                .groups="drop")
  }
  make.tax <- function(ss,level) {
    by1 <- paste(allranks,level,sep="_")
    by2 <- paste(allranks,level+1,sep="_")
    collapse_var <- str_glue("collapse{level}")
    rank <- length(allranks)+1-level
    parent.groups <- by1[1:(rank-1)]
    new.tax.var.exprs <- seq_along(by1) %>% setNames(by2) %>%
      map(~{
        if (.x<rank) {
          cur.rank <- sym(by1[.x])
          expr(!!cur.rank)
        } else if (.x==rank) {
          parent <- sym(by1[rank-1])
          expr(ifelse(!!sym(collapse_var),
                      paste("<miscellaneous>",!!parent),
                      !!sym(by1[.x])))
        } else {
          expr(ifelse(!!sym(collapse_var),
                      NA_character_,
                      !!sym(by1[.x])))
        }
      })
    tt <- ss %>%
      group_by(!!!syms(by1)) %>%
      summarize(!!!calcs,
                .groups="drop") %>%
      mutate(!!sym(collapse_var):=!!criteria,
             !!!new.tax.var.exprs) %>%
      group_by(!!!syms(parent.groups)) %>%
      mutate(n.collapse=sum(!!sym(collapse_var)),
             nrows=n()) %>%
      ungroup() %>%
      mutate(!!sym(collapse_var):=!!sym(collapse_var) & n.collapse>1,
             !!!new.tax.var.exprs) %>%
      select(!!sym(collapse_var),
             !!!syms(by1),!!!syms(by2))
    return(tt)
  }
  # each iteration checks criteria and collapses one level
  ss <- tax %>% inner_join(otu,by="otu")
  taxmap.raw <- tax
  trace <- c()
  for (i in 1:level) {
    # message(i)
    tt <- make.tax(ss,i)
    ss <- make.otu(ss,tt,i)
    byvar <- paste(allranks,i,sep="_")
    taxmap.raw <- taxmap.raw %>% left_join(tt,by=byvar)
    trace <- c(trace,nrow(tt))
  }

  by.tax <- paste(allranks,i+1,sep="_") %>% setNames(allranks) %>% map(~expr(!!sym(.x)))
  taxmap <- taxmap.raw %>% transmute(otu,!!!by.tax)

  # coll_vars <- paste0("collapse",1:level) %>% rev()
  # taxmap.raw %>% count(!!!syms(coll_vars))
  new.tax.otu <- otu %>%
    left_join(taxmap,by="otu") %>%
    group_by(sample,!!!syms(allranks)) %>%
    summarize(numseqs=sum(numseqs),
              pctseqs=sum(pctseqs),
              .groups="drop") %>%
    mutate(otu=paste2(!!!syms(allranks),sep="|")) %>% arrange(otu)
  if (fillin.levels) {
    for (i in seq_along(taxranks)[-1]) {
      var <- taxranks[i]
      allvars <- taxranks[i:1]
      new.tax.otu <- new.tax.otu %>%
        mutate(!!sym(var):=coalesce(!!!syms(allvars)))
    }
  }
  new.tax <- new.tax.otu %>% select(otu,!!!syms(taxranks)) %>% unique()
  new.otu <- new.tax.otu %>% select(otu,sample,numseqs,pctseqs)

  trace <- c(trace,nrow(new.tax)) %>% setNames(rev(allranks[1:level]))

  message(str_glue("Evaluated across levels: {paste(names(trace),collapse=', ')} ({length(trace)-1} rounds)"))
  message(str_glue("Number of taxa: {paste(trace,collapse=' -> ')} (final number of taxa)"))
  # ntaxa.final <- nrow(new.tax)
  # message(str_glue("Collapsed taxa, {ntaxa.orig} to {ntaxa.final}"))
  list(tax=new.tax,otu=new.otu)
}


#' @rdname phy.collapse.bins.old
phy.collapse.bins.old <- function(x,...) UseMethod("phy.collapse.bins.old")


#' Collapse phyloseq or otu.melt data into smaller tax bins
#'
#' Collapse phyloseq object into smaller bins, using specified criteria based on the data.
#' Examines the data at each level (e.g. otu, Species, Genus, Family, and so on), and at each level, collapses 2 or more taxa if they meet the specified criteria.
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
#'   * `n.rows`  total number of rows for a taxon
#'
#' @param phy phyloseq object to be collapsed
#' @param level number of tax levels to evaluate and collapse by, starting with `otu` and moving up. For instance, level=4 means collapse at otu, Species, Genus, Family.
#' @param fillin.levels Whether or not to fill in `NA` values with the collapsed taxa name. Default is `FALSE`.
#' @param criteria an expression that evaluates to TRUE/FALSE, whether to collapse at a particular level. Create this using calculated stats for each taxa (see Details)
#' @return phyloseq object or data frame (depending on what was supplied), representing the data, after criteria-based taxonomic binning.
#'
#' @examples
#' # original phyloseq
#' cid.phy
#'
#' # after default binning
#' phy.collapse.bins(cid.phy)
#'
#' # customized binning
#' phy.collapse.bins(cid.phy, level = 5,
#'                   criteria = mean.pctseqs < 0.001 & n.detectable <= 2)
#' @rdname phy.collapse.bins.old
phy.collapse.bins.old.phyloseq <- function(phy,
                                           level=length(rank_names(phy)),
                                           fillin.levels=FALSE,
                                           criteria=max.pctseqs<=0.001 | pct.detectable<=0.005) {
  # phy=cid.phy;criteria <- quo(max.pctseqs<=0.001 | pct.detectable<=0.005);level=7;fillin.levels=FALSE
  criteria <- enquo(criteria)
  phy <- suppressMessages(prune_unused_taxa(phy))
  taxranks <- rank_names(phy)
  otu <- get.otu.melt(phy,sample_data=FALSE,tax_data=FALSE)
  tax <- get.tax(phy)
  objset <- phy.collapse.base.old(otu=otu,tax=tax,taxranks=taxranks,level=level,criteria=!!criteria,fillin.levels=fillin.levels)
  new.tax <- objset$tax
  new.otu <- objset$otu %>%
    pivot_wider(id_cols=otu,
                names_from=sample,
                values_from=numseqs,
                values_fn = sum,
                values_fill=0)
  new.phy <- phyloseq(set.otu(new.otu),set.tax(new.tax),sample_data(phy))
  return(new.phy)
}


#' @param data data frame, formatted as `get.otu.melt`. Note, it must have columns `otu`, `sample`, `numseqs`, `pctseqs`, and all values in `taxranks`.
#' @param taxranks character vector of taxonomic ranks in `data`.
#' @param sample_vars character vector of column names in `data` that convey sample-level information. These will be retained as such after binning.
#' @param sample_id name of sample column identifier. Default is "sample".
#' @param taxa_id name of taxon column identifier. Default is "otu".
#' @rdname phy.collapse.bins.old
#' @examples
#' #  You can also enter the data in long form (rows=sample*taxa, such as that produced by get.otu.melt).
#' otu <- get.otu.melt(cid.phy)
#' otu.bin <- phy.collapse.bins(otu,
#'                              taxranks = c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "taxon"),
#'                              sample_vars = c("Sample_ID", "Patient_ID", "day", "day.old", "Consistency"),
#'                              level = 5,
#'                              criteria = mean.pctseqs < 0.001 & n.detectable <= 2)
#' n_distinct(otu$otu)
#' n_distinct(otu.bin$otu)
phy.collapse.bins.old.data.frame <- function(data,
                                             taxranks=c("Superkingdom","Phylum","Class","Order","Family","Genus","Species"),
                                             level=length(taxranks),
                                             fillin.levels=FALSE,
                                             sample_id="sample",
                                             taxa_id="otu",
                                             criteria=max.pctseqs<=0.001 | pct.detectable<=0.005,
                                             sample_vars=NULL) {


  # data <- get.otu.melt(cid.phy);taxranks <- rank_names(cid.phy);level=4;fillin.levels=FALSE;criteria=quo(max.pctseqs<=0.001 | pct.detectable<=0.005);sample_vars=NULL
  criteria <- enquo(criteria)
  needvars <- c(taxa_id,sample_id,"numseqs","pctseqs",taxranks)
  if (!all(needvars %in% names(data))) {
    stop(str_glue("YTError: vars not found in data: {paste(setdiff(needvars,names(data)),collapse=',')}"))
  }
  data <- data %>% rename(sample=!!sym(sample_id),otu=!!sym(taxa_id))
  rows.are.distinct <- is.distinct(data,otu,sample)
  if (!rows.are.distinct) {
    stop(str_glue("YTError: rows are not distinct across (sample_id x taxa_id)!"))
  }

  tax <- data %>% select(otu,!!!syms(taxranks)) %>% unique()
  sample_vars <- setdiff(sample_vars,"sample")
  if (is.null(sample_vars)) {
    message("Attempting to determine sample vars...\n")
  }
  samp <- data %>% select(sample,!!!syms(sample_vars)) %>% unique()
  otu <- data %>% select(otu,sample,numseqs,pctseqs)
  # phy.collapse()
  objset <- phy.collapse.base.old(otu=otu,tax=tax,taxranks=taxranks,level=level,criteria=!!criteria,fillin.levels=fillin.levels)
  new.data <- objset$otu %>%
    left_join(objset$tax,by="otu") %>%
    left_join(samp,by="sample") %>%
    rename(!!sym(taxa_id):=otu,!!sym(sample_id):=sample)
  return(new.data)

}




#' Collapse phyloseq into smaller bins
#'
#' Collapse phyloseq object into smaller bins, using specified criteria based on the data.
#'
#' These variables are available for criteria, for each taxon:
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
#'   * `n.rows`  total number of rows for a taxon
#'
#' @param phy phyloseq object to be collapsed
#' @param level number of tax levels to evaluate and collapse by, starting with `otu` and moving up. For instance, level=4 means collapse at otu, Species, Genus, Family.
#' @param fillin.levels Whether or not to fill in `NA` values with the collapsed taxa name. Default is `FALSE`.
#' @param criteria an expression that evaluates to TRUE/FALSE, whether to collapse at a particular level. Create this using calculated stats for each taxa (see Details)
#'
#' @return collapsed phyloseq object
#'
#' @examples
#' phy.binned <- phy.collapse.bins(cid.phy)
#' phy.binned2 <- phy.collapse.bins(cid.phy, level=5,
#'                                  criteria=mean.pctseqs<0.001 & n.detectable<=2)
phy.collapse.bins.old <- function(phy,
                                  level=length(rank_names(phy)),
                                  fillin.levels=FALSE,
                                  criteria=max.pctseqs<=0.001 | pct.detectable<=0.005) {
  # criteria <- quo(max.pctseqs<=0.001 | pct.detectable<=0.005);level=7;fillin.levels=TRUE
  criteria <- enquo(criteria)
  ntaxa.orig <- ntaxa(phy)
  phy <- suppressMessages(prune_unused_taxa(phy))
  nsamps <- nsamples(phy)
  taxranks <- rank_names(phy)
  allranks <- c(taxranks,"strain")
  # look at criteria, determine necessary calculations in make.tax
  allcalcs <- rlang::exprs(n.detectable=sum(pctseqs>0),
                           pct.detectable=n.detectable / nsamps,  # pct.detectable=mean(pctseqs>0),
                           mean.pctseqs=sum(pctseqs) / nsamps,
                           median.pctseqs=median(c(pctseqs,rep(0,length.out=nsamps-n()))),  # median.pctseqs=median(pctseqs),
                           max.pctseqs=max(pctseqs),
                           min.pctseqs=ifelse(nsamps==n(),min(pctseqs),0),   # min.pctseqs=min(pctseqs),
                           total.numseqs=sum(numseqs),
                           max.numseqs=max(numseqs),
                           min.numseqs=ifelse(nsamps==n(),min(numseqs),0),  # min.numseqs=min(numseqs),
                           n.samps=nsamps,
                           n.rows=nsamps)
  # some calcs depend on other lines, determine the dependencies
  depends <- allcalcs %>% imap(~all.vars(.x) %>% intersect(names(allcalcs)) %>% c(.y))
  calcvars <- depends[all.vars(criteria)] %>% unname() %>% simplify()
  # subset of allcalc that is needed
  calcs <- allcalcs[names(allcalcs) %in% calcvars]

  make.otu <- function(ss,tt,level) {
    by1 <- paste(allranks,level,sep="_")
    by2 <- paste(allranks,level+1,sep="_")
    ss %>%
      inner_join(tt,by=by1) %>%
      group_by(!!!syms(by2),
               sample) %>%
      summarize(pctseqs=sum(pctseqs),
                numseqs=sum(numseqs),
                .groups="drop")
  }
  make.tax <- function(ss,level) {
    # level=1
    by1 <- paste(allranks,level,sep="_")
    by2 <- paste(allranks,level+1,sep="_")
    collapse_var <- str_glue("collapse{level}")
    rank <- length(allranks)+1-level
    parent.groups <- by1[1:(rank-1)]
    new.tax.var.exprs <- seq_along(by1) %>% setNames(by2) %>%
      map(~{
        if (.x<rank) {
          expr(!!sym(by1[.x]))
        } else if (.x==rank) {
          parent <- rank-1
          expr(ifelse(!!sym(collapse_var),
                      paste("<miscellaneous>",!!sym(by1[parent])),
                      !!sym(by1[.x])))
        } else {
          expr(ifelse(!!sym(collapse_var),
                      NA_character_,
                      !!sym(by1[.x])))
        }
      })
    tt <- ss %>%
      group_by(!!!syms(by1)) %>%
      summarize(!!!calcs,
                .groups="drop") %>%
      mutate(!!sym(collapse_var):=!!criteria,
             !!!new.tax.var.exprs) %>%
      group_by(!!!syms(parent.groups)) %>%
      mutate(n.collapse=sum(!!sym(collapse_var)),
             nrows=n()) %>%
      ungroup() %>%
      mutate(!!sym(collapse_var):=!!sym(collapse_var) & n.collapse>1,
             !!!new.tax.var.exprs) %>%
      # filter(!!sym(collapse_var)) %>%
      select(!!sym(collapse_var),
             !!!syms(by1),!!!syms(by2))
    return(tt)
  }
  otu <- get.otu.melt(phy,sample_data=FALSE,tax_data = FALSE)
  tax <- get.tax(phy) %>% mutate(strain=otu) %>%
    rename_with(.fn=~paste(.x,"1",sep="_"),.cols=all_of(allranks))
  # each iteration checks criteria and collapses one level
  ss <- tax %>% inner_join(otu,by="otu")
  taxmap.raw <- tax
  for (i in 1:level) {
    tt <- make.tax(ss,i)
    ss <- make.otu(ss,tt,i)
    byvar <- paste(allranks,i,sep="_")
    taxmap.raw <- taxmap.raw %>% left_join(tt,by=byvar)
  }
  by.tax <- paste(allranks,i+1,sep="_") %>% setNames(allranks) %>% map(~expr(!!sym(.x)))
  taxmap <- taxmap.raw %>% mutate(otu,!!!by.tax)
  # coll_vars <- paste0("collapse",1:level) %>% rev()
  # xx=taxmap %>% mutate(asdf=coalesce_indicators(!!!syms(coll_vars),else.value="other",first.hit.only=TRUE))
  new.tax.otu <- otu %>%
    left_join(taxmap,by="otu") %>%
    pivot_wider(id_cols=c(!!!syms(allranks)),
                names_from=sample,
                values_from=numseqs,
                values_fn = sum,
                values_fill=0) %>%
    mutate(otu=paste2(!!!syms(allranks),sep="|")) %>% arrange(otu)

  if (fillin.levels) {
    for (i in seq_along(taxranks)[-1]) {
      var <- taxranks[i]
      allvars <- taxranks[i:1]
      new.tax.otu <- new.tax.otu %>%
        mutate(!!sym(var):=coalesce(!!!syms(allvars)))
    }
  }
  new.tax <- new.tax.otu %>% select(otu,!!!syms(taxranks))
  new.otu <- new.tax.otu %>% select(otu,!!!syms(sample_names(phy)))
  new.phy <- phyloseq(set.otu(new.otu),set.tax(new.tax),sample_data(phy))
  ntaxa.final <- ntaxa(new.phy)
  message(str_glue("Collapsed taxa, {ntaxa.orig} to {ntaxa.final}"))
  return(new.phy)
}



#' Read OTU table from text file
#'
#' Used for uparse pipeline to read in otu table.
#'
#' Assumes tab-delimited file, with 'OTUID' to specify otu column.
#' @param otu.file text file to be read, containing otu table data
#' @param otu.row.names specify column listing OTU names. This is passed to \code{read.delim}; i.e. can be vector of accual row names, single number of column, or character string name of the column.
#' @return Dataframe containing otu table
read.otu.table <- function(otu.file,row.names="OTUId") {
  warning("YTWarning: Please note that this function is deprecated, uparse/mothur functions have been taken offsite.")
  otu <- read.delim(otu.file,header=TRUE,check.names=FALSE,row.names=row.names) %>%
    rownames_to_column("otu")
  return(otu)
}

#' Read Tree File (Label-Fix)
#'
#' Read in tree file created by uparse pipeline.
#'
#' Functions like \code{read.tree} have trouble reading uparse-generated trees, because the OTU names contain semicolons(;), e.g. "\code{'OTU_2080;size=5;'}". This function temporarily replaces \code{;} with \code{__}, reads in successfully, and reverts back to names with semicolons. Also, removes the single quotes (\code{\'}) from the name. If read in this way, the tree can be quickly merged into a phyloseq object.
#'
#' @param tree.file Newick-formatted text file
#' @return Returns a \code{phylo} object, with original labels.
#' @examples
#' b <- import_biom("uparse/total.8.otu-tax.biom")
#' tr <- read.tree.uparse("uparse/total.10.tree")
#' phy <- merge_phyloseq(b,tr)
#' @author Ying Taur
read.tree.uparse <- function(tree.file) {
  warning("YTWarning: Please note that this function is deprecated, uparse/mothur functions have been taken offsite.")

  tree.text <- scan(tree.file,what=character(),quiet=TRUE)
  #replace ; with __, and place single quotes around, if not already there. (qiime places quotes, mothur does not)
  new.tree.text <- gsub("'?(OTU_[0-9]+);(size=[0-9]+);'?","'\\1__\\2__'",tree.text)
  #new.tree.text <- gsub("(OTU_[0-9]+);(size=[0-9]+);","\\1__\\2__",tree.text)
  tr <- ape::read.tree(text=new.tree.text)
  tr$tip.label <- gsub("(OTU_[0-9]+)__(size=[0-9]+)__","\\1;\\2;",tr$tip.label)
  tr$node.label <- gsub("(OTU_[0-9]+)__(size=[0-9]+)__","\\1;\\2;",tr$node.label)
  #tr$tip.label <- gsub("'?(OTU_[0-9]+)__(size=[0-9]+)__'?","\\1;\\2;",tr$tip.label)
  #tr$node.label <- gsub("'?(OTU_[0-9]+)__(size=[0-9]+)__'?","\\1;\\2;",tr$node.label)
  return(tr)
}


#' Read in mothur taxonomy file.
#'
#' @param tax.file mothur taxonomy file to be read.
#' @return Returns a data frame containing taxonomy
#' @author Ying Taur
read.mothur.taxfile <- function(tax.file) {
  warning("YTWarning: Please note that this function is deprecated, uparse/mothur functions have been taken offsite.")
  taxlevels <- c("Kingdom","Phylum","Class","Order","Family","Genus","Species")
  tbl <- read.delim(tax.file,header=FALSE,row.names=NULL) %>% rename(otu=V1,taxonomy=V2) %>%
    mutate(taxonomy=sub(";$","",taxonomy)) %>%
    separate(taxonomy,taxlevels,sep=";",remove=FALSE)
  for (lvl in taxlevels) {
    pctvar <- paste0(lvl,".pid")
    tbl[[pctvar]] <- as.numeric(str_extract(tbl[[lvl]],middle.pattern("\\(","[0-9.]+","\\)")))
    tbl[[lvl]] <- sub("\\([0-9.]+\\)","",tbl[[lvl]])
    tbl[[lvl]] <- sub("[kpcofgs]_+","",tbl[[lvl]])
  }
  return(tbl)
}

#' Import UPARSE pipeline data and create phyloseq
#'
#' Reads folder and looks for key files used to create phyloseq object.
#'
#' @param dirpath directory path (character) specifying folder where uparse data is.
#' @param otu.file otu table file. Default is 'total.6.otu-table.txt'
#' @param tax.file tax file (blastn). Default is 'total.5.repset.fasta.blastn.refseq_rna.txt'. Specify \code{NULL} to skip.
#' @param repseq.file rep seq file (fasta format). Defaul is 'total.5.repset.fasta' Specify \code{NULL} to skip.
#' @param tree.file phylo tree file (newick file). Default is 'total.10.tree' Specify \code{NULL} to skip.
#' @return phyloseq object containing the specified UPARSE data.
#' @author Ying Taur
read.uparse.data <- function(dirpath,
                             otu.file="total.6.otu-table.txt",
                             tax.file="total.5.repset.fasta.blastn.refseq_rna.txt",
                             repseq.file="total.5.repset.fasta",
                             tree.file="total.10.tree") {
  requireNamespace("phyloseq",quietly=TRUE)
  warning("YTWarning: Please note that this function is deprecated, uparse/mothur functions have been taken offsite.")
  # dirpath="uparse";otu.file="total.6.otu-table.txt";tax.file="total.5.repset.fasta.blastn.refseq_rna.txt";repseq.file="total.5.repset.fasta";tree.file="total.10.tree"
  if (!dir.exists(dirpath)) stop("YTError: This directory doesn't exist: ",dirpath)
  # dirpath="uparse"
  otu.file <- file.path(dirpath,otu.file)
  if (!file.exists(otu.file)) stop("YTError not found: ",otu.file)
  phy <- read.otu.table(otu.file) %>% set.otu()
  if (!is.null(tax.file)) {
    tax.file <- file.path(dirpath,tax.file)
    if (!file.exists(tax.file)) stop("YTError not found: ",tax.file)
    tax <- read.blastn.file(tax.file) %>% set.tax()
    phy <- merge_phyloseq(phy,tax)
  }
  if (!is.null(repseq.file)) {
    repseq.file <- file.path(dirpath,repseq.file)
    if (!file.exists(repseq.file)) stop("YTError not found: ",repseq.file)
    repseq <- phyloseq::import_qiime(refseqfilename=repseq.file)
    phy <- merge_phyloseq(phy,repseq)
  }
  if (!is.null(tree.file)) {
    tree.file <- file.path(dirpath,tree.file)
    if (!file.exists(tree.file)) stop("YTError not found: ",tree.file)
    tree <- read.tree.uparse(tree.file)
    phy <- merge_phyloseq(phy,tree)
  }
  return(phy)
}


# from yingtools.R --------------------------------------------------------



#' Inner/Left/Right/Full Join with Replace
#'
#' `r lifecycle::badge("deprecated")`
#' Same as `inner_join`, `left_join`, `right_join`, and `full_join` in the `dplyr` package, except that variables with the
#' same column name will not be renamed with the ".x" and ".y" suffix.
#' Instead, the variables will be turned into one column if the variables are equal. If they are not equal, an error (or warning) is thrown.
#'
#' This is a convenience function that just avoids the renaming of columns.
#' @param x first data frame to be joined
#' @param y second data frame to be joined
#' @param by a character vector of variables to be joined by.
#' @param conflict what to do if columns conflict.
#' 1. `y` always keep the y-value (default).
#' 2. `x` always keep the x-value.
#' 3. `y.coalesce` keep the y-value unless it is `NA`.
#' 4. `x.coalesce` keep the x-value unless it is `NA`.
#' 5. `error` throw error if there is a conflict.
#'
#' @examples
#' tbl1 <- tibble(id=1:10) %>% mutate(source="table1")
#' tbl2 <- tibble(id=5:15) %>% mutate(source="table2")
#' full_join(tbl1,tbl2,by="id")
#' full_join_replace(tbl1,tbl2,by="id") %>% arrange(id)
inner_join_replace_old <- function(x,y,by=NULL, conflict=c("yonly","xonly","ycoalesce","xcoalesce","error")) {

  mutual.vars <- intersect(names(x),names(y))
  by.vars <- by %||% mutual.vars
  overlap.vars <- setdiff(mutual.vars,by.vars)
  suffix <- paste0("__",c(rlang::hash(x),rlang::hash(y)))
  data <- inner_join(x,y,by=by.vars,suffix=suffix)
  if (length(overlap.vars)==0) {
    return(data)
  }
  non.ident.vars <- c()
  ident.vars <- c()
  conflict <- arg_match(conflict)

  for (var in overlap.vars) {
    xvar <- paste0(var,suffix[1])
    yvar <- paste0(var,suffix[2])
    is.identical <- identical(data[[xvar]],data[[yvar]])
    if (!is.identical) {
      non.ident.vars <- c(non.ident.vars, var)
    } else {
      ident.vars <- c(ident.vars, var)
    }
    data[[var]] <- switch(conflict,
                          yonly=data[[yvar]],
                          xonly=data[[xvar]],
                          ycoalesce=coalesce(data[[yvar]],data[[xvar]]),
                          xcoalesce=coalesce(data[[xvar]],data[[yvar]]),
                          error={
                            if (is.identical) {
                              data[[yvar]]
                            } else {
                              stop(str_glue("YTError: conflicting column: {var}"))
                            }
                          })
    data[[xvar]] <- NULL
    data[[yvar]] <- NULL
  }
  msg <- switch(conflict,
                yonly=str_glue("Encountered {length(non.ident.vars)} conflicting columns. Using Y col values: {paste(non.ident.vars,collapse=', ')}"),
                xonly=str_glue("Encountered {length(non.ident.vars)} conflicting columns. Using X col values: {paste(non.ident.vars,collapse=', ')}"),
                ycoalesce=str_glue("Encountered {length(non.ident.vars)} conflicting columns. Choosing values with coalesce(y,x): {paste(non.ident.vars,collapse=', ')}"),
                xcoalesce=str_glue("Encountered {length(non.ident.vars)} conflicting columns. Choosing values with coalesce(x,y): {paste(non.ident.vars,collapse=', ')}"),
                error=str_glue("Encountered {length(non.ident.vars)} conflicting columns."))
  warning(str_glue("YTWarning: {msg}"))
  return(data)
}


#' @rdname inner_join_replace_old
left_join_replace_old <- function(x,y,by=NULL,conflict=c("yonly","xonly","ycoalesce","xcoalesce","error")) {
  data1 <- inner_join_replace(x,y,by=by,conflict=arg_match(conflict))
  data2 <- anti_join(x,y,by=by)
  bind_rows(data1,data2)
}

#' @rdname inner_join_replace_old
right_join_replace_old <- function(x,y,by=NULL,conflict=c("yonly","xonly","ycoalesce","xcoalesce","error")) {

  flip <- function(by) {
    by.names <- names(by)
    if (is.null(by.names)) {
      return(by)
    }
    by.vals <- unname(by)
    by.names <- coalesce(na_if(by.names,""),by.vals)
    setNames(by.names,by.vals)
  }

  data1 <- inner_join_replace(x,y,by=by,conflict=arg_match(conflict))
  data2 <- anti_join(y,x,by=flip(by))
  bind_rows(data1,data2)
}


#' @rdname inner_join_replace_old
full_join_replace_old <- function(x,y,by=NULL,conflict=c("yonly","xonly","ycoalesce","xcoalesce","error")) {
  flip <- function(by) {
    by.names <- names(by)
    if (is.null(by.names)) {
      return(by)
    }
    by.vals <- unname(by)
    by.names <- coalesce(na_if(by.names,""),by.vals)
    setNames(by.names,by.vals)
  }
  data1 <- inner_join_replace(x,y,by=by,conflict=arg_match(conflict))
  data2 <- anti_join(x,y,by=by)
  data3 <- anti_join(y,x,by=flip(by))
  bind_rows(data1,data2,data3)
}




copy.as.sql.old <- function(x,copy.clipboard=TRUE,fit=TRUE,width=getOption("width")-15) {
  #converts x to R-code.
  if (is.vector(x)) {
    x <- as.character(x)
    sql <- paste0("(",paste0("'",x,"'",collapse=","),")")
    if (fit) {
      sql <- fit(sql,width=width,copy.clipboard=FALSE)
    }
  } else if (is.data.frame(x)) {
    #   select '12345678' as mrn, 12 as number, '2016-01-01' as trans_dte
    #   from idb.oms_ord_catalog where OOC_MSTR_ITEM_GUID = '1000001000074005'
    #   union all
    #   select '12345679' as mrn, 13 as number, '2016-01-01' as trans_dte
    #   from idb.oms_ord_catalog where OOC_MSTR_ITEM_GUID = '1000001000074005'
    #   union all
    #   select '12345668' as mrn, 12 as number, '2016-01-01' as trans_dte
    #   from idb.oms_ord_catalog where OOC_MSTR_ITEM_GUID = '1000001000074005'
    #   union all
    #   select '12345448' as mrn, 14 as number, '2016-01-01' as trans_dte
    #   from idb.oms_ord_catalog where OOC_MSTR_ITEM_GUID = '1000001000074005'

    #add quotations if necessary
    format.value <- function(col) {
      if (is.numeric(col)) {
        newcol <- as.character(col)
      } else {
        newcol <- paste0("'",as.character(col),"'")
      }
      return(newcol)
    }
    # data2 <- mutate_all(x,funs(format.value))
    data2 <- mutate_all(x,format.value)
    for (var in names(data2)) {
      data2[[var]] <- paste(data2[[var]],"as",var)
    }
    sql.values <- apply(data2,1,function(x) {
      paste(x,collapse=",")
    })
    sql <- paste("select",sql.values,"from idb.oms_ord_catalog where OOC_MSTR_ITEM_GUID = '1000001000074005'",collapse="\nunion all\n")
  }
  if (copy.clipboard) {
    copy.to.clipboard(sql)
  }
  return(sql)
}

#' Sample N Groups
#'
#' Sample groups from a grouped data frame
#' @param grouped_df the grouped data frame to be sampled
#' @param size number of groups to sample
#' @return a subset of the grouped data frame
#' @examples
#' gdf <- mtcars %>% group_by(gear,carb)
#' sample_n_groups(gdf,3)
sample_n_groups_OLD <- function(grouped_df, size) {
  dplyr::group_data(grouped_df) %>%
    dplyr::sample_n(size) %>%
    dplyr::select(-.rows) %>%
    dplyr::inner_join(grouped_df,by=dplyr::group_vars(grouped_df)) %>%
    dplyr::group_by(!!!groups(grouped_df))
}


#not sure I need this
fit <- function(x,width=100,copy.clipboard=TRUE) {
  #width=100;copy.clipboard=TRUE
  cr.pattern <- "(?<!\\\\)\\n"
  multi.line <- grepl(cr.pattern,x,perl=TRUE)
  if (multi.line) {
    lines <- str_split(x,cr.pattern)[[1]]
    out <- paste(sapply(lines,function(x) fit(x,width=width,copy.clipboard=FALSE)),collapse="\n")
  } else {
    #find quotes (cannot be preceded by backslash)
    if (nchar(x)<=width) {
      out <- x
    } else {
      quote.pos <- gregexpr("(?<!\\\\)\\\"",x,perl=TRUE)[[1]]
      if (quote.pos[1]==-1) {
        within.quotes <- NULL
      } else {
        if (length(quote.pos) %% 2!=0) stop("YTError: Found an odd number of quotes in this character string:\n",x)
        quote.pairs <- split(quote.pos,cumsum(rep(1:0,length.out=length(quote.pos))))
        #mark characters that are within quotes.
        within.quotes <- lapply(quote.pairs,function(x) x[1]:x[2])
        within.quotes <- stack(within.quotes)$values
      }
      comma.pos <- gregexpr(",",x)[[1]]
      if (comma.pos[1]==-1) {
        out <- x
      } else {
        valid.cr.pos <- setdiff(comma.pos,within.quotes)
        min.valid.cr.pos <- min(valid.cr.pos)
        if (min.valid.cr.pos>=width) {
          new.cr <- min.valid.cr.pos
        } else {
          chars <- strsplit(x,"")[[1]]
          cumsum.chars <- cumsum(chars!="\\")
          valid.crs.length <- cumsum.chars[valid.cr.pos]
          new.cr <- max(valid.cr.pos[valid.crs.length<=width])
        }
        first.half <- substr(x,1,new.cr)
        second.half <- substr(x,new.cr+1,nchar(x))
        out <- paste(first.half,fit(second.half,width=width,copy.clipboard=FALSE),sep="\n")
      }
    }
  }
  if (copy.clipboard) {
    copy.to.clipboard(out)
  }
  return(out)
}




#' Get Rows (optimized for timeline plots) OLD
#'
#' Given timeline event data with event type labels and start/stop times, calculate rows.
#' If requested, this will attempt to save vertical plot space by placing two event types on the same row, where possible.
#' @param start vector of event start times (numeric or Date).
#' @param stop vector of event stop times (numeric or Date).
#' @param row vector of event types. Can be original row assignments or event labels.
#' @param by optional grouping variable (vector or list of vectors), where events of the same group will be kept to together. Default is \code{NULL}
#' @param min.gap minimum allowable gap between two different event types, if they are to be placed on the same row. Default is \code{Inf}: no row merging, \code{0} tries to perform as much merging as possible.
#' @return Returns a vector of row number assignments for each time event.
#' @author Ying Taur
get.row.OLD <- function(start,stop,row,by=NULL,min.gap=Inf) {
  # start=medssub$start_day;stop=medssub$stop_day;row=medssub$y.row;by=list(medssub$abx_class,medssub$med_class3);min.gap=0
  if (min.gap<0) {
    stop("YTError: min.gap must be greater than 0")
  }
  if (length(start)==0|length(stop)==0) {return(NA_integer_)}
  if (!is.null(by)) {
    d <- data.frame(start,stop,row,by)
    by.list <- setdiff(names(d),c("start","stop","row"))
    dd <- d %>%
      mutate(orig.order=1:n()) %>%
      group_by_(.dots=by.list) %>%
      mutate(newrow=get.row(start,stop,row,min.gap=min.gap)) %>%
      ungroup() %>%
      arrange_(.dots=c(by.list,"newrow"))
    dd$newrow2 <- do.call(paste,dd[,c(by.list,"newrow")])
    dd <- dd %>%
      mutate(#newrow2=paste(by,newrow),
        newrow2=factor(newrow2,levels=unique(newrow2)),
        newrow2=as.numeric(newrow2)) %>%
      arrange(orig.order)
    return(dd$newrow2)
  }

  d <- data.frame(start,stop,row)
  d.collapse <- d %>% group_by(row) %>%
    summarize(start=min(start),stop=max(stop)) %>% ungroup() %>%
    mutate(y.row1=row_number(stop),
           y.row2=row_number(start)-n())
  # d.row.test <- plyr::adply(0:(nrow(d.collapse)-1),1,function(overlap) {
  d.row.test <- map(0:(nrow(d.collapse)-1),function(overlap) {
    d.test <- d.collapse %>%
      mutate(y.row2=y.row2+overlap,
             y.row3=ifelse(y.row2>=1,y.row2,y.row1))
    overlap.check <- d.test %>% filter(y.row3<=overlap) %>%
      group_by(y.row3) %>% filter(n()==2) %>%
      arrange(start) %>%
      summarize(start1=start[1],stop1=stop[1],start2=start[2],stop2=stop[2]) %>%
      mutate(gap=start2-stop1,
             overlaps=start2-stop1<=min.gap)
    data.frame(overlap,n.rows=n_distinct(d.test$y.row3),
               gap=suppressWarnings(min(overlap.check$gap)))
  }) %>% bind_rows()
  d.use.row <- d.row.test %>% filter(gap>=min.gap) %>% arrange(n.rows,desc(gap)) %>% slice(1)
  d.final <- d.collapse %>%
    mutate(y.row2=y.row2+d.use.row$overlap,
           y.row3=ifelse(y.row2>=1,y.row2,y.row1),
           y.row3=dense_rank(y.row3))
  newrow <- d.final$y.row3[match(d$row,d.final$row)]
  return(newrow)
}






#' Cox Proportional Hazards Regression (TAKE 2)
#'
#' STILL WRITING THIS
cox.old <- function(data, yvar, ... , starttime=NULL, return.split.data=FALSE,args5=list(cens.model="cox",model="fg")) {

  requireNamespace(c("coxphf","cmprsk","timereg","riskRegression"),quietly=TRUE)
  yvar <- enquo(yvar)
  starttime <- enquo(starttime)
  xvars <- quos(...)
  # yvar=sym("vre.bsi");xvars=syms("agebmt");starttime=sym(NULL)

  yvarday <- quo_name(yvar) %>% paste0("_day") %>% sym()
  is.td <- function(var) {
    var <- enquo(var)
    vardayname <- quo_name(var) %>% paste0("_day")
    has_name(data,vardayname)
  }
  xvars.td <- xvars[sapply(xvars,is.td)]
  if (length(xvars.td)>0) {
    xvarsdays.td <- xvars.td %>% sapply(quo_name) %>% paste0("_day") %>% syms()
  } else {
    xvarsdays.td <- syms(NULL)
  }
  timevars <- c(yvarday,xvarsdays.td)
  data <- data %>% mutate_at(vars(!!yvar,!!!xvars.td),as.numeric)

  if (quo_is_null(starttime)) {
    # data <- data %>% mutate(.y=!!yvar,.tstart=-10000,.tstop=!!yvarday)
    # .tstart is pmin of all time vars, because coxphf can't handle -Inf as tstart.
    mintime <- data %>% select(!!yvarday,!!!timevars) %>% min(na.rm=TRUE)
    start <- min(mintime-1,0)
    message("Setting start time as: ",start)
    data <- data %>% mutate(.y=!!yvar,.tstart=start,.tstop=!!yvarday) %>%
      mutate_at(vars(.tstart,.tstop,!!!timevars),function(x) x-start)
  } else {
    data <- data %>% mutate(.y=!!yvar,.tstart=!!starttime,.tstop=!!yvarday)
  }
  splitline <- function(data,xvar) {
    xvar <- enquo(xvar)
    xvarday <- quo_name(xvar) %>% paste0("_day") %>% sym()
    data.nochange <- data %>% filter(!!xvar==0|is.na(!!xvar))
    data.split <- data %>% filter(!!xvar==1,.tstart<!!xvarday,!!xvarday<.tstop)
    data.xafter <- data %>% filter(!!xvar==1,.tstop<=!!xvarday)
    data.xbefore <- data %>% filter(!!xvar==1,!!xvarday<=.tstart)
    data.nochange.new <- data.nochange
    data.xbefore.new <- data.xbefore
    data.xafter.new <- data.xafter %>% mutate(!!xvar:=0)
    data.split.new1 <- data.split %>% mutate(.tstop=!!xvarday,!!xvar:=0,.y=0)
    data.split.new2 <- data.split %>% mutate(.tstart=!!xvarday,!!xvar:=1)
    newdata <- bind_rows(data.nochange.new,data.xbefore.new,data.xafter.new,data.split.new1,data.split.new2) %>%
      select(-!!xvarday)
    return(newdata)
  }
  data2 <- data
  for (xvar in xvars.td) {
    data2 <- data2 %>% splitline(!!xvar)
  }
  if (return.split.data) {
    return(data2)
  }
  is.competing <- !all(pull(data,!!yvar) %in% c(0,1,NA))
  has.timevarying <- length(xvars.td)>0 & nrow(data2)>nrow(data)
  leftside <- "Surv(.tstart,.tstop,.y)"
  rightside <- xvars %>% sapply(quo_name) %>% paste(collapse=" + ")
  model <- paste(leftside,rightside,sep=" ~ ")
  formula <- as.formula(model)

  #result 1, regular cox
  src <- tibble(xvar="<error>",method="coxph")
  if (is.competing) {
    src <- tibble(xvar="<competing>",method="coxph")
  } else {
    tryCatch({
      results <- coxph(formula,data=data2)
      sr <- summary(results)
      src <- sr$conf.int %>% as.data.frame() %>% rownames_to_column("var") %>%
        as_tibble() %>%
        select(xvar=var,haz.ratio=`exp(coef)`,lower.ci=`lower .95`,upper.ci=`upper .95`) %>%
        mutate(p.value=sr$coefficients[,"Pr(>|z|)"],method="coxph")
    },error=function(e) {
    })
  }

  #result 2
  src2 <- tibble(xvar="<error>",method="coxphf.F")
  if (is.competing) {
    src2 <- tibble(xvar="<competing>",method="coxphf.F")
  } else {
    tryCatch({
      results2 <- coxphf(formula,data=data2,firth=F)
      sr2 <- summary(results2)
      src2 <- tibble(xvar=names(sr2$coefficients),
                     haz.ratio=exp(sr2$coefficients),
                     lower.ci=sr2$ci.lower,
                     upper.ci=sr2$ci.upper,
                     p.value=sr2$prob,
                     method="coxphf.F")

    },error=function(e) {
    })

  }
  #result 3
  src3 <- tibble(xvar="<error>",method="xxx")
  if (is.competing) {
    src3 <- tibble(xvar="<competing>",method="coxphf.T")
  } else {
    tryCatch({
      results3 <- coxphf(formula,data=data2,firth=T)
      sr3 <- summary(results3)
      src3 <- tibble(xvar=names(sr3$coefficients),
                     haz.ratio=exp(sr3$coefficients),
                     lower.ci=sr3$ci.lower,
                     upper.ci=sr3$ci.upper,
                     p.value=sr3$prob,
                     method="coxphf.T")
    },error=function(e) {
    })
  }

  #result 4
  src4 <- tibble(xvar="<error>",method="xxx")
  if (has.timevarying) {
    src4 <- tibble(xvar="<timevarying>",method="crr")
  } else {
    tryCatch({
      cov <- paste0("~",rightside) %>% as.formula() %>% model.matrix(data=data2)
      cov <- cov[,-1,drop=FALSE]
      results4 <- data2 %>% with(crr(.tstop,.y,cov1=cov))
      sr4 <- summary(results4)
      src4 <- sr4$conf.int %>% as.data.frame() %>% rownames_to_column("var") %>%
        as_tibble() %>%
        select(xvar=var,haz.ratio=`exp(coef)`,lower.ci=`2.5%`,upper.ci=`97.5%`) %>%
        mutate(p.value=sr4$coef[,"p-value"],method="crr")
    },error=function(e) {
    })

  }

  #results 5, Fine gray riskRegression
  src5 <- tibble(xvar="<error>",method="xxx")
  if (has.timevarying) {
    src5 <- tibble(xvar="<timevarying>",method="riskRegression")
  } else {
    tryCatch({
      leftside.b <- "Hist(.tstop, .y)"
      rightside <- xvars %>% sapply(quo_name) %>% paste(collapse=" + ")
      model <- paste(leftside.b,rightside,sep=" ~ ")
      formula <- as.formula(model)
      print(formula)
      r5 <- FGR(formula,data=data2,cause=1)
      sr5 <- summary(r5)
      src5 <- cbind(sr5$coef,sr5$conf.int) %>% as.data.frame() %>% rownames_to_column("var") %>%
        select(xvar=var,haz.ratio=`exp(coef)`,lower.ci=`2.5%`,upper.ci=`97.5%`,p.value=`p-value`) %>%
        mutate(method="riskRegression")
    },error=function(e) {
    })


  }

  # #results6 timereg
  # leftside.b <- "Event(.tstart, .tstop, .y)"
  # rightside.b <- xvars %>% sapply(quo_name) %>% paste0("const(",.,")",collapse=" + ")
  # model.b <- paste0(leftside.b," ~ ",rightside.b)
  # args <- c(list(formula=as.formula(model.b),data=data2,cause=1),args5)
  # results6 <- do.call(comp.risk,args)
  # sr6 <- coef(results6) %>% as.data.frame() %>% rownames_to_column("var")
  # src6 <- tibble(xvar=sr6$var,haz.ratio=exp(sr6$Coef.),lower.ci=exp(sr6$`lower2.5%`),upper.ci=exp(sr6$`upper97.5%`),p.value=sr6$`P-val`,method="timereg")

  d <- bind_rows(src,src2,src3,src4,src5)
  d
  # list(coxph=results,coxphf.F=results2,coxphf.T=results3,
  #      crr=results4,data=d)
}


# Moved from R/yingtools2.R on 2026-12-07 (not exported; only used for personal notifications).
send.text.message <- function(text,
                              to=Sys.getenv("TWILIO_DEFAULT_TO"),
                              from=Sys.getenv("TWILIO_DEFAULT_FROM")) {
  requireNamespace("twilio")
  if (to=="" | from=="") {
    TWILIO_DEFAULT_TO
    stop("YTError: to use defaults, need TWILIO_DEFAULT_TO and TWILIO_DEFAULT_FROM in the R environment.")
  }

  # (to, from, body = NULL, media_url = NULL)

  # need these in r_environ:
  # TWILIO_SID = xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
  # TWILIO_TOKEN = xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
  # TWILIO_DEFAULT_TO = 123456789
  # TWILIO_DEFAULT_FROM = 987654321
  twilio::tw_send_message(to=to,from=from,body=text)
}


# Moved from R/yingtools2.R on 2026-12-07.
#' @rdname custom_full_join
#' @export
custom_inner_join <- function(x,y,by=NULL,
                              keep=FALSE,
                              x.pre=function(data,by) data,
                              y.pre=function(data,by) data,
                              xy.rows=function(data,cols) data,
                              xy.compare=function(x,y,col) y) {
  custom_full_join(x,y,by=by,
                   keep=keep,
                   x.pre=x.pre,
                   y.pre=y.pre,
                   x.only.expr=function(data) NULL,
                   y.only.expr=function(data) NULL,
                   xy.rows=xy.rows,
                   xy.compare=xy.compare)
}

# Moved from R/yingtools2.R on 2026-12-07.
#' @rdname custom_full_join
#' @export
custom_left_join <- function(x,y,by=NULL,
                             keep=FALSE,
                             x.pre=function(data,by) data,
                             y.pre=function(data,by) data,
                             x.only.rows=function(data) data,
                             xy.rows=function(data,cols) data,
                             xy.compare=function(x,y,col) y) {
  custom_full_join(x,y,by=by,
                   keep=keep,
                   x.pre=x.pre,
                   y.pre=y.pre,
                   x.only.rows=x.only.rows,
                   y.only.rows=function(data) NULL,
                   xy.rows=xy.rows,
                   xy.compare=xy.compare)
}

# Moved from R/yingtools2.R on 2026-12-07.
#' @rdname custom_full_join
#' @export
custom_right_join <- function(x,y,by=NULL,
                              keep=FALSE,
                              x.pre=function(data,by) data,
                              y.pre=function(data,by) data,
                              y.only.rows=function(data) data,
                              xy.rows=function(data,cols) data,
                              xy.compare=function(x,y,col) y) {
  custom_full_join(x,y,by=by,
                   keep=keep,
                   x.pre=x.pre,
                   y.pre=y.pre,
                   x.only.rows=function(data) NULL,
                   y.only.rows=y.only.rows,
                   xy.rows=xy.rows,
                   xy.compare=xy.compare)
}

# Moved from R/data_release.R on 2026-12-07.
#' Get git info on all git folders
#'
#' `r lifecycle::badge('experimental')`
#' @param parent.dir path containing all github folders
#'
#' @return Table containing data on all git folders
#' @export
#'
#' @examples
#' \dontrun{
#' get_gitdir_info("~/R")
#' }
get_gitdir_info <- function(parent.dir = ".") {
  # parent.dir <- "~/R"
  dirs <- list.dirs(parent.dir,recursive=FALSE)
  get.status <- function(path) {
    # path = tbl$path[1]
    if (length(path)>1) {
      return(map_chr(path,get.status))
    }
    gitdir <- file.path(path,".git")
    projfile <- file.path(path,paste0(basename(path),".Rproj"))
    if (!(dir.exists(path) && dir.exists(gitdir) && file.exists(projfile))) {
      return(NA_character_)
    }
    old.dir <- getwd()
    setwd(path)
    status <- gitr::gst() %>% paste(collapse="\n")
    setwd(old.dir)
    return(status)
  }
  tbl <- tibble(path=dirs) %>%
    mutate(base=basename(dirs),
           status.text=get.status(path),
           # branch.uptodate=status.text %like% "branch is up to date",
           # nothing.to.commit=status.text %like% "nothing to commit",
           # git.uptodate=branch.uptodate & nothing.to.commit,
           NULL) %>%
    filter(!is.na(status.text)) %>%
    mutate(url=map_chr(path,get_giturl)) %>%
    select(base,path,git.uptodate,status.text,everything())
  return(tbl)
}
