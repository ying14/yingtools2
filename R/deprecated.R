



#' Regular Expression Widget (old)
#'
#' `r lifecycle::badge("deprecated")`
#' A widget for exploring regular expressions on a vector
#' @param vec a character vector where regex searches will be applied.
#' @keywords internal
#' @export
regex.widget0 <- function(vec,port=4567) {
  lifecycle::deprecate_soft("0.0.2.0","regex.widget0()","regex.widget()")
  if (!is.atomic(vec)) {
    stop("YTError: vec is not an atomic vector!")
  }
  app <- shinyApp(ui=fluidPage(
    tagList(
      div(textInput("textinput","Reg Ex #1",value="",width="100%"),
          textInput("textinput2","Reg Ex #2",value="",width="100%"),style="height: 17 px;"),
      fluidRow(column(3,actionButton("go","Run")),
               column(3,checkboxInput("grouphits","Group by Hit",TRUE))),
      div(DT::dataTableOutput("datatable",width="100%",height="400px"),style="font-size:80%"),
      div(DT::dataTableOutput("datatable2",width="100%",height="400px"),style="font-size:80%")
    )
  ),server=function(input, output) {
    tbl.all <- reactive({
      input$go
      tbl <- isolate({
        re1 <- regex(input$textinput,ignore_case=TRUE)
        re2 <- regex(input$textinput2,ignore_case=TRUE)
        tibble(vec=tolower(vec)) %>%
          mutate(match.re1=str_detect(vec,re1),
                 match.re2=!match.re1 & str_detect(vec,re2),
                 match.re1=coalesce(match.re1,FALSE),
                 match.re2=coalesce(match.re2,FALSE)) %>%
          filter(match.re1|match.re2) %>%
          mutate(loc1=str_locate_all(vec,re1),
                 loc2=str_locate_all(vec,re2))
      })
      tbl
    })
    output$datatable <- DT::renderDataTable({
      tbl1 <- tbl.all() %>% filter(match.re1) %>%
        unnest(loc1) %>%
        mutate(hits1=stringi::stri_sub(vec,loc1),
               hilight1=paste0("<b><font color=\"red\">",hits1,"</font></b>"),
               repl1=stringi::stri_sub_replace(vec,loc1,replacement=hilight1)) %>%
        select(hits1,repl1)

      if (input$grouphits) {
        tbl1 <- tbl1 %>%
          group_by(hits1) %>%
          summarize(n=n(),repl1=repl1[1]) %>%
          ungroup() %>% arrange(desc(n))
      } else {
        tbl1 <- tbl1 %>%
          group_by(repl1,hits1) %>%
          summarize(n=n()) %>%
          ungroup() %>% arrange(desc(n))
      }
      tbl1 <- tbl1 %>% filter(row_number()<=500)
      tbl1 %>% dt()
    })
    output$datatable2 <- DT::renderDataTable({
      tbl2 <- tbl.all() %>% filter(match.re2) %>%
        unnest(loc2) %>%
        mutate(hits2=stringi::stri_sub(vec,loc2),
               hilight2=paste0("<b><font color=\"red\">",hits2,"</font></b>"),
               repl2=stringi::stri_sub_replace(vec,loc2,replacement=hilight2)) %>%
        select(hits2,repl2)

      if (input$grouphits) {
        tbl2 <- tbl2 %>%
          group_by(hits2) %>%
          summarize(n=n(),repl2=repl2[1]) %>%
          ungroup() %>% arrange(desc(n))
      } else {
        tbl2 <- tbl2 %>%
          group_by(repl2,hits2) %>%
          summarize(n=n()) %>%
          ungroup() %>% arrange(desc(n))
      }
      tbl2 <- tbl2 %>% filter(row_number()<=500)
      tbl2 %>% dt()
    })
  })
  runGadget(app)
}




#' Calculate the `taxhorn` distance
#'
#' `r lifecycle::badge("deprecated")`
#' Ephraim Slamka helped to develop this metric, in which the Horn distance is calculated over after
#' collapsing at each taxonomic level and then taking the weighted average of distance values.
#' @param phy phyloseq object
#'
#' @return distance metric of `taxhorn` distances
#' @export
calc.taxhorn.distance <- function(phy) {
  message("YTNote: calc.taxhorn.distance is deprecated. Consider using distance2(phy, 'mean.horn')")

  fn <- function(x){
    set <- x[-1]
    weights <- length(set):1
    sum(set*weights) / sum(weights)
  }
  method <- "horn"

  phy <- phyloseq(otu_table(phy),tax_table(phy))
  ranks <- rank_names(phy)
  samples <- sample_names(phy)
  # create multiple phyloseq objects, collapsed at the
  # Superkingdom, Phylum, .... , Species level.
  phy.levels <- ranks %>% seq_along() %>%
    map(~ranks[1:.x]) %>% map(~phy.collapse(phy,taxranks=.x)) %>%
    setNames(ranks)
  phy.levels <- c(phy.levels,list("asv"=phy))
  all.levels <- names(phy.levels)
  # calculate the distance matrix (metric=method) for each level.
  # this is a list of distance matrices.
  dist.levels <- phy.levels %>% map(~distance(.x,method=method))
  # run get.pairwise() to get a list of pairwise distances.
  pairwise.levels <- dist.levels %>% imap(~{
    newname <- str_glue("dist.{.y}")
    get.pairwise(.x) %>% rename(!!sym(newname):=dist)
  })
  pairwise.all <- pairwise.levels[[1]]

  for (i in seq_along(all.levels)[-1]) {
    pairwise.all <- pairwise.all %>% full_join(pairwise.levels[[i]],by=c("sample1","sample2"))
  }
  pairwise.melt <- pairwise.all %>% pivot_longer(cols=-c(sample1,sample2),
                                                 names_to="dist.type",values_to="dist")
  pairwise.calcdist <- pairwise.melt %>% group_by(sample1,sample2) %>%
    summarize(dist.list=list(setNames(dist,dist.type)),
              dist=map_dbl(dist.list,fn),
              .groups = "drop")
  # if (show.work) {
  #   return(pairwise.calcdist)
  # }
  taxdist <- get.dist(pairwise.calcdist)
  taxdist
}



#' Calculate axis limits
#'
#' `r lifecycle::badge("deprecated")`
#' Determines the actual limits of X and Y, for a given ggplot object. This is used by [gg.align.xlim()].
#' @param gg the ggplot object
#' @return a list containing inforation about limits for X and Y.
#' @examples
#' library(tidyverse)
#' g1 <- ggplot(mtcars,aes(x=mpg)) + geom_histogram()
#' g2 <- ggplot(mtcars,aes(x=mpg,y=disp,color=factor(cyl))) + geom_point()
#' g3 <- ggplot(mtcars,aes(x=mpg)) + geom_histogram(bins=3) + coord_cartesian(expand=FALSE)
#' g4 <- ggplot(mtcars,aes(x=mpg,y=disp)) + geom_point() + coord_cartesian(xlim=c(2,55),expand=TRUE)
#' gg.axis.limits(g1)
#' gg.axis.limits(g2)
#' gg.axis.limits(g3)
#' gg.axis.limits(g4)
#'
#' g1 <- ggplot(mtcars,aes(x=mpg)) + geom_histogram() + scale_x_log10()
#' g2 <- ggplot(mtcars,aes(x=mpg,y=disp,color=factor(cyl))) + geom_point() + scale_x_log10()
#' g3 <- ggplot(mtcars,aes(x=mpg)) + geom_histogram(bins=3) + coord_cartesian(expand=FALSE) + scale_x_log10()
#' g4 <- ggplot(mtcars,aes(x=mpg,y=disp)) + geom_point() + coord_cartesian(expand=FALSE,xlim=c(2,55)) + scale_x_log10()
#' gg.axis.limits(g1)
#' gg.axis.limits(g2)
#' gg.axis.limits(g3)
#' gg.axis.limits(g4)
#'
#' g1 <- ggplot(starwars,aes(x=eye_color)) + geom_bar()
#' g2 <- ggplot(starwars,aes(x=eye_color,y=height)) + geom_boxplot()
#' g3 <- ggplot(starwars,aes(x=eye_color,fill=species)) + geom_bar(width=3)
#' g4 <- ggplot(starwars,aes(x=eye_color,y=height)) + geom_boxplot()
#' gg.axis.limits(g1)
#' gg.axis.limits(g2)
#' gg.axis.limits(g3)
#' gg.axis.limits(g4)
#'
#' g1 <- ggplot(presidential,aes(x=start)) + geom_histogram()
#' g2 <- ggplot(presidential,aes(x=end)) + geom_histogram()
#' g3 <- ggplot(presidential,aes(y=name,yend=name,x=start,xend=end)) + geom_segment(size=5)
#' g4 <- ggplot(presidential,aes(y=name,yend=name,x=start,xend=end,fill=party)) + geom_segment(size=5)
#' gg.axis.limits(g1)
#' gg.axis.limits(g2)
#' gg.axis.limits(g3)
#' gg.axis.limits(g4)
#' @keywords internal
#' @export
gg.axis.limits <- function(gg) {
  lifecycle::deprecate_soft("0.0.2.0","gg.axis.limits()",details="Use ggfun::xrange() and ggfun::yrange(), or ggplot2::layer_scales().")

  gb <- suppressMessages(ggplot_build(gg))
  coord_flip <- is(gb$layout$coord,"CoordFlip")
  # expand <- gb$layout$coord$expand
  x <- list(
    lim = gb$layout$panel_params[[1]]$x.range, #****the ultimate plot limits, post transform, post expansion, post coord lim
    # lim.fct = gb$layout$panel_scales_x[[1]]$range_c$range, #exists if categorical, and is numeric representation of lim
    # lim2 = gb$layout$panel_scales_x[[1]]$range$range, #lim is the data limits, can be numeric or factor, pre-expansion, post-transform, if not overruled by coord.
    # lim3 = gb$layout$panel_params[[1]]$x$limits, #basically same as lim
    # lim4 = gb$layout$panel_params[[1]]$x$continuous_range,
    # lim5 = gb$layout$panel_params[[1]]$x$get_limits(),
    # lim.coord=gb$layout$coord$limits$x,
    # expansion = gb$layout$panel_scales_x[[1]]$expand,
    transform = gb$layout$panel_scales_x[[1]]$trans$transform,
    inverse = gb$layout$panel_scales_x[[1]]$trans$inverse
  )
  y <- list(
    lim = gb$layout$panel_params[[1]]$y.range,
    transform = gb$layout$panel_scales_y[[1]]$trans$transform,
    inverse = gb$layout$panel_scales_y[[1]]$trans$inverse
  )
  if (is.null(x$inverse)) {
    x$coord_lim <- x$lim
  } else {
    x$coord_lim <- x$inverse(x$lim)
  }

  if (is.null(y$inverse)) {
    y$coord_lim <- y$lim
  } else {
    y$coord_lim <- y$inverse(y$lim)
  }
  return(list(x=x,y=y,coord_flip=coord_flip))
}



#' Create a color palette for taxonomy
#'
#' `r lifecycle::badge("superseded")`
#' Given microbiota data, generate a color palette that can be used in ggplot2 plots.
#'
#' Note that the `tax.palette` formula list is evaluated in order, and should probably end in TRUE  (similar to [dplyr::case_when()]).
#' @param data taxonomic data, can be [`phyloseq`][`phyloseq::phyloseq-class`], [get.otu.melt()] data frame, or [get.tax()] data frame.
#' @param unitvar the granular column (bare unquoted) by which colors will be assigned. Default is `Species`.
#' Sometimes you might want to switch to another granular identifer, such as `otu`. Depending on the situation.
#' @param tax.palette a list of formulas used to assign colors. Each element should take the form: `"<label>" = <true/false expression> ~ <color vector>`. See examples and details.
#' @return named vector of colors, which can be used in: `ggplot( ... ) + scale_fill_manual(values = <pal> )`
#' @examples
#' library(tidyverse)
#' library(phyloseq)
#' # generate a stacked plot for one subject
#' otusub <- cid.phy %>% get.otu.melt() %>% filter(Patient_ID=="221") %>%
#'   arrange(!!!syms(rank_names(cid.phy))) %>%
#'   mutate(otu=fct_inorder(otu))
#' g <- ggplot(otusub,aes(x=day,y=pctseqs,fill=otu)) +
#'   geom_col(show.legend=FALSE,width=1) +
#'   expand_limits(x=50)
#' g
#'
#' # use default bacterial palette (yt.palette3)
#' pal1 <- get.tax.palette(cid.phy,unitvar="otu")
#' legend1 <- get.tax.legend() %>%
#'   annotation_custom(xmin=30, xmax=50, ymin=0.7, ymax=1)
#' g + scale_fill_manual(values=pal1) + legend1
#'
#' # generate a custom palette
#' custom_pal <- rlang::exprs(
#'   "Gram positives" = Phylum=="Firmicutes" ~ shades("purple",variation=0.25),
#'   "Gram negatives" = Phylum=="Bacteroidetes" | Phylum=="Proteobacteria" ~ shades("red",variation=0.25),
#'   "Others" = TRUE ~ shades("gray", variation=0.25)
#' )
#' pal2 <- get.tax.palette(cid.phy,unitvar="otu",tax.palette = custom_pal)
#' legend2 <- get.tax.legend(tax.palette = custom_pal) %>%
#'   annotation_custom(xmin=30, xmax=50, ymin=0.7, ymax=1)
#' g + scale_fill_manual(values=pal2) + legend2
#' @export
get.tax.palette <- function(data,unitvar=Species,tax.palette=yt.palette3) {
  # data=phy1;unitvar="Species";tax.palette=yt.palette2
  requireNamespace("phyloseq",quietly=TRUE)
  unitvar <- ensym(unitvar)
  if (is(data,"phyloseq") | is(data,"taxonomyTable")) {
    data <- get.tax(data)
  }
  if (!(is.list(tax.palette) && all(map_lgl(tax.palette,is_formula)))) {
    stop("YTError: tax.palette needs to be a list of formulas!")
  }
  vars.needed <- tax.palette %>% map(~{
    rlang::f_lhs(.x) %>% all.vars()
  }) %>% simplify() %>% c(as_label(unitvar)) %>% unique() %>% as.character()
  if (!all(vars.needed %in% names(data))) {
    missing.vars <- setdiff(vars.needed,names(data))
    stop("YTError: the tax.palette has vars that were not found in data: ",paste(missing.vars,collapse=","))
  }
  tax <- data %>% select(!!!syms(vars.needed)) %>% unique() %>%
    assert_grouping_vars(id_vars=!!unitvar,stopIfTRUE = FALSE)
  is_color <- function(x) {
    iscolor <- grepl('^#[0-9A-Fa-f]{6}([0-9A-Fa-f]{2})?$', x) |
      (x %in% c(colors(),as.character(1:8),"transparent")) |
      is.na(x)
    return(all(iscolor))
  }
  color.list <- map(tax.palette,function(exp) {
    colors <- rlang::f_rhs(exp) %>% rlang::eval_tidy()
    if (!is_color(colors)) {
      stop("YTError: not a valid color set: {paste(colors,collapse=', ')}")
    }
    criteria <- rlang::f_lhs(exp)
    # message(criteria)
    color.yes.no <- tax %>%
      mutate(criteria=!!criteria,
             criteria=criteria & !is.na(criteria)) %>%
      pull(criteria)
    # x.color <- character()
    x.color <- rep(NA_character_,length.out=nrow(tax))
    x.color[color.yes.no] <- rep(colors,length.out=sum(color.yes.no))
    return(x.color)
  }) %>% do.call(coalesce,.)
  tax$color <- color.list
  pal <- setNames(tax$color,tax[[as_label(unitvar)]])
  return(pal)
}


#' Generate tax legend
#'
#' `r lifecycle::badge("superseded")`
#'
#' @param tax.palette a list of formulas specifying the palette. Default is [`yt.palette3`].
#' @param fontsize Font size. Default is 5.
#' @return a ggplot object showing the legend.
#' @describeIn get.tax.palette Draw the palette as a legend.
#' @export
get.tax.legend <- function(tax.palette=yt.palette3,fontsize=5) {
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
  rlang::inject(gridExtra::arrangeGrob(!!!glist,ncol=1))
}



#' Plot tax
#'
#' `r lifecycle::badge("superseded")`
#' @param t data frame containing melted tax data. Needs to have vars sample, pctseqs, Kingdom, ... , Species
#' @param xvar xvar by which to plot data. This should be a distinct identifier for samples.
#' @param data whether to return data frame only (`TRUE`), or  proceed with plotting (`FALSE`).
#' @param pctseqs the relative abundance column name  (default `pctseqs`)
#' @param unitvar unit variable (bare unquoted). Default `Species`
#' @param label column name (bare unquoted) for labels var. Default is `Species`.
#' @param tax.levels tax ranks.
#' @param label.pct.cutoff cutoff by which to label abundances, stored in tax.label
#'
#' @return either ggplot2 object, or data frame.
#' @author Ying Taur
#' @export
tax.plot <- function(t,xvar=sample,pctseqs=pctseqs,unitvar=Species,
                     label=Species,
                     tax.levels = c("Superkingdom","Phylum","Class","Order","Family","Genus","Species"),
                     data=TRUE,label.pct.cutoff=0.3) {

  #t=get.otu.melt(phy.species)
  # tax.levels <- c("Superkingdom","Phylum","Class","Order","Family","Genus","Species")
  xvar <- ensym(xvar)
  pctseqs <- ensym(pctseqs)
  unitvar <- ensym(unitvar)
  label <- ensym(label)

  vars <- c(as_label(xvar),as_label(pctseqs),tax.levels,as_label(unitvar),as_label(label)) %>% unique()

  if (!all(vars %in% names(t))) {
    missing.vars <- setdiff(vars,names(t))
    stop("YTError: missing var:",paste(missing.vars,collapse=","))
  }
  t <- t %>% arrange(!!!syms(tax.levels)) %>%
    mutate(!!unitvar:=fct_inorder(!!unitvar)) %>%
    group_by(!!xvar) %>% arrange(!!unitvar) %>%
    mutate(cum.pct=cumsum(!!pctseqs),
           y.text=(cum.pct + c(0,cum.pct[-length(cum.pct)])) / 2,
           y.text=1-y.text) %>%
    ungroup() %>%
    select(-cum.pct) %>%
    mutate(tax.label=ifelse(!!pctseqs>=label.pct.cutoff,as.character(!!label),""))
  # pal <- get.yt.palette(t,use.cid.colors=use.cid.colors)
  # attr(t,"pal") <- pal
  if (data) {
    return(t)
  } else {
    g <- ggplot() +
      geom_bar(data=t,aes(x=!!xvar,y=!!pctseqs,fill=!!unitvar),stat="identity",position="fill") +
      geom_text(data=t,aes(x=!!xvar,y=y.text,label=tax.label),angle=-90,lineheight=0.9) +
      scale_fill_manual(values=attr(t,"pal")) +
      theme(legend.position="none")
    return(g)
  }
}



#' Get YT Palette
#' @param tax either a data.frame, phyloseq, or tax_table
#' @param use.cid.colors whether to use classic CID colors
#' @return a color palette that can be used in \code{ggplot2}
#' @author Ying Taur
#' @keywords internal
#' @export
get.yt.palette <- function(tax,use.cid.colors=TRUE) {
  lifecycle::deprecate_soft("0.0.2.0","get.yt.palette()","scale_fill_taxonomy()")
  requireNamespace("phyloseq",quietly=TRUE)

  if (class(tax)[1] %in% c("phyloseq","taxonomyTable")) {
    tax <- get.tax(tax.obj)
  }
  ranks <- c("Superkingdom","Phylum","Class","Order","Family","Genus","Species")
  if (!all(ranks %in% names(tax))) {
    stop("YTError: need to have taxon levels: Superkingdom, Phylum, Class, Order, Family, Genus, Species")
  }
  tax.dict <- tax[,ranks] %>% distinct()
  #bacteria are shades of gray by default
  tax.dict$color <- rep(shades("gray"),length.out=nrow(tax.dict))
  #proteobacteria: red
  proteo <- tax.dict$Phylum=="Proteobacteria"
  tax.dict$color[proteo] <- rep(shades("red",variation=0.4),length.out=sum(proteo))
  #bacteroidetes: cyan
  bacteroidetes <- tax.dict$Phylum=="Bacteroidetes"
  tax.dict$color[bacteroidetes] <- rep(shades("#2dbfc2",variation=0.4),length.out=sum(bacteroidetes))
  #actinobacteria: purple
  actino <- tax.dict$Phylum=="Actinobacteria"
  tax.dict$color[actino] <- rep(shades("purple",variation=0.4),length.out=sum(actino))
  #firmicutes:
  firm <- tax.dict$Phylum=="Firmicutes"
  tax.dict$color[firm] <- rep(shades("#8f7536",variation=0.3),length.out=sum(firm))
  #within firmicutes, color bacilli
  bacilli <- tax.dict$Class=="Bacilli"
  tax.dict$color[bacilli] <- rep(shades("#3b51a3",variation=0.2),length.out=sum(bacilli))
  #within firmicutes, color blautia
  blautia <- tax.dict$Genus=="Blautia"
  tax.dict$color[blautia] <- rep(shades("#f69ea0",variation=0.2),length.out=sum(blautia))
  if (use.cid.colors) {
    cid.colors.new <- c("Enterococcus"="#129246","Streptococcus"="#a89e6a","Staphylococcus"="#f1eb25")
    cid <- cid.colors.new[match(tax.dict$Genus,names(cid.colors.new))]
    tax.dict$color <- ifelse(is.na(cid),tax.dict$color,cid)
  }
  tax.palette <- structure(tax.dict$color,names=as.character(tax.dict$Species))
  tax.palette
}




#' Get YT Palette 2
#'
#' `r lifecycle::badge("superseded")`
#' @param tax either a data.frame, phyloseq, or tax_table
#' @param use.cid.colors whether to use classic CID colors
#' @return a color palette that can be used in \code{ggplot2}
#' @author Ying Taur
#' @export
get.yt.palette2 <- function (tax) {
  requireNamespace("phyloseq",quietly=TRUE)

  if (is(tax,"phyloseq") | is(tax,"taxonomyTable")) {
    tax <- get.tax(tax)
  }
  ranks <- c("Superkingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species")
  if (!all(ranks %in% names(tax))) {
    missing.vars <- setdiff(ranks,names(tax))
    stop("YTError: need to have taxon levels: Superkingdom, Phylum, Class, Order, Family, Genus, Species; missing: ",paste(missing.vars,collapse=","))
  }
  tax.dict <- tax[, ranks] %>% distinct()
  tax.dict$color <- rep(shades("gray", variation=0.25),length.out = nrow(tax.dict))
  proteo <- tax.dict$Phylum == "Proteobacteria"
  tax.dict$color[proteo] <- rep(shades("red", variation = 0.4), length.out = sum(proteo))
  actino <- tax.dict$Phylum == "Actinobacteria"
  tax.dict$color[actino] <- rep(shades("#A77097", variation = 0.25), length.out = sum(actino))
  bacteroidetes <- tax.dict$Phylum == "Bacteroidetes"
  tax.dict$color[bacteroidetes] <- rep(shades("#51AB9B", variation = 0.25), length.out = sum(bacteroidetes))
  clost <- tax.dict$Order == "Clostridiales"
  tax.dict$color[clost] <- rep(shades("#9C854E", variation = 0.25), length.out = sum(clost))
  lachno <- tax.dict$Family == "Lachnospiraceae"
  tax.dict$color[lachno] <- rep(shades("#EC9B96", variation = 0.25), length.out = sum(lachno))
  rumino <- tax.dict$Family == "Ruminococcaceae"
  tax.dict$color[rumino] <- rep(shades("#9AAE73", variation = 0.25), length.out = sum(rumino))
  cid.colors.new <- c(Enterococcus = "#129246", Streptococcus = "#9FB846", Staphylococcus = "#f1eb25" , Lactobacillus="#3b51a3")
  cid <- cid.colors.new[match(tax.dict$Genus, names(cid.colors.new))]
  tax.dict$color <- ifelse(is.na(cid), tax.dict$color, cid)
  tax.palette <- structure(tax.dict$color, names = as.character(tax.dict$Species))
  tax.palette
}




#' Plot Principal Components Analysis
#'
#' `r lifecycle::badge("deprecated")`
#' Plots PCA from distance matrix data.
#'
#' @param dist distance matrix to be plotted.
#' @param data logical, if \code{TRUE}, returns a data frame of PCA axes instead of the plot. Default is \code{FALSE}.
#' @param prefix character, an optional prefix text for PCA variable names. E.g. if \code{"unifrac"} is used, \code{"PCA1"} becomes \code{"unifrac.PCA1"}.
#' @return Returns a \code{ggplot2} graph of PCA1 and PCA2.
#' @author Ying Taur
#' @keywords internal
#' @export
pca.plot <- function(dist,data=FALSE,prefix=NA) {
  lifecycle::deprecate_soft("0.0.2.0","pca.plot()","phy.ordinate()")
  pca <- prcomp(dist)
  pca.axes <- data.frame(pca$x,stringsAsFactors=FALSE)
  pca.loadings <- summary(pca)$importance["Proportion of Variance",]
  pca.labels <- paste0(sub("PC","PCA",names(pca.loadings))," (",scales::percent(pca.loadings)," variation explained)")
  for (i in 1:length(pca.labels)) {
    label(pca.axes[,i]) <- pca.labels[i]
  }
  pca.axes$sample <- row.names(pca.axes)
  if (data) {
    names(pca.axes) <- sub("^PC",paste2(prefix,"PCA",sep="."),names(pca.axes))
    return(pca.axes)
  } else {
    g <- ggplot(pca.axes) +
      geom_point(aes(x=PC1,y=PC2,color=sample,size=3)) +
      geom_text(aes(x=PC1,y=PC2,label=sample),size=3,vjust=1.4) +
      theme(aspect.ratio=1)
    return(g)
  }
}




#' LEfSe prep
#'
#' `r lifecycle::badge("deprecated")`
#' Create the initial file needed for LEfSe (LDA Effect Size) analysis.
#'
#' This function performs the analysis using the following steps.
#' (1) Creates lefse.txt from phyloseq data, a tab-delimited file in the format input required by LEfSe.
#' (2) Provides the command line for running the analysis, assuming you have the scripts locally.
#' @param phy the phyloseq object containing data
#' @param class variable to be tested by LEfSe. This must be a variable in sample_data(phy)
#' @param subclass variable to perform subclass testing. This step is skipped if it is not specified.
#' @param subject variable referring to the subject level designation. This is only necessary if multiple samples per subject.
#' @param anova.alpha alpha level of the kruskal-wallis testing. Default is 0.05
#' @param wilcoxon.alpha alpha level at which to perform wilcoxon testing of subclass testing. Default is 0.05.
#' @param lda.cutoff Cutoff LDA to be reported. Default is 2.0.
#' @param wilcoxon.within.subclass Set whether to perform Wilcox test only among subclasses with the same name (Default FALSE)
#' @param mult.test.correction Can be {0,1,2}. Set the multiple testing correction options. 0 no correction (more strict, default), 1 correction for independent comparisons, 2 correction for independent comparison
#' @param one.against.one for multiclass tasks, sets whether testing is performed one-against-one (TRUE - more strict) or one-against-all (FALSE - less strict)
#' @param levels Taxonomic levels to be tested. Default is to test all levels: rank_names(phy)
#' @return Returns data
#' @examples
#' \dontrun{
#' # writes lefse.txt to the working directory
#' lefse.prep(cid.phy,class="Consistency")
#' }
#' @keywords internal
#' @export
lefse.prep <- function(phy,class,subclass=NA,
                       subject=NA,
                       anova.alpha = 0.05,
                       wilcoxon.alpha = 0.05,
                       lda.cutoff = 2,
                       wilcoxon.within.subclass = FALSE,
                       one.against.one = FALSE,
                       n_boots = 30,
                       min_c = 10,
                       f_boots = 0.67,
                       mult.test.correction = 0,
                       by_otus=FALSE,
                       levels=phyloseq::rank_names(phy)) {
  lifecycle::deprecate_soft("0.0.2.0","lefse.prep()","lda.effect()",details="lefse.prep() only formats data for the external LEfSe scripts (Docker or Conda image).")
  rlang::check_installed("lazyeval")
  requireNamespace(c("phyloseq","data.table"),quietly=TRUE)
  # pkgs <- c("splines","stats4","survival","mvtnorm","modeltools","coin","MASS")
  # missing.pkgs <- setdiff(pkgs,installed.packages()[,"Package"])
  # if (length(missing.pkgs)>0) {
  #   warning("YTWarning: R packages are needed for the LEFSE scripts to work: ",paste(missing.pkgs,collapse=", "))
  # }

  keepvars <- c(class,subclass,subject,"sample")
  keepvars <- unique(keepvars[!is.na(keepvars)])
  samp <- get.samp(phy)[,keepvars]
  if (by_otus) { #perform by otu only
    otu <- get.otu.melt(phy,sample_data=FALSE)
    otu.levels <- otu %>% mutate(taxon=otu) %>%
      group_by(sample,taxon) %>% summarize(pctseqs=sum(pctseqs)) %>%
      mutate(taxon=gsub(" ","_",taxon))
  } else { #divide by taxonomy
    otu <- get.otu.melt(phy,sample_data=FALSE)
    otu.list <- lapply(1:length(levels),function(i) {
      lvls <- levels[1:i]
      lvl <- levels[i]
      otu.level <- otu
      otu.level$taxon <- do.call(paste,c(lapply(lvls,function(l) otu[[l]]),sep="|"))
      otu.level$rank <- lvl
      otu.level2 <- otu.level %>% group_by(sample,taxon,rank) %>% summarize(pctseqs=sum(pctseqs)) %>% ungroup()
      return(otu.level2)
    })
    otu.levels <- bind_rows(otu.list) %>%
      mutate(taxon=gsub(" ","_",taxon))
  }
  otu.tbl <- otu.levels %>%
    dcast(sample~taxon,value.var="pctseqs",fill=0) %>%
    left_join(samp,by="sample") %>%
    select_(.dots=c(keepvars,lazyeval::interp(~everything())))
  if (is.na(subject) | subject!="sample") {
    otu.tbl <- otu.tbl %>% select(-sample)
  }
  tbl <- otu.tbl %>% t()
  write.table(tbl,"lefse.txt",quote=FALSE,sep="\t",col.names=FALSE)

  opt.class <- paste("-c",which(keepvars %in% class))
  opt.subclass <- ifelse(is.na(subclass),"",paste("-s",which(keepvars %in% subclass)))
  opt.subject <-ifelse(is.na(subject),"",paste("-u",which(keepvars %in% subject)))
  format.command <- paste("format_input.py lefse.txt lefse.in",opt.class,opt.subclass,opt.subject,"-o 1000000")
  # system(format.command)
  #   -m {f,s}              set the policy to adopt with missin values: f removes
  #   the features with missing values, s removes samples
  #   with missing values (default f)
  #   -n int                set the minimum cardinality of each subclass
  #   (subclasses with low cardinalities will be grouped
  #   together, if the cardinality is still low, no pairwise
  #   comparison will be performed with them)

  lefse.command <- paste("run_lefse.py lefse.in lefse.res",
                         "-a",anova.alpha,
                         "-w",wilcoxon.alpha,
                         "-l",lda.cutoff,
                         "-e",as.numeric(wilcoxon.within.subclass),
                         "-y",as.numeric(one.against.one),
                         "-b",n_boots,
                         "--min_c",min_c,
                         "-f",f_boots,
                         "-s",mult.test.correction)
  message("Commands: ")
  message(format.command)
  message(lefse.command)
  message("plot_res.py lefse.res lefse_lda.png")
  message("plot_cladogram.py lefse.res lefse_clado.pdf --format pdf")
  return(list(format=format.command,
              lefse=lefse.command,
              plot1="plot_res.py lefse.res lefse_lda.png",
              plot2="plot_cladogram.py lefse.res lefse_clado.pdf --format pdf"))
}


#' Extract any text within quotes.
#'
#' `r lifecycle::badge("deprecated")`
#' Works like \code{str_extract_all}, but is used to extract quoted text within text. This comes for example text a character string contains code itself, like a python list.
#'
#' This is more difficult than you might think. \code{str_extract_all(text,middle.pattern("\"",".*","\""))}
#' doesn't work because (1) it includes stuff on either side of the quote, and (2) it will fail if there are quotes inside the text (which look like \code{\\\"})within the quoted text.
#' So you need to extract based on \code{\"} but ignore \code{\\\"}, and only extract stuff between pairs of quotes.
#' @param text character vector with quotes to be extracted.
#' @param convert.text.quotes logical indicating whether or not to convert \\\" to \" after converting.
#' @examples
#' library(tidyverse)
#' # Should be a 3 item python list, with middle item being empty.
#' python.list <- "[\"no quotes here, ok?\",\"\",\"I like to put \\\"things\\\" in quotes\"]"
#' #This doesn't work....
#' str_extract_all(python.list,middle.pattern("\"",".*","\""))
#' #This also doesn't work...
#' str_extract_all(python.list,middle.pattern("\"","[^\"]*","\""))
#' #Even this doesn't work
#' str_extract_all(python.list,middle.pattern("(?<!\\\\)\\\"",".*","(?<!\\\\)\\\""))
#' #But: use this function to get it done.
#' str_extract_all_quotes(python.list)
#' @author Ying Taur
#' @keywords internal
#' @export
str_extract_all_quotes <- function(text,convert.text.quotes=TRUE) {
  lifecycle::deprecate_soft("0.0.2.0","str_extract_all_quotes()")
  #text="\"\", \"tRNA acetyltransferase TAN1\""
  quote.pattern <- "(?<!\\\\)\\\""
  quote.list <- lapply(text,function(x) {
    quote.pos <- gregexpr(quote.pattern,x,perl=TRUE)[[1]]
    if (quote.pos[1]==-1) {
      return(NULL)
    }
    if (length(quote.pos) %% 2!=0) stop("YTError: Found an odd number of quotes in this character string:\n",x)
    quote.pairs <- split(quote.pos,cumsum(rep(1:0,length.out=length(quote.pos))))
    within.quotes <- sapply(quote.pairs,function(y) substr(x,y[1]+1,y[2]-1))
    if (convert.text.quotes) {
      within.quotes <- gsub("\\\\\"","\\\"",within.quotes)
    }
    return(within.quotes)
  })
  return(quote.list)
}




#' Make Table
#'
#' `r lifecycle::badge("deprecated")`
#' Creates a summary table (data frame) variables from the data.
#'
#' This was written to create a "Table 1" of a manuscript.
#' @param data Data frame containing data to be described.
#' @param vars character vector of variables within \code{data} to be summarized.
#' @param by Optional, variable name (character) by which to summarize the data. Each separate value will be a column of data in the table.
#' @param showdenom logical, whether to show denominator in the cells.
#' @param fisher.test fisher logical, whether or not to calculate Fisher exact tests. Only performed if \code{by} is also specified.
#' @return Returns a data frame formatted to be summary table.
#' @examples
#' make.table(mtcars,c("cyl","gear"))
#' make.table(mtcars,c("cyl","gear"),by="vs",showdenom=TRUE)
#' @author Ying Taur
#' @keywords internal
#' @export
make.table <- function(data,vars,by=NULL,showdenom=FALSE,fisher.test=TRUE) {
  lifecycle::deprecate_soft("0.0.2.0","make.table()","make_table()")
  all.vars <- unique(c(vars,by))
  if (any(all.vars %notin% names(data))) {stop("YTError, variable not found in data frame: ",paste(setdiff(c(vars,by),names(data)),collapse=", "))}
  data <- data[,all.vars,drop=FALSE]
  if (!is.null(by)) {
    if (by %in% vars) {warning("YTWarning, ",paste(intersect(by,vars),collapse=",")," is listed in both 'vars' and 'by'!")}
  }
  factorize <- function(x,ifany=TRUE,as.string=TRUE) {
    if (!is.factor(x)) {x <- factor(x)}
    if (ifany & !any(is.na(x))) {return(x)}
    ll <- levels(x)
    if (!any(is.na(ll))) {ll <- c(ll, NA)}
    x <- factor(x, levels = ll, exclude = NULL)
    if(as.string) {levels(x)[is.na(levels(x))] <- "NA"}
    return(x)
  }
  data <- data %>% mutate_all(factorize)
  get.column <- function(subdata) {
    #subdata=data
    denom <- nrow(subdata)
    # subtbl <- plyr::adply(vars,1,function(var) {
    subtbl <- vars %>% map(function(var) {
      subdata %>% group_by(value=!!sym(var)) %>% tally() %>% complete(value,fill=list(n=0)) %>%
        mutate(var=var,value=ifelse(!is.na(value),as.character(value),"NA"),denom=denom,pct=n/denom)
    }) %>% bind_rows()

    if (showdenom) {
      subtbl <- subtbl %>% mutate(lbl=paste0(n,"/",denom," (",scales::percent(pct),")"))
    } else {
      subtbl <- subtbl %>% mutate(lbl=paste0(n," (",scales::percent(pct),")"))
    }
    #combine var and value pairs. the combined variable is saved as factor to preserve the order during spread
    subtbl <- subtbl %>% unite(var_value,var,value,sep="==") %>% mutate(var_value=factor(var_value,levels=var_value))
    return(subtbl)
  }
  tbl <- get.column(data) %>% mutate(column="total")
  if (!is.null(by)) {
    #run get.column function for each subgroup
    sub.tbl <- data %>% group_by_(column=by) %>% do(get.column(.)) %>% ungroup()
    #recode subgroup values to include variable name
    levels(sub.tbl$column) <- paste0(by,"=",levels(sub.tbl$column))
    #combines total and subgroups. use factor levels to preserve subgroup order when spread is performed.
    tbl <- tbl %>% bind_rows(sub.tbl) %>%
      mutate(column=factor(column,levels=c("var","value",levels(sub.tbl$column),"total")))
  }
  #reshape into final columns using spread command. then re-separate the var_value into separate variables
  tbl.all <- tbl %>% dplyr::select(var_value,column,lbl) %>% spread(column,lbl) %>% separate(var_value,c("var","value"),sep="==")
  if (fisher.test & !is.null(by)) {
    fisher.pval <- sapply(vars,function(var) {
      if (n_distinct(data[[var]])==1) {
        warning("YTWarning: ",var," does not vary. Skipping Fisher test.")
        return(NA_real_)
      }
      ftest <- fisher.test(data[[var]],data[[by]])
      ftest$p.value
    })
    tbl.all$fisher <- ""
    tbl.all$fisher[match(names(fisher.pval),tbl.all$var)] <- formatC(fisher.pval,format="f",digits=3)
  }
  return(tbl.all)
}






#' Select 2
#'
#' `r lifecycle::badge("deprecated")`
#' Basically \code{dplyr::select}, but ignores variables that aren't found in the data frame.
#'
#' @param data Data frame
#' @param ... Comma separated list of unquoted expressions. You can treat variable names like they are positions. Use positive values to select variables; use negative values to drop variables.
#' @return Returns \code{data}, but grouped by times and other variables.
#' @author Ying Taur
#' @keywords internal
#' @export
select2 <- function(data,...) {
  lifecycle::deprecate_soft("0.0.2.0","select2()","dplyr::select()",details="Use dplyr::select(any_of(...)) to skip columns that are missing.")
  select_vars <- quos(...)
  select_var_names <- sapply(select_vars,as_name)
  select_vars_keep <- select_vars[select_var_names %in% names(data)]
  data %>% select(!!!select_vars_keep)
}



#' Cox Proportional Hazards Regression
#'
#' `r lifecycle::badge("deprecated")`
#' Analyzes survival data by Cox regression.
#'
#' Convenience function for survival analysis. Typically uses the \code{coxphf} function.
#'
#' @param  ... variable names in the regression
#' @param starttime character column name for start times (either point to zero or indicate left censor times). Default is "tstart".
#' @param data survival data.
#' @param addto if specified, add results to this data.frame of results. Default is NULL
#' @param as.survfit if TRUE, return the survival fit object (use for kaplan-meier stuff).
#' @param firth whether or not to perform Firth's penalized likelihood. Default is TRUE.
#' @param formatted whether to format the data.frame of results. Default is TRUE
#' @param logrank whether to calculate log rank p-value. Default is FALSE
#' @param coxphf.obj whether to return cox results object (rather than regression table). Default is FALSE.
#' @param return.split.data whether to return data after split (do this to split time-dependent variables and run Cox manually). Default is FALSE
#' @return a regression table with the survival results
#' @author Ying Taur
#' @examples
#' stcox("vre.bsi","enterodom30",starttime="firstsampday",data=cid.patients)
#' @keywords internal
#' @export
stcox <- function( ... ,starttime="tstart",data,addto,as.survfit=FALSE,firth=TRUE,formatted=TRUE,logrank=FALSE,coxphf.obj=FALSE,return.split.data=FALSE) {
  lifecycle::deprecate_soft("0.0.2.0","stcox()","cox()",details="cox() takes data first and unquoted variable names.")
  requireNamespace("coxphf",quietly=TRUE)
  data <- data.frame(data)
  y <- c(...)[1]
  xvars <- c(...)[-1]
  y.day <- paste0(y,"_day")
  #xvars that are time-dependent
  td.xvars <- xvars[paste(xvars,"_day",sep="") %in% names(data)]
  if (length(td.xvars)>0) {
    td.xvars.day <- paste(td.xvars,"_day",sep="")
  } else {
    td.xvars.day <- NULL
  }
  all.vars <- unique(c(y,y.day,xvars,td.xvars.day,starttime))
  #if data is large, this speeds up a lot
  data <- data[,all.vars]
  #define y, s.start and s.stop
  data$y <- data[,y]
  data$s.start <- data[,starttime]
  data$s.stop <- data[,y.day]
  data <- subset(data,s.start<s.stop)
  #### check for missing x values.
  for (x in xvars) {
    missing.x <- is.na(data[,x])
    if (any(missing.x)) {
      print(paste0("  NOTE - missing values in ",x,", removing ",length(sum(missing.x))," values."))
      data <- data[!is.na(data[,x]),]
    }
  }
  splitline <- function(x) {
    #time dep xvars where x=1 (xvar.split are vars from td.xvars where splitting needs to be done)
    xvar.split <- td.xvars[c(x[,td.xvars]==1)]
    xvarday.split <- td.xvars.day[c(x[,td.xvars]==1)]
    if (length(xvar.split)==0) {
      return(x)
    } else {
      #cutpoints=time dep where xvars=1, and are between s.start and s.stop
      cutpoints <- unlist(c(x[,xvarday.split])) #days at which an xvar==1
      cutpoints <- cutpoints[x$s.start<cutpoints & cutpoints<x$s.stop] #eliminate days on s.start or s.stop
      cutpoints <- unique(cutpoints)
      #sort cutpoints and add s.start and s.stop at ends.
      cutpoints <- c(x$s.start,cutpoints[order(cutpoints)],x$s.stop)
      #set up new.x, with s.start and s.stop, y=0 by default
      new.x <- data.frame(s.start=cutpoints[-length(cutpoints)],s.stop=cutpoints[-1],y=0)
      #the last row of new.x takes value of y, the rest are y=0
      new.x[nrow(new.x),"y"] <- x$y
      #determine values of time dep x's (td.xvars) for each time interval. first, x=0 by default
      new.x[,td.xvars] <- 0
      for (i in 1:length(xvar.split)) {
        xvar <- xvar.split[i]
        xvarday <- xvarday.split[i]
        new.x[new.x$s.start>=x[,xvarday.split[i]],xvar.split[i]] <- 1
      }
      remaining.vars <- setdiff(names(x),names(new.x))
      new.x[,remaining.vars] <- x[,remaining.vars]
      return(new.x)
    }
  }
  if (length(td.xvars)>0) {
    # split row by row; base rbind (not bind_rows) because split rows can have different column types
    data <- map(seq_len(nrow(data)),~splitline(data[.x,,drop=FALSE])) %>% do.call(rbind,.)
    rownames(data) <- NULL
  }
  if (return.split.data) {
    return(data)
  }

  #calculate model
  leftside <- "survival::Surv(s.start,s.stop,y)"
  rightside <- paste(xvars,collapse=" + ")
  model <- paste(leftside,rightside,sep=" ~ ")
  formula <- as.formula(model)

  for (x in xvars) { #check for nonvarying predictors
    xvalues <- unique(data[,x])
    if (length(xvalues)==1) {
      stop("YTError: This predictor does not vary across observations: ",x," is always equal to ",xvalues)
    }
  }
  if (as.survfit) {
    #return a survfit object
    return(survival::survfit(formula,data=data))
  } else if (logrank) {
    #output logrank test
    results <- summary(coxph(formula,data=data))
    return(results$logtest[3])
  } else {
    results <- coxphf::coxphf(formula,data=data,firth=firth)
    if (coxphf.obj) {
      return(results)
    }
    results.table <- data.frame(
      model=model,
      yvar=y,
      xvar=names(results$coefficients),
      haz.ratio=exp(results$coefficients),
      lower.ci=results$ci.lower,
      upper.ci=results$ci.upper,
      p.value=results$prob,
      row.names=NULL,stringsAsFactors=FALSE)
    #mark time-dependent xvars with "(td)". note that this just looks for var in td.xvars;
    #if variable has level specifications, then it won't work. (could fix this with reg expr instead)
    if (length(td.xvars)>0) {
      results.table$xvar[results.table$xvar %in% td.xvars] <- sapply(results.table$xvar[results.table$xvar %in% td.xvars],function(x) paste0(x,"(td)"))
    }
    if (formatted) {
      results.table$signif <- as.character(cut(results.table$p.value,breaks=c(-Inf,0.05,0.20,Inf),labels=c("****","*","-")))
      results.table$haz.ratio <- format(round(results.table$haz.ratio,2),nsmall=2)
      results.table$lower.ci <- format(round(results.table$lower.ci,2),nsmall=2)
      results.table$upper.ci <- format(round(results.table$upper.ci,2),nsmall=2)
      results.table$p.value <- format(round(results.table$p.value,3),nsmall=3)
      results.table$haz.ratio <- paste0(results.table$haz.ratio," (",results.table$lower.ci," - ",results.table$upper.ci,")")
      results.table <- subset(results.table,select=c(model,yvar,xvar,haz.ratio,p.value,signif))
    }
    if (missing(addto)) {
      return(results.table)
    } else {
      return(rbind(addto,results.table))
    }
  }
}






#' Univariate Cox Proportional Hazards
#'
#' `r lifecycle::badge("deprecated")`
#' Perform univariate survival, then multivariate on significant variables.
#' @param yvars column name of survival endpoint.
#' @param xvars column names of predictors.
#' @param tstart column name of start variable.
#' @param data the data frame to be analyzed
#' @param firth whether to perform Firth's penalized likelihood correction.
#' @param multi whether to perform multivariate modelling of signficant univariate predictors
#' @param multi.cutoff if multivariate is done, the P-value cutoff for inclusion into the multivariate model.
#' @return A regression table containing results
#' @keywords internal
#' @export
univariate.stcox <- function(yvar,xvars,starttime="tstart",data,firth=TRUE,multi=FALSE,multi.cutoff=0.2) {
  lifecycle::deprecate_soft("0.0.2.0","univariate.stcox()","univariate.cox()",details="cox() takes data first and unquoted variable names.")
  # yvar="dead.180";xvars=c("age","race.group","detect.trop","imm.med.group2");starttime="tstart";data=pt;firth=F;multi=TRUE;multi.cutoff=0.2;referrent=FALSE
  results.list <- lapply(xvars,function(xvar) {
    print(xvar)
    tryCatch({
      stcox(yvar,xvar,starttime=starttime,data=data,firth=firth)
    },error=function(e) {
      warning(e$message)
      data.frame(model=paste0("Surv(s.start,s.stop,y) ~ ",xvar),yvar=yvar,xvar=paste0(xvar,"[ERROR non-varying]"),haz.ratio=NA,p.value=NA,signif=NA)
    })
  })

  results.table <- results.list %>% bind_rows()
  if (multi) {
    multi.signif <- sapply(results.list,function(tbl) {
      any(tbl$p.value<=multi.cutoff)
    })
    multivars <- xvars[multi.signif]
    message("Multivariate model:")
    if (length(multivars)>0) {
      message(paste0(multivars,collapse=","))
      multi.table <- stcox(yvar,multivars,starttime=starttime,data=data,firth=firth)
      names(multi.table) <- recode2(names(multi.table),c("haz.ratio"="multi.haz.ratio","p.value"="multi.p.value","signif"="multi.signif"))
      multi.table <- multi.table %>% select(-model)
      results.table <- results.table %>% select(-model)

      combined.table <- results.table %>% left_join(multi.table,by=c("yvar","xvar")) %>%
        mutate_at(vars(multi.haz.ratio,multi.p.value,multi.signif),function(x) ifelse(is.na(x),"",x))
      # return(list(uni=results.table,multi=multi.table))

      n.events <- sum(data[[yvar]])
      n.multivars <- length(multivars)
      print(paste0(round(n.events/n.multivars,3)," events per multivariable (",n.events,"/",n.multivars,", consider overfitting if less than 10)"))
      return(combined.table)
    } else {
      print("No variables in multivariate!")
      results.table <- subset(results.table,select=-model)
      results.table$multi.haz.ratio <- ""
      results.table$multi.p.value <- ""
      results.table$multi.signif <- ""
      return(results.table)
    }
  }
  return(results.table)
}




#' Create Survival Data Frame
#'
#' `r lifecycle::badge("deprecated")`
#' @param f.survfit the survival data
#' @param time0 time0 can be specified. It must be <= first event
#' @return Returns survival data frame
#' @keywords internal
#' @author Ying Taur
#' @export
createSurvivalFrame <- function(f.survfit,time0=0) {
  lifecycle::deprecate_soft("0.0.2.0","createSurvivalFrame()",details="Use survival::survfit() with the ggsurvfit package or ggplot2.")
  # define custom function to create a survival data.frame
  #YT edit: time0 can be specified. it must be <= first event. if it isn't use first event as time0
  time0 <- min(time0,f.survfit$time[1])
  # initialise frame variable
  f.frame <- NULL
  # check if more then one strata
  if (length(names(f.survfit$strata))==0) {
    f.frame <- data.frame(time=f.survfit$time, n.risk=f.survfit$n.risk, n.event=f.survfit$n.event, n.censor = f.survfit$n.censor, surv=f.survfit$surv, upper=f.survfit$upper, lower=f.survfit$lower)
    # create first two rows (start at 1)
    f.start <- data.frame(time=c(time0, f.frame$time[1]), n.risk=c(f.survfit$n, f.survfit$n), n.event=c(0,0), n.censor=c(0,0), surv=c(1,1), upper=c(1,1), lower=c(1,1))
    # add first row to dataset
    f.frame <- rbind(f.start, f.frame)
    # remove temporary data
    rm(f.start)
    # create data.frame with data from survfit
  } else { #multiple strata
    # create vector for strata identification
    f.strata <- NULL
    for(f.i in 1:length(f.survfit$strata)){
      # add vector for one strata according to number of rows of strata
      f.strata <- c(f.strata, rep(names(f.survfit$strata)[f.i], f.survfit$strata[f.i]))
    }
    # create data.frame with data from survfit (create column for strata)
    f.frame <- data.frame(time=f.survfit$time, n.risk=f.survfit$n.risk, n.event=f.survfit$n.event, n.censor = f.survfit
                          $n.censor, surv=f.survfit$surv, upper=f.survfit$upper, lower=f.survfit$lower, strata=factor(f.strata))
    # remove temporary data
    rm(f.strata)
    # create first two rows (start at 1) for each strata
    for(f.i in 1:length(f.survfit$strata)){
      # take only subset for this strata from data
      f.subset <- subset(f.frame, strata==names(f.survfit$strata)[f.i])
      # create first two rows (time: time0, time of first event) YT edit, not time 0 but
      f.start <- data.frame(time=c(time0, f.subset$time[1]), n.risk=rep(f.survfit[f.i]$n, 2), n.event=c(0,0), n.censor=c(0,0), surv=c(1,1), upper=c(1,1), lower=c(1,1), strata=rep(names(f.survfit$strata)[f.i],2))
      # add first two rows to dataset
      f.frame <- rbind(f.start, f.frame)
      # remove temporary data
      rm(f.start, f.subset)
    }
    # reorder data
    f.frame <- f.frame[order(f.frame$strata, f.frame$time), ]
    # rename row.names
    rownames(f.frame) <- NULL
  }
  # return frame
  return(f.frame)
}




#' At-Risk Table from Survival Data Frame
#'
#' `r lifecycle::badge("deprecated")`
#' @param t.breaks vector of times to calculate at-risk
#' @param sf survival frame
#' @param minus.epsilon.last.t means we substract a small amt from last timepoint, because otherwise it's all NA.
#' @author Ying Taur
#' @keywords internal
#' @export
survival.frame.atrisk.table <- function(t.breaks,sf,minus.epsilon.last.t=TRUE,melt=FALSE,row.name.xloc) {
  lifecycle::deprecate_soft("0.0.2.0","survival.frame.atrisk.table()",details="Use survival::survfit() with the ggsurvfit package or ggplot2.")
  #t.breaks=0:3*365;minus.epsilon.last.t=TRUE;melt=TRUE;row.name.xloc=-200
  epsilon <- (max(t.breaks) - min(t.breaks)) / 1000000
  t.breaks2 <- ifelse(t.breaks==max(t.breaks),t.breaks-epsilon,t.breaks)
  tbl <- data.frame(lapply(t.breaks2,function(t) {
    survival.frame.info(t,sf,"n.risk")
  }))
  names(tbl) <- paste0("time.",t.breaks)
  #the factor is to keep factor order same as order of table
  tbl <- data.frame(strata=factor(row.names(tbl),levels=row.names(tbl)),tbl,row.names=NULL)
  if (melt) {
    #default for xlocation
    if (missing(row.name.xloc)) {
      row.name.xloc <- -200
    }
    tbl[,paste0("time.",row.name.xloc)] <- tbl$strata
    measure.vars <- grep("time\\.",names(tbl),value=TRUE)
    atrisk.melt <- melt(tbl,measure.vars=measure.vars)
    atrisk.melt$x <- as.numeric(sub("^time\\.","",atrisk.melt$variable))
    atrisk.melt$y <- as.numeric(atrisk.melt$strata)
    atrisk.melt$label <- atrisk.melt$value
    return(atrisk.melt)
  } else {
    return(tbl)
  }
}

#' Survival Frame Info
#'
#' `r lifecycle::badge("deprecated")`
#' Given survival.frame, and time, provide info in the survivalframe.
#' @param t time
#' @param sf survival frame
#' @param infotype type of info needed. Needs to be a variable in survival frame.
#' @return info needed from survival frame
#' @author Ying Taur
#' @keywords internal
#' @export
survival.frame.info <- function(t,sf,infotype) {
  lifecycle::deprecate_soft("0.0.2.0","survival.frame.info()",details="Use survival::survfit() with the ggsurvfit package or ggplot2.")
  #given survival.frame, and time, provide info in the survivalframe.
  #infotype is the name of variable: "n.risk","surv",etc.
  if (!(infotype %in% names(sf))) {
    print("Error, infotype needs to be a variable in survival.frame")
    return(NULL)
  }
  if (!("strata" %in% names(sf))) {
    sf$strata <- "num.at.risk"
  }
  sf <- sf[order(sf$strata),]
  daply(sf,"strata",function(x) {
    before.times <- x$time<=t
    if (all(before.times)) {
      return(NA)
    } else {
      sub.x <- x[before.times,]
      return(sub.x[order(sub.x$time,decreasing=TRUE)[1],infotype])
    }
  })
}



#' Generate Kaplan-Meier curve in ggplot2
#'
#' `r lifecycle::badge("deprecated")`
#' Creates a Kaplan-Meier curve which can be used like a geom in ggplot2.
#'
#' Use this to make Kaplan-Meier curves in ggplot2. Utilizes the \code{geom_step} function to draw.
#' \code{yingtools::stcox} function is used to generate data from a survival frame.
#'
#' @param yvar character, used to indicate the variable set to be used as survival endpoint of interest.
#' For example, if \code{yvar="var1"} is specified, then \code{data} should have \code{"var1"} will represent
#' whether the endpoint occurred (logical or 0-1), and \code{"var1_day"} will represent the time at which
#' the event occurred (or didn't occur).
#' @param xvar character, indicating the variable within \code{data} that will contain the groups by which curves will be generated.
#' @param data data frame containing the survival data.
#' @param starttime character, specifying the column within \code{data} that indicates the survival start time.
#' If there is no left censoring, then this would refer to a vector of 0's. Default is \code{"tstart"}
#' @param flip.y logical, indicating whether or not to flip the y-axis. \code{flip.y = FALSE} by default (curve is downwards).
#' @param size line thickness for the survival curve.
#' @return A ggplot2 geom object with Kaplan-Meier curve.
#' @examples
#' library(ggplot2)
#' ggplot() + geom_kaplanmeier("dead","intensity",data=cid.patients)
#' @author Ying Taur
#' @keywords internal
#' @export
geom_kaplanmeier <- function(yvar,xvar=NULL,data,starttime="tstart",flip.y=FALSE,size=NULL,logrank=FALSE,logrank.pos=NULL,logrank.fontsize=5) {
  lifecycle::deprecate_soft("0.0.2.0","geom_kaplanmeier()",details="Use survival::survfit() with the ggsurvfit package or ggplot2.")
  if (is.null(xvar)) {
    data$one <- 1
    sf <- createSurvivalFrame(stcox(yvar,"one",starttime=starttime,data=data,as.survfit=TRUE))
  } else {
    sf <- createSurvivalFrame(stcox(yvar,xvar,starttime=starttime,data=data,as.survfit=TRUE))
    sf[,xvar] <- sub("^.+=","",sf$strata)
    if (is.factor(data[,xvar])) {
      sf[,xvar] <- factor(sf[,xvar],levels=levels(data[,xvar]))
    }
  }
  if (flip.y) {
    sf$surv <- 1 - sf$surv
  }
  if (is.null(xvar)) {
    if (is.null(size)) {
      g <- geom_step(data=sf,aes_string(x="time",y="surv"))
    } else {
      g <- geom_step(data=sf,aes_string(x="time",y="surv"),size=size)
    }
    g <- list(g,ylim(0,1))
  } else {
    if (is.null(size)) {
      g <- geom_step(data=sf,aes_string(x="time",y="surv",color=xvar,group=xvar))
    } else {
      g <- geom_step(data=sf,aes_string(x="time",y="surv",color=xvar,group=xvar),size=size)
    }
    g <- list(g,ylim(0,1))
    if (logrank) {
      #function to find best x,y for text
      find_best_spot <- function(plot) {
        gb <- ggplot_build(plot)
        xlim <- gb$layout$panel_params[[1]]$x.range
        ylim <- gb$layout$panel_params[[1]]$y.range
        xrange <- xlim[2]-xlim[1]
        yrange <- ylim[2]-ylim[1]
        xs <- seq(xlim[1],xlim[2],length.out=50)
        ys <- seq(ylim[1],ylim[2],length.out=50)
        d.data <- lapply(gb$data,function(data) {
          d.pts <- tibble()
          if (c("x","y") %allin% names(data)) {
            newdata <- data %>% select(x=x,y=y)
            d.pts <- d.pts %>% bind_rows(newdata)
          }
          if (c("xend","yend") %allin% names(data)) {
            newdata <- data %>% select(x=x,y=y)
            d.pts <- d.pts %>% bind_rows(newdata)
          }
          if (c("xmin","xmax","ymin","ymax") %allin% names(data)) {
            newdata1 <- data %>% select(x=xmin,y=ymin)
            newdata2 <- data %>% select(x=xmax,y=ymin)
            newdata3 <- data %>% select(x=xmin,y=ymax)
            newdata4 <- data %>% select(x=xmax,y=ymax)
            d.pts <- d.pts %>% bind_rows(newdata1,newdata2,newdata3,newdata4)
          }
          return(d.pts)
        }) %>% bind_rows() %>%
          filter(between(x,xlim[1],xlim[2]),between(y,ylim[1],ylim[2]))
        d.box1 <- tibble(x=xs) %>% crossing(y=ylim)
        d.box2 <- tibble(y=ys) %>% crossing(x=xlim)
        d <- bind_rows(d.box1,d.box2,d.data)
        pts <- tibble(xx=xs) %>% crossing(yy=ys) %>%
          crossing(d) %>%
          mutate(dist=sqrt(abs((xx-x)/xrange)^2+abs((yy-y)/yrange)^2)) %>%
          group_by(xx,yy) %>%
          summarize(min.dist=min(dist)) %>%
          ungroup() %>%
          slice(which.max(min.dist))
        return(tibble(x=pts$xx,y=pts$yy))
      }
      if (is.null(logrank.pos)) {
        gg <- ggplot() + g
        bestpos <- find_best_spot(gg)
        logrank.pos <- c(bestpos$x,bestpos$y)
      }
      g <- list(g,geom_logrank(yvar=yvar,xvar=xvar,data=data,starttime=starttime,pos=logrank.pos,logrank.fontsize=logrank.fontsize))
    }
  }
  return(g)
}


#' Generate label for Log-rank test results in ggplot2
#'
#' `r lifecycle::badge("deprecated")`
#' Adds the p-value for a log-rank test to a ggplot2 graph.
#' @author Ying Taur
#' @keywords internal
#' @export
geom_logrank <- function(yvar,xvar,data,starttime="tstart",pos,logrank.fontsize=5) {
  lifecycle::deprecate_soft("0.0.2.0","geom_logrank()",details="Use survival::survfit() with the ggsurvfit package or ggplot2.")
  if (length(pos)!=2) {
    stop("YTError: Logrank position should be a vector of size 2: c(x,y)")
  }
  logrank <- stcox(yvar=yvar,yvar=xvar,data=data,starttime=starttime,logrank=TRUE)
  logrank <- paste0("Log-rank\nP = ",formatC(logrank,format="f",digits=3))
  annotate("text",x=pos[1],y=pos[2],label=logrank,size=logrank.fontsize)
}



#' Logistic Regression
#'
#' `r lifecycle::badge("deprecated")`
#' Performs univariate or multivariate logistic regression
#'
#' Logistic regression is for prediction of yes/no outcomes.
#'
#' @return A logistic regression table containing predictors, odds ratios, confidence limits, and p-values.
#' @examples
#' # logistic regression predicting vs with mpg, cyl, and disp:
#' # specify yvar and xvar in model:
#' logistic("vs",c("mpg","cyl","disp"),data=mtcars)
#' # specify model:
#' logistic(vs~mpg+cyl+disp,data=mtcars)
#' @author Ying Taur
#' @keywords internal
#' @export
logistic <- function(x,...) {
  lifecycle::deprecate_soft("0.0.2.0","logistic()","logit()",details="logit() takes data first and unquoted variable names.")
  UseMethod("logistic")
}


#' @rdname logistic
#' @param yvar Y-variable of interest (column name within data). Should be either logical or 0-1.
#' @param xvar X-variable(s) of interest (vector of column names within data). A vector of length=1 will perform a univariate analysis, length>1 will perform a multivariate analysis.
#' @param data data frame containing the data.
#' @param firth Whether to apply Firth's penalized likelihood correction. Default is \code{FALSE}
#' @param formatted logical specifying whether to format the data in a table. Default is \code{TRUE}.
#' @param digits number of significant digits in results. Default is 3.
#' @export
logistic.character <- function(yvar, xvars ,data,firth=FALSE,formatted=TRUE,digits=3) {
  # y <- c(...)[1]
  # x <- paste(c(...)[-1],collapse="+")
  # model <- paste(y,x,sep="~")
  model <- paste0(yvar,"~",paste(xvars,collapse="+"))
  logistic(as.formula(model),data=data,firth=firth,formatted=formatted,digits=digits)
}

#' @rdname logistic
#' @param formula formula on which to perform logistic regression.
#' @export
logistic.formula <- function(formula, data=sys.parent(), firth=FALSE,formatted=TRUE,digits=3) {
  requireNamespace("logistf",quietly=TRUE)
  results <- logistf::logistf(formula, data=data, firth=firth)
  results.table <- data.frame(
    model=gsub("\"| ","",paste(deparse(results$formula),collapse="")),
    yvar=as.character(results$formula)[2],
    xvar=results$terms,
    odds.ratio=exp(results$coefficients),
    lower.ci=exp(results$ci.lower),
    upper.ci=exp(results$ci.upper),
    p.value=results$prob,
    row.names=NULL,stringsAsFactors=FALSE)
  #get rid of intercept line, keep above vars only
  results.table <- subset(results.table,xvar!="(Intercept)",select=c(model,yvar,xvar,odds.ratio,lower.ci,upper.ci,p.value))
  if (formatted) {
    results.table$signif <- cut(results.table$p.value,breaks=c(-Inf,0.05,0.20,Inf),labels=c("****","*","-"))
    numvars <- sapply(results.table,is.numeric)
    results.table[,numvars] <- sapply(results.table[,numvars],function(x) formatC(x,format="f",digits=digits))
    results.table$odds.ratio <- paste0(results.table$odds.ratio," (",results.table$lower.ci," - ",results.table$upper.ci,")")
    results.table <- subset(results.table,select=c(model,yvar,xvar,odds.ratio,p.value,signif))
  }
  return(results.table)
}



#' Univariate Logistic Regression
#'
#' `r lifecycle::badge("deprecated")`
#' Perform logistic regression analysis on a group of predictors, and optionally perform multivariate analysis on significant univariate predictors.
#'
#' @param yvar ...param1.description...xxx
#' @param xvars ...param2.description...
#' @param data data frame containing the data.
#' @param firth Whether to apply Firth's penalized likelihood correction. Default is \code{FALSE}
#' @param multi whether to contruct a multivariate model using univariate predictors. Default is \code{FALSE}
#' @param multi.cutoff P-value cutoff at which a univariate predictor is included in the multivariate. Default is \code{0.2}.
#' @param digits number of significant digits in results. Default is 3.
#' @return A logistic regression table containing predictors, odds ratios, confidence limits, and p-values.
#' @examples
#' univariate.logistic("vs",c("mpg","cyl","disp","am","gear"),data=mtcars,multi=TRUE)
#' @author Ying Taur
#' @keywords internal
#' @export
univariate.logistic <- function(yvar,xvars,data,firth=FALSE,multi=FALSE,multi.cutoff=0.2,digits=3) {
  lifecycle::deprecate_soft("0.0.2.0","univariate.logistic()","univariate.logit()",details="logit() takes data first and unquoted variable names.")
  # yvar="vs";xvars=c("mpg","cyl","disp","hp","drat","wt","qsec","am","gear","carb");data=mtcars;firth=F;multi=T;multi.cutoff=0.2;digits=3
  # results.table <- data.frame()
  # for (xvar in xvars) {
  #   print(xvar)
  #   results.table <- logistic(yvar,xvar,data=data,firth=firth,addto=results.table,digits=digits)
  # }
  results.table <- lapply(xvars,function(xvar) {
    print(xvar)
    logistic(yvar,xvar,data=data,firth=firth,digits=digits)
  }) %>% bind_rows()

  if (multi) {
    multivars <- results.table$xvar[results.table$p.value<=multi.cutoff]
    multivars <- unique(multivars)
    multivars <- sapply(multivars,function(x) {
      xvars[sapply(xvars,function(y) {
        y==x | grepl(paste0("^",y),x) & sub(y,"",x) %in% as.character(unique(c(data[,y],levels(data[,y]))))
      })]
    })
    print("multivariate model: ")
    print(paste0(multivars,collapse=", "))
    multi.table <- logistic(yvar,multivars,data=data,firth=firth,digits=digits)
    names(multi.table) <- c("model","yvar","xvar","multi.odds.ratio","multi.p.value","multi.signif")
    multi.table <- subset(multi.table,select=-model)
    results.table <- subset(results.table,select=-model)
    combined.table <- merge(results.table,multi.table,all.x=TRUE)
    results.table <- combined.table[order(factor(combined.table$xvar,levels=results.table$xvar)),]
    results.table <- data.frame(lapply(results.table,function(x) ifelse(is.na(x),"",as.character(x))))
  }
  return(results.table)
}


#' Determines if tstart-tstop occurs anywhere within interval.
#' `r lifecycle::badge("deprecated")`
#' @keywords internal
#' @export
occurs.within <- function(tstart,tstop,start.interval,stop.interval) {
  lifecycle::deprecate_soft("0.0.2.0","occurs.within()","overlaps()")
  tstop>=start.interval & stop.interval>=tstart
}






