# library(tidyverse);library(yingtools2);library(testthat);library(phyloseq)

otu.179 <- function() {
  suppressMessages(get.otu.melt(cid.phy)) %>% dplyr::filter(Patient_ID=="179")
}
# drawn bars: position, color
bars <- function(g) {
  ggplot2::layer_data(g) %>% dplyr::as_tibble() %>%
    dplyr::transmute(PANEL=as.character(PANEL),x=as.numeric(x),ymin,ymax,fill) %>%
    dplyr::arrange(PANEL,x,ymin,ymax,fill)
}
legend <- function(g) {
  ggplot2::get_guide_data(g,"fill")
}

test_that("scale_fill_taxonomy() gets data and fill from geom_taxonomy()", {
  otu <- otu.179()
  pal <- bacterial.palette[c(1:4,length(bacterial.palette))]
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu,label=Genus))
  long <- g + geom_taxonomy() + scale_fill_taxonomy(name="Bacterial Taxa",data=otu,fill=otu,tax.palette=pal)
  short <- g + geom_taxonomy() + scale_fill_taxonomy("Bacterial Taxa",tax.palette=pal)
  expect_equal(bars(short),bars(long))
  expect_equal(legend(short),legend(long))
  expect_equal(ggplot2::get_labs(short)$fill,"Bacterial Taxa")
  # order of layer and scale doesn't matter, and mapping can be in the layer
  first <- ggplot(otu) + scale_fill_taxonomy("Bacterial Taxa",tax.palette=pal) +
    geom_taxonomy(aes(x=sample,y=pctseqs,fill=otu))
  expect_equal(bars(first),bars(long))
  # palette can be in the geom instead
  geom.pal <- g + geom_taxonomy(tax.palette=pal) + scale_fill_taxonomy("Bacterial Taxa")
  expect_equal(bars(geom.pal),bars(long))
  expect_equal(legend(geom.pal),legend(long))
})

test_that("scale_fill_taxonomy() without data does not keep data from an earlier plot", {
  otu <- otu.179()
  sc <- scale_fill_taxonomy("Bacterial Taxa")
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy() + sc
  before <- bars(g)
  g2 <- ggplot(otu,aes(x=sample,y=pctseqs,fill=Genus)) + geom_taxonomy() + sc
  expect_equal(bars(g2),bars(ggplot(otu,aes(x=sample,y=pctseqs,fill=Genus)) + geom_taxonomy()))
  expect_equal(bars(g),before)
})

test_that("scale_fill_taxonomy() without data covers taxa from all geom_taxonomy() layers", {
  otu <- otu.179()
  samps <- unique(otu$sample)
  g <- ggplot(mapping=aes(x=sample,y=pctseqs,fill=otu)) +
    geom_taxonomy(data=dplyr::filter(otu,sample==samps[1])) +
    geom_taxonomy(data=dplyr::filter(otu,sample!=samps[1]))
  all <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  b <- ggplot2::ggplot_build(g)
  expect_setequal(c(ggplot2::layer_data(g,1)$fill,ggplot2::layer_data(g,2)$fill),bars(all)$fill)
  expect_false("grey50" %in% ggplot2::layer_data(g,2)$fill)
})

test_that("taxonomy scales give a clear error if data or fill cannot be determined", {
  otu <- otu.179()
  # scale is added before the geom that has the data
  g <- ggplot() + scale_fill_taxonomy("Bacterial Taxa") + geom_col(aes(x=sample,y=pctseqs,fill=otu),data=otu)
  expect_error(ggplot2::ggplot_build(g),"needs data")
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=paste(otu))) + geom_taxonomy()
  expect_error(ggplot2::ggplot_build(g),"column name")
})

test_that("geom_taxonomy() stacking order comes from the scale", {
  otu <- otu.179()
  # plot data without the taxonomy columns
  slim <- otu %>% dplyr::select(sample,otu,pctseqs)
  g <- ggplot(slim,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy() + scale_fill_taxonomy(data=cid.phy,fill=otu)
  full <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  expect_equal(bars(g),bars(full))
  # groups are stacked in the order of the palette, from the top
  colors <- get.taxonomy.colordata(otu,unitvar=otu)
  grp <- colors$name[match(bars(full)$fill,colors$color)]
  expect_true(all(tapply(as.integer(grp),bars(full)$x,function(x) all(diff(x)<=0))))
})

test_that("geom_taxonomy() has correct totals if y is transformed, with or without ribbon", {
  otu <- otu.179()
  totals <- otu %>% dplyr::group_by(day) %>% dplyr::summarize(total=sum(numseqs)) %>% dplyr::arrange(day)
  g <- ggplot(otu,aes(x=day,y=numseqs,fill=otu))
  for (ribbon in c(FALSE,TRUE)) {
    for (trans in list(log_epsilon_trans(100),scales::log10_trans())) {
      b <- suppressWarnings(bars(g + geom_taxonomy(show.ribbon=ribbon) + scale_y_continuous(trans=trans)))
      tops <- b %>% dplyr::group_by(x) %>% dplyr::summarize(top=max(ymax)) %>% dplyr::arrange(x)
      expect_equal(tops$top,trans$transform(totals$total))
    }
  }
})


# list all grobs within a grob, by class or name
find_grobs <- function(x,class=NULL,name=NULL) {
  found <- (!is.null(class) && inherits(x,class)) || (!is.null(name) && identical(x$name,name))
  children <- c(x$grobs,x$children)
  c(if (found) list(x),unlist(lapply(children,find_grobs,class=class,name=name),recursive=FALSE))
}
legend_grob <- function(g,position="right") {
  # avoid creating Rplots.pdf
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  gt <- ggplot2::ggplotGrob(g)
  gt$grobs[[which(gt$layout$name==paste0("guide-box-",position))]]
}
n_brackets <- function(...) {
  length(find_grobs(legend_grob(...),class="legendbracket"))
}

test_that("taxonomy scales get data and column from the plot, for other geoms", {
  otu <- otu.179()
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_col()
  expect_equal(bars(g + scale_fill_taxonomy()),bars(g + scale_fill_taxonomy(data=otu,fill=otu)))
  colours <- function(g) ggplot2::layer_data(g)$colour
  g <- ggplot(otu,aes(x=sample,y=pctseqs,color=otu)) + geom_point()
  full <- colours(g + scale_color_taxonomy(data=otu,color=otu))
  expect_equal(colours(g + scale_color_taxonomy()),full)
  # data and mapping in the layer
  g <- ggplot() + geom_point(aes(x=sample,y=pctseqs,color=otu),data=otu)
  expect_equal(colours(g + scale_color_taxonomy()),full)
  # as a list
  expect_equal(colours(ggplot(otu,aes(x=sample,y=pctseqs,color=otu)) + list(geom_point(),scale_color_taxonomy())),full)
  # the same scale can be used for another plot
  sc <- scale_color_taxonomy()
  invisible(ggplot2::ggplot_build(g + sc))
  g2 <- ggplot(dplyr::filter(otu,Phylum=="Firmicutes"),aes(x=sample,y=pctseqs,color=taxon)) + geom_point()
  expect_equal(colours(g2 + sc),colours(g2 + scale_color_taxonomy()))
})

test_that("scale_fill_taxonomy() works for geom_taxonomy() plus a layer without taxonomy columns", {
  otu <- otu.179()
  slim <- otu %>% dplyr::select(sample,otu,pctseqs) %>% dplyr::slice_head(n=3)
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy() + geom_col(data=slim)
  expect_error(ggplot2::ggplot_build(g + scale_fill_taxonomy("Bacterial Taxa")),NA)
})

test_that("guide_taxonomy() draws the same keys for different geoms", {
  otu <- otu.179()
  g <- ggplot(otu,aes(x=sample,y=pctseqs,color=otu)) + geom_point()
  expect_length(find_grobs(legend_grob(g + scale_color_taxonomy()),class="points"),0)
  expect_gt(length(find_grobs(legend_grob(g + scale_color_taxonomy(guide=guide_taxonomy(key.type="layer"))),class="points")),0)
  fills <- function(g) {
    find_grobs(legend_grob(g),class="rect") %>% lapply(function(x) x$gp$fill) %>% unlist(use.names=FALSE)
  }
  tax <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  expect_equal(fills(g + scale_color_taxonomy()),fills(tax))
})

test_that("guide_taxonomy(downwards=TRUE) sets the theme, unless specified", {
  otu <- otu.179()
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy() +
    scale_fill_taxonomy(guide=guide_taxonomy(downwards=TRUE))
  angles <- function(g) {
    find_grobs(legend_grob(g),class="text") %>% lapply(function(x) x$rot) %>% unlist() %>% unique() %>% sort()
  }
  expect_equal(angles(g) %% 360,270)
  expect_equal(angles(g + theme(legend.text=element_text(angle=-45))) %% 360,c(270,315))
  # one row by default
  labels <- grep("^label-",find_grobs(legend_grob(g),class="gtable")[[2]]$layout$name,value=TRUE)
  expect_length(labels,length(bacterial.palette))
  expect_length(unique(sub("^label-([0-9]+)-.*","\\1",labels)),1)
})

test_that("guide_taxonomy() draws brackets", {
  otu <- otu.179()
  clostridia <- list("Clostridia"=c("Lachnospiraceae (family)","Oscillospiraceae (family)","Eubacteriales (order)"))
  bacilli <- list("Bacilli"=c("Enterococcus (genus)","Streptococcus (genus)","Staphylococcus (genus)","Lactobacillus (genus)"))
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  bracket <- function(...) g + scale_fill_taxonomy(guide=guide_taxonomy(...))
  expect_equal(n_brackets(bracket()),0)
  expect_equal(n_brackets(bracket(brackets=clostridia)),1)
  expect_equal(n_brackets(bracket(brackets=c(clostridia,bacilli))),2)
  expect_equal(n_brackets(bracket(brackets=c(clostridia,bacilli),downwards=TRUE)),2)
  # split if in more than one column
  expect_equal(n_brackets(bracket(brackets=c(clostridia,bacilli),ncol=3)),3)
  expect_warning(n_brackets(bracket(brackets=clostridia,ncol=3) + theme(legend.byrow=TRUE)),"split")
  # bracket covers the right rows, next to the labels
  for (pos in c("right","left")) {
    gt <- find_grobs(legend_grob(bracket(brackets=clostridia,bracket.position="labels") + theme(legend.text.position=pos)),class="gtable")[[2]]
    lay <- gt$layout
    labels <- lay[grepl("^label-",lay$name),]
    br <- lay[grepl("^bracket",lay$name),]
    expect_equal(c(br$t,br$b),labels$t[c(2,4)])
    expect_equal(br$l-labels$l[1],if (pos=="right") 1 else -1)
  }
  # wrong names are an error, but groups dropped from the legend are not
  expect_error(n_brackets(bracket(brackets=list(x="Lachnospiraceae"))),"Lachnospiraceae")
  expect_error(guide_taxonomy(brackets=c("a","b")),"named list")
  few <- ggplot(dplyr::filter(otu,Phylum=="Firmicutes",Genus!="Enterococcus"),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy() +
    scale_fill_taxonomy(drop=TRUE,guide=guide_taxonomy(brackets=bacilli))
  expect_equal(n_brackets(few),1)
})

test_that("geom_taxonomy() works when faceted by sample", {
  otu <- otu.179()
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  faceted <- g + ggplot2::facet_wrap(~sample,scales="free_x")
  by.sample <- function(b,var) split(b[c("ymin","ymax","fill")],as.integer(b[[var]])) %>% lapply(as.list)
  expect_equal(by.sample(bars(faceted),"PANEL"),by.sample(bars(g),"x"))
})


# one bar with 3 taxa: large, medium, and too small to label
small_bar <- function() {
  dplyr::tibble(sample="s1",otu=c("a","b","c"),pctseqs=c(0.7,0.299,0.001),
                Phylum="P",Order="O",Family="F",Genus=c("Blautia","Enterococcus","Tiny"))
}
# panel, after calculating everything needed for drawing (e.g. fitted text)
panel_grob <- function(g) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  gt <- ggplot2::ggplotGrob(g + theme(legend.position="none"))
  # calculated grobs are in children (grobs has the originals)
  forced <- grid::grid.force(gt)$children
  lapply(forced,find_grobs,class="gTree") %>% unlist(recursive=FALSE) %>%
    purrr::keep(~grepl("^panel",.x$name)) %>% .[[1]]
}
text_labels <- function(x) {
  find_grobs(x,class="text") %>% lapply(function(x) as.character(x$label)) %>% unlist(use.names=FALSE)
}

test_that("geom_taxonomy() draws labels that fit", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu,label=Genus))
  labels <- function(...) sort(text_labels(panel_grob(g + geom_taxonomy(...))))
  expect_equal(labels(),c("Blautia","Enterococcus"))
  # label.pct.cutoff is for regular text
  expect_equal(labels(fit.text=FALSE),"Blautia")
  expect_equal(labels(fit.text=FALSE,label.pct.cutoff=0.2),c("Blautia","Enterococcus"))
  expect_null(text_labels(panel_grob(g + geom_taxonomy(fit.text=FALSE,label.pct.cutoff=0.9))))
  # no label
  expect_null(text_labels(panel_grob(ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy())))
})

test_that("geom_taxonomy(contrast=TRUE) changes label color on dark fills only", {
  pal <- rlang::exprs("dark"=Genus=="Blautia" ~ "navy","light"=TRUE ~ "lightyellow")
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu,label=Genus))
  colors <- function(...) {
    txt <- find_grobs(panel_grob(g + geom_taxonomy(tax.palette=pal,...)),class="text")
    # alpha() is used for text, so colors are in hex
    purrr::map_chr(txt,~substr(scales::alpha(.x$gp$col),1,7)) %>% setNames(purrr::map_chr(txt,~as.character(.x$label)))
  }
  expect_equal(unname(colors()),c("#000000","#000000"))
  contrast <- colors(contrast=TRUE)
  expect_false(contrast[["Blautia"]]=="#000000")
  expect_equal(contrast[["Enterococcus"]],"#000000")
})

test_that("geom_taxonomy() warns about arguments that do not go together", {
  expect_warning(geom_taxonomy(fit.text=FALSE,contrast=TRUE),"Ignoring contrast")
  expect_warning(geom_taxonomy(fit.text=FALSE,reflow=TRUE),"Ignoring reflow")
  expect_warning(geom_taxonomy(check_overlap=TRUE),"Ignoring check_overlap")
})

test_that("geom_taxonomy() draws ribbons and sample outlines", {
  bar <- dplyr::bind_rows(small_bar(),dplyr::mutate(small_bar(),sample="s2"))
  g <- ggplot(bar,aes(x=sample,y=pctseqs,fill=otu))
  n_ribbons <- function(...) length(find_grobs(panel_grob(g + geom_taxonomy(...)),class="polygon"))
  expect_equal(n_ribbons(),0)
  # one for each taxon
  expect_equal(suppressWarnings(n_ribbons(show.ribbon=TRUE)),3)
  # one outline for each sample, covering the whole bar
  outlines <- find_grobs(panel_grob(g + geom_taxonomy(sample.colour="red")),class="rect") %>%
    purrr::keep(~"red" %in% .x$gp$col)
  expect_length(outlines,1)
  bars <- find_grobs(panel_grob(g + geom_taxonomy()),class="rect") %>% purrr::keep(~length(.x$height)==6)
  expect_length(outlines[[1]]$height,2)
  expect_equal(sum(as.numeric(outlines[[1]]$height)),sum(as.numeric(bars[[1]]$height)))
})

test_that("geom_taxonomy() shows samples with no reads as empty bars", {
  bar <- dplyr::bind_rows(small_bar(),dplyr::mutate(small_bar(),sample="s2",pctseqs=0)) %>%
    dplyr::mutate(numseqs=pctseqs*1000)
  g <- ggplot(bar,aes(x=sample,y=numseqs,fill=otu))
  for (ribbon in c(FALSE,TRUE)) {
    for (trans in list(scales::identity_trans(),log_epsilon_trans(100))) {
      b <- bars(g + geom_taxonomy(show.ribbon=ribbon) + scale_y_continuous(trans=trans))
      expect_equal(b$ymax[b$x==2],c(0,0,0))
      expect_equal(max(b$ymax[b$x==1]),trans$transform(1000))
    }
  }
})

test_that("geom_taxonomy() draws an empty panel if there is no data", {
  g <- ggplot(small_bar()[0,],aes(x=sample,y=pctseqs,fill=otu))
  expect_error(legend_grob(g + geom_taxonomy()),NA)
  expect_error(legend_grob(g + geom_col() + scale_fill_taxonomy()),NA)
})

test_that("geom_taxonomy() gives clear errors for unsupported plots", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu,label=Genus))
  expect_error(legend_grob(ggplot(small_bar(),aes(x=pctseqs,y=sample,fill=otu)) + geom_taxonomy()),"coord_flip")
  expect_error(legend_grob(g + geom_taxonomy() + coord_flip()),NA)
  expect_error(legend_grob(g + geom_taxonomy() + coord_polar()),"polar")
  expect_error(legend_grob(g + geom_taxonomy(fit.text=FALSE) + coord_polar()),NA)
})

test_that("fill and color taxonomy scales can be used together", {
  otu <- otu.179()
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu,color=otu)) + geom_col()
  expect_no_warning(both <- legend_grob(g + scale_fill_taxonomy() + scale_color_taxonomy()))
  # one legend, same as with fill only
  fill.only <- legend_grob(ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_col() + scale_fill_taxonomy())
  gp <- function(x,var) find_grobs(x,class="rect") %>% lapply(function(x) x$gp[[var]]) %>% unlist(use.names=FALSE)
  expect_equal(text_labels(both),text_labels(fill.only))
  expect_equal(gp(both,"fill"),gp(fill.only,"fill"))
  expect_equal(gp(both,"col"),gp(fill.only,"col"))
})

test_that("guide_taxonomy(position=) moves the legend", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  for (pos in c("top","right","bottom","left")) {
    gd <- legend_grob(g + scale_fill_taxonomy(guide=guide_taxonomy(position=pos)),position=pos)
    expect_true("Other Bacteria" %in% text_labels(gd))
  }
  expect_error(guide_taxonomy(position="middle"),"position")
})

test_that("guide_taxonomy(override.tax.palette=) changes the legend, and warns if colors are missing", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  labels <- function(pal) {
    text_labels(legend_grob(g + scale_fill_taxonomy(guide=guide_taxonomy(override.tax.palette=pal)))) %>% setdiff("otu")
  }
  used <- bacterial.palette[c("Enterococcus (genus)","Other Bacteria")]
  expect_no_warning(shown <- labels(used))
  expect_equal(shown,names(used))
  expect_warning(shown <- labels(used[2]),"not represented")
  expect_equal(shown,"Other Bacteria")
})

test_that("guide_taxonomy() keys are strips, in the right direction", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy() + theme(legend.key.size=unit(1,"cm"))
  # dimensions of the legend keys in cm, and of the colors within a key
  keys <- function(downwards) {
    gt <- find_grobs(legend_grob(g + scale_fill_taxonomy(guide=guide_taxonomy(downwards=downwards))),class="gtable")[[2]]
    lay <- gt$layout[grepl("^key-",gt$layout$name),]
    strips <- find_grobs(gt,class="gtable") %>% purrr::keep(~all(purrr::map_lgl(.x$grobs,inherits,"rect")))
    list(size=as.numeric(if (downwards) gt$heights[lay$t[1]] else gt$widths[lay$l[1]]),strip=dim(strips[[1]]))
  }
  n.colors <- length(rlang::eval_tidy(rlang::f_rhs(bacterial.palette[[1]])))
  expect_equal(keys(FALSE),list(size=3,strip=c(1,n.colors)))
  expect_equal(keys(TRUE),list(size=3,strip=c(n.colors,1)))
})

test_that("guide_taxonomy() brackets show their label, and work with reverse=TRUE", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  groups <- names(bacterial.palette)[2:4]
  for (reverse in c(FALSE,TRUE)) {
    lg <- legend_grob(g + scale_fill_taxonomy(guide=guide_taxonomy(reverse=reverse,brackets=list("Clostridia"=groups))))
    expect_equal(text_labels(find_grobs(lg,class="legendbracket")[[1]]),"Clostridia")
    # labels in the rows covered by the bracket
    gt <- find_grobs(lg,class="gtable")[[2]]
    is.label <- grepl("^label-",gt$layout$name)
    br <- gt$layout[grepl("^bracket",gt$layout$name),]
    covered <- is.label & gt$layout$t>=br$t & gt$layout$t<=br$b
    expect_setequal(unlist(lapply(gt$grobs[covered],text_labels)),groups)
  }
})

test_that("get.taxonomy.colordata() gives clear errors", {
  bar <- small_bar()
  colordata <- function(...) get.taxonomy.colordata(bar,unitvar=otu,tax.palette=rlang::exprs(...))
  expect_error(get.taxonomy.colordata(bar,unitvar=otu,tax.palette=list(a="red")),"list of formulas")
  expect_error(colordata(a=Species=="x" ~ "red"),"not found in data: Species")
  expect_error(colordata(a=TRUE ~ "notacolor"),"not a valid color set: notacolor")
  expect_error(colordata(a=Genus=="Blautia" ~ "red",b=TRUE ~ "red"),"duplicated")
})

test_that("taxonomy colors are stable, and the same for old and new taxon names", {
  tax <- get.tax(cid.phy)
  colors <- function(tax) {
    get.taxonomy.colordata(tax,unitvar=otu) %>% dplyr::filter(!is.na(unit)) %>% {setNames(.$color,.$unit)}
  }
  full <- colors(tax)
  # a subset of taxa, in another order
  part <- colors(tax[seq(nrow(tax),1,by=-50),])
  expect_equal(part,full[names(part)])
  new.names <- c("Bacteroidetes"="Bacteroidota","Proteobacteria"="Pseudomonadota","Actinobacteria"="Actinomycetota",
                 "Clostridiales"="Eubacteriales","Ruminococcaceae"="Oscillospiraceae")
  renamed <- tax %>% dplyr::mutate(dplyr::across(c(Phylum,Order,Family),~dplyr::recode(.x,!!!new.names)))
  expect_false(identical(renamed,tax))
  expect_equal(colors(renamed)[names(full)],full)
})

test_that("show.tax.legend() draws all groups in the palette", {
  for (pal in list(bacterial.palette,fungal.palette)) {
    grDevices::pdf(NULL)
    show.tax.legend(pal)
    drawn <- grid::grid.grab()
    grDevices::dev.off()
    expect_true(all(names(pal) %in% text_labels(drawn)))
  }
})

test_that("guide_taxonomy() brackets can be next to colors or labels, with vertical or horizontal text", {
  g <- ggplot(small_bar(),aes(x=sample,y=pctseqs,fill=otu)) + geom_taxonomy()
  groups <- names(bacterial.palette)[2:4]
  # where the bracket is, compared to the colors and labels, and the angle and thickness (cm) of the bracket
  bracket <- function(...,text.position=NULL) {
    guide <- guide_taxonomy(brackets=list("Clostridia"=groups),...)
    lg <- legend_grob(g + scale_fill_taxonomy(guide=guide) + theme(legend.text.position=text.position))
    gt <- find_grobs(lg,class="gtable")[[2]]
    rows <- function(pattern) gt$layout[grepl(pattern,gt$layout$name),]
    br <- rows("^bracket")
    key <- rows("^key-")
    label <- rows("^label-")
    br.grob <- find_grobs(lg,class="legendbracket")[[1]]
    # 2nd to 4th group are covered
    across <- if (key$l[1]==key$l[2]) "l" else "t"
    along <- if (across=="l") c("t","b") else c("l","r")
    expect_equal(unlist(br[along],use.names=FALSE),key[[along[1]]][c(2,4)])
    list(from.colors=br[[across]]-key[[across]][1],from.labels=br[[across]]-label[[across]][1],
         angle=find_grobs(br.grob,class="text")[[1]]$rot,size=br.grob$size)
  }
  # default: left of the colors, vertical text
  default <- bracket()
  expect_equal(default$from.colors,-1)
  expect_equal(default$angle,90)
  expect_equal(bracket(bracket.position="colors",bracket.text="vertical"),default)
  # horizontal text needs more space
  horizontal <- bracket(bracket.text="horizontal")
  expect_equal(horizontal$from.colors,-1)
  expect_equal(horizontal$angle,0)
  expect_gt(horizontal$size,default$size)
  # right of the labels
  expect_equal(bracket(bracket.position="labels")[c("from.labels","angle")],list(from.labels=1,angle=90))
  expect_equal(bracket(bracket.position="labels",bracket.text="horizontal")[c("from.labels","angle")],list(from.labels=1,angle=0))
  # labels on the left: sides are switched
  expect_equal(bracket(text.position="left")$from.colors,1)
  expect_equal(bracket(text.position="left",bracket.position="labels")$from.labels,-1)
  # downwards: above the colors or below the labels, and text is horizontal by default
  down <- bracket(downwards=TRUE)
  expect_equal(down$from.colors,-1)
  expect_equal(down$angle,0)
  down.vertical <- bracket(downwards=TRUE,bracket.text="vertical")
  expect_equal(down.vertical$angle,-90)
  expect_gt(down.vertical$size,down$size)
  expect_equal(bracket(downwards=TRUE,bracket.position="labels")[c("from.labels","angle")],list(from.labels=1,angle=0))
  # not valid
  expect_error(guide_taxonomy(bracket.position="top"),"arg")
  expect_error(guide_taxonomy(bracket.text="diagonal"),"bracket.text")
})
