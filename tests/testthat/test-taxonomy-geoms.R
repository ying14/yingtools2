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

test_that("scale_fill_taxonomy() without data gives a clear error with other geoms", {
  otu <- otu.179()
  g <- ggplot(otu,aes(x=sample,y=pctseqs,fill=otu)) + geom_col() + scale_fill_taxonomy("Bacterial Taxa")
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
