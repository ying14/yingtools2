
# library(tidyverse);library(yingtools2);library(testthat);library(phyloseq)
test_that("calc.distance works", {
  # filter.phyloseq works
  phy <- cid.phy %>% filter(Patient_ID=="301")
  expect_true(is(phy,"phyloseq"))
  expect_lt(ntaxa(phy),ntaxa(cid.phy))
  # calc.distance works
  d.bray <- calc.distance(phy,method="bray")
  expect_true(is(d.bray,"dist"))
  d.unifrac <- calc.distance(phy,method="unifrac")
  expect_true(is(d.unifrac,"dist"))
  d.taxhorn <- calc.distance(phy,method="mean.horn")
  expect_true(is(d.taxhorn,"dist"))

})


test_that("phy.collapse.bins() handles NA criteria, and keeps samples", {
  phy <- phyloseq::prune_samples(phyloseq::sample_names(cid.phy)[30:1],cid.phy)
  ranks <- phyloseq::rank_names(phy)
  bins <- function(...) suppressMessages(phy.collapse.bins(...))
  # rows in a bin with no name: NA at a rank, but no <miscellaneous> or taxon name below
  n.unnamed <- function(tax) sum(is.na(tax$Phylum) & !grepl("<miscellaneous>",tax$Kingdom))
  # criteria that become NA after collapsing past Genus
  phy1 <- bins(phy,criteria=max.pctseqs<=0.001 & Genus!="Blautia")
  expect_equal(n.unnamed(get.tax(phy1)),0)
  expect_equal(phyloseq::sample_sums(phy1),phyloseq::sample_sums(phy))
  # samples without the taxon are kept, in the original order
  top.taxon <- names(which.max(phyloseq::taxa_sums(phy)))
  phy2 <- suppressWarnings(phyloseq::prune_taxa(top.taxon,phy))
  expect_true(any(phyloseq::sample_sums(phy2)==0))
  expect_warning(phy2.bin <- bins(phy2),"no reads")
  expect_equal(phyloseq::sample_sums(phy2.bin),phyloseq::sample_sums(phy2))
  # data frame where one sample has zero reads
  otu <- get.otu.melt(phy,filter.zero=FALSE,sample_data=FALSE)
  otu0 <- otu %>% dplyr::mutate(numseqs=ifelse(sample==sample[1],0,numseqs))
  otu.nosamp <- otu0 %>% dplyr::filter(sample!=sample[1])
  expect_warning(bin0 <- bins(otu0,taxranks=ranks,sample_vars=FALSE,criteria=max.pctseqs<=0.001),"1 sample has no reads")
  bin.nosamp <- bins(otu.nosamp,taxranks=ranks,sample_vars=FALSE,criteria=max.pctseqs<=0.001)
  expect_equal(n.unnamed(bin0),0)
  expect_setequal(bin0$otu,bin.nosamp$otu)
  expect_equal(sum(bin0$numseqs),sum(otu0$numseqs))
})


test_that("phy.collapse.bins() counts samples with no reads", {
  # A and B are in 5 of 10 samples, and s10 has no reads
  otu <- rbind(A=rep(1:0,each=5),B=rep(1:0,each=5),C=c(rep(98,5),rep(100,4),0))
  colnames(otu) <- paste0("s",1:10)
  tax <- cbind(Phylum="P",Genus=c("G","G","H"))
  rownames(tax) <- rownames(otu)
  phy <- phyloseq::phyloseq(phyloseq::otu_table(otu,taxa_are_rows=TRUE),phyloseq::tax_table(tax))
  bins <- function(...) suppressMessages(phy.collapse.bins(...,level=1,criteria=pct.detectable<=0.5))
  expect_warning(phy.bin <- bins(phy),"1 sample has no reads")
  expect_warning(df.bin <- bins(get.otu.melt(phy,filter.zero=FALSE),taxranks=c("Phylum","Genus"),sample_vars=FALSE),
                 "1 sample has no reads")
  expect_setequal(phyloseq::taxa_names(phy.bin),c("P|G|<miscellaneous> G","P|H|C"))
  expect_setequal(phyloseq::taxa_names(phy.bin),df.bin$otu)
  # no warning if all samples have reads
  expect_warning(bins(phyloseq::prune_samples(paste0("s",1:9),phy)),NA)
})
