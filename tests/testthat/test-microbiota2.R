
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


# 4 samples with 1000 reads each. G1 has 2 taxa, all others have 1.
#       Phylum Family Genus  % of reads
# a1    P1     F1     G1     0.5
# a2    P1     F1     G1     0.5
# b1    P1     F1     G2     2
# c1    P1     F2     G3     47
# d1    P2     F3     G4     50
bins.phy <- function(otu=matrix(c(5,5,20,470,500),nrow=5,ncol=4)) {
  tax <- cbind(Phylum=c("P1","P1","P1","P1","P2"),Family=c("F1","F1","F1","F2","F3"),Genus=c("G1","G1","G2","G3","G4"))
  dimnames(otu) <- list(c("a1","a2","b1","c1","d1"),paste0("s",1:4))
  rownames(tax) <- rownames(otu)
  samp <- data.frame(site=c("x","x","y","y"),row.names=colnames(otu))
  phyloseq::phyloseq(phyloseq::otu_table(otu,taxa_are_rows=TRUE),phyloseq::tax_table(tax),phyloseq::sample_data(samp))
}
quiet.bins <- function(...) suppressMessages(phy.collapse.bins(...))

test_that("phy.collapse.bins() collapses one rank at a time, up to level", {
  phy <- bins.phy()
  reads <- function(...) phyloseq::taxa_sums(quiet.bins(phy,criteria=max.pctseqs<=0.03,...))/4
  # a1+a2
  level1 <- c("P1|F1|G1|<miscellaneous> G1"=10,"P1|F1|G2|b1"=20,"P1|F2|G3|c1"=470,"P2|F3|G4|d1"=500)
  # then G1+G2. F1 is not collapsed, because there is nothing to combine it with
  level2 <- c("P1|F1|<miscellaneous> F1|NA"=30,"P1|F2|G3|c1"=470,"P2|F3|G4|d1"=500)
  sorted <- function(x) x[order(names(x))]
  expect_equal(sorted(reads(level=1)),sorted(level1))
  expect_equal(sorted(reads(level=2)),sorted(level2))
  expect_equal(sorted(reads()),sorted(level2))
  # samples are not mixed up
  expect_equal(phyloseq::sample_sums(quiet.bins(phy)),phyloseq::sample_sums(phy))
})

test_that("phy.collapse.bins() gives a clear error if level is out of range", {
  phy <- bins.phy()
  for (level in list(0,4,1.5,"Genus",1:2)) {
    expect_error(quiet.bins(phy,level=level),"should be a whole number from 1 to 3")
  }
})

test_that("phy.collapse.bins(fillin.levels=TRUE) fills in ranks below the collapsed one", {
  phy <- bins.phy()
  # F1+F2
  tax <- function(...) {
    get.tax(quiet.bins(phy,criteria=max.pctseqs<=0.47,...)) %>% dplyr::filter(Phylum=="P1")
  }
  expect_equal(tax()$Family,"<miscellaneous> P1")
  expect_true(is.na(tax()$Genus))
  expect_equal(tax(fillin.levels=TRUE)$Genus,"<miscellaneous> P1")
})

test_that("phy.collapse.bins() default criteria use the documented cutoffs", {
  # 200 samples with 1000 reads. each genus has 2 taxa with the same counts.
  one <- c(1,rep(0,199))
  two <- c(1,1,rep(0,198))
  counts <- list(max.yes=rep(1,200),max.no=rep(2,200),pct.yes=50*one,pct.no=50*two)
  otu <- do.call(rbind,rep(counts,each=2))
  otu <- rbind(otu,1000-colSums(otu))
  rownames(otu) <- paste0("t",1:9)
  colnames(otu) <- paste0("s",1:200)
  tax <- cbind(Phylum="P",Genus=c(rep(names(counts),each=2),"rest"))
  rownames(tax) <- rownames(otu)
  phy <- phyloseq::phyloseq(phyloseq::otu_table(otu,taxa_are_rows=TRUE),phyloseq::tax_table(tax))
  n <- table(get.tax(quiet.bins(phy,level=1))$Genus)
  # max.pctseqs<=0.001 or pct.detectable<=0.005
  expect_equal(c(n),c(max.no=2,max.yes=1,pct.no=2,pct.yes=1,rest=1))
})

test_that("phy.collapse.bins() calculates each criteria variable correctly", {
  otu <- matrix(c(5,5,20,470,500),nrow=5,ncol=4)
  otu[1:2,] <- rep(c(0,10,20,50),each=2)
  otu[5,] <- 1000-colSums(otu[1:4,])
  phy <- bins.phy(otu)
  # for a1 and a2
  stats <- list(n.detectable=3,pct.detectable=0.75,mean.pctseqs=0.02,median.pctseqs=0.015,max.pctseqs=0.05,min.pctseqs=0,
                total.numseqs=80,max.numseqs=50,min.numseqs=0,n.samps=4)
  inputs <- list(phyloseq=function(...) quiet.bins(phy,...),
                 data.frame=function(...) quiet.bins(get.otu.melt(phy),taxranks=phyloseq::rank_names(phy),sample_vars=FALSE,...))
  for (input in names(inputs)) {
    for (var in names(stats)) {
      collapsed <- function(value) {
        bin <- rlang::inject(inputs[[input]](level=1,criteria=abs(!!rlang::sym(var)-!!value)<1e-9))
        taxa <- if (is.data.frame(bin)) bin$otu else phyloseq::taxa_names(bin)
        "P1|F1|G1|<miscellaneous> G1" %in% taxa
      }
      expect_true(collapsed(stats[[var]]),label=paste(input,var))
      expect_false(collapsed(stats[[var]]+0.001),label=paste(input,var,"+0.001"))
    }
  }
  # min is not 0 if the taxon is in all samples
  bin <- quiet.bins(bins.phy(),level=1,criteria=min.pctseqs>=0.005 & min.numseqs>=5)
  expect_true("P1|F1|G1|<miscellaneous> G1" %in% phyloseq::taxa_names(bin))
})

test_that("phy.collapse.bins() for data frames: sample_vars and renamed columns", {
  phy <- bins.phy()
  ranks <- phyloseq::rank_names(phy)
  otu <- get.otu.melt(phy)
  bins <- function(data,...) quiet.bins(data,taxranks=ranks,criteria=max.pctseqs<=0.03,...)
  none <- bins(otu,sample_vars=FALSE)
  expect_setequal(none$otu,phyloseq::taxa_names(quiet.bins(phy,criteria=max.pctseqs<=0.03)))
  expect_false("site" %in% names(none))
  # determined from the data, or specified
  for (vars in list(TRUE,"site")) {
    bin <- bins(otu,sample_vars=vars)
    expect_equal(nrow(bin),nrow(none))
    expect_equal(bin$site,ifelse(bin$sample %in% c("s1","s2"),"x","y"))
  }
  renamed <- otu %>% dplyr::rename(samp=sample,asv=otu,n=numseqs) %>%
    bins(sample_id=samp,taxa_id=asv,abundance_var=n,sample_vars=FALSE) %>%
    dplyr::rename(sample=samp,otu=asv,numseqs=n)
  sorted <- function(x) dplyr::arrange(x,sample,otu)
  expect_equal(sorted(renamed),sorted(none))
})

test_that("phy.collapse.bins() for data frames gives clear errors", {
  otu <- get.otu.melt(bins.phy())
  ranks <- c("Phylum","Family","Genus")
  expect_error(quiet.bins(otu),"vars not found")
  expect_error(quiet.bins(rbind(otu,otu[1,]),taxranks=ranks),"not distinct")
  expect_error(quiet.bins(otu,taxranks=ranks,sample_vars=1),"character or logical")
  expect_error(quiet.bins(otu,taxranks=ranks,sample_vars="pctseqs"),"not unique")
})

test_that("phy.collapse.bins(return.tax.assignments=TRUE) shows what was collapsed", {
  phy <- bins.phy()
  assigned <- list(quiet.bins(phy,criteria=max.pctseqs<=0.03,return.tax.assignments=TRUE),
                   quiet.bins(get.otu.melt(phy),taxranks=c("Phylum","Family","Genus"),sample_vars=FALSE,
                              criteria=max.pctseqs<=0.03,return.tax.assignments=TRUE))
  for (x in assigned) {
    expect_equal(sum(x$n.taxa),5)
    misc <- x[x$n.taxa>1,]
    expect_equal(misc$new_taxonomy,"P1|F1|<miscellaneous> F1|NA")
    expect_setequal(strsplit(misc$old_taxonomy,"\n")[[1]],c("P1|F1|G1|a1","P1|F1|G1|a2","P1|F1|G2|b1"))
  }
})

test_that("as.phylo.formula2() gives the same tree for factors and characters", {
  tax <- data.frame(Family=c("F1","F1","F2"),Genus=c("G1","G2","G3"),Species=c("S1","S2","S3"))
  tree <- as.phylo.formula2(~Family/Genus/Species,data=tax)
  expect_setequal(tree$tip.label,tax$Species)
  expect_equal(as.phylo.formula2(~Family/Genus/Species,data=dplyr::mutate(tax,dplyr::across(dplyr::everything(),factor))),tree)
})

test_that("phy.ordinate() CAP matches phyloseq, and works if formula.tools is loaded", {
  phy <- phyloseq::prune_samples(phyloseq::sample_names(cid.phy)[1:20],cid.phy)
  ord <- suppressWarnings(phy.ordinate(phy,"CAP",distance="bray",formula=~day+Consistency))
  if (!isNamespaceLoaded("formula.tools")) {
    ref <- suppressWarnings(phyloseq::ordinate(phy,"CAP",distance="bray",formula=~day+Consistency))
    expect_equal(ord$obj$CA,ref$CA)
    expect_equal(ord$obj$CCA$eig,ref$CCA$eig)
  }
  skip_if_not_installed("formula.tools")
  loadNamespace("formula.tools")
  ord2 <- suppressWarnings(phy.ordinate(phy,"CAP",distance="bray",formula=~day+Consistency))
  expect_equal(ord2$data,ord$data)
})
