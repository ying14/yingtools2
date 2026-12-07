# library(tidyverse);library(yingtools2);library(testthat);library(phyloseq)

test_that("mutate on phyloseq can reuse columns created earlier in the same call", {
  phy <- cid.phy %>% mutate(g2=paste(Genus,"x"),g3=paste(g2,"y"))
  expect_true(all(c("g2","g3") %in% rank_names(phy)))
  phy <- cid.phy %>% mutate(liquid=Consistency=="liquid",notliquid=!liquid)
  expect_true(all(c("liquid","notliquid") %in% sample_variables(phy)))
})

test_that("constant mutate on an existing column goes to that table", {
  phy <- cid.phy %>% mutate(Genus="x")
  expect_true(all(get.tax(phy)$Genus=="x"))
  expect_false("Genus" %in% sample_variables(phy))
})

test_that("unroutable expressions error and point to the explicit variants", {
  expect_error(cid.phy %>% mutate(batch="b1"),"mutate_sample_data")
  keep <- TRUE
  expect_error(cid.phy %>% filter(keep),"filter_sample_data")
  # explicit variants still work
  phy <- cid.phy %>% mutate_sample_data(batch="b1")
  expect_true("batch" %in% sample_variables(phy))
  phy <- cid.phy %>% filter_sample_data(keep)
  expect_equal(nsamples(phy),nsamples(cid.phy))
})

test_that("expressions mixing sample_data and tax_table vars still error", {
  expect_error(cid.phy %>% filter(Genus=="Blautia" | Consistency=="liquid"),"both tax_table and sample_data")
})

test_that("taxa filter reports samples left with zero reads", {
  expect_message(phy <- cid.phy %>% filter(Phylum=="Bacteroidetes"),"0 reads")
  expect_equal(nsamples(phy),nsamples(cid.phy))
  phy2 <- cid.phy %>% filter(Phylum=="Bacteroidetes",prune_unused_samples=TRUE)
  expect_true(all(sample_sums(phy2)>0))
})
