test_that("hdiploma code 1 (CEPE) is elementary; the legacy label is high school", {
  d <- data.frame(hdiploma = 0:10)
  r <- recode_ehcvm(d)
  expect_equal(r$hdiploma_lab[r$hdiploma == 1], "CEPE")
  expect_equal(r$hdiploma_grp[r$hdiploma == 1], "AtMostElemt Sch. Cert.")
  expect_equal(r$hdiploma_grp[r$hdiploma == 5], "AtMostHigh Sch. Cert.")
  expect_equal(unique(r$hdiploma_grp[r$hdiploma %in% 2:4]), "AtMostMid Sch. Cert.")
  expect_equal(unique(r$hdiploma_grp[r$hdiploma %in% 6:10]), "AtLeastU Diploma Cert.")
  l <- recode_legacy(d)
  expect_equal(l$hdiploma2[l$hdiploma == 1], "AtMostHigh Sch. Cert.")
  expect_equal(l$hdiploma2[l$hdiploma == 5], "AtMostElemt Sch. Cert.")
  a <- recode_audit(d)
  row1 <- a[a$variable == "hdiploma" & a$code == "1", ]
  expect_equal(row1$legacy_label, "AtMostHigh Sch. Cert.")
  expect_equal(row1$corrected_label, "AtMostElemt Sch. Cert.")
  expect_true(row1$changed)
})

test_that("hsectins and hcsp are mapped by code", {
  d <- data.frame(hsectins = c(1:6, NA), hcsp = c(1, 2, 9, 10, 8, NA, 5))
  r <- recode_ehcvm(d)
  expect_equal(r$hsectins_grp, c("PublicSect Ent.", "PublicSect Ent.",
                                 "PrivateSect Ent.", "Others Ent.", "Others Ent.",
                                 "Others Ent.", "NotActiv"))
  expect_equal(r$hcsp_grp[1:4], c("Senior executive", "Middle manager/supervisor",
                                  "Self-employed worker", "Employer or business owner"))
  expect_equal(r$hcsp_grp[6], "NotActiv")
  l <- recode_legacy(d)
  expect_equal(l$hsectinsEmp[3], "PublicSect Ent.")   # legacy error (A7)
  expect_equal(l$hcsp2[6], "Self-employed worker")    # legacy error (A7)
})

test_that("out-of-dictionary codes are flagged, counted and not folded", {
  d <- data.frame(hbranch = c(1, 6, 12, 12, 930, NA, 11))
  expect_warning(r <- recode_ehcvm(d), "out-of-dictionary")
  expect_equal(r$hbranch_grp, c("Primary", "Commerce", "Other", "Other", "Other",
                                "NotActiv", "Tertiary"))
  ood <- attr(r, "out_of_dictionary")
  expect_equal(ood$n[ood$code == "12"], 2L)
  expect_equal(ood$n[ood$code == "930"], 1L)
  r2 <- suppressWarnings(recode_ehcvm(d, other = NA))
  expect_true(all(is.na(r2$hbranch_grp[3:5])))
  l <- recode_legacy(d)
  expect_equal(l$hSectEconAct[3], "NotActiv")         # legacy fold
  r3 <- suppressWarnings(recode_ehcvm(d, legacy_names = TRUE))
  expect_s3_class(r3$hSectEconAct, "factor")
})

test_that("codebook follows the EHCVM dictionary", {
  cb <- ehcvm_codebook()
  dic <- raw_file("ehcvm_welfare_2b_bfa2021_dictionary.csv")
  skip_if_not(file.exists(dic), "dictionary not available")
  dd <- utils::read.csv(dic, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  dd <- dd[dd$row_type == "category", ]
  dd$name[dd$name == "halfa"] <- "halfab"
  for (v in c("hdiploma", "hsectins", "hcsp", "hbranch", "heduc", "hmstat",
              "hreligion", "hnation", "hactiv7j", "hactiv12m")) {
    expect_setequal(cb$code[cb$variable == v],
                    as.numeric(dd$value[dd$name == v]))
  }
  i <- match(paste("hdiploma", 0:10), paste(cb$variable, cb$code))
  j <- match(paste("hdiploma", 0:10), paste(dd$name, dd$value))
  expect_equal(cb$label[i], dd$value_label[j])
})

test_that("recode_legacy reproduces the stored legacy recodes", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  hh <- legacy_households()
  raw <- c("hmstat", "hreligion", "hnation", "heduc", "hdiploma", "hactiv7j",
           "hactiv12m", "hbranch", "hsectins", "hcsp", "milieu", "hgender",
           "halfab", "hhandig")
  l <- recode_legacy(hh[, raw])
  for (v in c("hmstat2", "hmstat4", "hreligion2", "hnation2", "heduc2",
              "hdiploma2", "hOccupStat7D5", "hOccupStat7D4", "hOccupStat7D3",
              "hOccupStat12M", "hSectEconAct", "hsectinsEmp", "hcsp2",
              "Residency", "hgender2", "LiteracyStat", "hhandig2"))
    expect_identical(l[[v]], hh[[v]], label = v)
  au <- recode_audit(hh)
  h1 <- au[au$variable == "hdiploma" & au$code == "1", ]
  expect_equal(h1$n, 13266L)
  expect_equal(h1$legacy_label, "AtMostHigh Sch. Cert.")
  s3 <- au[au$variable == "hsectins" & au$code == "3", ]
  expect_equal(c(s3$n, s3$legacy_label, s3$corrected_label),
               c("97450", "PublicSect Ent.", "PrivateSect Ent."))
  expect_warning(rc <- recode_ehcvm(hh), "out-of-dictionary")
  ood <- attr(rc, "out_of_dictionary")
  expect_equal(sum(ood$n[ood$variable == "hbranch"]), 800L)
})
