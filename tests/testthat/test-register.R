test_that("register keeps the top units per chart and sets priorities", {
  tab <- mk_tab(c("watts", "gini"),
                vals = list(list(c(0.1, 0.5, 0.6, 0.2), c(0.1, 0.6, 0.5, 0.2)),
                            list(c(0.3, 0.3, 0.4, 0.5), c(0.3, 0.3, 0.3, 0.6))))
  s <- spc_signals(tab, calibrated = FALSE)
  r <- spc_register(s, top_n = 1)
  expect_s3_class(r, "spc_register")
  e <- attr(r, "entries")
  # one entry per chart (watts S2 2018, S2 2021, S3; gini S2 2018, S2 2021, S3)
  expect_equal(nrow(e), 6)
  expect_equal(e$region[e$index == "watts" & e$rule == "S2" &
                          e$profile == "2018"], "r3")
  expect_equal(e$region[e$index == "watts" & e$rule == "S2" &
                          e$profile == "2021"], "r2")
  expect_equal(e$region[e$index == "watts" & e$rule == "S3"], "r2")
  expect_equal(e$region[e$index == "gini" & e$rule == "S3"], "r4")
  # r2: S2 2021 and S3 on Watts (poverty) -> priority 3, first row
  expect_equal(r$region[1], "r2")
  expect_equal(r$priority[1], 3L)
  expect_match(r$rule[1], "[S2 and S3 (poverty)]", fixed = TRUE)
  expect_equal(r$priority[r$region == "r4"], 2L)
  expect_match(r$rule[r$region == "r4"], "[S2 and S3 (inequality)]",
               fixed = TRUE)
  expect_match(r$signals[r$region == "r3"], "S2 2018: Watts")
  expect_output(print(r), "spc_register")
  # all flagged units
  rall <- spc_register(s, top_n = NULL)
  expect_setequal(rall$region, s$region[s$S2_2018 | s$S2_2021 | s$S3])
  # rules / profiles
  r3 <- spc_register(s, top_n = NULL, rules = "S3")
  expect_true(all(attr(r3, "entries")$rule == "S3"))
  r21 <- spc_register(s, top_n = NULL, rules = "S2", profiles = 2021)
  expect_true(all(attr(r21, "entries")$profile == "2021"))
  expect_error(spc_register(s, profiles = 2030), "profiles")
  expect_error(spc_register(s, calibrated = TRUE), "calibrated")
  expect_error(spc_register(tab), "spc_signals")
})

test_that("a rise from a zero base ranks first among S3 entries", {
  tab <- mk_tab("fgt0", vals = list(c(0, 0.1, 0.2), c(0.05, 0.3, 0.25)))
  s <- spc_signals(tab, calibrated = FALSE)
  r <- spc_register(s, top_n = 1, rules = "S3")
  expect_equal(attr(r, "entries")$region, "r1")
})

test_that("calibrated register uses S2*/S3*", {
  p <- p3_profile()
  s <- spc_signals(spc_indices(p, indices = c("gini", "fgt0")))
  rc <- spc_register(s, top_n = NULL, calibrated = TRUE)
  e <- attr(rc, "entries")
  d <- as.data.frame(s)
  expect_equal(sum(e$rule == "S3"), sum(d$S3cal, na.rm = TRUE))
  expect_true(all(rc$priority == vapply(seq_len(nrow(rc)), function(i)
    max(d$priority_cal[d$region == rc$region[i] &
                         d$country == rc$country[i]]), 1L)))
  empty <- spc_register(s, top_n = 0)
  expect_equal(nrow(empty), 0)
})

test_that("legacy register recovers the Table 9 regions", {
  skip_if_not(have_derived(), "derived WAEMU data not available")
  skip_on_cran()   # several seconds
  lp <- legacy_profile(legacy_households())
  s <- suppressMessages(spc_signals(spc_indices(lp, by = "region",
                                                legacy = TRUE)))
  t9 <- c("Kidal", "Savanes", "Nord", "Maradi", "Zinder", "Koulikoro",
          "Kayes", "Gao", "Timbuktu", "Mopti", "Sahel", "Sud-Ouest",
          "Boucle du Mouhoun", "Haut-Bassins", "Dosso", "Tillabéry",
          "Matam", "Kaffrine", "Kaolack", "Fatick", "Tchologo", "Gontougo",
          "Kabadougou", "Bafing", "Guémon", "Marahoué", "Agnéby-Tiassa",
          "Grands Ponts", "Alibori", "Zou")
  r5 <- spc_register(s, top_n = 5)
  expect_gte(sum(t9 %in% r5$region), 18)
  rall <- spc_register(s, top_n = NULL)
  expect_true(all(t9 %in% rall$region))
  # Savanes: highest Watts and Sen in 2018, S2 and S3 on a poverty index
  sv <- r5[r5$region == "Savanes", ]
  expect_equal(sv$priority, 3L)
  expect_match(sv$rule, "[S2 and S3 (poverty)]", fixed = TRUE)
  check_rule_priority(r5)
  check_rule_priority(rall)
})

test_that("the rule text explains the priority, also beyond the top-n cut (audit)", {
  # r1 records S2 2021 and S3 on Watts but is not the top unit of either
  # Watts chart; it enters the register through Gini. Its priority (3)
  # comes from Watts, and the rule text must say so (previously it only
  # described the Gini entries, giving a priority-3 row without any
  # "S2 and S3 (poverty)" statement).
  tab <- mk_tab(c("watts", "gini"),
                vals = list(list(c(0.40, 0.50, 0.10, 0.10),
                                 c(0.45, 0.70, 0.10, 0.10)),
                            list(c(0.30, 0.20, 0.25, 0.25),
                                 c(0.40, 0.20, 0.20, 0.20))))
  s <- spc_signals(tab, calibrated = FALSE)
  r <- spc_register(s, top_n = 1)
  r1 <- r[r$region == "r1", ]
  expect_equal(r1$priority, 3L)
  expect_false(grepl("Watts", r1$signals))           # not a Watts entry
  expect_match(r1$rule, "High and rising poverty (Watts) [S2 and S3 (poverty)]",
               fixed = TRUE)
  expect_match(r1$rule, "[S2 and S3 (inequality)]", fixed = TRUE)
  check_rule_priority(r)
  # restricting the indices restricts the priority and its explanation
  rg <- spc_register(s, top_n = 1, indices = "gini")
  expect_equal(rg$priority[rg$region == "r1"], 2L)
  expect_false(grepl("poverty", rg$rule[rg$region == "r1"]))
  check_rule_priority(rg)
})

test_that("rule text and priority agree on synthetic data, both flag types", {
  p <- p3_profile()
  s <- spc_signals(spc_indices(p, indices = c("gini", "watts", "fgt0",
                                              "fgt1")))
  for (cal in c(FALSE, TRUE)) for (k in list(1, 3, NULL)) {
    r <- spc_register(s, top_n = k, calibrated = cal)
    check_rule_priority(r)
    d <- as.data.frame(s)
    pc <- if (cal) "priority_cal" else "priority"
    key <- paste(d$country, d$region)
    expect_equal(r$priority, vapply(paste(r$country, r$region), function(u)
      max(d[[pc]][key == u]), 1L, USE.NAMES = FALSE))
  }
})
