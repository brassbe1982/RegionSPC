# Explicit code -> label tables for the EHCVM welfare file (finding A7).
# Codes and French labels are those of the EHCVM data dictionary
# (ehcvm_welfare_2b_bfa2021); the grouped labels use the vocabulary of the
# companion article, assigned by code (never by position).

.cb_rows <- c(
  "milieu", 1, "Urbain", "Urban",
  "milieu", 2, "Rural", "Rural",
  "hgender", 1, "Masculin", "Male",
  "hgender", 2, "F\u00e9minin", "Female",
  "hmstat", 1, "C\u00e9libataire", "NeverMarried",
  "hmstat", 2, "Mari\u00e9(e) monogame", "Monogamous",
  "hmstat", 3, "Mari\u00e9(e) polygame", "Polygamous",
  "hmstat", 4, "Union libre", "NeverMarried",
  "hmstat", 5, "Veuf(ve)", "PreviousMarried",
  "hmstat", 6, "Divorc\u00e9(e)", "PreviousMarried",
  "hmstat", 7, "S\u00e9par\u00e9(e)", "PreviousMarried",
  "hreligion", 1, "Musulman", "Muslim",
  "hreligion", 2, "Chr\u00e9tien", "Christian",
  "hreligion", 3, "Animiste", "Animist",
  "hreligion", 4, "Autre R\u00e9ligion", "Others",
  "hreligion", 5, "Sans R\u00e9ligion", "None",
  "hnation", 1, "B\u00e9nin", "B\u00e9nin",
  "hnation", 2, "Burkina Faso", "Burkina Faso",
  "hnation", 3, "Cape-vert", "Cape-vert",
  "hnation", 4, "Cote d'ivoire", "Cote d'ivoire",
  "hnation", 5, "Gambie", "Gambie",
  "hnation", 6, "Ghana", "Ghana",
  "hnation", 7, "Guinee", "Guinee",
  "hnation", 8, "Guin\u00e9e Bissau", "Guin\u00e9e Bissau",
  "hnation", 9, "Liberia", "Liberia",
  "hnation", 10, "Mali", "Mali",
  "hnation", 11, "Niger", "Niger",
  "hnation", 12, "Nigeria", "Nigeria",
  "hnation", 13, "S\u00e9n\u00e9gal", "S\u00e9n\u00e9gal",
  "hnation", 14, "Serra-Leonne", "Others",
  "hnation", 15, "Togo", "Togo",
  "hnation", 17, "Autre Afrique", "Others",
  "hnation", 18, "Autre pays hors Afrique", "Others",
  "halfab", 0, "Non", "Non-Literate",
  "halfab", 1, "Oui", "Literate",
  "heduc", 1, "Aucun", "None",
  "heduc", 2, "Maternelle", "None",
  "heduc", 3, "Primaire", "Primary",
  "heduc", 4, "Postprimaire g\u00e9n\u00e9ral", "Secondary",
  "heduc", 5, "Postprimaire technique", "Secondary",
  "heduc", 6, "Secondaire g\u00e9n\u00e9ral", "Secondary",
  "heduc", 7, "Secondaire technique", "Secondary",
  "heduc", 8, "Postsecondaire", "Secondary",
  "heduc", 9, "Superieur", "Higher",
  "hdiploma", 0, "Aucun", "None",
  "hdiploma", 1, "CEPE", "AtMostElemt Sch. Cert.",
  "hdiploma", 2, "BEPC", "AtMostMid Sch. Cert.",
  "hdiploma", 3, "CAP", "AtMostMid Sch. Cert.",
  "hdiploma", 4, "BT", "AtMostMid Sch. Cert.",
  "hdiploma", 5, "BAC", "AtMostHigh Sch. Cert.",
  "hdiploma", 6, "DEUG, DUT, BTS", "AtLeastU Diploma Cert.",
  "hdiploma", 7, "Licence", "AtLeastU Diploma Cert.",
  "hdiploma", 8, "Maitrise", "AtLeastU Diploma Cert.",
  "hdiploma", 9, "Master/DEA/DESS", "AtLeastU Diploma Cert.",
  "hdiploma", 10, "Doctorat/Phd", "AtLeastU Diploma Cert.",
  "hhandig", 0, "Non", "None",
  "hhandig", 1, "Oui", "MHandicap",
  "hactiv7j", 1, "Occupe", "Occupied",
  "hactiv7j", 2, "TF cherchant emploi", "XBorUnempJobSeekr",
  "hactiv7j", 3, "TF cherchant pas", "XBorUnempNotSeek",
  "hactiv7j", 4, "Chomeur", "Unemployed",
  "hactiv7j", 5, "Inactif", "Inactive",
  "hactiv7j", 6, "Moins de 5 ans", NA,
  "hactiv12m", 1, "Occupe", "Activ",
  "hactiv12m", 2, "Trav. fam.", "Activ",
  "hactiv12m", 3, "Non occupe", "NotActiv",
  "hactiv12m", 4, "Moins de 5 ans", NA,
  "hbranch", 1, "Agriculture", "Primary",
  "hbranch", 2, "Elevage/syl./peche", "Primary",
  "hbranch", 3, "Indust. extr.", "Secondary",
  "hbranch", 4, "Autr. indust.", "Secondary",
  "hbranch", 5, "BTP", "Secondary",
  "hbranch", 6, "Commerce", "Commerce",
  "hbranch", 7, "Restaurant/Hotel", "Tertiary",
  "hbranch", 8, "Trans./Comm.", "Tertiary",
  "hbranch", 9, "Education/Sante", "Tertiary",
  "hbranch", 10, "Services perso.", "Tertiary",
  "hbranch", 11, "Aut. services", "Tertiary",
  "hsectins", 1, "Etat/Collectivit\u00e9s locales", "PublicSect Ent.",
  "hsectins", 2, "Entreprise publique/ parapublique", "PublicSect Ent.",
  "hsectins", 3, "Entreprise Priv\u00e9e", "PrivateSect Ent.",
  "hsectins", 4, "Entreprise associative", "Others Ent.",
  "hsectins", 5, "M\u00e9nage comme employeur de personnel domestique", "Others Ent.",
  "hsectins", 6, "Organisme international /Ambassade", "Others Ent.",
  "hcsp", 1, "Cadre sup\u00e9rieur", "Senior executive",
  "hcsp", 2, "Cadre moyen/agent de ma\u00eetrise", "Middle manager/supervisor",
  "hcsp", 3, "Ouvrier ou employ\u00e9 qualifi\u00e9", "Skilled worker",
  "hcsp", 4, "Ouvrier ou employ\u00e9 non qualifi\u00e9", "Unskilled worker",
  "hcsp", 5, "Man\u0153uvre, aide m\u00e9nag\u00e8re", "Manual laborer/domestic helper",
  "hcsp", 6, "Stagiaire ou Apprenti r\u00e9num\u00e9r\u00e9", "Intern or apprentice",
  "hcsp", 7, "Stagiaire ou Apprenti non r\u00e9num\u00e9r\u00e9", "Intern or apprentice",
  "hcsp", 8, "Travailleur Familial contribuant pour une entreprise familial", "Contributing family worker",
  "hcsp", 9, "Travailleur pour compte propre", "Self-employed worker",
  "hcsp", 10, "Patron", "Employer or business owner"
)

# variables for which a missing code means "not working" (no branch,
# sector or socio-professional category), as in the legacy script
.na_is_notactiv <- c("hbranch", "hsectins", "hcsp")

# legacy derived-variable names, keyed by raw variable
.legacy_names <- c(milieu = "Residency", hgender = "hgender2",
                   hmstat = "hmstat4", hreligion = "hreligion2",
                   hnation = "hnation2", halfab = "LiteracyStat",
                   heduc = "heduc2", hdiploma = "hdiploma2",
                   hhandig = "hhandig2", hactiv7j = "hOccupStat7D5",
                   hactiv12m = "hOccupStat12M", hbranch = "hSectEconAct",
                   hsectins = "hsectinsEmp", hcsp = "hcsp2")

#' EHCVM code book
#'
#' The explicit code-to-label tables used by [recode_ehcvm()]: one row per
#' (variable, code) with the label of the EHCVM data dictionary and the
#' grouped label used in the companion article. The grouping is assigned
#' code by code, so it does not depend on which codes occur in the data
#' (unlike the positional `levels<-` recodes of the legacy script; audit
#' finding A7).
#'
#' @return A data frame with columns `variable`, `code`, `label` and
#'   `group`.
#' @export
#' @examples
#' cb <- ehcvm_codebook()
#' cb[cb$variable == "hdiploma", ]
ehcvm_codebook <- function() {
  m <- matrix(.cb_rows, ncol = 4, byrow = TRUE)
  data.frame(variable = m[, 1], code = as.numeric(m[, 2]), label = m[, 3],
             group = m[, 4], stringsAsFactors = FALSE)
}

#' Recode EHCVM household-head variables with explicit lookup tables
#'
#' Replaces the positional `levels<-` recodes of the legacy script by
#' lookups in [ehcvm_codebook()]. For each variable two columns are added:
#' `<var>_lab` (the dictionary label) and `<var>_grp` (the grouped label of
#' the companion article: e.g. `hdiploma` CEPE = elementary, BEPC/CAP/BT =
#' middle school, BAC = high school, DEUG and above = university). Missing
#' `hbranch`, `hsectins` and `hcsp` (heads who do not work) become
#' `"NotActiv"`, as do the strings `"NotActiv"` already present in the
#' legacy data. Codes that are not in the dictionary become `other` (or
#' `NA`), with a warning that gives their counts; they are never folded
#' silently into another category.
#'
#' @param data A data frame or [as_profile()] object with raw EHCVM codes.
#' @param vars Variables to recode; default all those of
#'   [ehcvm_codebook()] present in `data`.
#' @param other Label given to out-of-dictionary codes (`NA` to set them
#'   missing).
#' @param legacy_names If `TRUE`, the grouped labels are also written into
#'   the variable names of the legacy script (`hdiploma2`, `hsectinsEmp`,
#'   `hcsp2`, `hSectEconAct`, ...) as factors, so that legacy model formulas
#'   can be refitted with corrected recodes. Existing columns of these names
#'   are overwritten.
#' @param warn Emit a warning about out-of-dictionary codes.
#' @return `data` with the added columns. The attribute
#'   `out_of_dictionary` is a data frame (`variable`, `code`, `n`) of the
#'   codes not found in the dictionary.
#' @seealso [recode_legacy()], [recode_audit()]
#' @export
#' @examples
#' d <- data.frame(hdiploma = c(0, 1, 5, 7), hbranch = c(1, NA, 6, 930))
#' r <- recode_ehcvm(d)
#' r
#' attr(r, "out_of_dictionary")
recode_ehcvm <- function(data, vars = NULL, other = "Other",
                         legacy_names = FALSE, warn = TRUE) {
  cb <- ehcvm_codebook()
  vars <- vars %||% intersect(unique(cb$variable), names(data))
  miss <- setdiff(vars, unique(cb$variable))
  if (length(miss)) stop("No code table for: ", paste(miss, collapse = ", "),
                         call. = FALSE)
  ood <- list()
  for (v in vars) {
    if (!v %in% names(data)) next
    r <- .recode_one(data[[v]], v, cb, other)
    data[[paste0(v, "_lab")]] <- r$label
    data[[paste0(v, "_grp")]] <- r$group
    if (legacy_names) {
      lv <- unique(cb$group[cb$variable == v & !is.na(cb$group)])
      if (v %in% .na_is_notactiv) lv <- c(lv, "NotActiv")
      lv <- unique(c(lv, stats::na.omit(unique(r$group))))
      data[[.legacy_names[[v]]]] <- factor(r$group, levels = lv)
    }
    if (nrow(r$ood)) ood[[v]] <- data.frame(variable = v, r$ood,
                                            stringsAsFactors = FALSE)
  }
  ood <- if (length(ood)) do.call(rbind, ood) else
    data.frame(variable = character(), code = character(), n = integer())
  rownames(ood) <- NULL
  if (warn && nrow(ood)) {
    msg <- paste0(ood$variable, "=", ood$code, " (n=", ood$n, ")",
                  collapse = ", ")
    warning(sum(ood$n), " value(s) with out-of-dictionary codes set to ",
            if (is.na(other)) "NA" else paste0("'", other, "'"), ": ", msg,
            call. = FALSE)
  }
  attr(data, "out_of_dictionary") <- ood
  data
}

.recode_one <- function(x, v, cb, other) {
  tab <- cb[cb$variable == v, ]
  xc <- as.character(x)
  xc <- trimws(xc)
  num <- suppressWarnings(as.numeric(xc))
  notact <- is.na(xc) | xc == "NotActiv"
  i <- match(num, tab$code)
  label <- tab$label[i]
  group <- tab$group[i]
  if (v %in% .na_is_notactiv) {
    label[notact] <- "NotActiv"
    group[notact] <- "NotActiv"
  }
  bad <- !is.na(xc) & !(v %in% .na_is_notactiv & notact) & is.na(i)
  if (any(bad)) {
    label[bad] <- other
    group[bad] <- other
  }
  ood <- if (any(bad)) {
    t <- table(xc[bad])
    data.frame(code = names(t), n = as.integer(t), stringsAsFactors = FALSE)
  } else data.frame(code = character(), n = integer())
  list(label = label, group = group, ood = ood)
}

# Legacy recodes ----------------------------------------------------------
# The legacy script recoded with `levels(f) <- labels` on as.factor(x), so
# the label of a code depends on its position in the sorted set of levels
# present in the full WAEMU data. These are those level sets (after the
# legacy NA fills) and the labels assigned to them, reproduced verbatim.

.legacy_tables <- list(
  hmstat4 = list(var = "hmstat", fill = "2", levels = as.character(1:7),
    labels = c("NeverMarried", "Monogamous", "Polygamous", "NeverMarried",
               "PreviousMarried", "PreviousMarried", "PreviousMarried")),
  hmstat2 = list(var = "hmstat", fill = "2", levels = as.character(1:7),
    labels = c("NotMarried", "Married", "Married", "NotMarried",
               "NotMarried", "NotMarried", "NotMarried")),
  hreligion2 = list(var = "hreligion", fill = NULL, levels = as.character(1:6),
    labels = c("Muslim", "Christian", "Animist", "Others", "None", "Others")),
  hnation2 = list(var = "hnation", fill = NULL, levels = as.character(1:18),
    labels = c("B\u00e9nin", "Burkina Faso", "Cape-vert", "Cote d'ivoire",
               "Gambie", "Ghana", "Guinee", "Guin\u00e9e Bissau", "Liberia",
               "Mali", "Niger", "Nigeria", "S\u00e9n\u00e9gal", "Others",
               "Togo", "Others", "Others", "Others")),
  heduc2 = list(var = "heduc", fill = "1", levels = as.character(1:9),
    labels = c("None", "None", "Primary", "Secondary", "Secondary",
               "Secondary", "Secondary", "Secondary", "Higher")),
  hdiploma2 = list(var = "hdiploma", fill = NULL, levels = as.character(0:10),
    labels = c("None", "AtMostHigh Sch. Cert.", "AtMostMid Sch. Cert.",
               "AtMostMid Sch. Cert.", "AtMostMid Sch. Cert.",
               "AtMostElemt Sch. Cert.", "AtLeastU Diploma Cert.",
               "AtLeastU Diploma Cert.", "AtLeastU Diploma Cert.",
               "AtLeastU Diploma Cert.", "AtLeastU Diploma Cert.")),
  hOccupStat7D5 = list(var = "hactiv7j", fill = NULL, levels = as.character(1:5),
    labels = c("Occupied", "XBorUnempJobSeekr", "XBorUnempNotSeek",
               "Unemployed", "Inactive")),
  hOccupStat7D4 = list(var = "hactiv7j", fill = NULL, levels = as.character(1:5),
    labels = c("Occupied", "XBorUnemp", "XBorUnemp", "Unemployed", "Inactive")),
  hOccupStat7D3 = list(var = "hactiv7j", fill = NULL, levels = as.character(1:5),
    labels = c("Occupied", "Unemployed", "Unemployed", "Unemployed",
               "Inactive")),
  hOccupStat12M = list(var = "hactiv12m", fill = NULL, levels = as.character(1:3),
    labels = c("Activ", "Activ", "NotActiv")),
  hSectEconAct = list(var = "hbranch", fill = "NotActiv",
    levels = NULL, labels = NULL),
  hsectinsEmp = list(var = "hsectins", fill = "NotActiv",
    levels = c(as.character(1:6), "NotActiv"),
    labels = c("Others Ent.", "PrivateSect Ent.", "PublicSect Ent.",
               "PublicSect Ent.", "Others Ent.", "NotActiv", "Others Ent.")),
  hcsp2 = list(var = "hcsp", fill = "NotActiv",
    levels = c("1", "10", "2", "3", "4", "5", "6", "7", "8", "9", "NotActiv"),
    labels = c("Middle manager/supervisor", "Senior executive",
               "Manual laborer/domestic helper", "NotActiv",
               "Unskilled worker", "Skilled worker",
               "Employer or business owner", "Intern or apprentice",
               "Intern or apprentice", "Self-employed worker",
               "Self-employed worker"))
)
# hbranch: the 18 levels of the legacy data in R's character sort order
.legacy_tables$hSectEconAct$levels <- c("1", "10", "11", "12", "13", "2", "3",
  "34", "4", "5", "502", "6", "7", "8", "9", "930", "9610", "NotActiv")
.legacy_tables$hSectEconAct$labels <- c("Primary", "Tertiary", "Tertiary",
  "NotActiv", "NotActiv", "Primary", "Secondary", "NotActiv", "Secondary",
  "Secondary", "NotActiv", "Commerce", "Tertiary", "Tertiary", "Tertiary",
  "NotActiv", "NotActiv", "NotActiv")

# reference levels set by relevel() in the legacy script
.legacy_ref <- c(hreligion2 = "None", heduc2 = "None", hdiploma2 = "None",
                 hSectEconAct = "NotActiv", hsectinsEmp = "NotActiv",
                 hcsp2 = "NotActiv", LiteracyStat = "Non-Literate",
                 hhandig2 = "None")

.legacy_key <- function(x, fill) {
  if (!is.null(fill)) x[is.na(x)] <- fill
  k <- as.character(x)
  # numeric codes stored as "1.0" etc. map to "1"
  num <- suppressWarnings(as.numeric(k))
  ok <- !is.na(num)
  k[ok] <- as.character(num[ok])
  k
}

#' Reproduce the legacy recodes exactly
#'
#' Rebuilds the recoded factors of the legacy script (`hdiploma2`,
#' `hsectinsEmp`, `hcsp2`, `hSectEconAct`, `hmstat2`, `hmstat4`, `heduc2`,
#' `hreligion2`, `hnation2`, `hOccupStat7D5/4/3`, `hOccupStat12M`,
#' `Residency`, `hgender2`, `LiteracyStat`, `hhandig2`), including their
#' errors (audit finding A7), so that the published models can be refitted.
#' The legacy script assigned labels by position in the sorted set of codes
#' of the full WAEMU data; here that position-to-label map is stored as an
#' explicit code-to-label table, so the same (erroneous) label is given to a
#' code whatever subset of the data is recoded. The legacy missing-value
#' fills are applied (`hmstat` to 2, `heduc` to 1, `hbranch`, `hsectins` and
#' `hcsp` to `"NotActiv"`).
#'
#' @param data A data frame with raw EHCVM codes.
#' @param factors Return factors with the legacy reference levels (`TRUE`)
#'   or character vectors.
#' @return `data` with the legacy columns added (overwriting existing ones).
#'   Codes outside the legacy level sets (on which the legacy code would have
#'   failed) are `NA`, with a warning.
#' @seealso [recode_ehcvm()], [recode_audit()]
#' @export
#' @examples
#' d <- data.frame(hdiploma = c(0, 1, 5), hsectins = c(1, 3, NA))
#' recode_legacy(d)[, c("hdiploma", "hdiploma2", "hsectins", "hsectinsEmp")]
recode_legacy <- function(data, factors = FALSE) {
  bad <- character()
  for (nm in names(.legacy_tables)) {
    tb <- .legacy_tables[[nm]]
    if (!tb$var %in% names(data)) next
    k <- .legacy_key(data[[tb$var]], tb$fill)
    lab <- tb$labels[match(k, tb$levels)]
    nb <- sum(!is.na(k) & is.na(lab))
    if (nb) bad <- c(bad, paste0(tb$var, " (", nb, ")"))
    data[[nm]] <- lab
  }
  simple <- list(Residency = list("milieu", "1", "Urban", "Rural"),
                 hgender2 = list("hgender", "1", "Male", "Female"),
                 LiteracyStat = list("halfab", "0", "Non-Literate", "Literate"),
                 hhandig2 = list("hhandig", "0", "None", "MHandicap"))
  for (nm in names(simple)) {
    s <- simple[[nm]]
    if (!s[[1]] %in% names(data)) next
    k <- .legacy_key(data[[s[[1]]]], NULL)
    data[[nm]] <- ifelse(k == s[[2]], s[[3]], s[[4]])
  }
  if (length(bad))
    warning("Codes outside the legacy level sets set to NA: ",
            paste(unique(bad), collapse = ", "), call. = FALSE)
  if (factors) {
    for (nm in intersect(c(names(.legacy_tables), names(simple)), names(data))) {
      f <- as.factor(data[[nm]])
      if (nm %in% names(.legacy_ref) && .legacy_ref[[nm]] %in% levels(f))
        f <- stats::relevel(f, ref = .legacy_ref[[nm]])
      data[[nm]] <- f
    }
  }
  data
}

#' Audit of legacy versus corrected recodes
#'
#' Cross-tabulates every raw code of the selected variables against the
#' label given by the legacy script ([recode_legacy()]) and the corrected,
#' dictionary-driven label ([recode_ehcvm()]): audit finding A7.
#'
#' @param data A data frame with raw EHCVM codes.
#' @param vars Raw variables to audit; default `hdiploma`, `hsectins`,
#'   `hcsp`, `hbranch`, `heduc`, `hmstat`, `hreligion`, `hnation`,
#'   `hactiv7j` and `hactiv12m` (those present in `data`).
#' @return A data frame with one row per (variable, raw code): `variable`,
#'   `legacy_variable`, `code`, `n`, `dictionary_label`, `legacy_label`,
#'   `corrected_label` and `changed` (legacy and corrected labels differ).
#' @export
#' @examples
#' d <- data.frame(hdiploma = c(0, 1, 1, 5, 7), hsectins = c(1, 3, 3, NA, 6))
#' recode_audit(d)
recode_audit <- function(data, vars = NULL) {
  vars <- vars %||% intersect(c("hdiploma", "hsectins", "hcsp", "hbranch",
                                "heduc", "hmstat", "hreligion", "hnation",
                                "hactiv7j", "hactiv12m"), names(data))
  cb <- ehcvm_codebook()
  out <- list()
  for (v in vars) {
    lname <- .legacy_names[[v]]
    tb <- .legacy_tables[[lname]]
    k <- .legacy_key(data[[v]], tb$fill)
    leg <- tb$labels[match(k, tb$levels)]
    cor <- .recode_one(data[[v]], v, cb, "Other")
    raw <- as.character(data[[v]])
    raw[is.na(raw)] <- "<NA>"
    key <- paste(raw, leg, cor$label, cor$group, sep = "\r")
    t <- table(key)
    parts <- do.call(rbind, strsplit(names(t), "\r", fixed = TRUE))
    parts[parts == "NA"] <- NA
    o <- data.frame(variable = v, legacy_variable = lname,
                    code = parts[, 1], n = as.integer(t),
                    dictionary_label = parts[, 3], legacy_label = parts[, 2],
                    corrected_label = parts[, 4], stringsAsFactors = FALSE)
    num <- suppressWarnings(as.numeric(o$code))
    o <- o[order(is.na(num), num, o$code), ]
    out[[v]] <- o
  }
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  l <- out$legacy_label
  k <- out$corrected_label
  out$changed <- (is.na(l) != is.na(k)) | (!is.na(l) & !is.na(k) & l != k)
  out
}
