## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

library(admiraldev)

## ----message=FALSE, warning=FALSE---------------------------------------------
library(admiral)
library(dplyr, warn.conflicts = FALSE)
library(pharmaversesdtm)
library(lubridate)

ae <- pharmaversesdtm::ae
adsl <- admiral::admiral_adsl
ex <- pharmaversesdtm::ex

ae <- convert_blanks_to_na(ae)
ex <- convert_blanks_to_na(ex)

## -----------------------------------------------------------------------------
ex <- ex %>%
  derive_vars_dtm(
    dtc = EXSTDTC,
    new_vars_prefix = "EXST",
    time_imputation = "first",
    flag_imputation = "none"
  ) %>%
  derive_vars_dtm(
    dtc = EXENDTC,
    new_vars_prefix = "EXEN",
    time_imputation = "first",
    flag_imputation = "none",
    min_dates = exprs(EXSTDTM)
  ) %>%
  derive_vars_dtm_to_dt(exprs(EXSTDTM, EXENDTM))

## ----echo = FALSE-------------------------------------------------------------
ae <- filter(ae, USUBJID %in% c("01-701-1015", "01-701-1023", "01-701-1211", "01-703-1086", "01-703-1096", "01-707-1037", "01-716-1024"))

## ----eval=TRUE----------------------------------------------------------------
adsl_vars <- exprs(TRTSDT, TRTEDT, TRTEDTM, TRT01A, TRT01P, DTHDT, EOSDT)

adae <- derive_vars_merged(
  ae,
  dataset_add = adsl,
  new_vars = adsl_vars,
  by = exprs(STUDYID, USUBJID)
)

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, AESEQ, AETERM, AESTDTC, TRTSDT,
    TRTEDT, TRT01A, TRT01P, DTHDT, EOSDT
  )
)

## ----eval=TRUE----------------------------------------------------------------
adae <- adae %>%
  derive_vars_dtm(
    dtc = AEENDTC,
    new_vars_prefix = "AEN",
    highest_imputation = "M",
    date_imputation = "last",
    time_imputation = "last",
    max_dates = exprs(DTHDT, EOSDT)
  ) %>%
  derive_vars_dtm(
    dtc = AESTDTC,
    new_vars_prefix = "AST",
    highest_imputation = "M",
    min_dates = exprs(TRTSDT),
    max_dates_strict = exprs(AENDTM)
  ) %>%
  derive_vars_dtm_to_dt(exprs(ASTDTM, AENDTM)) %>%
  derive_vars_dy(
    reference_date = TRTSDT,
    source_vars = exprs(ASTDT, AENDT)
  )

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, AESTDTC, AEENDTC, ASTDTM, ASTDT,
    ASTDY, AENDTM, AENDT, AENDY
  )
)

## ----eval=TRUE----------------------------------------------------------------
adae <- adae %>%
  derive_vars_duration(
    new_var = ADURN,
    new_var_unit = ADURU,
    start_date = ASTDT,
    end_date = AENDT
  )

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, AESTDTC, AEENDTC, ASTDT, AENDT,
    ADURN, ADURU
  )
)

## ----eval=TRUE----------------------------------------------------------------
cm <- tibble::tribble(
  ~STUDYID,  ~USUBJID,       ~CMGRPID, ~CMREFID,  ~CMDECOD,
  "STUDY01", "BP40257-1001", "14",     "1192056", "PARACETAMOL",
  "STUDY01", "BP40257-1001", "18",     "2007001", "SOLUMEDROL",
  "STUDY01", "BP40257-1002", "19",     "2791596", "SPIRONOLACTONE"
)
facm <- tibble::tribble(
  ~STUDYID,  ~USUBJID,       ~FAGRPID, ~FAREFID,  ~FATESTCD,  ~FASTRESC,
  "STUDY01", "BP40257-1001", "1",      "1192056", "CMATC1CD", "N",
  "STUDY01", "BP40257-1001", "1",      "1192056", "CMATC2CD", "N02",
  "STUDY01", "BP40257-1001", "1",      "1192056", "CMATC3CD", "N02B",
  "STUDY01", "BP40257-1001", "1",      "1192056", "CMATC4CD", "N02BE",
  "STUDY01", "BP40257-1001", "1",      "2007001", "CMATC1CD", "D",
  "STUDY01", "BP40257-1001", "1",      "2007001", "CMATC2CD", "D10",
  "STUDY01", "BP40257-1001", "1",      "2007001", "CMATC3CD", "D10A",
  "STUDY01", "BP40257-1001", "1",      "2007001", "CMATC4CD", "D10AA",
  "STUDY01", "BP40257-1001", "2",      "2007001", "CMATC1CD", "D",
  "STUDY01", "BP40257-1001", "2",      "2007001", "CMATC2CD", "D07",
  "STUDY01", "BP40257-1001", "2",      "2007001", "CMATC3CD", "D07A",
  "STUDY01", "BP40257-1001", "2",      "2007001", "CMATC4CD", "D07AA",
  "STUDY01", "BP40257-1001", "3",      "2007001", "CMATC1CD", "H",
  "STUDY01", "BP40257-1001", "3",      "2007001", "CMATC2CD", "H02",
  "STUDY01", "BP40257-1001", "3",      "2007001", "CMATC3CD", "H02A",
  "STUDY01", "BP40257-1001", "3",      "2007001", "CMATC4CD", "H02AB",
  "STUDY01", "BP40257-1002", "1",      "2791596", "CMATC1CD", "C",
  "STUDY01", "BP40257-1002", "1",      "2791596", "CMATC2CD", "C03",
  "STUDY01", "BP40257-1002", "1",      "2791596", "CMATC3CD", "C03D",
  "STUDY01", "BP40257-1002", "1",      "2791596", "CMATC4CD", "C03DA"
)

derive_vars_atc(cm, dataset_facm = facm, id_vars = exprs(FAGRPID))

## ----eval=TRUE----------------------------------------------------------------
adae <- mutate(adae, TRTP = TRT01P, TRTA = TRT01A)

count(adae, TRTP, TRTA, TRT01P, TRT01A)

## ----eval=TRUE----------------------------------------------------------------
ex_single <- ex %>%
  filter(!is.na(EXSTDT), !is.na(EXENDT)) %>%
  create_single_dose_dataset(
    dose_freq = EXDOSFRQ,
    start_date = EXSTDT,
    start_datetime = EXSTDTM,
    end_date = EXENDT,
    end_datetime = EXENDTM,
    keep_source_vars = exprs(
      STUDYID, USUBJID, EXTRT, EXDOSE, EXDOSU, EXSTDT, EXENDT, EXSTDTM, EXENDTM
    )
  )

## ----eval=TRUE----------------------------------------------------------------
adae <- derive_vars_joined(
  adae,
  ex_single,
  by_vars = exprs(STUDYID, USUBJID),
  new_vars = exprs(LDOSEDTM = EXSTDTM),
  join_vars = exprs(EXSTDTM),
  join_type = "all",
  order = exprs(EXSTDTM),
  filter_add = (EXDOSE > 0 | (EXDOSE == 0 & grepl("PLACEBO", EXTRT))) & !is.na(EXSTDTM),
  filter_join = EXSTDTM <= ASTDTM,
  mode = "last"
)

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, AEDECOD, AESEQ, AESTDTC, AEENDTC,
    ASTDT, AENDT, LDOSEDTM
  )
)

## ----eval=TRUE----------------------------------------------------------------
adae <- derive_vars_joined(
  adae,
  ex,
  by_vars = exprs(STUDYID, USUBJID),
  new_vars = exprs(DOSEON = EXDOSE, DOSEU = EXDOSU),
  order = exprs(EXSTDTM),
  mode = "last",
  join_vars = exprs(EXSTDTM, EXENDTM),
  join_type = "all",
  filter_add = (EXDOSE > 0 | (EXDOSE == 0 & grepl("PLACEBO", EXTRT))) & !is.na(EXSTDTM),
  filter_join = EXSTDTM <= ASTDTM & (ASTDTM < EXENDTM + days(1) | is.na(EXENDTM))
)

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, AEDECOD, AESEQ, AESTDTC, AEENDTC,
    ASTDT, AENDT, DOSEON, DOSEU
  )
)

## ----eval=TRUE----------------------------------------------------------------
adae <- adae %>%
  mutate(
    ASEV = AESEV,
    AREL = AEREL
  )

## ----eval=TRUE----------------------------------------------------------------
adae <- adae %>%
  derive_var_trtemfl(
    trt_start_date = TRTSDT,
    trt_end_date = TRTEDT,
    end_window = 30
  )

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, TRTSDT, TRTEDT, AESTDTC, ASTDT,
    TRTEMFL
  )
)

## ----eval=TRUE----------------------------------------------------------------
bds1 <- tibble::tribble(
  ~USUBJID, ~ADT,              ~TRTSDT,           ~TRTEDT,
  "P01",    ymd("2020-02-24"), ymd("2020-01-01"), ymd("2020-03-01"),
  "P02",    ymd("2020-01-01"), ymd("2020-01-01"), ymd("2020-03-01"),
  "P03",    ymd("2019-12-31"), ymd("2020-01-01"), ymd("2020-03-01")
)
derive_var_ontrtfl(
  bds1,
  start_date = ADT,
  ref_start_date = TRTSDT,
  ref_end_date = TRTEDT
)

bds2 <- tibble::tribble(
  ~USUBJID, ~ADT,              ~TRTSDT,           ~TRTEDT,
  "P01",    ymd("2020-07-01"), ymd("2020-01-01"), ymd("2020-03-01"),
  "P02",    ymd("2020-04-30"), ymd("2020-01-01"), ymd("2020-03-01"),
  "P03",    ymd("2020-03-15"), ymd("2020-01-01"), ymd("2020-03-01")
)
derive_var_ontrtfl(
  bds2,
  start_date = ADT,
  ref_start_date = TRTSDT,
  ref_end_date = TRTEDT,
  ref_end_window = 60
)

bds3 <- tibble::tribble(
  ~ADTM,              ~TRTSDTM,           ~TRTEDTM,           ~TPT,
  "2020-01-02T12:00", "2020-01-01T12:00", "2020-03-01T12:00", NA,
  "2020-01-01T12:00", "2020-01-01T12:00", "2020-03-01T12:00", "PRE",
  "2019-12-31T12:00", "2020-01-01T12:00", "2020-03-01T12:00", NA
) %>%
  mutate(
    ADTM = ymd_hm(ADTM),
    TRTSDTM = ymd_hm(TRTSDTM),
    TRTEDTM = ymd_hm(TRTEDTM)
  )
derive_var_ontrtfl(
  bds3,
  start_date = ADTM,
  ref_start_date = TRTSDTM,
  ref_end_date = TRTEDTM,
  filter_pre_timepoint = TPT == "PRE"
)

## ----eval=FALSE---------------------------------------------------------------
# adae <- adae %>%
#   restrict_derivation(
#     derivation = derive_var_extreme_flag,
#     args = params(
#       by_vars = exprs(USUBJID),
#       order = exprs(desc(ATOXGR), ASTDTM, AESEQ),
#       new_var = AOCCIFL,
#       mode = "first"
#     ),
#     filter = TRTEMFL == "Y"
#   )

## ----eval=TRUE----------------------------------------------------------------
adae <- adae %>%
  restrict_derivation(
    derivation = derive_var_extreme_flag,
    args = params(
      by_vars = exprs(USUBJID),
      order = exprs(
        as.integer(factor(
          ASEV,
          levels = c("DEATH THREATENING", "SEVERE", "MODERATE", "MILD")
        )),
        ASTDTM, AESEQ
      ),
      new_var = AOCCIFL,
      mode = "first"
    ),
    filter = TRTEMFL == "Y"
  )

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, ASTDTM, ASEV, AESEQ, TRTEMFL, AOCCIFL
  )
)

## ----eval=TRUE----------------------------------------------------------------
summary(adae)

## ----eval=TRUE----------------------------------------------------------------
queries <- admiral::queries

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(queries)

## ----eval=TRUE----------------------------------------------------------------
adae1 <- tibble::tribble(
  ~USUBJID, ~ASTDTM, ~AETERM, ~AESEQ, ~AEDECOD, ~AELLT, ~AELLTCD,
  "01", "2020-06-02 23:59:59", "ALANINE AMINOTRANSFERASE ABNORMAL",
  3, "Alanine aminotransferase abnormal", NA_character_, NA_integer_,
  "02", "2020-06-05 23:59:59", "BASEDOW'S DISEASE",
  5, "Basedow's disease", NA_character_, 1L,
  "03", "2020-06-07 23:59:59", "SOME TERM",
  2, "Some query", "Some term", NA_integer_,
  "05", "2020-06-09 23:59:59", "ALVEOLAR PROTEINOSIS",
  7, "Alveolar proteinosis", NA_character_, NA_integer_
)

adae_query <- derive_vars_query(dataset = adae1, dataset_queries = queries)

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(adae_query)

## ----eval=TRUE----------------------------------------------------------------
sdg <- tibble::tribble(
  ~PREFIX, ~GRPNAME,          ~GRPID, ~SCOPE,  ~SCOPEN, ~SRCVAR,   ~TERMCHAR,          ~TERMNUM,
  "SDG01", "Diuretics",           11, "BROAD", 1,       "CMDECOD", "Diuretic 1",       NA,
  "SDG01", "Diuretics",           11, "BROAD", 1,       "CMDECOD", "Diuretic 2",       NA,
  "SDG02", "Costicosteroids",     12, "BROAD", 1,       "CMDECOD", "Costicosteroid 1", NA,
  "SDG02", "Costicosteroids",     12, "BROAD", 1,       "CMDECOD", "Costicosteroid 2", NA,
  "SDG02", "Costicosteroids",     12, "BROAD", 1,       "CMDECOD", "Costicosteroid 3", NA,
)
adcm <- tibble::tribble(
  ~USUBJID, ~ASTDTM,               ~CMDECOD,
  "01",     "2020-06-02 23:59:59", "Diuretic 1",
  "02",     "2020-06-05 23:59:59", "Diuretic 1",
  "03",     "2020-06-07 23:59:59", "Costicosteroid 2",
  "05",     "2020-06-09 23:59:59", "Diuretic 2"
)
adcm_query <- derive_vars_query(adcm, sdg)

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(adcm_query)

## ----include=FALSE------------------------------------------------------------
# Stand-in for the company MedDRA database and get_terms() function, so that
# this article can be run. Not shown to the reader.
smq_anaphylaxis_db <- tribble(
  ~TERMCHAR,                  ~SCOPE,   ~ALGCAT,
  "ANAPHYLACTIC REACTION",    "NARROW", NA,
  "ANAPHYLACTIC SHOCK",       "NARROW", NA,
  "ANAPHYLACTOID REACTION",   "NARROW", NA,
  "CIRCULATORY COLLAPSE",     "BROAD",  "A",
  "SHOCK",                    "BROAD",  "A",
  "BRONCHOSPASM",             "BROAD",  "B",
  "DYSPNOEA",                 "BROAD",  "B",
  "STRIDOR",                  "BROAD",  "B",
  "WHEEZING",                 "BROAD",  "B",
  "ANGIOEDEMA",               "BROAD",  "C",
  "FLUSHING",                 "BROAD",  "C",
  "PRURITUS",                 "BROAD",  "C",
  "URTICARIA",                "BROAD",  "C",
  "BLOOD PRESSURE DECREASED", "BROAD",  "D",
  "HYPOTENSION",              "BROAD",  "D",
  "TACHYCARDIA",              "BROAD",  "D"
)

get_terms <- function(basket_select, version, keep_id, temp_env) {
  terms <- smq_anaphylaxis_db

  # a narrow search returns the narrow terms only, a broad search returns all
  # terms of the SMQ
  if (!is.na(basket_select$scope) && basket_select$scope == "NARROW") {
    terms <- filter(terms, SCOPE == "NARROW")
  }

  # `algorithm_category` is passed in via the `...` argument of
  # `basket_select()` and restricts the terms to one algorithm category
  if (!is.null(basket_select$algorithm_category)) {
    terms <- filter(terms, !is.na(ALGCAT) & ALGCAT == basket_select$algorithm_category)
  }

  out <- mutate(
    terms,
    SRCVAR = "AEDECOD",
    TERMCHAR,
    GRPNAME = "Anaphylactic reaction (SMQ)",
    .keep = "none"
  )
  if (keep_id) {
    out <- mutate(out, GRPID = 20000021L)
  }
  out
}

## -----------------------------------------------------------------------------
anaphylaxis_queries <- list(
  query(
    prefix = "SMQ01",
    name = auto,
    id = auto,
    add_scope_num = TRUE,
    definition = basket_select(
      name = "Anaphylactic reaction (SMQ)",
      scope = "NARROW",
      type = "smq"
    )
  ),
  query(
    prefix = "CQ01",
    name = "Anaphylaxis algorithm category B (upper airway/respiratory)",
    definition =
      basket_select(
        name = "Anaphylactic reaction (SMQ)",
        scope = NA_character_,
        type = "smq",
        algorithm_category = "B"
      )
  ),
  query(
    prefix = "CQ02",
    name = "Anaphylaxis algorithm category C (angioedema/urticaria/pruritus/flush)",
    definition =
      basket_select(
        name = "Anaphylactic reaction (SMQ)",
        scope = NA_character_,
        type = "smq",
        algorithm_category = "C"
      )
  ),
  query(
    prefix = "CQ03",
    name = "Anaphylaxis algorithm category D (cardiovascular/hypotension)",
    definition =
      basket_select(
        name = "Anaphylactic reaction (SMQ)",
        scope = NA_character_,
        type = "smq",
        algorithm_category = "D"
      )
  )
)

queries_anaphylaxis <- create_query_data(
  queries = anaphylaxis_queries,
  get_terms_fun = get_terms,
  version = "29.1"
)

## ----echo=FALSE---------------------------------------------------------------
dataset_vignette(queries_anaphylaxis)

## -----------------------------------------------------------------------------
adae2 <- tribble(
  ~USUBJID, ~AESEQ, ~ASTDT,       ~AEDECOD,
  "01",     1,      "2021-03-05", "Anaphylactic reaction",
  "01",     2,      "2021-05-12", "Headache",
  "02",     1,      "2021-02-11", "Confusion",
  "03",     1,      "2021-04-02", "Dyspnoea",
  "03",     2,      "2021-04-02", "Urticaria",
  "04",     1,      "2021-06-18", "Hypotension",
  "04",     2,      "2021-06-18", "Wheezing",
  "05",     1,      "2021-07-21", "Hypotension",
  "06",     1,      "2021-08-03", "Urticaria",
  "06",     2,      "2021-08-04", "Pruritus",
  "07",     1,      "2021-09-09", "Nausea",
  "08",     1,      "2021-01-05", "Dyspnoea",
  "08",     2,      "2021-06-20", "Urticaria"
) %>%
  mutate(ASTDT = ymd(ASTDT))

## -----------------------------------------------------------------------------
adae_algquery <- adae2 %>%
  derive_vars_query(dataset_queries = queries_anaphylaxis)

## ----echo=FALSE---------------------------------------------------------------
dataset_vignette(
  adae_algquery,
  display_vars = exprs(
    USUBJID, AESEQ, AEDECOD, SMQ01NAM,
    CQ01NAM, CQ02NAM, CQ03NAM
  )
)

## -----------------------------------------------------------------------------
adae_algquery1 <- adae_algquery %>%
  derive_var_joined_exist_flag(
    dataset_add = adae_algquery,
    by_vars = exprs(USUBJID),
    new_var = ANAPTFL,
    join_vars = exprs(ASTDT, CQ01NAM, CQ02NAM, CQ03NAM),
    join_type = "all",
    filter_join = abs(ASTDT.join - ASTDT) <= 7 &
      (
        # a narrow term (Category A) contributes on its own
        !is.na(SMQ01NAM) |
          # category B together with category C
          (!is.na(CQ01NAM) & !is.na(CQ02NAM.join)) |
          (!is.na(CQ02NAM) & !is.na(CQ01NAM.join)) |
          # category D together with category B or category C
          (!is.na(CQ03NAM) & (!is.na(CQ01NAM.join) | !is.na(CQ02NAM.join))) |
          ((!is.na(CQ01NAM) | !is.na(CQ02NAM)) & !is.na(CQ03NAM.join))
      )
  )

## ----echo=FALSE---------------------------------------------------------------
dataset_vignette(
  adae_algquery1,
  display_vars = exprs(
    USUBJID, AESEQ, ASTDT, AEDECOD, SMQ01NAM, CQ01NAM, CQ02NAM, CQ03NAM, ANAPTFL
  )
)

## ----eval=TRUE, echo=TRUE-----------------------------------------------------
adae <- adae %>%
  derive_vars_merged(
    dataset_add = select(adsl, !!!negate_vars(adsl_vars)),
    by_vars = exprs(STUDYID, USUBJID)
  )

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(
  adae,
  display_vars = exprs(
    USUBJID, AEDECOD, ASTDTM, DTHDT, RFSTDTC,
    RFENDTC, AGE, AGEU, SEX
  )
)

## ----eval=TRUE----------------------------------------------------------------
adae <- admiral_df(
  adae,
  dataset_name = "ADAE",
  dataset_keys = exprs(STUDYID, USUBJID, AESEQ)
)

summary(adae, adsl = adsl)

## ----eval=TRUE, echo=TRUE-----------------------------------------------------
adcm <- tibble::tribble(
  ~USUBJID,       ~ASTDTM,          ~CMSEQ, ~CMDECOD,         ~ATC1CD, ~ATC2CD, ~ATC3CD, ~ATC4CD,
  "BP40257-1001", "2013-07-05 UTC", "14",   "PARACETAMOL",    "N",     "N02",   "N02B",  "N02BE",
  "BP40257-1001", "2013-08-15 UTC", "18",   "SOLUMEDROL",     "D",     "D10",   "D10A",  "D10AA",
  "BP40257-1001", "2013-08-15 UTC", "18",   "SOLUMEDROL",     "D",     "D07",   "D07A",  "D07AA",
  "BP40257-1001", "2013-08-15 UTC", "18",   "SOLUMEDROL",     "H",     "H02",   "H02A",  "H02AB",
  "BP40257-1002", "2012-12-15 UTC", "19",   "SPIRONOLACTONE", "C",     "C03",   "C03D",  "C03DA"
)

adcm_aseq <- adcm %>%
  # Calculate ASEQ (Optional Variable)
  derive_var_obs_number(
    by_vars    = exprs(USUBJID),
    order      = exprs(ASTDTM, CMSEQ, ATC1CD, ATC2CD, ATC3CD, ATC4CD),
    new_var    = ASEQ,
    check_type = "error"
  )

## ----eval=TRUE, echo=FALSE----------------------------------------------------
dataset_vignette(adcm_aseq)

## ----results='asis', echo=FALSE-----------------------------------------------
admiral_labels_attrs_section()

