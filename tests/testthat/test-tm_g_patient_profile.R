patient_id_cs <- teal.transform::choices_selected(
  choices = "USUBJID",
  selected = "USUBJID"
)

sl_start_date_cs <- teal.transform::choices_selected(
  choices = c("TRTSDTM", "RANDDT"),
  selected = "TRTSDTM"
)

patient_id_picks <- teal.picks::variables(
  choices = "USUBJID",
  selected = "USUBJID"
)

sl_start_date_picks <- teal.picks::variables(
  choices = c("TRTSDTM", "RANDDT"),
  selected = "TRTSDTM"
)

ex_var_cs <- teal.transform::choices_selected(
  choices = "PARCAT2",
  selected = "PARCAT2"
)

ex_var_picks <- variables(
  choices = "PARCAT2",
  selected = "PARCAT2"
)

describe("tm_g_patient_profile input validation", {
  it("plot arguments input validation", {
    expect_error(
      {
        suppressWarnings(
          tm_g_patient_profile(
            label = "Patient Profile Plot",
            patient_id = patient_id_cs,
            sl_dataname = "ADSL",
            sl_start_date = sl_start_date_cs,
            plot_height = c(1200, 5000, 400)
          ),
          classes = c("picks_delayed", "lifecycle_warning_deprecated")
        )
      },
      "Assertion on 'plot_height' failed"
    )

    expect_error(
      expect_warning(
        {
          suppressWarnings(
            tm_g_patient_profile(
              label = "Patient Profile Plot",
              patient_id = patient_id_cs,
              sl_dataname = "ADSL",
              sl_start_date = sl_start_date_cs,
              plot_width = c(1200, 5000, 400)
            ),
            classes = "picks_delayed"
          )
        },
        "is deprecated"
      ),
      "Assertion on 'plot_width' failed"
    )
  })

  it("Forcing conversion from multiple picks to single", {
    expect_error(
      {
        suppressWarnings(
          tm_g_patient_profile(
            label = "Patient Profile Plot",
            patient_id = teal.picks::variables(
              choices = dplyr::where(is.character),
              selected = 1L,
              multiple = TRUE
            ),
            sl_dataname = "ADSL",
            sl_start_date = sl_start_date_cs
          ),
          classes = c("picks_delayed", "lifecycle_warning_deprecated")
        )
      },
      "metadata does not match the requirement for patient_id"
    )

    expect_error(
      {
        suppressWarnings(
          tm_g_patient_profile(
            label = "Patient Profile Plot",
            patient_id = patient_id_cs,
            sl_dataname = "ADSL",
            sl_start_date = teal.picks::variables(
              choices = dplyr::where(function(x) inherits(x, c("Date", "POSIXct", "POSIXt"))),
              selected = 1L,
              multiple = TRUE
            )
          ),
          classes = c("picks_delayed", "lifecycle_warning_deprecated")
        )
      },
      "metadata does not match the requirement for sl_start_date"
    )
  })
})

describe("tm_g_patient_profile module creation", {
  it("fails without datanames", {
    expect_error(
      suppressWarnings(
        tm_g_patient_profile(
          label = "Patient Profile Plot",
          patient_id = patient_id_cs,
          sl_dataname = "ADSL",
          sl_start_date = sl_start_date_cs,
          plot_height = c(1200, 400, 5000)
        ),
        classes = c("picks_delayed", "lifecycle_warning_deprecated")
      ),
      "Please specify some datanames."
    )
  })

  it("produces a valid ui", {
    mod <- suppressWarnings(
      tm_g_patient_profile(
        patient_id = patient_id_picks,
        sl_dataname = "ADSL",
        ex_dataname = "ADEX",
        ae_dataname = "ADAE",
        rs_dataname = "ADRS",
        cm_dataname = "ADCM",
        lb_dataname = "ADLB",
        sl_start_date = sl_start_date_picks,
        ex_var = ex_var_picks,
        ae_var = variables(
          choices = c("AEDECOD", "AESOC"),
          selected = "AEDECOD"
        ),
        ae_line_col_var = variables(
          choices = c("AESER", "AEREL"),
          selected = "AESER"
        ),
        ae_line_col_opt = c("Y" = "red", "N" = "blue"),
        rs_var = variables(
          choices = "PARAMCD",
          selected = "PARAMCD"
        ),
        cm_var = variables(
          choices = c("CMDECOD", "CMCAT"),
          selected = "CMDECOD"
        ),
        lb_var = variables(
          choices = c("LBTESTCD", "LBCAT"),
          selected = "LBTESTCD"
        )
      ),
      classes = "picks_delayed"
    )
    ui <- do.call(mod$ui, c(list(id = "test"), mod$ui_args))
    expect_s3_class(ui, "shiny.tag.list")
  })

  it("creates a teal module using choices_selected", {
    mod <- suppressWarnings(
      tm_g_patient_profile(
        label = "Patient Profile Plot",
        patient_id = patient_id_cs,
        sl_dataname = "ADSL",
        ex_dataname = "ADEX",
        ex_var = ex_var_cs,
        sl_start_date = sl_start_date_cs,
        plot_height = c(1200, 400, 5000)
      ),
      classes = c("picks_delayed", "lifecycle_warning_deprecated")
    )
    expect_s3_class(mod, "teal_module")
  })

  it("creates a teal module using teal.picks variables", {
    mod <- suppressWarnings(
      tm_g_patient_profile(
        label = "Patient Profile Plot",
        patient_id = patient_id_picks,
        sl_dataname = "ADSL",
        ex_dataname = "ADEX",
        ex_var = ex_var_picks,
        sl_start_date = sl_start_date_picks,
        plot_height = c(1200, 400, 5000)
      ),
      classes = "picks_delayed"
    )
    expect_s3_class(mod, "teal_module")
  })
})

describe("tm_g_patient_profile module works using", {
  data <- within(teal_data(), {
    library(nestcolor)
    library(dplyr)
    ADSL <- rADSL
    ADAE <- mutate(rADAE, ASTDT = as.Date(ASTDTM), AENDT = as.Date(AENDTM))
    ADCM <- mutate(rADCM, ASTDT = as.Date(ASTDTM), AENDT = as.Date(AENDTM))
    # The step below is to pre-process ADCM to legacy standard
    ADCM <- ADCM %>%
      select(-starts_with("ATC")) %>%
      unique()
    ADRS <- mutate(rADRS, ADT = as.Date(ADTM))
    ADEX <- mutate(rADEX, ASTDT = as.Date(ASTDTM), AENDT = as.Date(AENDTM))
    ADLB <- mutate(rADLB, ADT = as.Date(ADTM), LBSTRESN = as.numeric(LBSTRESC))
  })

  join_keys(data) <- default_cdisc_join_keys[names(data)]

  it("returns patient-profile data and a plot using teal.picks", {
    mod <- suppressWarnings(
      tm_g_patient_profile(
        patient_id = patient_id_picks,
        sl_dataname = "ADSL",
        ex_dataname = "ADEX",
        sl_start_date = sl_start_date_picks,
        ex_var = ex_var_picks
      ),
      classes = "picks_delayed"
    )

    testServer(
      mod$server,
      args = c(list(id = "test_id", data = shiny::reactive(data)), mod$server_args),
      expr = {
        session$setInputs(select_ADaM = "ADEX", x_limit = "-28, 750")
        result <- session$returned()
        expect_s4_class(result, "teal_data")
        expect_s3_class(result[["plot"]], "ggplot")
        expect_equal(nrow(result[["ADSL"]]), 1L)
      }
    )
  })

  it("returns a patient-profile plot using all datasets and variables", {
    all_data <- within(data, {
      ADLB <- dplyr::mutate(ADLB, LBSTRESN = AVAL)
    })
    mod <- suppressWarnings(
      tm_g_patient_profile(
        patient_id = patient_id_picks,
        sl_dataname = "ADSL",
        ex_dataname = "ADEX",
        ae_dataname = "ADAE",
        rs_dataname = "ADRS",
        cm_dataname = "ADCM",
        lb_dataname = "ADLB",
        sl_start_date = sl_start_date_picks,
        ex_var = ex_var_picks,
        ae_var = variables(choices = "AEDECOD", selected = "AEDECOD"),
        ae_line_col_var = variables(choices = "AESER", selected = "AESER"),
        ae_line_col_opt = c("Y" = "red", "N" = "blue"),
        rs_var = variables(choices = "PARAMCD", selected = "PARAMCD"),
        cm_var = variables(choices = "CMDECOD", selected = "CMDECOD"),
        lb_var = variables(choices = "LBTESTCD", selected = "LBTESTCD")
      ),
      classes = "picks_delayed"
    )

    testServer(
      mod$server,
      args = c(list(id = "test_id", data = shiny::reactive(all_data)), mod$server_args),
      expr = {
        session$setInputs(
          select_ADaM = c("ADEX", "ADAE", "ADRS", "ADCM", "ADLB"),
          lb_var_show = c("ALT", "CRP", "IGA"),
          x_limit = "-28, 750"
        )
        result <- session$returned()
        expect_s4_class(result, "teal_data")
        expect_s3_class(result[["plot"]], "ggplot")
        patient <- result[["ADSL"]]$USUBJID
        expect_length(patient, 1L)
        for (domain in c("ex", "ae", "rs", "cm", "lb")) {
          domain_data <- result[[domain]]$data
          expect_true(nrow(domain_data) > 0L, info = domain)
          expect_true(all(domain_data$USUBJID == patient), info = domain)
        }
        expect_equal(result[["ae"]]$line_col_opt, c("Y" = "red", "N" = "blue"))
        expect_true(all(result[["lb"]]$var %in% c("ALT", "CRP", "IGA")))
      }
    )
  })
})
