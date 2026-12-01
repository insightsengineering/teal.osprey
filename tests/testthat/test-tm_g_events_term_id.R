describe("tm_g_events_term_id module creation", {
  it("using choices_selected", {
    mod <- suppressWarnings(tm_g_events_term_id(
      label = "Common AE",
      dataname = "ADAE",
      parentname = "ADSL",
      term_var = choices_selected(
        selected = "AEDECOD",
        choices = c(
          "AEDECOD", "AETERM",
          "AEHLT", "AELLT", "AEBODSYS"
        )
      ),
      arm_var = choices_selected(
        selected = "ACTARMCD",
        choices = c("ACTARM", "ACTARMCD")
      )
    ), classes = c("picks_delayed", "lifecycle_warning_deprecated"))

    expect_s3_class(mod, "teal_module")
    expect_identical(mod$server, srv_g_events_term_id)
    expect_equal(mod$datanames, c("ADAE", "ADSL"))
  })

  it("produces a valid ui", {
    mod <- suppressWarnings(
      tm_g_events_term_id(label = "Events", dataname = "ADAE", parentname = "ADSL"),
      classes = "picks_delayed"
    )
    ui <- do.call(mod$ui, c(list(id = "test"), mod$ui_args))
    expect_s3_class(ui, "shiny.tag.list")
  })

  it("using picks", {
    mod <- suppressWarnings(tm_g_events_term_id(
      label = "Common AE",
      dataname = "ADAE",
      parentname = "ADSL",
      term_var = picks(
        datasets("ADAE"),
        variables(
          choices = "AEDECOD",
          selected = "AEDECOD"
        )
      ),
      arm_var = picks(
        datasets("ADSL"),
        variables(
          choices = "ACTARMCD",
          selected = "ACTARMCD"
        )
      )
    ), classes = "picks_delayed")
    expect_s3_class(mod, "teal_module")
    expect_identical(mod$server, srv_g_events_term_id)
    expect_equal(mod$datanames, c("ADAE", "ADSL"))
  })

  data <- within(teal_data(), {
    ADSL <- rADSL
    ADAE <- rADAE
  })

  join_keys(data) <- default_cdisc_join_keys[names(data)]

  it("using choices_selected works", {
    mod <- suppressWarnings(tm_g_events_term_id(
      label = "Common AE",
      dataname = "ADAE",
      parentname = "ADSL",
      term_var = choices_selected(
        selected = "AEDECOD",
        choices = c(
          "AEDECOD", "AETERM",
          "AEHLT", "AELLT", "AEBODSYS"
        )
      ),
      arm_var = choices_selected(
        selected = "ACTARMCD",
        choices = c("ACTARM", "ACTARMCD")
      )
    ), classes = "lifecycle_warning_deprecated")
    testServer(
      mod$server,
      args = c(list(id = "test_id", data = shiny::reactive(data)), mod$server_args),
      expr = {
        session$setInputs(
          arm_ref = "ARM A",
          arm_trt = "ARM B",
          ci = "wald", conf_level = 0.95,
          raterange = c(.1, 1),
          diffrange = c(-.5, .5),
          reverse = FALSE,
          fontsize = 5
        )
        expect_no_error(session$returned())
      }
    )
  })

  it("using picks works", {
    mod <- suppressWarnings(tm_g_events_term_id(
      label = "Common AE",
      dataname = "ADAE",
      parentname = "ADSL",
      term_var = picks(
        datasets("ADAE"),
        variables(
          choices = "AEDECOD",
          selected = "AEDECOD"
        )
      ),
      arm_var = picks(
        datasets("ADSL"),
        variables(
          choices = "ACTARMCD",
          selected = "ACTARMCD"
        )
      )
    ), classes = "picks_delayed")

    testServer(
      mod$server,
      args = c(list(id = "test_id", data = shiny::reactive(data)), mod$server_args),
      expr = {
        session$setInputs(
          arm_ref = "ARM A",
          arm_trt = "ARM B",
          ci = "wald", conf_level = 0.95,
          raterange = c(.1, 1),
          diffrange = c(-.5, .5),
          reverse = FALSE,
          fontsize = 5
        )
        expect_no_error(session$returned())
      }
    )
  })

  it("using default arguments works", {
    mod <- suppressWarnings(tm_g_events_term_id(
      label = "Common AE",
      dataname = "ADAE",
      parentname = "ADSL",
    ), classes = "picks_delayed")

    testServer(
      mod$server,
      args = c(list(id = "test_id", data = shiny::reactive(data)), mod$server_args),
      expr = {
        session$setInputs(
          arm_ref = "A: Drug X",
          arm_trt = "B: Placebo",
          ci = "wald", conf_level = 0.95,
          raterange = c(.1, 1),
          diffrange = c(-.5, .5),
          reverse = FALSE,
          fontsize = 5
        )
        session$flushReact()
        expect_no_error(session$returned())
      }
    )
  })
})

test_that("tm_g_events_term_id coerces multiple variable selection", {
  term_var <- suppressWarnings(picks(
    datasets("ADAE"),
    variables(
      choices = c("AEDECOD", "AETERM"),
      selected = c("AEDECOD", "AETERM"),
      multiple = TRUE
    )
  ), classes = "picks_delayed")
  arm_var <- suppressWarnings(picks(
    datasets("ADSL"),
    variables(
      choices = "ACTARMCD",
      selected = "ACTARMCD"
    )
  ), classes = "picks_delayed")

  mod <- expect_warning(
    tm_g_events_term_id(
      label = "Common AE",
      dataname = "ADAE",
      parentname = "ADSL",
      term_var = term_var,
      arm_var = arm_var
    ),
    "accepts only a single variable selection"
  )
  expect_false(is_pick_multiple(mod$ui_args$term_var$variables))
})
