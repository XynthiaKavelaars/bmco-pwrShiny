server <- function(input, output, session) {

  # ===== HELPERS =====
  validate_inputs <- function(input) {
    errors <- c()
    if (is.null(input$alpha) || input$alpha <= 0 || input$alpha >= 1)
      errors <- c(errors, "Alpha must be strictly between 0 and 1")
    if (is.null(input$power) || input$power <= 0 || input$power >= 1)
      errors <- c(errors, "Power must be strictly between 0 and 1")
    if (is.null(input$nmax) || input$nmax < 1)
      errors <- c(errors, "Maximum sample size must be at least 1")
    if (is.null(input$es))
      errors <- c(errors, "Select an effect size input method")
    errors
  }

  # Dark-mode plot palette — called at top of every renderPlot
  apply_plot_theme <- function(dark = FALSE) {
    bg  <- if (dark) "#1e293b" else "white"
    fg  <- if (dark) "#f1f5f9" else "black"
    par(
      bg       = bg,
      fg       = fg,
      col.axis = fg,
      col.lab  = fg,
      col.main = fg,
      col.sub  = fg,
      family   = "sans"
    )
  }

  show_error <- function(msg) {
    HTML(paste0(
      "<div style='background:#fff0f0;border:1px solid #f5c6cb;border-radius:6px;",
      "padding:12px;color:#721c24;margin:8px 0;'>",
      "<strong>&#10060; Error:</strong> ", msg, "</div>"
    ))
  }

  # ===== REACTIVE STATE =====
  rv <- reactiveValues(
    ss_ready   = FALSE,
    post_ready = FALSE,
    error_msg  = NULL,
    PostA      = NULL,
    PostB      = NULL
  )

  # snap: frozen copy of all compute outputs — updated ONLY on button press.
  # Every render function reads from snap$* so nothing changes until Compute is clicked.
  snap <- reactiveValues(
    ready       = FALSE,
    error_msg   = NULL,
    n_outcome   = "two",
    rule        = NULL,
    one_sided   = "os",
    one_sided_b = TRUE,
    w1          = 0.5,
    w2          = 0.5,
    alpha       = 0.05,
    power       = 0.80,
    n           = NULL,
    thetaA      = NULL,
    thetaB      = NULL,
    rhoA        = NULL,
    rhoB        = NULL,
    phiA        = NULL,
    phiB        = NULL,
    phiA_univ   = NULL,
    phiB_univ   = NULL,
    phi_ok      = TRUE,
    PostA       = NULL,
    PostB       = NULL,
    DataA       = NULL,
    DataB       = NULL,
    DataA_univ  = NULL,
    DataB_univ  = NULL,
    PriorA      = NULL,
    PriorB      = NULL,
    PriorA_univ = NULL,
    PriorB_univ = NULL
  )

  n        <- reactiveValues(n = n_start)
  test     <- reactiveValues(one.sided = TRUE)
  decision <- reactiveValues(rule = rule_start, weights = weights_start)
  nOutcome <- reactiveValues(nOutcome = nOutcome_start)

  es <- reactiveValues(
    alpha_prior = alpha_prior_start,
    rho         = rho_start,
    phi_data    = phi_data_start,
    phi_tab     = phi_tab_start,
    s_data      = s_data_start,
    s_tab       = s_tab_start,
    theta_data  = theta_data_start,
    theta_tab   = theta_tab_start,
    prior_tab   = prior_tab_start
  )

  data <- reactiveValues(
    DataA       = data_start$DataA,
    DataB       = data_start$DataB,
    PriorA      = data_start$PriorA,
    PriorB      = data_start$PriorB,
    DataA_univ  = data_start$DataA_univ,
    DataB_univ  = data_start$DataB_univ,
    PriorA_univ = data_start$PriorA_univ,
    PriorB_univ = data_start$PriorB_univ
  )

  # ===== INFO BUTTONS =====
  make_modal <- function(trigger, title_txt, body_html) {
    observeEvent(input[[trigger]], {
      showModal(modalDialog(title = title_txt, HTML(body_html), footer = modalButton("Close")))
    })
  }
  make_modal("input_info",       "Input information",                         input_text)
  make_modal("theta_info",       "Success probabilities",                     theta_text)
  make_modal("phi_info",         "Joint response probabilities",              phi_text)
  make_modal("s_info",           "Anticipated data",                          s_text)
  make_modal("rule_single_info", "Single decision rule",                      rule_single_text)
  make_modal("rule_single_info2","Single decision rule",                      rule_single_text)
  make_modal("rule_all_info",    "All decision rule",                         rule_all_text)
  make_modal("rule_any_info",    "Any decision rule",                         rule_any_text)
  make_modal("rule_comp_info",   "Compensatory decision rule",                rule_comp_text)
  make_modal("os_info",          "One-sided test",                            os_test_text)
  make_modal("ts_info",          "Two-sided test",                            ts_test_text)
  make_modal("plot_power_info",  "Power curve",                               plot_power_text)
  make_modal("plot_theta_info",  "Posterior success probabilities",           plot_theta_text)
  make_modal("plot_delta_info",  "Posterior group difference",            plot_delta_text)

  observeEvent(input$info_prior_jeffreys, {
    showModal(modalDialog(
      title = "Jeffreys' prior",
      HTML("<p><strong>Jeffreys' prior</strong> is a non-informative prior for the Dirichlet-Multinomial model.
            It sets all Dirichlet concentration parameters (&alpha;) to <strong>0.5</strong>,
            corresponding to half an imaginary observation per response category.</p>
            <p>This is the recommended default when no prior information is available.</p>
            <p><em>Bivariate case:</em> &alpha; = (0.5, 0.5, 0.5, 0.5)<br/>
               <em>Univariate case:</em> &alpha; = (0.5, 0.5)</p>"),
      footer = modalButton("Close")
    ))
  })
  observeEvent(input$info_prior_manual, {
    showModal(modalDialog(
      title = "Manual prior specification",
      HTML("<p>You can enter your own Dirichlet concentration parameters as prior information.
            These act as <em>pseudo-counts</em>: the number of imaginary prior observations in each response category.</p>
            <p>Values must be non-negative. Larger values reflect stronger prior beliefs;
            values close to 0 yield a weakly informative prior.</p>
            <p>The default Jeffreys' prior uses 0.5 for each cell.</p>"),
      footer = modalButton("Close")
    ))
  })

  observeEvent(input$app_info, {
    showModal(modalDialog(
      title = "\U0001F4D6 App info", size = "l", easyClose = TRUE,
      HTML(disclaimer_text),
      footer = modalButton("Close")
    ))
  })
  
  observeEvent(input$app_help, {
    showModal(modalDialog(
      title = "\U0001F4D6 User Guide", size = "l", easyClose = TRUE,
      tabsetPanel(
        tabPanel("Quick Start",
          h4("How to use this app"),
          tags$ol(
            tags$li("Select number of outcomes (1 or 2 binary outcomes)"),
            tags$li("Specify effect sizes via success probabilities, joint probabilities, or anticipated data"),
            tags$li("Optionally set a prior (default: Jeffreys' non-informative prior)"),
            tags$li("Choose a decision rule and test side"),
            tags$li("Set Alpha (Type I error) and Power"),
            tags$li("Click 'Compute sample size'"),
            tags$li("Explore results in the tabs on the right")
          )
        ),
        tabPanel("Decision Rules",
          h4("Available rules (two outcomes)"),
          tags$dl(
            tags$dt("Compensatory"), tags$dd("Weighted combination of both outcomes must exceed threshold."),
            tags$dt("Primary 1/2"), tags$dd("Only outcome 1 (or 2) must be superior."),
            tags$dt("Any"), tags$dd("At least one outcome must be superior (Bonferroni correction applied)."),
            tags$dt("All"), tags$dd("All outcomes must simultaneously be superior.")
          )
        ),
        tabPanel("Prior",
          h4("Prior specification"),
          p("Jeffreys' prior (default): all Dirichlet parameters = 0.5."),
          p("Manual: enter any non-negative pseudo-counts as concentration parameters.")
        )
      ),
      footer = modalButton("Close")
    ))
  })

  # ===== WEIGHT SYNC =====
  debounced_w1 <- debounce(reactive(input$w1), 1000)
  observeEvent(debounced_w1(), {
    req(!is.null(input$w1))
    updateAutonumericInput(session, "w2", value = round(1 - debounced_w1(), 4))
  })
  debounced_w2 <- debounce(reactive(input$w2), 1000)
  observeEvent(debounced_w2(), {
    req(!is.null(input$w2))
    updateAutonumericInput(session, "w1", value = round(1 - debounced_w2(), 4))
  })

  # ===== EFFECT SIZE INPUT TYPE UI =====
  output$input_es <- renderUI({
    if (input$n_outcome == "one") {
      radioButtons("es",
        label = list("Input type",
                     actionLink("input_info", label = NULL, icon = icon("info-circle"))),
        choiceNames  = list(
          list("Success probabilities",
               actionLink("theta_info", label = "", icon = icon("info-circle"))),
          list("Anticipated data",
               actionLink("s_info",    label = "", icon = icon("info-circle")))
        ),
        choiceValues = c("theta", "data"), selected = "theta"
      )
    } else {
      radioButtons("es",
        label = list("Input type",
                     actionLink("input_info", label = NULL, icon = icon("info-circle"))),
        choiceNames  = list(
          list("Success probabilities & correlations",
               actionLink("theta_info", label = "", icon = icon("info-circle"))),
          list("Joint response probabilities",
               actionLink("phi_info",   label = "", icon = icon("info-circle"))),
          list("Anticipated data",
               actionLink("s_info",     label = "", icon = icon("info-circle")))
        ),
        choiceValues = c("theta", "phi", "data"), selected = "phi"
      )
    }
  })

  # ===== EFFECT SIZE TABLES =====
  # Theta (success prob) tables
  update_phi_from_theta <- function(group) {
    if (group == "A") {
      es$phi_data$phiA <- Theta2Phi(es$theta_data$thetaA,
                                     Rho = matrix(c(1, input$rhoA, input$rhoA, 1), nrow = 2))
      es$theta_data$rhoA <- ComputeRhoMultivariate(es$phi_data$phiA)
      updateAutonumericInput(session, "rhoA", value = es$theta_data$rhoA[2, 1])
    } else {
      es$phi_data$phiB <- Theta2Phi(es$theta_data$thetaB,
                                     Rho = matrix(c(1, input$rhoB, input$rhoB, 1), nrow = 2))
      es$theta_data$rhoB <- ComputeRhoMultivariate(es$phi_data$phiB)
      updateAutonumericInput(session, "rhoB", value = es$theta_data$rhoB[2, 1])
    }
  }

  make_theta_obs <- function(input_id, tab_slot, data_idx, group) {
    observeEvent(input[[input_id]], {
      mat <- as.matrix(hot_to_r(input[[input_id]]))
      if (abs(sum(mat[1:2, 1]) - 1) > 1e-2) {
        rn  <- input[[input_id]]$changes$changes[[1]][[1]] + 1
        nv  <- input[[input_id]]$changes$changes[[1]][[4]]
        if (rn == 1) mat[2, 1] <- 1 - nv else mat[1, 1] <- 1 - nv
      }
      es$theta_tab[[tab_slot]] <- mat
      if (group == "A") es$theta_data$thetaA[data_idx] <- mat[1, 1]
      else                   es$theta_data$thetaB[data_idx] <- mat[1, 1]
      update_phi_from_theta(group)
    })
  }
  make_theta_obs("hot_thetaA1", "thetaA1", 1, "A")
  make_theta_obs("hot_thetaA2", "thetaA2", 2, "A")
  make_theta_obs("hot_thetaB1", "thetaB1", 1, "B")
  make_theta_obs("hot_thetaB2", "thetaB2", 2, "B")

  make_theta_tbl <- function(out_id, tab_slot, col_hdr, row_hdrs) {
    output[[out_id]] <- renderRHandsontable({
      rhandsontable(as.matrix(es$theta_tab[[tab_slot]]), width = 100,
                    colHeaders = col_hdr, rowHeaders = row_hdrs) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1, min = 0, max = 1, allowInvalid = FALSE) %>%
        hot_cols(colWidths = 50, format = "0.00") %>%
        hot_rows(rowHeights = 28) %>%
        hot_row(3, readOnly = TRUE)
    })
  }
  make_theta_tbl("hot_thetaA1", "thetaA1", "p1", c("p1=1","p1=0",""))
  make_theta_tbl("hot_thetaA2", "thetaA2", "p2", c("p2=1","p2=0",""))
  make_theta_tbl("hot_thetaB1", "thetaB1", "p1", c("p1=1","p1=0",""))
  make_theta_tbl("hot_thetaB2", "thetaB2", "p2", c("p2=1","p2=0",""))

  # Phi bivariate tables
  make_phi_biv_obs <- function(input_id, tab_slot, rho_id) {
    observeEvent(input[[input_id]], {
      df <- hot_to_r(input[[input_id]])
      df[3, 1:2] <- colSums(df[1:2, 1:2])
      df[1:2, 3] <- rowSums(df[1:2, 1:2])
      df[3, 3]   <- sum(df[1:2, 1:2])
      es$phi_tab[[tab_slot]] <- df
      rho <- ComputeRhoMultivariate(as.numeric(unlist(df[1:2, 1:2])))
      updateAutonumericInput(session, rho_id, value = rho[2, 1])
    })
  }
  make_phi_biv_obs("hot_phiA_biv", "phiA", "rhoA")
  make_phi_biv_obs("hot_phiB_biv", "phiB", "rhoB")

  observeEvent(es$phi_data$phiA, {
    df <- es$phi_tab$phiA
    df[1:2, 1:2] <- es$phi_data$phiA
    df[3, 1:2] <- colSums(df[1:2, 1:2]); df[1:2, 3] <- rowSums(df[1:2, 1:2]); df[3, 3] <- sum(df[1:2, 1:2])
    es$phi_tab$phiA <- df
    updateAutonumericInput(session, "rhoA", value = ComputeRhoMultivariate(es$phi_data$phiA)[2,1])
  })
  observeEvent(es$phi_data$phiB, {
    df <- es$phi_tab$phiB
    df[1:2, 1:2] <- es$phi_data$phiB
    df[3, 1:2] <- colSums(df[1:2, 1:2]); df[1:2, 3] <- rowSums(df[1:2, 1:2]); df[3, 3] <- sum(df[1:2, 1:2])
    es$phi_tab$phiB <- df
    updateAutonumericInput(session, "rhoB", value = ComputeRhoMultivariate(es$phi_data$phiB)[2,1])
  })

  make_phi_biv_tbl <- function(out_id, tab_slot) {
    output[[out_id]] <- renderRHandsontable({
      rhandsontable(es$phi_tab[[tab_slot]], width = 250,
                    colHeaders = c("p1=1","p1=0",""), rowHeaders = c("p2=1","p2=0","")) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1:3, min = 0, max = 1, allowInvalid = FALSE) %>%
        hot_cols(colWidths = c(55,55,55), format = "0.00") %>%
        hot_rows(rowHeights = 28) %>%
        hot_col(3, readOnly = TRUE) %>% hot_row(3, readOnly = TRUE)
    })
  }
  make_phi_biv_tbl("hot_phiA_biv", "phiA")
  make_phi_biv_tbl("hot_phiB_biv", "phiB")

  # Phi univariate tables
  make_phi_univ_obs <- function(input_id, tab_slot) {
    observeEvent(input[[input_id]], {
      df <- hot_to_r(input[[input_id]])
      if (abs(sum(df[1:2, 1]) - 1) > 1e-2) {
        rn <- input[[input_id]]$changes$changes[[1]][[1]] + 1
        nv <- input[[input_id]]$changes$changes[[1]][[4]]
        if (rn == 1) df[2, 1] <- 1 - nv else df[1, 1] <- 1 - nv
      }
      es$phi_tab[[tab_slot]] <- df
    })
  }
  make_phi_univ_obs("hot_phiA_univ", "phiA_univ")
  make_phi_univ_obs("hot_phiB_univ", "phiB_univ")

  make_phi_univ_tbl <- function(out_id, tab_slot) {
    output[[out_id]] <- renderRHandsontable({
      rhandsontable(es$phi_tab[[tab_slot]], width = 100,
                    colHeaders = "p1", rowHeaders = c("p1=1","p1=0","")) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1, min = 0, max = 1, allowInvalid = FALSE) %>%
        hot_cols(colWidths = 50, format = "0.00") %>%
        hot_rows(rowHeights = 28) %>%
        hot_row(3, readOnly = TRUE)
    })
  }
  make_phi_univ_tbl("hot_phiA_univ", "phiA_univ")
  make_phi_univ_tbl("hot_phiB_univ", "phiB_univ")

  # Data (counts) tables
  make_s_biv_obs <- function(input_id, tab_slot) {
    observeEvent(input[[input_id]], {
      df <- hot_to_r(input[[input_id]])
      df[3, 1:2] <- colSums(df[1:2, 1:2]); df[1:2, 3] <- rowSums(df[1:2, 1:2]); df[3, 3] <- sum(df[1:2, 1:2])
      es$s_tab[[tab_slot]] <- df
    })
  }
  make_s_biv_obs("hot_sA", "sA"); make_s_biv_obs("hot_sB", "sB")

  make_s_biv_tbl <- function(out_id, tab_slot) {
    output[[out_id]] <- renderRHandsontable({
      input$es          # re-render when input type changes (fixes hidden-panel layout)
      input$n_outcome
      rhandsontable(es$s_tab[[tab_slot]], width = 250,
                    colHeaders = c("p1=1","p1=0",""), rowHeaders = c("p2=1","p2=0","")) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1:3, min = 0, allowInvalid = FALSE) %>%
        hot_cols(colWidths = c(55,55,55), format = "0") %>%
        hot_rows(rowHeights = 28) %>%
        hot_col(3, readOnly = TRUE) %>% hot_row(3, readOnly = TRUE)
    })
  }
  make_s_biv_tbl("hot_sA", "sA"); make_s_biv_tbl("hot_sB", "sB")

  make_s_univ_obs <- function(input_id, tab_slot) {
    observeEvent(input[[input_id]], {
      df <- hot_to_r(input[[input_id]]); df[3,1] <- sum(df[1:2,1])
      es$s_tab[[tab_slot]] <- df
    })
  }
  make_s_univ_obs("hot_sA_univ", "sA_univ"); make_s_univ_obs("hot_sB_univ", "sB_univ")

  make_s_univ_tbl <- function(out_id, tab_slot) {
    output[[out_id]] <- renderRHandsontable({
      input$es          # re-render when input type changes (fixes hidden-panel layout)
      input$n_outcome
      rhandsontable(es$s_tab[[tab_slot]], width = 100, rowHeaders = c("p1=1","p1=0","")) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1, min = 0, allowInvalid = FALSE) %>%
        hot_cols(colWidths = 50, format = "0") %>%
        hot_rows(rowHeights = 28) %>%
        hot_row(3, readOnly = TRUE)
    })
  }
  make_s_univ_tbl("hot_sA_univ", "sA_univ"); make_s_univ_tbl("hot_sB_univ", "sB_univ")

  # ===== PRIOR TABLES =====
  # Sync alpha_prior whenever prior type radio or prior tables change
  sync_alpha_prior <- function() {
    if (is.null(input$prior) || input$prior == "jeffreys") {
      es$alpha_prior$aA      <- rep(0.5, 4)
      es$alpha_prior$aB      <- rep(0.5, 4)
      es$alpha_prior$aA_univ <- rep(0.5, 2)
      es$alpha_prior$aB_univ <- rep(0.5, 2)
    } else {
      es$alpha_prior$aA      <- as.numeric(unlist(es$prior_tab$priorA[1:2, 1:2]))
      es$alpha_prior$aB      <- as.numeric(unlist(es$prior_tab$priorB[1:2, 1:2]))
      es$alpha_prior$aA_univ <- as.numeric(unlist(es$prior_tab$priorA_univ[1:2, 1]))
      es$alpha_prior$aB_univ <- as.numeric(unlist(es$prior_tab$priorB_univ[1:2, 1]))
    }
  }

  observeEvent(input$prior, { sync_alpha_prior() })

  # Prior bivariate observers
  make_prior_biv_obs <- function(input_id, tab_slot, alpha_slot) {
    observeEvent(input[[input_id]], {
      df <- hot_to_r(input[[input_id]])
      df[3, 1:2] <- colSums(df[1:2, 1:2]); df[1:2, 3] <- rowSums(df[1:2, 1:2]); df[3, 3] <- sum(df[1:2, 1:2])
      es$prior_tab[[tab_slot]] <- df
      es$alpha_prior[[alpha_slot]] <- as.numeric(unlist(df[1:2, 1:2]))
    })
  }
  make_prior_biv_obs("hot_priorA_biv", "priorA", "aA")
  make_prior_biv_obs("hot_priorB_biv", "priorB", "aB")

  make_prior_biv_tbl <- function(out_id, tab_slot) {
    output[[out_id]] <- renderRHandsontable({
      rhandsontable(es$prior_tab[[tab_slot]], width = 250,
                    colHeaders = c("p1=1","p1=0","Total"), rowHeaders = c("p2=1","p2=0","Total")) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1:2, min = 0, allowInvalid = FALSE) %>%
        hot_cols(colWidths = c(55,55,55), format = "0.00") %>%
        hot_rows(rowHeights = 28) %>%
        hot_col(3, readOnly = TRUE) %>% hot_row(3, readOnly = TRUE)
    })
  }
  make_prior_biv_tbl("hot_priorA_biv", "priorA")
  make_prior_biv_tbl("hot_priorB_biv", "priorB")

  # Prior univariate observers
  make_prior_univ_obs <- function(input_id, tab_slot, alpha_slot) {
    observeEvent(input[[input_id]], {
      df <- hot_to_r(input[[input_id]]); df[3,1] <- sum(df[1:2,1])
      es$prior_tab[[tab_slot]] <- df
      es$alpha_prior[[alpha_slot]] <- as.numeric(unlist(df[1:2, 1]))
    })
  }
  make_prior_univ_obs("hot_priorA_univ_inp", "priorA_univ", "aA_univ")
  make_prior_univ_obs("hot_priorB_univ_inp", "priorB_univ", "aB_univ")

  make_prior_univ_tbl <- function(out_id, tab_slot) {
    output[[out_id]] <- renderRHandsontable({
      rhandsontable(es$prior_tab[[tab_slot]], width = 120,
                    colHeaders = "\u03b1", rowHeaders = c("p=1","p=0","Total")) %>%
        hot_table(rowHeaderWidth = 50) %>%
        hot_validate_numeric(col = 1, min = 0, allowInvalid = FALSE) %>%
        hot_cols(colWidths = 60, format = "0.00") %>%
        hot_rows(rowHeights = 28) %>%
        hot_row(3, readOnly = TRUE)
    })
  }
  make_prior_univ_tbl("hot_priorA_univ_inp", "priorA_univ")
  make_prior_univ_tbl("hot_priorB_univ_inp", "priorB_univ")

  # Prior UI panel (shown in accordion sidebar)
  # NOTE: radioButtons("prior") is static in ui.R so its value persists.
  # This renderUI only renders the conditional table inputs.
  output$prior_tables_ui <- renderUI({
    if (is.null(input$prior) || input$prior != "manual") return(NULL)
    if (input$n_outcome == "two") {
      tagList(
        h6("Prior parameters – Group A"),
        rHandsontableOutput("hot_priorA_biv"),
        br(),
        h6("Prior parameters – Group B"),
        rHandsontableOutput("hot_priorB_biv")
      )
    } else {
      tagList(
        h6("Prior parameters – Group A"),
        rHandsontableOutput("hot_priorA_univ_inp"),
        br(),
        h6("Prior parameters – Group B"),
        rHandsontableOutput("hot_priorB_univ_inp")
      )
    }
  })

  # ===== DECISION RULE UI =====
  output$input_rule <- renderUI({
    if (input$n_outcome == "two") {
      tagList(
        radioButtons("one.sided", label = "Test side",
          choiceNames = list(
            list("One-sided",  actionLink("os_info", label = NULL, icon = icon("info-circle"))),
            list("Two-sided",  actionLink("ts_info", label = NULL, icon = icon("info-circle")))
          ),
          choiceValues = c("os", "ts"), selected = "os"
        ),
        radioButtons("rule", label = "Decision rule",
          choiceNames = list(
            list("Primary – outcome 1",  actionLink("rule_single_info",  label = NULL, icon = icon("info-circle"))),
            list("Primary – outcome 2",  actionLink("rule_single_info2", label = NULL, icon = icon("info-circle"))),
            list("All",                  actionLink("rule_all_info",     label = NULL, icon = icon("info-circle"))),
            list("Any",                  actionLink("rule_any_info",     label = NULL, icon = icon("info-circle"))),
            list("Compensatory",         actionLink("rule_comp_info",    label = NULL, icon = icon("info-circle")))
          ),
          choiceValues = c("s1","s2","all","any","ci"), selected = "ci"
        ),
        conditionalPanel(
          condition = "input.rule == 'ci'",
          h6("Weights"),
          fluidRow(
            column(6, autonumericInput("w1", "Outcome 1", min = 0, max = 1, value = 0.5)),
            column(6, autonumericInput("w2", "Outcome 2", min = 0, max = 1, value = 0.5))
          )
        )
      )
    } else {
      radioButtons("one.sided", label = "Test side",
        choiceNames = list(
          list("One-sided",  actionLink("os_info", label = NULL, icon = icon("info-circle"))),
          list("Two-sided",  actionLink("ts_info", label = NULL, icon = icon("info-circle")))
        ),
        choiceValues = c("os", "ts"), selected = "os"
      )
    }
  })

  # ===== COMPUTE =====
  observeEvent(input$compute, {
    rv$error_msg  <- NULL
    rv$ss_ready   <- FALSE
    rv$post_ready <- FALSE

    if (input$n_outcome == "two" && (is.null(input$rule) || input$rule == "")) {
      rv$error_msg <- "Please select a decision rule."; return()
    }
    if (is.null(input$`one.sided`)) {
      rv$error_msg <- "Please select a test side."; return()
    }
    errs <- validate_inputs(input)
    if (length(errs) > 0) {
      rv$error_msg <- paste("<strong>Input errors:</strong><br/>",
                            paste("&bull;", errs, collapse = "<br/>"))
      return()
    }

    tryCatch({
      test$one.sided <- ifelse(input$`one.sided` == "os", TRUE, FALSE)
      w1 <- if (is.null(input$w1)) 0.5 else input$w1
      w2 <- if (is.null(input$w2)) 0.5 else input$w2

      # --- TWO OUTCOMES ---
      if (input$n_outcome == "two") {
        decision$rule <- input$rule
        if (input$rule == "ci") decision$weights <- c(w1, w2)

        if (input$es == "theta") {
          es$phi_data$phiA <- Theta2Phi(es$theta_data$thetaA,
                                         Rho = matrix(c(1, input$rhoA, input$rhoA, 1), nrow=2))
          es$phi_data$phiB <- Theta2Phi(es$theta_data$thetaB,
                                         Rho = matrix(c(1, input$rhoB, input$rhoB, 1), nrow=2))
        } else if (input$es == "phi") {
          es$phi_data$phiA <- as.numeric(unlist(es$phi_tab$phiA[1:2, 1:2]))
          es$phi_data$phiB <- as.numeric(unlist(es$phi_tab$phiB[1:2, 1:2]))
        } else if (input$es == "data") {
          es$phi_data$phiA <- as.numeric(unlist(es$s_tab$sA[1:2, 1:2])) / as.numeric(es$s_tab$sA[3,3])
          es$phi_data$phiB <- as.numeric(unlist(es$s_tab$sB[1:2, 1:2])) / as.numeric(es$s_tab$sB[3,3])
        }

        n$n <- switch(input$rule,
          ci  = ComputeSampleSizeComp(phiA=es$phi_data$phiA, phiB=es$phi_data$phiB,
                                      priorA=es$alpha_prior$aA, priorB=es$alpha_prior$aB,
                                       weights=c(w1,w2), nMax=input$nmax,
                                       alpha=input$alpha, beta=1-input$power, one.sided=test$one.sided),
          s1  = ComputeSampleSizeComp(phiA=es$phi_data$phiA, phiB=es$phi_data$phiB,
                                      priorA=es$alpha_prior$aA, priorB=es$alpha_prior$aB,
                                       weights=c(1,0), nMax=input$nmax,
                                       alpha=input$alpha, beta=1-input$power, one.sided=test$one.sided),
          s2  = ComputeSampleSizeComp(phiA=es$phi_data$phiA, phiB=es$phi_data$phiB,
                                      priorA=es$alpha_prior$aA, priorB=es$alpha_prior$aB,
                                       weights=c(0,1), nMax=input$nmax,
                                       alpha=input$alpha, beta=1-input$power, one.sided=test$one.sided),
          any = ComputeSampleSizeAny(phiA=es$phi_data$phiA, phiB=es$phi_data$phiB,
                                     priorA=es$alpha_prior$aA, priorB=es$alpha_prior$aB,
                                      nMax=input$nmax, alpha=input$alpha, beta=1-input$power, one.sided=test$one.sided),
          all = ComputeSampleSizeAll(phiA=es$phi_data$phiA, phiB=es$phi_data$phiB,
                                     priorA=es$alpha_prior$aA, priorB=es$alpha_prior$aB,
                                      nMax=input$nmax, alpha=input$alpha, beta=1-input$power, one.sided=test$one.sided)
        )
        if (is.null(n$n) || is.na(n$n)) stop("Computation returned an invalid result.")

        # Update expected data tables
        for (slot in c("DataA","DataB")) {
          phi <- if (slot=="DataA") es$phi_data$phiA else es$phi_data$phiB
          df  <- data[[slot]]
          df[1:2,1:2] <- matrix(phi * n$n, nrow=2)
          df[3,1:2] <- colSums(df[1:2,1:2]); df[1:2,3] <- rowSums(df[1:2,1:2]); df[3,3] <- sum(df[1:2,1:2])
          data[[slot]] <- df
        }

        post <- ComputePost(sA=n$n*es$phi_data$phiA, sB=n$n*es$phi_data$phiB,
                             aA=es$alpha_prior$aA, aB=es$alpha_prior$aB)
        rv$PostA <- post$PostA; rv$PostB <- post$PostB

      # --- ONE OUTCOME ---
      } else {
        if (input$es == "theta") {
          es$phi_data$phiA_univ <- as.numeric(unlist(es$phi_tab$phiA_univ[1:2,1]))
          es$phi_data$phiB_univ <- as.numeric(unlist(es$phi_tab$phiB_univ[1:2,1]))
        } else if (input$es == "data") {
          tot_a <- as.numeric(es$s_tab$sA_univ[3,1])
          tot_b <- as.numeric(es$s_tab$sB_univ[3,1])
          es$phi_data$phiA_univ <- as.numeric(unlist(es$s_tab$sA_univ[1:2,1])) / tot_a
          es$phi_data$phiB_univ <- as.numeric(unlist(es$s_tab$sB_univ[1:2,1])) / tot_b
        }

        n$n <- ComputeSampleSizeUni(phiA=es$phi_data$phiA_univ, phiB=es$phi_data$phiB_univ,
                                    priorA=es$alpha_prior$aA_univ, priorB=es$alpha_prior$aB_uni,
                                     nMax=input$nmax, alpha=input$alpha, beta=1-input$power,
                                     one.sided=test$one.sided)
        if (is.null(n$n) || is.na(n$n)) stop("Computation returned an invalid result.")

        data$DataA_univ[1:2,1] <- es$phi_data$phiA_univ * n$n
        data$DataA_univ[3,1]   <- n$n
        data$DataB_univ[1:2,1] <- es$phi_data$phiB_univ * n$n
        data$DataB_univ[3,1]   <- n$n

        post <- ComputePost(sA=n$n*es$phi_data$phiA_univ, sB=n$n*es$phi_data$phiB_univ,
                             aA=es$alpha_prior$aA_univ, aB=es$alpha_prior$aB_univ)
        rv$PostA <- post$PostA; rv$PostB <- post$PostB
      }

      # ---- Populate snap (the single update that drives all outputs) ----
      snap$error_msg   <- NULL
      snap$n_outcome   <- input$n_outcome
      snap$rule        <- if (input$n_outcome == "two") input$rule else NULL
      snap$one_sided   <- input$`one.sided`
      snap$one_sided_b <- test$one.sided
      snap$w1          <- w1
      snap$w2          <- w2
      snap$alpha       <- input$alpha
      snap$power       <- input$power
      snap$n           <- n$n
      snap$PostA       <- post$PostA
      snap$PostB       <- post$PostB

      if (input$n_outcome == "two") {
        i <- IndicesTheta(length(es$phi_data$phiA))
        snap$thetaA  <- Phi2Theta(es$phi_data$phiA, i)
        snap$thetaB  <- Phi2Theta(es$phi_data$phiB, i)
        snap$rhoA    <- ComputeRhoMultivariate(es$phi_data$phiA)
        snap$rhoB    <- ComputeRhoMultivariate(es$phi_data$phiB)
        snap$phiA    <- es$phi_data$phiA
        snap$phiB    <- es$phi_data$phiB
        snap$phi_ok  <- (abs(es$phi_tab$phiA[3,3]-1) <= 1e-2 &&
                          abs(es$phi_tab$phiB[3,3]-1) <= 1e-2)
        snap$DataA   <- data$DataA
        snap$DataB   <- data$DataB
      } else {
        i <- IndicesTheta(length(es$phi_data$phiA_univ))
        snap$thetaA     <- Phi2Theta(es$phi_data$phiA_univ, i)
        snap$thetaB     <- Phi2Theta(es$phi_data$phiB_univ, i)
        snap$phiA_univ  <- es$phi_data$phiA_univ
        snap$phiB_univ  <- es$phi_data$phiB_univ
        snap$phi_ok     <- (abs(es$phi_tab$phiA_univ[3,1]-1) <= 1e-2 &&
                             abs(es$phi_tab$phiB_univ[3,1]-1) <= 1e-2)
        snap$DataA_univ <- data$DataA_univ
        snap$DataB_univ <- data$DataB_univ
      }

      # ---- Populate prior snapshot for \"Prior info\" tab ----
      if (input$n_outcome == "two") {
        make_prior_snap_biv <- function(alpha_vec) {
          df <- as.data.frame(matrix(0, nrow = 3, ncol = 3))
          df[1:2, 1:2] <- matrix(alpha_vec, nrow = 2)
          df[3, 1:2]   <- colSums(df[1:2, 1:2])
          df[1:2, 3]   <- rowSums(df[1:2, 1:2])
          df[3, 3]     <- sum(df[1:2, 1:2])
          df
        }
        snap$PriorA <- make_prior_snap_biv(es$alpha_prior$aA)
        snap$PriorB <- make_prior_snap_biv(es$alpha_prior$aB)
      } else {
        make_prior_snap_univ <- function(alpha_vec) {
          data.frame(V1 = c(alpha_vec, sum(alpha_vec)))
        }
        snap$PriorA_univ <- make_prior_snap_univ(es$alpha_prior$aA_univ)
        snap$PriorB_univ <- make_prior_snap_univ(es$alpha_prior$aB_univ)
      }

      snap$ready    <- TRUE   # single trigger – fires all renders
      rv$ss_ready   <- TRUE
      rv$post_ready <- TRUE
      session$sendCustomMessage("compute_done", list())
      cat("SUCCESS: n =", n$n, "\n")

    }, error = function(e) {
      if (inherits(e, "shiny.silent.error")) stop(e)
      msg <- paste0(conditionMessage(e),
        "<br/><small>Check: Alpha/Power in (0,1), Correlations in (-1,1), Probabilities in (0,1).</small>")
      rv$error_msg   <- msg
      snap$error_msg <- msg
      snap$ready <- isolate(snap$ready)
      session$sendCustomMessage("compute_done", list())
      cat("ERROR:", conditionMessage(e), "\n")
    })
  })

  # ===== SAMPLE SIZE OUTPUT =====
  output$n <- renderUI({
    # Depend only on snap so nothing updates until Compute is pressed
    if (!is.null(snap$error_msg)) return(show_error(snap$error_msg))
    if (!snap$ready) return(helpText("Set parameters and click \u2018Compute sample size\u2019."))

    if (snap$n_outcome == "two") {
      if (!snap$phi_ok)
        return(helpText("Joint response probabilities must sum to 1."))

      tA <- snap$thetaA; tB <- snap$thetaB
      rA <- snap$rhoA;   rB <- snap$rhoB

      n_str <- sprintf("<strong>Required sample size: n&nbsp;=&nbsp;%d per group</strong>
                        (%.0f%% Type&nbsp;I error, %.0f%% power).",
                       round(snap$n), snap$alpha*100, snap$power*100)
      body <- paste(
        sprintf("&theta;<sub>A</sub> = (%.2f, %.2f), &rho;<sub>A</sub> = %.2f", tA[1], tA[2], rA[2,1]),
        sprintf("&theta;<sub>B</sub> = (%.2f, %.2f), &rho;<sub>B</sub> = %.2f", tB[1], tB[2], rB[2,1]),
        sprintf("&delta; = (%.2f, %.2f)", tA[1]-tB[1], tA[2]-tB[2]),
        sep="<br/>"
      )
      if (!is.null(snap$rule) && snap$rule == "ci")
        body <- paste(body,
          sprintf("Weighted difference: %.2f (w<sub>1</sub>=%.2f, w<sub>2</sub>=%.2f)",
                   snap$w1*(tA[1]-tB[1])+snap$w2*(tA[2]-tB[2]), snap$w1, snap$w2),
          sep="<br/>")
      if (!is.null(snap$rule) && snap$rule %in% c("any"))
        body <- paste(body,
          "<small><em>Bonferroni correction applied for multiple testing.</em></small>", sep="<br/>")

      tagList(div(class="hero-result", HTML(n_str)), helpText(HTML(body)))

    } else {
      tA <- snap$thetaA; tB <- snap$thetaB
      n_str <- sprintf("<strong>Required sample size: n&nbsp;=&nbsp;%d per group</strong>
                        (%.0f%% Type&nbsp;I error, %.0f%% power).",
                       round(snap$n), snap$alpha*100, snap$power*100)
      body <- paste(
        sprintf("&theta;<sub>A</sub> = %.2f, &theta;<sub>B</sub> = %.2f", tA[1], tB[1]),
        sprintf("&delta; = %.2f", tA[1]-tB[1]),
        sep="<br/>")
      tagList(div(class="hero-result", HTML(n_str)), helpText(HTML(body)))
    }
  })

  # ===== PRIOR INFO TAB =====
  make_prior_out_tbl <- function(out_id, snap_slot, rh, ch) {
    output[[out_id]] <- renderRHandsontable({
      df <- snap[[snap_slot]]
      req(!is.null(df))
      # Width = rowHeaderWidth(50) + 3 cols × 65px = 245px
      rhandsontable(df, rowHeaders=rh, colHeaders=ch, width=245, stretchH="none") %>%
        hot_table(rowHeaderWidth=50) %>%
        hot_cols(format="0.00", halign="htCenter", colWidths=65) %>%
        hot_rows(rowHeights=28) %>%
        hot_col(seq_along(ch), readOnly=TRUE) %>%
        hot_row(seq_len(nrow(df)), readOnly=TRUE)
    })
  }
  make_prior_out_tbl("hot_priorA", "PriorA", c("p2=1","p2=0","Tot"), c("p1=1","p1=0","Tot"))
  make_prior_out_tbl("hot_priorB", "PriorB", c("p2=1","p2=0","Tot"), c("p1=1","p1=0","Tot"))
  
  output$prior_info_output <- renderUI({
    if (!snap$ready) return(helpText("Run a computation first to see prior summary."))
    tbl_wrap <- function(label, tbl_out) {
      div(style="display:inline-block; vertical-align:top;",
        h6(label, style="text-align:center; margin-bottom:6px;"),
        tbl_out
      )
    }
    if (snap$n_outcome == "two") {
      div(style="display:flex; gap:32px; flex-wrap:wrap;",
        tbl_wrap("Group A", rHandsontableOutput("hot_priorA")),
        tbl_wrap("Group B", rHandsontableOutput("hot_priorB"))
      )
    } else {
      div(style="display:flex; gap:32px; flex-wrap:wrap;",
        tbl_wrap("Group A", rHandsontableOutput("hot_priorA_univ")),
        tbl_wrap("Group B", rHandsontableOutput("hot_priorB_univ"))
      )
    }
  }) 
    
    output$hot_priorA_univ <- renderRHandsontable({
      req(!is.null(snap$PriorA_univ))
      rhandsontable(snap$PriorA_univ, rowHeaders=c("Succ","Fail","Tot"), colHeaders="α",
                    width=115, stretchH="none") %>%
        hot_table(rowHeaderWidth=50) %>%
        hot_cols(format="0.00", halign="htCenter", colWidths=65) %>%
        hot_rows(rowHeights=28) %>%
        hot_col(1, readOnly=TRUE) %>% hot_row(1:3, readOnly=TRUE)
    })
    output$hot_priorB_univ <- renderRHandsontable({
      req(!is.null(snap$PriorB_univ))
      rhandsontable(snap$PriorB_univ, rowHeaders=c("Succ","Fail","Tot"), colHeaders="α",
                    width=115, stretchH="none") %>%
        hot_table(rowHeaderWidth=50) %>%
        hot_cols(format="0.00", halign="htCenter", colWidths=65) %>%
        hot_rows(rowHeights=28) %>%
        hot_col(1, readOnly=TRUE) %>% hot_row(1:3, readOnly=TRUE)
    })
  
  # ===== DATA OUTPUT TAB =====
  # Read-only handsontable outputs
  # Data output tables read from snap (frozen at compute time)
  make_data_out_tbl <- function(out_id, snap_slot, rh, ch) {
    output[[out_id]] <- renderRHandsontable({
      df <- snap[[snap_slot]]
      req(!is.null(df))
      # Width = rowHeaderWidth(50) + 3 cols × 65px = 245px
      rhandsontable(df, rowHeaders=rh, colHeaders=ch, width=245, stretchH="none") %>%
        hot_table(rowHeaderWidth=50) %>%
        hot_cols(format="0.00", halign="htCenter", colWidths=65) %>%
        hot_rows(rowHeights=28) %>%
        hot_col(seq_along(ch), readOnly=TRUE) %>%
        hot_row(seq_len(nrow(df)), readOnly=TRUE)
    })
  }
  make_data_out_tbl("hot_dataA", "DataA", c("p2=1","p2=0","Tot"), c("p1=1","p1=0","Tot"))
  make_data_out_tbl("hot_dataB", "DataB", c("p2=1","p2=0","Tot"), c("p1=1","p1=0","Tot"))

  output$hot_dataA_univ <- renderRHandsontable({
    req(!is.null(snap$DataA_univ))
    rhandsontable(snap$DataA_univ, rowHeaders=c("Succ","Fail","Tot"), colHeaders="n",
                  width=115, stretchH="none") %>%
      hot_table(rowHeaderWidth=50) %>%
      hot_cols(format="0", halign="htCenter", colWidths=65) %>%
      hot_rows(rowHeights=28) %>%
      hot_col(1, readOnly=TRUE) %>% hot_row(1:3, readOnly=TRUE)
  })
  output$hot_dataB_univ <- renderRHandsontable({
    req(!is.null(snap$DataB_univ))
    rhandsontable(snap$DataB_univ, rowHeaders=c("Succ","Fail","Tot"), colHeaders="n",
                  width=115, stretchH="none") %>%
      hot_table(rowHeaderWidth=50) %>%
      hot_cols(format="0", halign="htCenter", colWidths=65) %>%
      hot_rows(rowHeights=28) %>%
      hot_col(1, readOnly=TRUE) %>% hot_row(1:3, readOnly=TRUE)
  })
  
  output$data_output <- renderUI({
    if (!snap$ready) return(helpText("Run a computation first to see expected data."))
    tbl_wrap <- function(label, tbl_out) {
      div(style="display:inline-block; vertical-align:top;",
        h6(label, style="text-align:center; margin-bottom:6px;"),
        tbl_out
      )
    }
    if (snap$n_outcome == "two") {
      div(style="display:flex; gap:32px; flex-wrap:wrap;",
        tbl_wrap("Group A", rHandsontableOutput("hot_dataA")),
        tbl_wrap("Group B", rHandsontableOutput("hot_dataB"))
      )
    } else {
      div(style="display:flex; gap:32px; flex-wrap:wrap;",
        tbl_wrap("Group A", rHandsontableOutput("hot_dataA_univ")),
        tbl_wrap("Group B", rHandsontableOutput("hot_dataB_univ"))
      )
    }
  })

  # ===== DECISION TEXT + PLOT =====
  output$decision <- renderUI({
    if (!snap$ready) return(helpText("Click \u2018Compute sample size\u2019 to see the decision rule."))
    test_lbl <- c(os="one-sided", ts="two-sided")[snap$one_sided]

    if (snap$n_outcome == "two") {
      req(!is.null(snap$rule))
      rule_lbl <- c(s1="Primary outcome 1", s2="Primary outcome 2",
                    all="All", any="Any", ci="Compensatory")[snap$rule]
      str_rule <- if (snap$rule == "ci")
        sprintf("A %s test with the <strong>Compensatory</strong> rule (w<sub>1</sub>=%.2f, w<sub>2</sub>=%.2f).",
                test_lbl, snap$w1, snap$w2)
      else
        sprintf("A %s test with the <strong>%s</strong> rule.", test_lbl, rule_lbl)
      str_space <- if (snap$one_sided=="os") "Shaded area = superiority space:"
                   else "Shaded areas = superiority and inferiority spaces:"
      withMathJax(helpText(HTML(paste(str_rule, str_space, sep="<br/>"))))
    } else {
      str_space <- if (snap$one_sided=="os") "Shaded area = superiority space (right-sided test):"
                   else "Shaded areas = two-sided decision spaces:"
      helpText(str_space)
    }
  })

  output$plot_decision <- renderPlot({
    if (!snap$ready) return(NULL)
    apply_plot_theme(isTRUE(input$dark_mode))

    if (snap$n_outcome == "two") {
      req(!is.null(snap$rule))
      PlotDecisionSpace(rule=snap$rule,
                        test=if(snap$one_sided=="os") "superiority" else "two.sided",
                        w1.i=snap$w1, w2.i=snap$w2)
    } else {
      if (snap$one_sided=="os") {
        plot(NULL, xlim=c(-1,1), ylim=c(0,1), las=1, xaxs="i", yaxs="i",
             xlab=expression("Group difference "~delta~"(A-B)"), ylab="Probability")
        rect(0, par("usr")[3], par("usr")[2], par("usr")[4], density=10)
      } else {
        layout(matrix(1:2, nrow=1))
        for (side in c("Superiority","Inferiority")) {
          plot(NULL, xlim=c(-1,1), ylim=c(0,1), las=1, xaxs="i", yaxs="i", main=side,
               xlab=expression("Group difference "~delta~"(A-B)"), ylab="Probability")
          if (side=="Superiority") rect(0, par("usr")[3], par("usr")[2], par("usr")[4], density=10)
          else                     rect(par("usr")[1], par("usr")[3], 0, par("usr")[4], density=10)
        }
      }
    }
  }, height=280)

  output$render_plot_decision <- renderUI({
    if (!snap$ready) return(NULL)
    max_w <- if (snap$one_sided=="os") "360px" else "680px"
    div(class="plot-scroll-wrap",
      div(style=paste0("max-width:", max_w, "; width:100%;"),
        plotOutput("plot_decision", width="100%", height="280px")
      )
    )
  })

  # ===== POSTERIOR PLOTS =====
  output$plot_posttheta <- renderPlot({
    if (!snap$ready || is.null(snap$PostA)) return(NULL)
    apply_plot_theme(isTRUE(input$dark_mode))
    tryCatch({
      rule_val <- if (snap$n_outcome=="two" && !is.null(snap$rule)) snap$rule else "ci"
      PlotPost(PostA=snap$PostA, PostB=snap$PostB, diff=FALSE, rule=rule_val,
               w1.i=snap$w1, w2.i=snap$w2, w1.e=snap$w1, w2.e=snap$w2)
    }, error=function(e) {
      plot(1, type="n", axes=FALSE, xlab="", ylab="")
      text(1, 1, paste("Plot error:", e$message), col="red", cex=0.9)
    })
  }, height=380)
  
  output$plot_postdelta <- renderPlot({
    if (!snap$ready || is.null(snap$PostA)) return(NULL)
    apply_plot_theme(isTRUE(input$dark_mode))
    tryCatch({
      rule_val <- if (snap$n_outcome=="two" && !is.null(snap$rule)) snap$rule else "ci"
      PlotPost(PostA=snap$PostA, PostB=snap$PostB, diff=TRUE, rule=rule_val,
               w1.i=snap$w1, w2.i=snap$w2, w1.e=snap$w1, w2.e=snap$w2)
    }, error=function(e) {
      plot(1, type="n", axes=FALSE, xlab="", ylab="")
      text(1, 1, paste("Plot error:", e$message), col="red", cex=0.9)
    })
  }, height=340)

  output$render_plot_delta <- renderUI({
    if (!snap$ready) return(NULL)
    max_w <- if (snap$one_sided=="ts") "640px" else "360px"
    lbl   <- if (snap$one_sided=="ts")
      "Posterior density of &delta; (A &minus; B) &mdash; superiority and inferiority:"
    else
      "Posterior density of &delta; (A &minus; B) &mdash; right-sided (superiority) test:"
    tagList(
      HTML(lbl),
      div(class="plot-scroll-wrap",
        div(style=paste0("max-width:", max_w, "; width:100%;"),
          plotOutput("plot_postdelta", width="100%", height="340px")
        )
      )
    )
  })

  # ===== POWER CURVES =====
  output$plot_power <- renderPlot({
    if (!snap$ready) return(NULL)
    apply_plot_theme(isTRUE(input$dark_mode))

    if (snap$n_outcome == "two") {
      req(!is.null(snap$rule))
      if (!snap$phi_ok) return(NULL)
      trt <- if (is.null(input$plot_power_curve)) "trtA" else input$plot_power_curve
      PlotPower(phiA=snap$phiA, phiB=snap$phiB, priorA = es$alpha_prior$aA, priorB = es$alpha_prior$aB, n=snap$n, rule=snap$rule,
                w1.i=snap$w1, w2.i=snap$w2, alpha=snap$alpha, pwr=snap$power,
                one.sided=snap$one_sided_b, trt=trt)

    } else {
      req(!is.null(snap$phiA_univ), !is.null(snap$phiB_univ))
      if (!snap$phi_ok) return(NULL)

      theta_seq <- seq(0.01, 0.99, 0.01)
      phiA_cur  <- snap$phiA_univ
      phiB_cur  <- snap$phiB_univ

      pwrA <- sapply(theta_seq, function(th) {
        tryCatch(ComputePowerUni(c(th, 1-th), phiB_cur, priorA = es$alpha_prior$aA_univ, priorB = es$alpha_prior$aB_univ, n=snap$n,
                                  alpha=snap$alpha, one.sided=snap$one_sided_b),
                 error=function(e) NA_real_)
      })
      pwrB <- sapply(theta_seq, function(th) {
        tryCatch(ComputePowerUni(phiA_cur, c(th, 1-th), priorA = es$alpha_prior$aA_univ, priorB = es$alpha_prior$aB_univ, n=snap$n,
                                  alpha=snap$alpha, one.sided=snap$one_sided_b),
                 error=function(e) NA_real_)
      })

      layout(matrix(1:2, nrow=1))

      plot(NULL, xlim=c(0,1), ylim=c(0,1), las=1, xaxs="i", yaxs="i",
           xlab=expression("Success probability "~theta[A]), ylab="Power")
      lines(theta_seq, pwrA, lwd=2, col=CLR_A)
      abline(h=snap$power, lty=2, col=CLR_B, lwd=1.5)
      abline(v=phiA_cur[1], lty=3, col="#888", lwd=1)
      legend("topleft",
             legend=c("Power curve", "Target power", expression(theta[A]~"(current)")),
             lty=c(1,2,3), lwd=c(2,1.5,1), col=c(CLR_A,CLR_B,"#888"),
             bty="n", cex=0.8)

      plot(NULL, xlim=c(0,1), ylim=c(0,1), las=1, xaxs="i", yaxs="i",
           xlab=expression("Success probability "~theta[B]), ylab="Power")
      lines(theta_seq, pwrB, lwd=2, col=CLR_B)
      abline(h=snap$power, lty=2, col=CLR_B, lwd=1.5)
      abline(v=phiB_cur[1], lty=3, col="#888", lwd=1)
      legend("topright",
             legend=c("Power curve", "Target power", expression(theta[B]~"(current)")),
             lty=c(1,2,3), lwd=c(2,1.5,1), col=c(CLR_B,CLR_B,"#888"),
             bty="n", cex=0.8)
    }
  }, height=300)

  output$render_plot_power <- renderUI({
    if (!snap$ready) return(helpText("Run a computation first to see power curves."))
    if (snap$n_outcome == "two") {
      tagList(
        radioButtons("plot_power_curve",
          label = list("Show curve for",
                       actionLink("plot_power_info", label=NULL, icon=icon("info-circle"))),
          choices=c("Group A"="trtA","Group B"="trtB"), selected="trtA", inline=TRUE),
        helpText("Power as outcome 1 (left), outcome 2 (middle), or correlation (right) changes."),
        div(class="plot-scroll-wrap",
          div(style="max-width:900px; width:100%;",
            plotOutput("plot_power", width="100%", height="300px")
          )
        )
      )
    } else {
      tagList(
        helpText("Power as the success probability of group A (left) or B (right) changes."),
        div(class="plot-scroll-wrap",
          div(style="max-width:640px; width:100%;",
            plotOutput("plot_power", width="100%", height="300px")
          )
        )
      )
    }
  })

}
