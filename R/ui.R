ui <- bslib::page_sidebar(
  theme = bslib::bs_theme(
    version      = 5,
    bootswatch   = "flatly",
    primary      = "#2c7bb6",
    "sidebar-bg" = "#f8f9fa",
    "sidebar-width" = "315px"
  ),
  
  tags$head(
    tags$style(HTML("
      /* ===================== DESIGN TOKENS ===================== */
      :root {
        --primary-color: #2c7bb6;
        --primary-hover: #1e5a8a;
        --bg-body: #ffffff;
        --bg-card: #ffffff;
        --bg-sidebar: #f8f9fa;
        --text-main: #1a1a2e;
        --text-muted: #64748b;
        --border-color: #e2e8f0;
        --hero-bg: #e1effe;
        --hero-text: #0d2d52;
      }

      /* ===================== DARK MODE – custom tokens + Bootstrap 5 overrides ===================== */
      body.dark-mode {
        --bg-body:     #0f172a;
        --bg-card:     #1e293b;
        --bg-sidebar:  #131c2e;
        --text-main:   #f1f5f9;
        --text-muted:  #94a3b8;
        --border-color:#334155;
        --hero-bg:     #1e3a8a;
        --hero-text:   #ffffff;

        /* Bootstrap 5 CSS custom properties – prevent dark-on-dark */
        --bs-body-bg:                      #0f172a;
        --bs-body-color:                   #f1f5f9;
        --bs-secondary-bg:                 #1e293b;
        --bs-tertiary-bg:                  #131c2e;
        --bs-emphasis-color:               #f8fafc;
        --bs-border-color:                 #334155;
        --bs-border-color-translucent:     rgba(51,65,85,0.5);
        --bs-card-bg:                      #1e293b;
        --bs-card-border-color:            #334155;
        --bs-card-cap-bg:                  #131c2e;
        --bs-nav-tabs-border-color:        #334155;
        --bs-nav-tabs-link-hover-border-color: #334155 #334155 #1e293b;
        --bs-nav-tabs-link-active-color:   #f1f5f9;
        --bs-nav-tabs-link-active-bg:      #1e293b;
        --bs-nav-tabs-link-active-border-color: #334155 #334155 #1e293b;
        --bs-nav-link-color:               #94a3b8;
        --bs-nav-link-hover-color:         #f1f5f9;
        --bs-navbar-color:                 #f1f5f9;
        --bs-form-control-bg:              #1e293b;
        --bs-form-control-color:           #f1f5f9;
        --bs-input-bg:                     #1e293b;
        --bs-input-color:                  #f1f5f9;
        --bs-input-border-color:           #334155;
        --bs-dropdown-bg:                  #1e293b;
        --bs-dropdown-border-color:        #334155;
        --bs-dropdown-color:               #f1f5f9;
        --bs-dropdown-link-color:          #f1f5f9;
        --bs-dropdown-link-hover-bg:       #131c2e;
        --bs-modal-bg:                     #1e293b;
        --bs-modal-color:                  #f1f5f9;
        --bs-modal-border-color:           #334155;
        --bs-modal-header-border-color:    #334155;
        --bs-modal-footer-border-color:    #334155;
        color-scheme: dark;
      }

      /* --- Body & background --- */
      body {
        background-color: var(--bg-body) !important;
        color: var(--text-main);
        font-size: 14px !important;
      }

      /* --- Sidebar --- */
      .sidebar { background-color: var(--bg-sidebar) !important; font-size: 14px !important; }
      body.dark-mode .bslib-sidebar-layout > .sidebar {
        background-color: var(--bg-sidebar) !important;
        border-color: var(--border-color) !important;
      }

      /* --- Navbar / page title bar --- */
      body.dark-mode .navbar,
      body.dark-mode .bslib-page-title,
      body.dark-mode header.bslib-page-title {
        background-color: var(--bg-sidebar) !important;
        color: var(--text-main) !important;
        border-color: var(--border-color) !important;
      }
      body.dark-mode .navbar-brand,
      body.dark-mode .navbar-text { color: var(--text-main) !important; }

      /* --- Cards --- */
      .card { background-color: var(--bg-card); border: 1px solid var(--border-color); }
      .card-header { background-color: var(--bg-sidebar); color: var(--text-main); font-weight: 600; border-bottom: 1px solid var(--border-color); }
      body.dark-mode .card,
      body.dark-mode .card-body { background-color: var(--bg-card) !important; color: var(--text-main) !important; }
      body.dark-mode .card-header { background-color: var(--bg-sidebar) !important; color: var(--text-main) !important; border-color: var(--border-color) !important; }

      /* --- Nav tabs --- */
      body.dark-mode .nav-tabs { border-color: var(--border-color) !important; }
      body.dark-mode .nav-tabs .nav-link { color: var(--text-muted) !important; }
      body.dark-mode .nav-tabs .nav-link.active,
      body.dark-mode .nav-tabs .nav-link:hover {
        background-color: var(--bg-card) !important;
        color: var(--text-main) !important;
        border-color: var(--border-color) var(--border-color) var(--bg-card) !important;
      }
      body.dark-mode .tab-content { background-color: var(--bg-card) !important; color: var(--text-main) !important; }

      /* --- Form controls --- */
      body.dark-mode .form-control,
      body.dark-mode .form-select {
        background-color: var(--bg-card) !important;
        color: var(--text-main) !important;
        border-color: var(--border-color) !important;
      }
      body.dark-mode .form-control:focus,
      body.dark-mode .form-select:focus { box-shadow: 0 0 0 0.2rem rgba(44,123,182,0.35); }
      body.dark-mode .form-check-input {
        background-color: var(--bg-card) !important;
        border-color: var(--border-color) !important;
      }
      body.dark-mode .form-check-input:checked { background-color: var(--primary-color) !important; }

      /* --- Labels, text --- */
      body.dark-mode label,
      body.dark-mode .form-label,
      body.dark-mode .control-label,
      body.dark-mode .form-check-label,
      body.dark-mode .shiny-input-container .control-label { color: var(--text-main) !important; }
      body.dark-mode p, body.dark-mode span, body.dark-mode div { color: inherit; }

      /* --- Accordion --- */
      .accordion-item { background-color: transparent; border: none; border-bottom: 1px solid var(--border-color); }
      .accordion-button { background-color: transparent; color: var(--text-main); }
      .accordion-button:not(.collapsed) { background-color: rgba(44, 123, 182, 0.1); color: var(--primary-color); }
      body.dark-mode .accordion-item { border-color: var(--border-color) !important; }
      body.dark-mode .accordion-button { background-color: transparent !important; color: var(--text-main) !important; }
      body.dark-mode .accordion-button:not(.collapsed) { background-color: rgba(44,123,182,0.15) !important; color: var(--primary-color) !important; }
      body.dark-mode .accordion-button::after { filter: invert(0.7) brightness(1.5); }
      body.dark-mode .accordion-body { background-color: transparent; color: var(--text-main); }

      /* --- Modal --- */
      body.dark-mode .modal-content {
        background-color: var(--bg-card) !important;
        color: var(--text-main) !important;
        border-color: var(--border-color) !important;
      }
      body.dark-mode .modal-header,
      body.dark-mode .modal-footer { border-color: var(--border-color) !important; }
      body.dark-mode .modal-title { color: var(--text-main) !important; }
      body.dark-mode .btn-close { filter: invert(0.7) brightness(1.5); }

      /* --- helpText / shiny outputs --- */
      body.dark-mode .shiny-text-output,
      body.dark-mode .help-block { color: var(--text-muted) !important; }

      /* --- Standardized font sizes --- */
      .accordion-button, .accordion-body, .form-control, .form-select,
      label, .shiny-text-output, .nav-link { font-size: 14px !important; }
      small, .help-block, .info-text { font-size: 12px !important; color: var(--text-muted); }

      /* ===================== HERO / RESULT BOX ===================== */
      .hero-result {
        background: var(--hero-bg);
        color: var(--hero-text);
        padding: 18px 24px;
        border-radius: 10px;
        border-left: 5px solid var(--primary-color);
        margin-bottom: 16px;
        box-shadow: 0 3px 6px -1px rgba(0,0,0,0.1);
        font-size: 15px;
      }
      .hero-result h2 { margin: 0; font-weight: 800; font-size: 22px; }
      .hero-result p  { margin: 6px 0 0 0; opacity: 0.9; font-size: 14px; }

      /* ===================== HANDSONTABLE – consistent, no scrollbars ===================== */
      .handsontable { font-size: 13px !important; }
      /* height+box-sizing must match rowHeights=28 set in R */
      .htCore td, .htCore th {
        height: 28px !important;
        line-height: 18px !important;
        box-sizing: border-box !important;
        vertical-align: middle !important;
        background-color: var(--bg-card) !important;
        color: var(--text-main) !important;
        border-color: var(--border-color) !important;
        padding: 5px 6px !important;
      }
      .htCore th { background-color: var(--bg-sidebar) !important; font-weight: 600; }
      /* rhandsontable sets inline height/overflow on .wtHolder which (a) clips the bottom
         row and (b) leaves an invisible block that intercepts clicks on elements below.
         CSS !important beats inline styles, so these two rules fix both issues reliably
         without any JS timing tricks. */
      .rhandsontable .wtHolder,
      .rhandsontable .wtHider {
        height: auto !important;
        overflow: visible !important;
      }

      /* ===================== PRIOR SUMMARY TABLE ===================== */
      .prior-summary-table {
        width: auto;
        min-width: 160px;
        border-collapse: collapse;
        font-size: 13px;
        margin: 6px 0 10px 0;
      }
      .prior-summary-table th,
      .prior-summary-table td {
        border: 1px solid var(--border-color);
        padding: 5px 10px;
        text-align: center;
        background-color: var(--bg-card);
        color: var(--text-main);
      }
      .prior-summary-table th {
        background-color: var(--bg-sidebar);
        font-weight: 600;
        font-size: 12px;
        color: var(--text-muted);
        text-transform: uppercase;
        letter-spacing: 0.04em;
      }
      .prior-summary-table td:first-child { font-weight: 600; text-align: left; padding-left: 8px; }

      /* ===================== RESPONSIVE PLOTS ===================== */
      /* Prevent cards from choking heights; scale seamlessly across aspect ratios */
      .shiny-plot-output { max-width: 100%; display: block; }
      .shiny-plot-output img { max-width: 100% !important; height: auto !important; display: block; }
      /* Scrollable plot wrappers only show scrollbar when needed */
      .plot-scroll-wrap { overflow-x: auto; overflow-y: hidden; width: 100%; padding-bottom: 5px; }

      /* ===================== FLEXIBLE CARD HEIGHTS ===================== */
      .bslib-card { min-height: 400px; height: auto !important; }
      /* Allow tab content to scroll naturally without clipping tables/plots */
      .tab-content > .tab-pane { overflow: visible; padding-bottom: 12px; }

      /* ===================== COMPUTE BUTTON – loading state ===================== */
      #compute.computing {
        opacity: 0.75;
        pointer-events: none;
        position: relative;
      }
      #compute.computing::after {
        content: '';
        display: inline-block;
        width: 14px; height: 14px;
        margin-left: 8px;
        border: 2px solid rgba(255,255,255,0.5);
        border-top-color: #fff;
        border-radius: 50%;
        animation: btn-spin 0.7s linear infinite;
        vertical-align: middle;
      }
      @keyframes btn-spin { to { transform: rotate(360deg); } }

      /* ===================== DARK TOGGLE ===================== */
      #dark_toggle {
        background: none; border: 1px solid var(--border-color); border-radius: 8px;
        cursor: pointer; font-size: 18px; padding: 4px 10px; color: var(--text-muted); transition: 0.2s;
      }
      #dark_toggle:hover { border-color: var(--primary-color); color: var(--primary-color); }
      body.dark-mode #dark_toggle { color: #fbbf24; }
    ")),
    tags$script(HTML("
      // ---- Dark mode toggle ----
      $(document).on('click', '#dark_toggle', function() {
        $('body').toggleClass('dark-mode');
        var isDark = $('body').hasClass('dark-mode');
        $(this).html(isDark ? '\u2600\ufe0f' : '\uD83C\uDF19');
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('dark_mode', isDark, {priority: 'event'});
        }
        window.dispatchEvent(new Event('resize'));
        setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 250);
      });

      // ---- Compute button: show spinner while busy ----
      $(document).on('click', '#compute', function() {
        var $btn = $(this);
        var orig = $btn.html();
        $btn.data('orig-label', orig)
            .html('<i class=\"fa fa-calculator\" role=\"presentation\" aria-label=\"calculator icon\"></i> Computing\u2026')
            .addClass('computing')
            .prop('disabled', true);
      });
      Shiny.addCustomMessageHandler('compute_done', function(msg) {
        var $btn = $('#compute');
        $btn.html($btn.data('orig-label') ||
                  '<i class=\"fa fa-calculator\" role=\"presentation\"></i> Compute Sample Size')
            .removeClass('computing')
            .prop('disabled', false);
      });

      $(document).on('shiny:inputchanged', function(event) {
        if (event.name === 'es' || event.name === 'n_outcome') {
          setTimeout(function() {
            window.dispatchEvent(new Event('resize'));
          }, 100);
        }
      });

      $(document).on('shiny:value', function() {
        var sidebarEl = document.querySelector('.bslib-sidebar-layout > .sidebar');
        var savedSidebar = sidebarEl ? sidebarEl.scrollTop : 0;
        var savedWindow  = window.scrollY || window.pageYOffset || 0;
        setTimeout(function() {
          if (sidebarEl) sidebarEl.scrollTop = savedSidebar;
          window.scrollTo({ top: savedWindow, behavior: 'instant' });
        }, 50);
      });
    ")),
    tags$script(
      defer = NA,
      src = "https://cloud.umami.is/script.js",
      `data-website-id` = "303970fa-4ce3-4e5e-98b9-a2cb82a5647d",
      `data-auto-track` = "true"
    )
  ),
  shinyjs::useShinyjs(),
  
  title = div(
    style = "display:flex; justify-content:space-between; align-items:center; width:100%;",
    div("bmco-pwr: Bayesian analysis with Multiple Categorical Outcomes - Power Analysis", style = "font-weight:800; letter-spacing:-0.5px;"),
    div(
      style = "display:flex; align-items:center; gap:12px;",
      tags$button(id = "dark_toggle", "🌙", title = "Toggle Theme"),
      actionLink("app_info", label=NULL, icon=icon("circle-info"), style="font-size:20px; color:var(--text-muted);"),
      actionLink("app_help", label=NULL, icon=icon("circle-question"), style="font-size:20px; color:var(--text-muted);")
    )
  ),
  
  sidebar = bslib::sidebar(
    width = 315,
    withMathJax(),
    bslib::accordion(
      open     = c("Outcomes", "Effect size", "Prior", "Decision rule", "Criteria"),
      multiple = TRUE,
      
      bslib::accordion_panel("Outcomes",
                             radioButtons("n_outcome", label = NULL,
                                          choices  = c("One binary outcome" = "one", "Two binary outcomes" = "two"),
                                          selected = "two")
      ),
      
      bslib::accordion_panel("Effect size",
                             uiOutput("input_es"),
                             conditionalPanel("input.es == 'theta' && input.n_outcome == 'two'",
                                              h6("Group A"),
                                              fluidRow(column(6, rhandsontable::rHandsontableOutput("hot_thetaA1")), column(6, rhandsontable::rHandsontableOutput("hot_thetaA2"))),
                                              h6("Group B"),
                                              fluidRow(column(6, rhandsontable::rHandsontableOutput("hot_thetaB1")), column(6, rhandsontable::rHandsontableOutput("hot_thetaB2"))),
                                              h6("Correlations"),
                                              fluidRow(
                                                column(6, shinyWidgets::autonumericInput("rhoA", "Group A", min=-1, max=1, value=0)),
                                                column(6, shinyWidgets::autonumericInput("rhoB", "Group B", min=-1, max=1, value=0))
                                              )
                             ),
                             conditionalPanel("input.es == 'phi' && input.n_outcome == 'two'",
                                              h6("Group A"), rhandsontable::rHandsontableOutput("hot_phiA_biv"), br(),
                                              h6("Group B"), rhandsontable::rHandsontableOutput("hot_phiB_biv")
                             ),
                             conditionalPanel("input.es == 'data' && input.n_outcome == 'two'",
                                              h6("Group A"), rhandsontable::rHandsontableOutput("hot_sA"), br(),
                                              h6("Group B"), rhandsontable::rHandsontableOutput("hot_sB")
                             ),
                             conditionalPanel("input.es == 'theta' && input.n_outcome == 'one'",
                                              h6("Group A"), rhandsontable::rHandsontableOutput("hot_phiA_univ"), br(),
                                              h6("Group B"), rhandsontable::rHandsontableOutput("hot_phiB_univ")
                             ),
                             conditionalPanel("input.es == 'data' && input.n_outcome == 'one'",
                                              h6("Group A"), rhandsontable::rHandsontableOutput("hot_sA_univ"), br(),
                                              h6("Group B"), rhandsontable::rHandsontableOutput("hot_sB_univ")
                             )
      ),
      
      bslib::accordion_panel("Prior",
                             radioButtons("prior", label = NULL,
                                          choiceNames = list("Jeffreys' prior (default)", "Manual specification"),
                                          choiceValues = c("jeffreys", "manual"), selected = "jeffreys"
                             ),
                             uiOutput("prior_tables_ui")
      ),
      
      bslib::accordion_panel("Decision rule", uiOutput("input_rule")),
      
      bslib::accordion_panel("Criteria",
                             fluidRow(
                               column(6, shinyWidgets::autonumericInput("alpha", "Alpha (\u03b1)", min=0, max=1, value=0.05)),
                               column(6, shinyWidgets::autonumericInput("power", "Power (1-\u03b2)", min=0, max=1, value=0.80))
                             ),
                             shinyWidgets::autonumericInput("nmax", "Max N per group", min=1, value=1000, decimalPlaces=0)
      )
    ),
    br(),
    actionButton("compute", "Compute Sample Size", class="btn btn-primary w-100", icon=icon("calculator"))
  ),
  
  bslib::layout_column_wrap(
    width = 1,
    bslib::navset_card_tab(
      id = "results_tabs", title = "Analysis Results",
      bslib::nav_panel("Sample size",    div(style="padding:15px;", uiOutput("n"))),
      bslib::nav_panel("Prior info",     div(style="padding:15px;", uiOutput("prior_info_output"))),
      bslib::nav_panel("Expected data",  div(style="padding:15px;", uiOutput("data_output"))),
      bslib::nav_panel("Decision rule",  div(style="padding:15px;", uiOutput("render_plot_decision")))
    ),
    bslib::navset_card_tab(
      id = "viz_tabs", title = "Visualizations",
      bslib::nav_panel("Posterior \u03b8",
                       div(class="plot-scroll-wrap",
                           div(style="max-width:400px; width:100%;",
                               plotOutput("plot_posttheta", width="100%", height="380px")
                           )
                       )
      ),
      bslib::nav_panel("Posterior \u03b4", uiOutput("render_plot_delta")),
      bslib::nav_panel("Power curves", uiOutput("render_plot_power"))
    )
  )
)