
dynamic_simulationUI_ODEs <- function() {
  tagList(
    useShinyjs(),
    titlePanel("♻️ Changing Environment ODEs"),
    fluidRow(
      column(4,
             fluidRow(
               column(6,
                      selectizeInput("new_expr_ODEs", tags$span("Biogeochemical variables", style = "font-weight: bold; font-size: 18px;"), 
                                     choices = vapply(variable_list_ODEs, function(x) x$value, character(1)),
                                     options = list(options = variable_list_ODEs, render = I("{option: function(item, escape) {
                           return '<div title=\"' + item.tooltip + '\">' + escape(item.label) + '</div>';}}"))
                      )
               ),
               column(6,
                      selectizeInput("alt_expr_ODEs", tags$span("Environmental functions", style = "font-weight: bold; font-size: 18px;"),
                                     choices = vapply(expr_list_ODEs, function(x) x$value, character(1)),
                                     options = list(options = expr_list_ODEs, render = I("{option: function(item, escape) {
                           return '<div title=\"' + item.tooltip + '\">' + escape(item.label) + '</div>';}}"))
                      )
               )
             ),
             fluidRow(
               column(6, actionButton("add_expr_ODEs", "➕ Add expression")),
               column(6, actionButton("add_alt_expr_ODEs", "➕ Add function"))
             ),
             tags$span("Add by yourself", style = "font-weight: bold; font-size: 18px;"),
             fluidRow(
               column(6,
                      tags$label("Your expression", class = "control-label", style = "font-size: 14px;"),
                      textInput("manual_expr_ODEs", NULL, placeholder = "e.g.: a*b+c")
               ),
               column(6,
                      tags$label("Choose unit", class = "control-label", style = "font-size: 14px;"),
                      # Numerator
                      selectInput(
                        "manual_unit_num_ODEs",
                        "Numerator",
                        choices = c("unitless", "g", "gN", "gP", "gC", "L", "day", "C", "m", "s", "umolphotons", "PSU"),
                        selected = "unitless"
                      ),
                      # Denominator
                      selectInput(
                        "manual_unit_den_ODEs",
                        "Denominator",
                        choices = c("none", "g", "gN", "gP", "gC", "L", "day", "C", "m", "s", "umolphotons", "PSU"),
                        selected = "none"
                      ),
                      # Exponent (para m², 1/m², etc.)
                      numericInput(
                        "manual_unit_exp_ODEs",
                        "Exponent",
                        value = 1,
                        min = -5,
                        max = 5,
                        step = 1
                      )
               )
             ),
             actionButton("add_manual_expr_ODEs", "➕ Add manually"),
             tags$hr(),
             
             actionButton("add_plus_ODEs", "➕"),
             actionButton("add_minus_ODEs", "➖"),
             actionButton("add_mult_ODEs", "✖️"),
             actionButton("add_div_ODEs", "➗"),
             actionButton("add_open_paren_ODEs", "("),
             actionButton("add_close_paren_ODEs", ")"),
             tags$hr(),
             
             fluidRow(
               column(6,
                      actionButton("reset_all_ODEs", "🔄 Reload")
               ),
               column(6,
                      downloadButton("download_matlab_ODEs", "AMIGO2", disabled = TRUE)
               )
             ),
             tags$hr(),
             
             fileInput("file_excel_ODEs", "Upload Excel file (.xlsx)", accept = c(".xlsx", ".xls")),
             checkboxInput("no_external_file", "No environmental data", value = FALSE),
             actionButton("run_chain_ODEs", "▶️ Run chained simulation"),
             #selectInput("method", "Integration method", choices = methods),
             selectInput(
               "method",
               "Integration method",
               choices = c(
                 "LSODA" = "lsoda",
                 "Runge-Kutta 4" = "rk4",
                 "ODE45" = "ode45",
                 "Euler" = "euler"
               ),
               selected = "lsoda"
             ),
             sliderInput("plot_range_ODEs", "Time range (days)", min = 0, max = 365, value = c(0, 4))
      ),
      
      column(8,
             tags$span("📝 Expression preview", style = "font-weight: bold; font-size: 18px;"),
             div(style = "overflow-x: auto; width: 100%; max-width: 100%; ", uiOutput("latex_output_tab2_ODEs")),
             uiOutput("param_inputs_ODEs"),
             
             uiOutput("ODEs_b_check_alert"),
             uiOutput("ODEs_unit_check_alert"),
             
             
             tags$span("🔢 Number of simulations", style = "font-weight: bold; font-size: 18px;"),
             div(style = "display: flex; align-items: center; gap: 10px;",
                 numericInput("num_simulations_ODEs", NULL, value = 10, min = 10, step = 1, width = "100px"),
                 tags$span("⚠️ Be aware of the computational time!", style = "color: red; font-size: 0.8em; font-style: italic;")),
             
             uiOutput("initial_conditions_ui"),
             DT::dataTableOutput("preview_table_ODEs"),
             
             tags$span("📈 Simulation Plots", style = "font-weight: bold; font-size: 18px;"),
             div(id = "sim_status_div", strong(textOutput("sim_status"))),
             
             fluidRow(
               column(4, plotlyOutput("left_inputs_ODEs")),
               column(8,
                      plotlyOutput("right_main_ODEs", height = "900px", width = "100%")
               )
             )
      )
    )
  )
}


# ------------------------------------------------------------------ #
# ----------------------------- SERVER ----------------------------- #
# ------------------------------------------------------------------ #
dynamic_simulationServer_ODEs <- function(input, output_ODEs, session, 
                                          reset_trigger = reactiveVal(FALSE),
                                          num_simulations_ODEs = reactive(input$num_simulations_ODEs)) {
  # Reactive values for timing
  start_time <- reactiveVal(NULL)
  end_time   <- reactiveVal(NULL)
  
  rv <- reactiveValues(rendering = FALSE)
  
  matlab_file_path_ODEs <- reactiveVal(NULL)
  
  expr_parts_ODEs <- reactiveVal(list())
  params <- reactiveVal(list())
  params_selected <- reactiveVal(list())
  equation_system_ODEs <- reactiveVal(list())
  builder_RHS <- reactiveVal("")
  ode_system_ODEs <- reactiveVal(list())
  x0_inputs_ODEs <- reactiveVal(list())
  state_messages <- reactiveVal(NULL)
  unit_message <- reactiveVal(NULL)
  sim_ready <- reactiveVal(FALSE)
  
  observeEvent(input$run_chain_ODEs, {
    sim_ready(TRUE)
  })
  
  # Reset all states
  reset_all_state <- function() {
    expr_parts_ODEs(list())
    params(list())
    params_selected(list())
    equation_system_ODEs(list())
    builder_RHS("")
    ode_system_ODEs(list())
    x0_inputs_ODEs(list())
    
    bio_store$pars <- list(); bio_store$vals <- list()
    bio_store$descp <- list(); bio_store$vary <- list(); bio_store$pct <- list()
    
    env_store$pars <- list(); env_store$vals <- list()
    env_store$descp <- list(); env_store$vary <- list(); env_store$pct <- list()
    
    inp_store$pars <- list(); inp_store$vals <- list(); inp_store$descp <- list()
    
    man_store$pars <- list(); man_store$vals <- list()
    man_store$descp <- list(); man_store$vary <- list(); man_store$pct <- list()
    
    unit_message(NULL)
    
    sim_ready(FALSE)
    
    shinyjs::enable("run_chain_ODEs")
  }
  
  unit_to_label <- function(u) {
    num <- names(u[u > 0])
    den <- names(u[u < 0])
    
    num_part <- if (length(num) > 0)
      paste0(num, collapse="·")
    else
      "1"
    
    den_part <- if (length(den) > 0)
      paste0(den, collapse="·")
    else
      NULL
    
    if (!is.null(den_part))
      paste0(" (", num_part, "/", den_part, ")")
    else
      paste0(" (", num_part, ")")
  }
  
  # Reset all button
  observeEvent(input$reset_all_ODEs, {
    reset_all_state()
  })
  
  observeEvent(reset_trigger(), {
    if (isTRUE(reset_trigger())) {
      reset_all_state()
      reset_trigger(FALSE)
    }
  }, ignoreInit = TRUE)
  
  
  # ------------------------------------------------------------------ #
  # -------------- Store parameters in groups and vary --------------- #
  # ------------------------------------------------------------------ #
  # Assemble complete string
  expr_string_ODEs <- reactive({
    paste(sapply(expr_parts_ODEs(), function(e) e$value), collapse = " ")
  })
  
  observeEvent(expr_parts_ODEs(), {
    expr_ODEs <- expr_string_ODEs()
    symbs <- detect_parameters(expr_ODEs)
    current <- params()
    
    for (p in symbs) {
      if (is.null(current[[p]])) {
        current[[p]] <- if (!is.null(default_param_values_ODEs[[p]])) default_param_values_ODEs[[p]] else 1
      }
    }
    # Clear parameters that no longer appear
    current <- current[names(current) %in% symbs]
    params(current)
    
    cur_selected <- params_selected()
    for (p in names(current)) {
      if (is.null(cur_selected[[p]])) {
        cur_selected[[p]] <- current[[p]]
      }
    }
    params_selected(cur_selected)
  })
  
  # Persistent containers for parameters
  bio_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  inp_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  env_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  man_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  
  input_names <- reactive({
    system <- ode_system_ODEs()
    if (length(system) == 0) return(NULL)
    
    state_vars <- sapply(system, function(eq) eq$var)
    
    # No excel file
    if (isTRUE(input$no_external_file)) {
      return(base_inputs)
    }
    # With excel info
    df <- param_data()
    if (is.null(df) || nrow(df) == 0) {
      return(base_inputs)
    }
    
    excel_cols <- trimws(colnames(df))
    base_present <- intersect(base_inputs, excel_cols)
    extra_inputs <- setdiff(excel_cols, c(state_vars, base_present))
  
    unique(c(base_present, extra_inputs))
  })
  
  params <- reactiveVal(default_param_values_ODEs)
  
  # UI for parameter input
  output_ODEs$param_inputs_ODEs <- renderUI({
    req(params_selected())
    
    param_vals <- params_selected()
    system <- ode_system_ODEs()
    if (length(system) == 0) return(NULL)
    
    state_vars <- sapply(system, function(eq) eq$var)
    input_names_cached <- input_names()
    
    bio <- list(); inp <- list(); env <- list(); man <- list()
    
    for (p in names(param_vals)) {
      
      desc <- param_descriptions[[p]] %||% paste("Manual parameter", p)
      
      is_input <- p %in% input_names_cached
      is_state <- p %in% state_vars
      is_base  <- p %in% base_inputs
      
      param_input <- tags$div(
        title = paste0(desc, " (Default value: ", param_vals[[p]], ")"),
        style = "display:flex;flex-direction:column;align-items:flex-start;gap:2px;min-width:120px;margin-right:5px;",
        
        tags$label(strong(p)),
        numericInput(paste0("param_val_", p), NULL, param_vals[[p]], width = "90px", step = 0.1),
      
        if (!is_input) {
          checkboxInput(paste0("param_var_", p), "Vary?", FALSE, width = "90px")
        },
        if (!is_input) {
          uiOutput(paste0("param_pct_ui_", p))
        }
      )
      
      if (is_input || is_base) {
        inp[[p]] <- param_input
      } else if (p %in% biogeo_names) {
        bio[[p]] <- param_input
      } else if (p %in% env_names) {
        env[[p]] <- param_input
      } else if (!is_state) {
        man[[p]] <- param_input
      }
    }
    
    make_group <- function(elems, title) {
      if (length(elems) == 0) return(NULL)
      tags$div(
        tags$h5(title),
        tags$div(
          style = "display:flex;flex-wrap:wrap;gap:5px;",
          elems
        ),
        tags$hr()
      )
    }
    
    tagList(
      make_group(inp, "📥 Input Parameters"),
      make_group(bio, "🧪 Model Parameters"),
      make_group(env, "🌿 Environmental Parameters"),
      make_group(man, "✍️ Manual Parameters")
    )
  })
  
  # Show/hide % input based on Vary? check box
  observe({
    req(params_selected())
    
    param_vals <- params_selected()
    input_names_cached <- input_names()
    
    for (p in names(param_vals)) {
      if (p %in% input_names_cached) next
      local({
        param <- p
        vary_val <- input[[paste0("param_var_", param)]]
        
        output_ODEs[[paste0("param_pct_ui_", param)]] <- renderUI({
          if (isTRUE(vary_val)) {
            numericInput(
              inputId = paste0("param_pct_", param),
              label = "% [0, 1]",
              value = input[[paste0("param_pct_", param)]] %||% 0.1,
              min = 0.01,
              step = 0.01,
              width = "100px"
            )
          } else {
            NULL
          }
        })
      })
    }
  })
  
  # Reactive value to hold the number of unique parameters
  param_count <- reactiveVal(0)
  
  observe({
    req(params_selected())
    
    param_vals <- params_selected()
    
    input_names_cached <- input_names()
    base_inputs_cached <- base_inputs
    
    system <- ode_system_ODEs()
    if (length(system) == 0) return(NULL)
    
    state_vars <- sapply(system, function(eq) eq$var)
    tmp <- character(0)
    
    for (p in names(param_vals)) {
      is_input <- p %in% input_names_cached
      is_base  <- p %in% base_inputs_cached
      is_state <- p %in% state_vars
      
      store <- if (is_input || is_base) {
        inp_store
      } else if (p %in% biogeo_names) {
        bio_store
      } else if (p %in% env_names) {
        env_store
      } else if (!is_state) {
        man_store
      } else {
        NULL
      }
      
      if (is.null(store)) next
      store$pars[[p]]  <- p
      store$descp[[p]] <- param_descriptions[[p]] %||%
        paste("Manual parameter", p)
      
      val <- input[[paste0("param_val_", p)]]
      if (!is.null(val)) {
        store$vals[[p]] <- val
      }
      if (!(is_input || is_base)) {
        tmp <- c(tmp, p)
        vary <- input[[paste0("param_var_", p)]]
        if (!is.null(vary)) {
          store$vary[[p]] <- vary
        }
        if (isTRUE(vary)) {
          pct <- input[[paste0("param_pct_", p)]]
          store$pct[[p]] <- if (!is.null(pct)) pct else 0.5
        } else {
          store$pct[[p]] <- NA
        }
      }
    }
    param_count(length(unique(tmp)))
  })
  
  # Get parameter values, either fixed or varied
  get_param_value <- function(p, default) {
    num_sim <- input$num_simulations_ODEs
    base_val <- input[[paste0("param_val_", p)]] %||% default
    
    # If the parameter is marked to vary
    if (isTRUE(input[[paste0("param_var_", p)]])) {
      pct <- input[[paste0("param_pct_", p)]] %||% 0
      delta <- base_val * (pct / 2)
      vals <- seq(base_val - delta, base_val + delta, length.out = num_sim)
    } else {
      vals <- base_val
    }
    vals
  }
  
  # Unit check
  observeEvent(input$add_manual_expr_ODEs, {
    expr <- trimws(input$manual_expr_ODEs)
    
    if (!nzchar(expr)) {
      message("Empty manual expression.")
      return()
    }
    
    num <- input$manual_unit_num_ODEs
    den <- input$manual_unit_den_ODEs
    exp <- input$manual_unit_exp_ODEs
    
    u <- base_units
    
    # Numerator
    if (num != "unitless") {
      u[num] <- u[num] + exp
    }
    # Denominator
    if (den != "none") {
      u[den] <- u[den] - exp
    }
    
    current <- manual_units()
    current[[expr]] <- u
    manual_units(current)
    
    add_to_expr_ODEs("expr", expr, source = "manual")
    
    parsed <- try(rlang::parse_expr(expr), silent = TRUE)
    if (!inherits(parsed, "try-error")) {
      result <- eval_units(parsed, units)
    }
  })
  # Manual units 
  manual_units <- reactiveVal(list()) 
  
  check_units <- function(expr_string_ODEs, unit_map) { 
    parsed <- rlang::parse_expr(expr_string_ODEs) 
    u <- eval_units(parsed, unit_map) 
    unit_to_string(u) 
  }
  
  # Reset
  observeEvent(input$reset_all_ODEs, {
    expr_parts_ODEs(list())
    params(list())
    params_selected(list())
    
    if (nzchar(expr_string_ODEs())) {
      expr_string_ODEs("")
    }
    if (length(ode_system_ODEs()) > 0) {
      ode_system_ODEs(list())
    }
  })
  
  
  # ------------------------------------------------------------------ #
  # ------------- Generate symbolic and LaTex expression ------------- #
  # ------------------------------------------------------------------ #
  expr_string_ODEs <- reactive({
    paste(sapply(expr_parts_ODEs(), function(e) e$value), collapse = " ")
  })
  
  # Detect parameters (letters other than math functions or "x")
  detect_parameters <- function(expr_text_ODEs) {
    tokens <- unique(str_extract_all(expr_text_ODEs, "\\b[a-zA-Z]\\w*\\b")[[1]])
    setdiff(tokens, c("x", "t", "sin", "cos", "log", "exp", "abs", "tan", "sqrt", "B", "QN", "QP", "A", "C", "DO"))
  }
  
  add_to_expr_ODEs <- function(type, value, source = NULL) {
    current <- expr_parts_ODEs()
    expr_parts_ODEs(append(current, list(list(type = type, value = value, source = source))))
  }
  
  observeEvent(input$add_alt_expr_ODEs, {
    add_to_expr_ODEs("expr_ODEs", input$alt_expr_ODEs, source = "enviro")
  })
  
  # Symbolic expression preview
  expr_text_ODEs <- reactive({
    expr <- expr_string_ODEs()
    if (is.null(expr) || !nzchar(expr)) return("Empty")
    paste("f(x) =", expr)
  })
  
  output_ODEs$expr_preview_tab2_ODEs <- renderText({
    expr_text_ODEs()
  })
  
  # Operator buttons 
  observe({
    op_buttons <- list(
      add_plus_ODEs        = "+",
      add_minus_ODEs       = "-",
      add_mult_ODEs        = "*",
      add_div_ODEs         = "/",
      add_open_paren_ODEs  = "(",
      add_close_paren_ODEs = ")"
    )
    
    for (btn in names(op_buttons)) {
      local({
        button <- btn
        op <- op_buttons[[btn]]
        
        observeEvent(input[[button]], {
          rhs <- builder_RHS()
          sep <- if (nzchar(rhs)) " " else ""
          
          builder_RHS(
            paste0(rhs, sep,
                   if (op == "*") "\\cdot " else op)
          )
        })
      })
    }
  })
  
  apply_latex_patterns <- function(s) {
    for (p in names(latex_patterns)) {
      s <- gsub(p, latex_patterns[[p]], s, perl = TRUE)
    }
    s
  }
  
  # normalize expression
  normalize_expr <- function(x){
    x <- trimws(x)
    x <- gsub("\\s+", "", x)
    x
  }
  
  # Create latex_var_map from variable_list_ODEs
  latex_var_map <- setNames(
    lapply(variable_list_ODEs, function(x) x$latex),
    lapply(variable_list_ODEs, function(x) x$value)
  )
  
  variable_symbol <- reactive({
    val <- input$new_expr_ODEs
    if (is.null(val)) return(NULL)
    
    mapped <- latex_var_map[[as.character(val)]]
    
    if (is.null(mapped)) {
      gsub("([A-Za-z])([0-9])", "\\1_\\2", val)
    } else {
      mapped
    }
  })
  
  # Create latex_mapand latex_map_env
  latex_map <- setNames(
    lapply(variable_list_expressions_ODEs, function(x) trimws(x$latex)),
    sapply(variable_list_expressions_ODEs, function(x) normalize_expr(x$value))
  )
  
  latex_map_env <- setNames(
    lapply(environmental_list_ODEs, function(x) trimws(x$latex)),
    sapply(environmental_list_ODEs, function(x) normalize_expr(x$value))
  )
  
  generate_latex_patterns <- function(expr_list){
    patterns <- list()
    
    for(item in expr_list){
      val <- normalize_expr(item$value)
      latex <- trimws(item$latex)
      
      pattern <- gsub("([.|()\\^{}+$*?]|\\[|\\]|\\\\)", "\\\\\\1", val)
      replacement <- gsub("\\\\", "\\\\\\\\", latex)
      
      patterns[[pattern]] <- replacement
    }
    patterns
  }
  
  latex_patterns <- c(
    generate_latex_patterns(environmental_list_ODEs),
    generate_latex_patterns(variable_list_ODEs),
    generate_latex_patterns(variable_list_expressions_ODEs)
  )
  
  apply_latex_patterns <- function(text) {
    if (!nzchar(text)) return(text)
    
    for (pattern in names(latex_patterns)) {
      text <- gsub(pattern, latex_patterns[[pattern]], text, perl = TRUE)
    }
    text
  }
  
  fallback_to_latex <- function(s){
    if (!nzchar(s)) return(s)
    
    s <- gsub("exp\\(([^()]*)\\)", "e^{\\1}", s, perl=TRUE)
    s <- gsub("\\*", "\\\\cdot ", s)
    
    s <- gsub("([A-Za-z0-9_]+)\\/\\(([^)]+)\\)", "\\\\frac{\\1}{\\2}", s, perl=TRUE)
    s <- gsub("([A-Za-z0-9_]+)\\/([A-Za-z0-9_]+)", "\\\\frac{\\1}{\\2}", s, perl=TRUE)
    
    s
  }
  
  convert_to_latex <- function(expr){
    key <- normalize_expr(expr)
    key_env <- normalize_expr(names(latex_map_env))
    
    idx <- match(key, key_env)
    
    if (!is.na(idx)){
      return(latex_map_env[[idx]])
    }
    if (!is.null(latex_map[[key]])){
      return(latex_map[[key]])
    }
    fallback_to_latex(expr)
  }
  
  # Add alternative expression
  observeEvent(input$add_alt_expr_ODEs, {
    req(input$alt_expr_ODEs)
    cur_parts <- expr_parts_ODEs()
    expr_parts_ODEs(append(cur_parts, list(list(type="expr_ODEs", value=input$alt_expr_ODEs, source="enviro"))))
    builder_RHS(paste0(builder_RHS(), input$alt_expr_ODEs))
  })
  
  # Manual added expression
  observeEvent(input$add_manual_expr_ODEs, {
    raw <- trimws(input$manual_expr_ODEs)
    if (!nzchar(raw)) return()
    cur_parts <- expr_parts_ODEs()
    expr_parts_ODEs(append(cur_parts, list(list(type="manual", value=raw, source="manual"))))
    builder_RHS(paste0(builder_RHS(), convert_to_latex(raw)))
  })
  
  replace_patterns <- function(s, patterns){
    for (p in names(patterns)) s <- gsub(p, patterns[[p]], s, perl=TRUE)
    s
  }
  
  build_from_parts_to_latex <- function(parts) {
    if (length(parts) == 0) return("")
    
    tokens <- vapply(parts, function(pp) pp$value, FUN.VALUE = "")
    mapped <- sapply(seq_along(tokens), function(i) {
      
      tok <- tokens[i]
      k <- normalize_expr(tok)
      # Expressions list
      if (!is.null(latex_map[[k]])) {
        return(latex_map[[k]])
      }
      # Environmental list
      if (!is.null(latex_map_env[[k]])) {
        return(latex_map_env[[k]])
      }
      if (tok %in% c("+", "-", "*", "/", "(", ")")) {
        if (tok == "*") return("\\cdot")
        return(tok)
      }
      if (i > 1 && !tokens[i-1] %in% c("+", "-", "*", "/", "(", "")) {
        return(paste0("\\cdot ", tok))
      }
      fallback_to_latex(tok)
    }, USE.NAMES = FALSE)
    paste(mapped, collapse = " ")
  }
  
  # Finalize RHS expression
  observeEvent(input$add_expr_ODEs, {
    req(varlatex <- variable_symbol())
    rhs <- isolate(builder_RHS())
    if (!nzchar(rhs)) rhs <- build_from_parts_to_latex(isolate(expr_parts_ODEs()))
    if (!nzchar(rhs)) {
      showNotification("No RHS to add — add at least one term", type="warning"); return()
    }
    
    rhs_latex <- replace_patterns(rhs, latex_patterns)
    full_eq_latex <- paste0("\\frac{d", varlatex, "}{dt} = ", rhs_latex)
    rhs_r <- rhs
    
    rhs_r <- gsub("\\\\cdot", "*", rhs_r)
    rhs_r <- gsub(
      "\\\\frac\\{([^{}]+)\\}\\{([^{}]+)\\}",
      "(\\1)/(\\2)",
      rhs_r,
      perl = TRUE
    )
    
    rhs_r <- normalize_expr(rhs_r)
    ode_expr <- tryCatch(
      parse(text = rhs_r)[[1]],
      error = function(e){
        showNotification(
          paste("Failed to parse expression:", rhs_r, e$message),
          type="error"
        )
        NULL
      })
    
    all_units <- c(units, manual_units())
    unit_result <- tryCatch({
      rhs_unit <- eval_units(ode_expr, all_units)
      
      if (!input$new_expr_ODEs %in% names(all_units)) {
        stop(paste("No unit defined for variable", input$new_expr_ODEs))
      }
      
      expected_unit <- unit_div(all_units[[input$new_expr_ODEs]],
                                make_unit(day = 1))
      if (!identical(rhs_unit, expected_unit)) {
        paste0("ERROR: Expected ", unit_to_string(expected_unit), " but got ", unit_to_string(rhs_unit))
      } else {
        unit_to_string(rhs_unit)
      }
    }, error = function(e) {
      paste("ERROR:", e$message)
    })
    
    print(paste("d", input$new_expr_ODEs, "/dt →", unit_result))
    
    # Append to LaTeX system
    equation_system_ODEs(c(isolate(equation_system_ODEs()), list(full_eq_latex)))
    # Append to ODE system for simulation
    ode_system_ODEs(c(isolate(ode_system_ODEs()),
                      list(list(
                        var = varlatex,
                        expr = ode_expr,
                        unit_check = unit_result
                      ))))
    
    # Clear builder and token store for next equation
    builder_RHS("")
    expr_parts_ODEs(list())
    # Optional feedback
    #showNotification("Expression added to system.", type = "message")
  })
  
  # Render LaTeX preview & system
  output_ODEs$latex_output_tab2_ODEs <- renderUI({
    rhs <- builder_RHS()
    
    if (nzchar(rhs)) {
      rhs_preview <- apply_latex_patterns(rhs)
      return(
        withMathJax(
          HTML(
            paste0(
              "$$\\frac{d",
              variable_symbol(),
              "}{dt} = ",
              rhs_preview,
              "$$"
            )
          )
        )
      )
    }
    eqs <- equation_system_ODEs()
    
    if (length(eqs) > 0) {
      combined <- paste(eqs, collapse = "\\\\[8pt]")
      return(
        withMathJax(
          HTML(paste0("$$", combined, "$$"))
        )
      )
    }
    NULL
  })
  
  
  # ------------------------------------------------------------------ #
  # ------------------------ Check dx/dt units ----------------------- #
  # ------------------------------------------------------------------ #
  # General evaluator of dimensional expressions
  invalid_unit <- function() {
    u <- base_units
    u[] <- NA
    return(u)
  }
  
  unit_mul <- function(u1, u2) {
    if (is.character(u1)) return(u1)
    if (is.character(u2)) return(u2)
    u1 + u2
  }
  
  unit_div <- function(u1, u2) {
    if (is.character(u1)) return(u1)
    if (is.character(u2)) return(u2)
    u1 - u2
  }
  
  unit_add <- function(u1, u2) {
    if (is.character(u1)) return(u1)
    if (is.character(u2)) return(u2)
    
    if (!all(u1 == u2)) {
      return("ERROR: Unit mismatch in addition/subtraction")
    }
    u1
  }
  
  unit_pow <- function(u, n) u * n
  
  eval_units <- function(expr, unit_map) {
    if (is.numeric(expr)) {
      return(empty_unit())
    }
    # Symbolic
    if (is.symbol(expr)) {
      name <- as.character(expr)
      # Model variable
      if (name %in% names(unit_map)) {
        return(unit_map[[name]])
      }
      # Manually added variable (from Shiny)
      manual_map <- manual_units()
      if (name %in% names(manual_map)) {
        return(manual_map[[name]])
      }
      # Unknown variable = dimensionless
      return(empty_unit())
    }
    if (is.call(expr)) {
      op <- as.character(expr[[1]])
      if (op == "(") {
        return(eval_units(expr[[2]], unit_map))
      }
      if (op == "*") {
        return(unit_mul(
          eval_units(expr[[2]], unit_map),
          eval_units(expr[[3]], unit_map)
        ))
      }
      if (op == "/") {
        return(unit_div(
          eval_units(expr[[2]], unit_map),
          eval_units(expr[[3]], unit_map)
        ))
      }
      if (op == "+") {
        return(unit_add(
          eval_units(expr[[2]], unit_map),
          eval_units(expr[[3]], unit_map)
        ))
      }
      if (op == "-") {
        if (length(expr) == 2) {
          return(eval_units(expr[[2]], unit_map))
        }
        if (length(expr) == 3) {
          return(unit_add(
            eval_units(expr[[2]], unit_map),
            eval_units(expr[[3]], unit_map)
          ))
        }
      }
      #if (op == "^") {
      #  base_unit <- eval_units(expr[[2]], unit_map)
      #  exponent_expr <- expr[[3]]
      #  # Numerical exponent
      #  if (is.numeric(exponent_expr)) {
      #    return(unit_pow(base_unit, exponent_expr))
      #  }
      #  # symbolic exponent = dimensionless
      #  exp_unit <- eval_units(exponent_expr, unit_map)
      #  if (!all(exp_unit == 0)) {
      #    stop("The exponent must be dimensionless.", call. = FALSE)
      #  }
      #  if (!all(base_unit == 0)) {
      #    stop("You cannot raise a dimensional magnitude to a symbolic exponent.", call. = FALSE)
      #  }
      #  return(base_units)
      #}
      if (op == "^") {
        strip_parens <- function(expr) {
          while (is.call(expr) && as.character(expr[[1]]) == "(") {
            expr <- expr[[2]]
          }
          expr
        }
        base_unit <- eval_units(expr[[2]], unit_map)
        exponent_expr <- expr[[3]]
        
        # Code for exception: the case where there is an exponent, for example (T-20), 
        # to convert it into a dimensionless quantity
        exponent_expr <- strip_parens(exponent_expr)
        
        # Numeric exponent
        if (is.numeric(exponent_expr)) {
          return(unit_pow(base_unit, exponent_expr))
        }
        # Exception (T - 20)
        if (is.call(exponent_expr)) {
          exp_op <- as.character(exponent_expr[[1]])
          if (exp_op == "-" && length(exponent_expr) == 3) {
            left_expr  <- exponent_expr[[2]]
            right_expr <- exponent_expr[[3]]
            
            left_unit <- eval_units(left_expr, unit_map)
            right_is_numeric <- is.numeric(right_expr)
            
            # Exception for T-20
            if (
              right_is_numeric &&
              !is.character(left_unit) &&
              !all(left_unit == 0)
            ) {
              return(empty_unit())
            }
          }
        }
        # General case
        exp_unit <- eval_units(exponent_expr, unit_map)
        if (!all(exp_unit == 0)) {
          stop("The exponent must be dimensionless.", call. = FALSE)
        }
        if (!all(base_unit == 0)) {
          stop(
            "You cannot raise a dimensional magnitude to a symbolic exponent.",
            call. = FALSE
          )
        }
        return(base_units)
      }
      # Mathematical functions
      if (op %in% c("exp", "log", "sin", "cos", "tan")) {
        arg_unit <- eval_units(expr[[2]], unit_map)
        
        if (is.character(arg_unit)) return(arg_unit)
        
        if (!all(arg_unit == 0)) {
          return(paste("ERROR: Function", op, "requires dimensionless argument."))
        }
        
        return(empty_unit())
      }
      stop(paste("Operator not supported:", op))
    }
    stop("Unsupported expression.")
  }
  
  # Print units
  unit_to_string <- function(u) {
    num <- names(u[u > 0])
    den <- names(u[u < 0])
    
    num_part <- if (length(num) > 0)
      paste0(num, ifelse(u[num] == 1, "", paste0("^", u[num])), collapse="*")
    else "1"
    
    den_part <- if (length(den) > 0)
      paste0(den, ifelse(abs(u[den]) == 1, "", paste0("^", abs(u[den]))), collapse="*")
    else NULL
    
    if (!is.null(den_part))
      paste0(num_part, "/", den_part)
    else
      num_part
  }
  
  empty_unit <- function() {
    base_units
  }
  
  evaluate_expression_units <- function(expr_string, unit_map) {
    if (is.null(expr_string) || !nzchar(trimws(expr_string))) {
      return(NULL)
    }
    
    parsed <- try(rlang::parse_expr(expr_string), silent = TRUE)
    if (inherits(parsed, "try-error")) {
      return("ERROR: Invalid expression syntax.")
    }
    
    result <- tryCatch(
      {
        eval_units(parsed, unit_map)
      },
      error = function(e) {
        return(paste("ERROR:", e$message))
      }
    )
    
    if (is.character(result)) {
      return(result)
    }
    return(unit_to_string(result))
  }
  
  final_units_ODEs <- reactiveVal(list())
  
  observeEvent(input$add_expr_ODEs, {
    req(expr_string_ODEs())
    
    var_raw <- input$new_expr_ODEs
    expr_full <- expr_string_ODEs()
    if (!nzchar(trimws(expr_full))) {
      showNotification("Expression is empty.", type = "error")
      return()
    }
    
    parsed_expr <- try(rlang::parse_expr(expr_full), silent = TRUE)
    if (inherits(parsed_expr, "try-error")) {
      showNotification("Invalid expression syntax.", type = "error")
      return()
    }
    all_units <- c(units, manual_units())
    
    # Evaluate units 
    unit_result <- tryCatch({
      rhs_unit <- eval_units(ode_expr, all_units)
      
      if (inherits(rhs_unit, "unit_error")) {
        return(rhs_unit)
      }
      
      if (!input$new_expr_ODEs %in% names(all_units)) {
        stop(paste("No unit defined for variable", input$new_expr_ODEs))
      }
      
      expected_unit <- unit_div(all_units[[input$new_expr_ODEs]],
                                make_unit(day = 1))
      
      if (!identical(rhs_unit, expected_unit)) {
        paste0(
          "ERROR: Expected ",
          unit_to_string(expected_unit),
          " but got ",
          unit_to_string(rhs_unit)
        )
      } else {
        unit_to_string(rhs_unit)
      }
      
    }, error = function(e) {
      paste("ERROR:", e$message)
    })
    
    # Print unit
    print(paste("d", var_raw, "/dt →", unit_result))
    
    # Save equation together with unit result
    ode_system_ODEs(
      c(isolate(ode_system_ODEs()),
        list(list(
          var = var_raw,
          expr = parsed_expr,
          unit_check = unit_result
        )))
    )
    expr_string_ODEs("")
  })
  
  output_ODEs$equation_system_ODEs <- renderUI({
    eqs <- ode_system_ODEs()
    if (length(eqs) == 0) return(NULL)
    
    tagList(
      lapply(eqs, function(eq) {
        unit_text <- eq$unit_check
        div(
          withMathJax(
            paste0("$$\\frac{d", eq$var, "}{dt} = ",
                   deparse(eq$expr), "$$")
          ),
          div(
            paste("Unit:", unit_text)
          ),
          hr()
        )
      })
    )
  })
  
  unit_messages <- reactive({
    eqs <- ode_system_ODEs()
    
    if (length(eqs) == 0) return(NULL)
    
    lapply(eqs, function(eq) {
      uc <- eq$unit_check
      
      if (is.null(uc) || !nzchar(uc)) {
        return(paste0(
          "<b>Unit check:</b> d", eq$var,
          "/dt : No unit computed"
        ))
      }
      
      if (grepl("^ERROR", uc)) {
        return(paste0(
          "<b>Unit check:</b> d", eq$var,
          "/dt : ", uc
        ))
      }
      paste0(
        "<b>Unit check:</b> d", eq$var,
        "/dt : Units are consistent (", uc, ")."
      )
    })
  })
  
  output_ODEs$ODEs_unit_check_alert <- renderUI({
    msgs <- unit_messages()
    
    if (is.null(msgs)) return(NULL)
    
    msg_divs <- lapply(msgs, function(msg) {
      is_error <- grepl("ERROR", msg)
      
      color <- if (is_error) "red" else "green"
      bg_color <- if (is_error) "#f8d7da" else "#d4edda"
      border_color <- if (is_error) "#f5c6cb" else "#c3e6cb"
      
      div(
        style = paste0(
          "background-color:", bg_color, ";",
          "color:", color, ";",
          "border: 1px solid ", border_color, ";",
          "padding: 10px; border-radius: 5px; margin-top: 5px;"
        ),
        HTML(msg)
      )
    })
    do.call(tagList, msg_divs)
  })
  
  has_unit_error <- reactive({
    eqs <- ode_system_ODEs()
    
    if (length(eqs) == 0) return(FALSE)
    
    any(sapply(eqs, function(eq) {
      uc <- eq$unit_check
      is.null(uc) || !nzchar(uc) || grepl("ERROR", uc)
    }))
  })
  
  observe({
    eqs <- ode_system_ODEs()
    if (length(eqs) == 0) {
      shinyjs::disable("run_chain_ODEs")  # nada agregado = no ejecutar
      return()
    }
    
    any_error <- any(sapply(eqs, function(eq) {
      uc <- eq$unit_check
      is.null(uc) || !nzchar(uc) || grepl("ERROR", uc, ignore.case = TRUE)
    }))
    
    if (any_error) {
      shinyjs::disable("run_chain_ODEs")
    } else {
      shinyjs::enable("run_chain_ODEs")
    }
  })
  
  # unit_messages() 
  unit_messages_pdf <- reactive({
    eqs <- ode_system_ODEs()
    if (length(eqs) == 0) return(NULL)
    
    lapply(eqs, function(eq) {
      uc <- eq$unit_check
      if (is.null(uc) || !nzchar(uc)) {
        uc <- "No unit computed"
      }
      
      # If it begins with ERROR
      if (grepl("^ERROR", uc)) {
        paste0("d", eq$var, "/dt : ", uc)
      } else {
        paste0("d", eq$var, "/dt : Units are consistent (", uc, ").")
      }
    })
  })
  
  # Construct LaTeX for PDF
  build_unit_check_latex <- function(msgs) {
    if (is.null(msgs) || length(msgs) == 0) return("")
    paste(msgs, collapse = " \\\\\n")  # cada mensaje en nueva línea
  }
  
  unit_check_latex <- reactive({
    msgs <- unit_messages_pdf()
    build_unit_check_latex(msgs)
  })
  
  
  # ------------------------------------------------------------------ #
  # ---- Split LaTex expression at a max_len for each line in pdf ---- #
  # ------------------------------------------------------------------ #
  split_latex_system <- function(eq_vec, max_len = 300) {
    split_rhs <- function(rhs, max_len) {
      n <- nchar(rhs)
      i <- 1
      brace_depth <- 0
      segments <- character(0)
      current <- ""
      
      while (i <= n) {
        ch <- substr(rhs, i, i)
        
        # Detect LaTeX commands
        if (ch == "\\") {
          j <- i + 1
          cmd <- ""
          while (j <= n) {
            c2 <- substr(rhs, j, j)
            if (!grepl("[A-Za-z]", c2)) break
            cmd <- paste0(cmd, c2)
            j <- j + 1
          }
          full_cmd <- paste0("\\", cmd)
          
          # Treat \cdot as safe split point at top level
          if (brace_depth == 0 && identical(cmd, "cdot")) {
            segments <- c(segments, current)
            current <- full_cmd
            i <- j
            next
          } else {
            current <- paste0(current, full_cmd)
            i <- j
            next
          }
        }
        
        # Split at + or - ONLY at top level
        if (brace_depth == 0 && (ch == "+" || ch == "-") && nchar(current) > 0) {
          segments <- c(segments, current)
          current <- ch
          i <- i + 1
          next
        }
        
        # Append char
        current <- paste0(current, ch)
        
        # Track braces
        if (ch == "{") brace_depth <- brace_depth + 1
        if (ch == "}") brace_depth <- brace_depth - 1
        
        i <- i + 1
      }
      segments <- c(segments, current)
      
      # Build lines respecting max_len
      lines <- character(0)
      cur_line <- ""
      
      for (seg in segments) {
        if (nchar(cur_line) + nchar(seg) > max_len && nchar(cur_line) > 0) {
          lines <- c(lines, cur_line)
          cur_line <- seg
        } else {
          cur_line <- paste0(cur_line, seg)
        }
      }
      
      if (nzchar(cur_line)) lines <- c(lines, cur_line)
      
      lines
    }
    out <- c()
    
    for (eq in eq_vec) {
      eq <- trimws(eq)
      if (!nzchar(eq)) next
      
      m <- regmatches(eq, regexec("\\\\frac\\{d([^}]+)\\}\\{dt\\} *= *(.*)", eq))[[1]]
      
      if (length(m) != 3) {
        warning(paste("Skipping malformed equation:", eq))
        next
      }
      
      var <- m[2]
      rhs <- m[3]
      
      if (!nzchar(var) || !nzchar(rhs)) next
      
      rhs_lines <- split_rhs(rhs, max_len)
      
      # First line
      out <- c(out, sprintf("\\frac{d%s}{dt} &= %s", var, rhs_lines[1]))
      
      # Continuation lines
      if (length(rhs_lines) > 1) {
        for (line in rhs_lines[-1]) {
          out <- c(out, paste0("&", line))
        }
      }
    }
    if (length(out) == 0) return("% No valid equations")
    paste(out, collapse = " \\\\ \n")
  }
  
  
  # ------------------------------------------------------------------ #
  # --------------- Define initial conditions for ODEs --------------- #
  # ------------------------------------------------------------------ #
  x0_inputs_ODEs <- reactiveVal(list())
  
  # UI for initial conditions (horizontal layout)
  output_ODEs$initial_conditions_ui <- renderUI({
    system <- ode_system_ODEs()
    if (length(system) == 0) return(NULL)
    vars <- sapply(system, function(eq) eq$var)
    tagList(
      tags$span("⚙️ Initial condition", style = "font-weight: bold; font-size: 18px;"),
      # horizontal layout
      tags$div(
        style = "
          display: flex;
          flex-wrap: wrap;
          gap: 12px;
          align-items: center;
        ",
        lapply(vars, function(v) {
          # take default value from default_param_values_ODEs
          default_val <- default_param_values_ODEs[[v]]
          val <- if (!is.null(default_val)) {
            default_val
          } else {
            1
          }
          numericInput(
            inputId = paste0("IC_", v),
            label = paste0(v, "(0)"),
            value = val,
            step = 0.1,
            width = "100px"
          )
        })
      )
    )
  })
  # Observer: automatically initialize newly added variables with default values
  observeEvent(ode_system_ODEs(), {
    system <- ode_system_ODEs()
    if (length(system) == 0) return()
    
    vars <- sapply(system, function(eq) eq$var)
    current_vals <- x0_inputs_ODEs()
    
    # Add any missing variables with their default values
    for (v in vars) {
      if (is.null(current_vals[[v]])) {
        current_vals[[v]] <- default_param_values_ODEs[[v]] %||% 1
      }
    }
    x0_inputs_ODEs(current_vals)
  })
  
  # Update if initial conditions are changed
  observeEvent(
    lapply(ode_system_ODEs(), function(eq) input[[paste0("IC_", eq$var)]]),
    {
      system <- ode_system_ODEs()
      if (length(system) == 0) return()
      
      vars <- sapply(system, function(eq) eq$var)
      init_list <- lapply(vars, function(v) {
        val <- input[[paste0("IC_", v)]]
        if (!is.null(val) && !is.na(val)) as.numeric(val) else 1
      })
      names(init_list) <- vars
      x0_inputs_ODEs(init_list)
    },
    ignoreNULL = TRUE
  )
  
  
  # ------------------------------------------------------------------ #
  # --------------------------- Read Excel --------------------------- #
  # ------------------------------------------------------------------ #
  param_data <- reactive({
    req(input$file_excel_ODEs)
    
    df <- read_excel(input$file_excel_ODEs$datapath)
    # Clear column names
    colnames(df) <- gsub("\\s+", "", trimws(colnames(df)))
    # Convert all numeric columns (except Date)
    num_cols <- setdiff(colnames(df), "Date")
    df <- df %>% dplyr::mutate(dplyr::across(all_of(num_cols), as.numeric))
    # Auxiliary function for converting Date
    convert_date <- function(d) {
      if (is.null(d)) return(NULL)
      d_non_na <- d[!is.na(d)]
      if (length(d_non_na) == 0) return(d)
      if (is.numeric(d)) {
        if (mean(d_non_na) > 1e9) { # Unix timestamp
          as.Date(as.POSIXct(d, origin = "1970-01-01", tz = "UTC"))
        } else { # Excel serial
          as.Date(d, origin = "1899-12-30")
        }
      } else if (is.double(d)) {
        as.Date(d, origin = "1970-01-01")
      } else if (is.character(d)) {
        try_formats <- c("%d/%m/%Y", "%Y-%m-%d", "%m/%d/%Y")
        for (fmt in try_formats) {
          converted <- as.Date(d, format = fmt)
          if (all(!is.na(converted))) return(converted)
        }
        stop("Cannot convert Date column")
      } else d
    }
    if ("Date" %in% colnames(df)) df$Date <- convert_date(df$Date)
    # Define time column for ODEs
    if ("Hours" %in% colnames(df)) {
      df$time <- df$Hours
    } else if ("Days" %in% colnames(df)) {
      df$time <- df$Days
    } else {
      df$time <- seq_len(nrow(df))
    }
    df
  })
  
  output_ODEs$preview_table_ODEs <- DT::renderDataTable({
    req(df <- param_data())
    df
  }, 
  options = list(
    pageLength = 5, 
    lengthMenu = c(5,10,20,50), 
    scrollX = TRUE))
  
  
  # ------------------------------------------------------------------ #
  # ------------- Check equation consistency (x in dx/dt) ------------ #
  # ------------------------------------------------------------------ #
  check_state_presence <- function(ode_system) {
    if (length(ode_system) == 0) {
      return(list(ok = FALSE, message = "No equations in the system.", details = NULL))
    }
    
    results <- vector("list", length(ode_system))
    
    for (i in seq_along(ode_system)) {
      eq  <- ode_system[[i]]
      var <- eq$var
      
      expr_chr <- gsub("\\s+", "", paste0(deparse(eq$expr), collapse = ""))
      tokens <- unlist(strsplit(expr_chr, "(?<=\\W)|(?=\\W)", perl = TRUE))
      present <- var %in% tokens
      
      results[[i]] <- list(variable = var, present = present)
    }
    ok_all <- all(vapply(results, `[[`, logical(1), "present"))
    list(ok = ok_all, details = results)
  }
  
  state_check <- reactive({
    req(ode_system_ODEs())
    check_state_presence(ode_system_ODEs())
  })
  
  state_messages <- reactive({
    res <- state_check()
    if (is.null(res$details)) return(NULL)
    
    # Build a list of messages for each variable
    lapply(res$details, function(x) {
      if (x$present) {
        paste0("<b>Variable check:</b>The state variable ", x$variable, " is correctly present in its equation.")
      } else {
        paste0("<b>Variable check:</b>ERROR: The state variable ", x$variable, " is missing from its equation.")
      }
    })
  })
  
  build_state_message <- function(variable, present) {
    if (present) {
      text_plain <- sprintf("The state variable %s is correctly present in its equation.", variable)
    } else {
      text_plain <- sprintf("ERROR: The state variable %s is missing from its equation.", variable)
    }
    
    # Text in HTML (app)
    if (present) {
      html <- sprintf(
        "<div style='background-color:#d4edda; color:green; border:1px solid #c3e6cb; padding:10px; border-radius:5px; margin-top:5px;'>
       <b>Variable check:</b> The state variable %s is correctly present in its equation.
       </div>", variable)
    } else {
      html <- sprintf(
        "<div style='background-color:#f8d7da; color:red; border:1px solid #f5c6cb; padding:10px; border-radius:5px; margin-top:5px;'>
       <b>Variable check:</b> ERROR: The state variable %s is missing from its equation.
       </div>", variable)
    }
    
    # LaTeX (for PDF)
    if (present) {
      latex <- sprintf(
        "\\textbf{Variable check:} The state variable  $%s$ is correctly present in its equation.",
        variable)
    } else {
      latex <- sprintf(
        "\\textbf{Variable check:} \\textcolor{red}{ERROR: The state variable $%s$ is missing from its equation.}",
        variable)
    }
    list(html = html, latex = latex, plain = text_plain)
  }
  
  output_ODEs$ODEs_b_check_alert <- renderUI({
    res <- state_check()
    if (is.null(res$details)) return(NULL)
    
    msgs <- lapply(res$details, function(x) {
      build_state_message(x$variable, x$present)$html
    })
    do.call(tagList, lapply(msgs, function(m) withMathJax(HTML(m))))
  })
  
  state_check_latex <- reactive({
    res <- state_check()
    if (is.null(res$details)) return("")
    
    lines <- vapply(
      res$details,
      function(x) {
        build_state_message(x$variable, x$present)$latex
      },
      character(1)
    )
    paste(lines, collapse = " \\\\ ")
  })
  
  observe({
    eqs <- ode_system_ODEs()
    msgs <- state_messages()
    
    # If nothing yet -> disable
    if (length(eqs) == 0 || is.null(msgs)) {
      shinyjs::disable("run_chain_ODEs")
      return()
    }
    # Unit errors
    unit_error <- any(sapply(eqs, function(eq) {
      uc <- eq$unit_check
      is.null(uc) || !nzchar(uc) || grepl("ERROR", uc, ignore.case = TRUE)
    }))
    # State errors
    state_error <- any(grepl("ERROR", msgs))
    # Final decision
    if (unit_error || state_error) {
      shinyjs::disable("run_chain_ODEs")
    } else {
      shinyjs::enable("run_chain_ODEs")
    }
  })
  
  
  # ------------------------------------------------------------------ #
  # ------------------------ Simulation  ----------------------------- #
  # ------------------------------------------------------------------ #
  observe({
    if (isTRUE(input$no_external_file)) {
      updateSliderInput(
        session,
        "plot_range_ODEs",
        min = 0,
        max = 365,
        value = c(0, 1),
        step = 1
      )
      return()
    }
    
    df <- param_data()
    req(df)
    
    if ("Days" %in% colnames(df)) {
      min_val <- min(df$Days, na.rm = TRUE)
      max_val <- max(df$Days, na.rm = TRUE)
    } else {
      min_val <- 0
      max_val <- nrow(df) - 1
    }
    
    updateSliderInput(
      session,
      "plot_range_ODEs",
      min = min_val,
      max = max_val,
      value = c(min_val, max_val),
      step = 1
    )
  })
  
  # Dynamic slider
  observe({
    # Simulation without excel
    if (isTRUE(input$no_external_file)) {
      updateSliderInput(
        session,
        "plot_range_ODEs",
        min = 0,
        max = 365,
        value = c(0, 1),
        step = 1
      )
      return()
    }
    
    # Simulation with excel
    df <- param_data()
    req(df, nrow(df) > 0)
    
    if ("Days" %in% colnames(df)) {
      min_val <- 0  
      max_val <- max(df$Days, na.rm = TRUE)
    } else if ("Hours" %in% colnames(df)) {
      min_val <- 0
      max_val <- max(df$Hours / 24, na.rm = TRUE)
    } else {
      min_val <- 0
      max_val <- nrow(df) - 1
    }
    updateSliderInput(
      session,
      "plot_range_ODEs",
      min = min_val,
      max = max_val,
      value = c(min_val, max_val),
      step = 1
    )
  })
  
  # Reactive time range
  time_range_ODEs <- reactive({
    req(input$plot_range_ODEs)
    input$plot_range_ODEs
  })
  
  # Compile ODE system
  compiled_ode_system <- reactive({
    ode_sys <- ode_system_ODEs()
    req(ode_sys, length(ode_sys) > 0)
    
    state_names <- vapply(ode_sys, `[[`, character(1), "var")
    
    ode_exprs <- setNames(
      lapply(ode_sys, function(eq) {
        if (is.character(eq$expr)) {
          parse(text = eq$expr)[[1]]
        } else {
          eq$expr
        }
      }),
      state_names
    )
    list(
      state_names = state_names,
      ode_exprs   = ode_exprs
    )
  })
  
  # Derivative function
  deriv_func_ODE <- reactive({
    comp <- compiled_ode_system()
    req(comp)
    
    state_names <- comp$state_names
    ode_exprs   <- comp$ode_exprs
    
    function(t, state, parms) {
      env <- new.env(parent = baseenv())
      list2env(parms, env)
      list2env(as.list(state), env)
      env$t <- t
      dx <- vapply(state_names, function(nm) {
        tryCatch(
          eval(ode_exprs[[nm]], envir = env),
          error = function(e) NA_real_
        )
      }, numeric(1))
      list(dx)
    }
  })
  
  observe({
    # Only using excel
    df <- param_data()
    req(df)
    
    if (isTRUE(input$no_external_file)) return()
    if (is.null(df) || nrow(df) == 0) return()
    
    params <- params_selected()
    
    for (p in names(params)) {
      if (p %in% colnames(df)) {
        val <- df[[p]][1]
        
        if (!is.null(val) && !is.na(val)) {
          updateNumericInput(
            session,
            inputId = paste0("param_val_", p),
            value = val
          )
        }
      }
    }
  })
  
  sol_chain_data_ODEs <- eventReactive(input$run_chain_ODEs, {
    req(params_selected(), x0_inputs_ODEs(), input$method)
    
    no_file <- isTRUE(input$no_external_file)
    
    param_vals <- params_selected()
    comp <- compiled_ode_system()
    state_names <- comp$state_names
    deriv_func <- deriv_func_ODE()
    
    ode_sys <- ode_system_ODEs()
    ode_vars <- unique(unlist(lapply(ode_sys, function(eq) all.vars(eq$expr))))
    
    # Input data
    if (no_file) {
      
      df_inputs <- NULL
      input_vars <- setdiff(ode_vars, state_names)
      slider <- input$plot_range_ODEs
      
      if (is.null(slider) || length(slider) != 2) {
        slider <- c(0, 1)
      } else {
        slider[1] <- 0
      }
      time_vec <- seq(slider[1], slider[2], by = 1)
    } else {
      df_inputs <- param_data()
      req(df_inputs)
      
      input_vars <- setdiff(
        intersect(ode_vars, colnames(df_inputs)),
        state_names
      )
      
      time_vec <- if ("Hours" %in% names(df_inputs)) {
        t <- df_inputs$Hours / 24
        t - t[1] 
      } else if ("Days" %in% names(df_inputs)) {
        t <- df_inputs$Days
        t - t[1] 
      } else {
        seq(0, nrow(df_inputs) - 1)
      }
    }
    
    # Initial conditions
    x0_list <- x0_inputs_ODEs()
    if (!isTRUE(no_file) && exists("df_inputs") && !is.null(df_inputs) && nrow(df_inputs) > 0) {
      for (s in state_names) {
        if (s %in% colnames(df_inputs)) {
          val <- df_inputs[[s]][1]
          
          if (!is.null(val) && !is.na(val)) {
            x0_list[[s]] <- val
          }
        }
      }
    }
    
    for (s in state_names) {
      if (is.null(x0_list[[s]]) || is.na(x0_list[[s]])) {
        x0_list[[s]] <- 0
      }
    }
    
    x_init_vec <- setNames(
      as.numeric(x0_list[state_names]),
      state_names
    )

    # Base parameters
    base_params <- setNames(
      lapply(names(param_vals), function(p) {
        # take first excel row info
        if (p %in% colnames(df_inputs)) {
          val <- df_inputs[[p]][1]
          if (!is.null(val) && !is.na(val)) {
            return(val)
          }
        }
        # Param value from UI
        val_ui <- input[[paste0("param_val_", p)]]
        if (!is.null(val_ui) && !is.na(val_ui)) {
          return(val_ui)
        }
        # Default value
        param_vals[[p]]
      }),
      names(param_vals)
    )
    
    # Perturbations
    pert_list <- lapply(
      names(param_vals),
      function(p) get_param_value(p, param_vals[[p]])
    )
    
    names(pert_list) <- names(param_vals)
    n_runs <- max(vapply(pert_list, length, integer(1)))
    
    pert_list <- lapply(pert_list, function(v) {
      if (length(v) == 1) rep(v, n_runs) else v
    })
    
    param_sets <- rbind(
      data.frame(base_params, Run = 1),
      data.frame(pert_list, Run = seq_len(n_runs) + 1)
    )
    
    varying_params <- names(pert_list)[
      vapply(pert_list, function(v) length(unique(v)) > 1, logical(1))
    ]
    
    # Simulation loop
    all_runs <- vector("list", nrow(param_sets))
    
    for (i in seq_len(nrow(param_sets))) {
      params_i <- as.list(param_sets[i, names(base_params), drop = FALSE])
      run_id <- param_sets$Run[i]
      
      label_i <- if (i == 1) {
        "Baseline"
      } else {
        paste0(
          "Run ", i - 1,
          if (length(varying_params) > 0) {
            paste0(
              " (",
              paste(
                paste0(
                  varying_params, "=",
                  signif(unlist(params_i[varying_params]), 4)
                ),
                collapse = ", "
              ),
              ")"
            )
          } else ""
        )
      }
      
      # tooltip
      param_text_i <- if (i == 1 || length(varying_params) == 0) {
        ""
      } else {
        paste(
          paste0(
            varying_params, " = ",
            signif(unlist(params_i[varying_params]), 5)
          ),
          collapse = "<br>"
        )
      }
      x_curr <- x_init_vec
      t_curr <- time_vec[1]
      
      sim_rows <- list()
      
      # Save initial state (t = 0)
      sim_rows[[1]] <- data.frame(
        time = t_curr,
        Run = run_id,
        Label = label_i,
        Params = param_text_i,
        t(x_curr),
        stringsAsFactors = FALSE
      )
      
      for (k in 2:length(time_vec)) {
        t_next <- time_vec[k]
        
        # inputs
        if (no_file) {
          row_inputs <- list()
        } else {
          if (length(input_vars) > 0) {
            row_inputs <- as.list(df_inputs[k, input_vars, drop = FALSE])
          } else {
            row_inputs <- list()
          }
        }
        
        parms_k <- c(params_i, row_inputs)
        times <- seq(t_curr, t_next, length.out = 50)
        
        out <- tryCatch(
          as.data.frame(
            ode(
              y = x_curr,
              times = times,
              func = deriv_func,
              parms = parms_k,
              method = input$method
            )
          ),
          error = function(e) NULL
        )
        
        if (!is.null(out) && nrow(out) > 1) {
          x_curr <- setNames(
            as.numeric(out[nrow(out), state_names]),
            state_names
          )
        }
        
        t_curr <- t_next
        
        sim_rows[[k]] <- data.frame(
          time = t_curr,
          Run = run_id,
          Label = label_i,
          Params = param_text_i,
          t(x_curr),
          stringsAsFactors = FALSE
        )
      }
      all_runs[[i]] <- do.call(rbind, sim_rows)
    }
    
    sim_df_all <- do.call(rbind, all_runs)
    
    # Tooltip
    sim_df_all$tooltip <- vapply(
      seq_len(nrow(sim_df_all)),
      function(i) {
        state_text <- paste(
          paste0(
            state_names, ": ",
            signif(as.numeric(sim_df_all[i, state_names]), 6)
          ),
          collapse = "<br>"
        )
        
        param_text <- sim_df_all$Params[i]
        
        if (!is.null(param_text) && param_text != "") {
          param_block <- paste0("<br>", param_text)
        } else {
          param_block <- ""
        }
        
        paste0(
          "time: ", signif(sim_df_all$time[i], 4),
          "<br>",
          state_text,
          param_block
        )
      },
      character(1)
    )
    
    list(
      all_df = sim_df_all,
      state_names = state_names,
      df_inputs_subset = df_inputs,
      input_vars = input_vars,
      n_runs = nrow(param_sets)
    )
  })
  
  
  # ------------------------------------------------------------------ #
  # ---------------------- Plots for PDF and APP --------------------- #
  # ------------------------------------------------------------------ #
  thin_run <- function(df, max_points = 200) {
    if (is.null(df) || nrow(df) == 0) return(df)
    
    df <- dplyr::arrange(df, Run, time)
    df %>%
      dplyr::group_by(Run, Variable) %>%
      dplyr::group_modify(~{
        n <- nrow(.x)
        
        if (n == 0) return(.x)
        if (n <= max_points) return(.x)
        
        idx <- unique(round(seq(1, n, length.out = max_points)))
        .x[idx, , drop = FALSE]
      }) %>%
      dplyr::ungroup()
  }
  
  prepare_plot_data_ODEs <- function(sim, max_points = 200) {
    df <- sim$all_df
    df_inputs <- sim$df_inputs_subset
    
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
      stop("Simulation returned empty data")
    }
    
    if (is.null(df_inputs) || !is.data.frame(df_inputs) || nrow(df_inputs) == 0) {
      df_inputs <- data.frame(Date = seq_len(nrow(df)))
    }
    
    if (!"time" %in% colnames(df)) df$time <- seq_len(nrow(df))
    if (!"Date" %in% colnames(df_inputs)) df_inputs$Date <- seq_len(nrow(df_inputs))
    if (!"Run" %in% colnames(df)) df$Run <- 1
    if (!"is_baseline" %in% colnames(df)) df$is_baseline <- df$Run == 1
    
    if (!"Label" %in% colnames(df)) {
      df$Label <- ifelse(df$Run == 1, "Baseline", paste0("Run ", df$Run))
    }
    
    df$Run <- factor(df$Run)
    state_names <- sim$state_names
    input_vars <- setdiff(sim$input_vars, state_names)

    if (length(state_names) == 0) {
      stop("No state variables found")
    }
    
    df_long <- tidyr::pivot_longer(
      df,
      cols = all_of(state_names),
      names_to = "Variable",
      values_to = "Value",
      values_drop_na = FALSE
    )
    
    if (!"tooltip" %in% colnames(df_long)) {
      df_long$tooltip <- paste0(
        "time: ", signif(df_long$time, 4),
        "<br>", df_long$Variable, ": ", signif(df_long$Value, 4)
      )
    }
    
    df_long_pert <- df_long[!df_long$is_baseline, , drop = FALSE]
    df_long_base <- df_long[df_long$is_baseline, , drop = FALSE]
    
    df_long_pert_thin <- thin_run(df_long_pert, max_points = max_points)
    
    list(
      df_long_B_pert      = df_long_pert_thin[df_long_pert_thin$Variable == "B", , drop = FALSE],
      df_long_B_base      = df_long_base[df_long_base$Variable == "B", , drop = FALSE],
      df_long_other_pert  = df_long_pert_thin[df_long_pert_thin$Variable != "B", , drop = FALSE],
      df_long_other_base  = df_long_base[df_long_base$Variable != "B", , drop = FALSE],
      df_inputs           = df_inputs,
      state_names         = state_names
    )
  }
  
  get_state_vars <- function(df, state_names) {
    vars <- intersect(state_names, colnames(df))
    if (length(vars) == 0) stop("No state variables found for plotting!")
    vars
  }
  
  # Plotly main (app)
  render_plotly_main_ODEs <- function(plot_data) {
    df_long_B_pert      <- plot_data$df_long_B_pert
    df_long_B_base      <- plot_data$df_long_B_base
    df_long_other_pert  <- plot_data$df_long_other_pert
    df_long_other_base  <- plot_data$df_long_other_base
    
    # Biomass
    p_B <- p_B <- plot_ly(type = "scatter", mode = "lines")
    for (r in unique(df_long_B_pert$Run)) {
      df_r <- df_long_B_pert[df_long_B_pert$Run == r, , drop = FALSE]
      p_B <- p_B %>%
        add_lines(
          data = df_r,
          x = ~time, y = ~Value,
          text = ~tooltip,
          hoverinfo = "text",
          color = I("grey70"),
          line = list(width = 0.6),
          opacity = 0.8,
          showlegend = FALSE
        )
    }
    
    p_B <- p_B %>%
      add_lines(
        data = df_long_B_base,
        x = ~time, y = ~Value,
        text = ~tooltip,
        hoverinfo = "text",
        color = I("red"),
        line = list(width = 2),
        showlegend = FALSE
      ) %>%
      add_markers(
        data = df_long_B_base,
        x = ~time, y = ~Value,
        text = ~tooltip,
        hoverinfo = "text",
        marker = list(color = "red", size = 5),
        showlegend = FALSE
      ) %>%
      layout(
        xaxis = list(
          title = "time (days)",
          showgrid = FALSE,
          showline = TRUE,
          linecolor = "black",
          ticks = "outside",
          zeroline = FALSE
        ),
        yaxis = list(
          title = "B (g)",
          showgrid = FALSE,
          showline = TRUE,
          linecolor = "black",
          ticks = "outside",
          zeroline = FALSE
        ),
        margin = list(t = 20)
      )
    
    ## Data frame with points
    #df_points <- data.frame(
    #  time = c(1, 34, 55, 86,111,119,126,133,139,147,155,162),
    #  Value = c(0.006, 0.825, 3.959, 23.161, 61.262,87.17,133.411,146.294,194.001,201.834,215.667,209.667),
    #  tooltip = c("Start", "Middle", "End")
    #)
    #
    #p_B <- p_B %>%
    #  add_markers(
    #    data = df_points,
    #    x = ~time, y = ~Value,
    #    text = ~tooltip,
    #    hoverinfo = "text",
    #    marker = list(color = "blue", size = 6, line = list(color = "white", width = 1.2)),
    #    showlegend = FALSE
    #  )
    
    ## ---------------------------------------------------------
    #writeMat(
    #  "biomass.mat", 
    #  time = df_long_B_base$time, 
    #  value = df_long_B_base$Value 
    #  )
    #writeMat(
    #  "NO3.mat", 
    #  time = df_long_other_base$time, 
    #  value = df_long_other_base$Value 
    #)
    
    ## generate .mat para baseline+perturbed
    ## --- Prepare baseline ---
    #time_base  <- df_long_B_base$time
    #value_base <- df_long_B_base$Value
    
    ## --- Prepare perturbations ---
    #time_pert  <- df_long_B_pert$time
    #value_pert <- df_long_B_pert$Value
    #run_id     <- as.numeric(as.factor(df_long_B_pert$Run))
    
    ## --- Save to .mat ---
    #writeMat(
    #  "biomass_perturbed.mat",
    #  time_base  = time_base,
    #  value_base = value_base,
    #  time_pert  = time_pert,
    #  value_pert = value_pert,
    #  run_id     = run_id
    #)
    ## ---------------------------------------------------------
    
    
    # Other variables
    other_vars <- setdiff(
      unique(c(df_long_other_pert$Variable, df_long_other_base$Variable)),
      plot_data$state_names
    )
    other_vars <- unique(c(df_long_other_pert$Variable, df_long_other_base$Variable))
    
    panel_plots <- lapply(other_vars, function(var) {
      df_pert_var <- df_long_other_pert[df_long_other_pert$Variable == var, ]
      df_base_var <- df_long_other_base[df_long_other_base$Variable == var, ]
      
      var_unit  <- if (var %in% names(units)) unit_to_label(units[[var]]) else ""
      var_label <- paste0(var, var_unit)
      
      p <- plot_ly(type = "scatter", mode = "lines")
      
      for (r in unique(df_pert_var$Run)) {
        df_r <- df_pert_var[df_pert_var$Run == r, , drop = FALSE]
        p <- p %>%
          add_lines(
            data = df_r,
            x = ~time, y = ~Value,
            text = ~tooltip,
            hoverinfo = "text",
            color = I("grey70"),
            line = list(width = 0.6),
            opacity = 0.8,
            showlegend = FALSE
          )
      }
      
      p <- p %>%
        add_lines(
          data = df_base_var,
          x = ~time, y = ~Value,
          text = ~tooltip,
          hoverinfo = "text",
          color = I("red"),
          line = list(width = 2),
          showlegend = FALSE
        ) %>%
        add_markers(
          data = df_base_var,
          x = ~time, y = ~Value,
          text = ~tooltip,
          hoverinfo = "text",
          marker = list(color = "red", size = 5),
          showlegend = FALSE
        ) %>%
        layout(
          xaxis = list(
            title = "time (days)",
            showgrid = FALSE,
            showline = TRUE,
            linecolor = "black",
            ticks = "outside",
            zeroline = FALSE
          ),
          yaxis = list(
            title = var_label,
            showgrid = FALSE,
            showline = TRUE,
            linecolor = "black",
            ticks = "outside",
            zeroline = FALSE
          ),
          margin = list(t = 20)
        )
      p
    })
    
    panel_plots <- Filter(Negate(is.null), panel_plots)
    
    if (length(panel_plots) == 0) return(p_B)
    
    if (length(panel_plots) == 1) {
      p_other <- panel_plots[[1]]
    } else {
      p_other <- subplot(
        panel_plots,
        nrows  = length(panel_plots),
        shareX = TRUE,
        titleX = TRUE,
        titleY = TRUE,
        margin = 0.02
      )
      
      writeMat(
        "biomass_other.mat", 
        time = df_long_B_base$time, 
        value = df_long_B_base$Value 
      )
    }
    
    subplot(
      p_B,
      p_other,
      nrows   = 2,
      heights = c(0.70, 0.30),
      margin  = 0.05,
      titleX  = TRUE,
      titleY  = TRUE
    )
  }
  
  # ggplot main (PDF)
  render_gg_main_ODEs <- function(plot_data) {
    df_long_B_pert      <- plot_data$df_long_B_pert
    df_long_B_base      <- plot_data$df_long_B_base
    df_long_other_pert  <- plot_data$df_long_other_pert
    df_long_other_base  <- plot_data$df_long_other_base
    
    # Biomass
    p_B <- ggplot() +
      geom_line(
        data = df_long_B_pert,
        aes(x = time, y = Value, group = Run),
        color = "grey70",
        linewidth = 0.35,
        alpha = 0.7
      ) +
      geom_line(
        data = df_long_B_base,
        aes(x = time, y = Value),
        color = "red",
        linewidth = 1
      ) +
      geom_point(
        data = df_long_B_base,
        aes(x = time, y = Value),
        color = "red",
        size = 2
      ) +
      labs(x = "t (days)", y = "B (g)") +
      theme_minimal(base_size = 9) +
      guides(color = "none") +
      theme(
        panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        axis.ticks = element_line(color = "black")
      )
    
    # Other variables
    other_vars <- unique(c(df_long_other_pert$Variable, df_long_other_base$Variable))
    
    panel_plots <- lapply(other_vars, function(var) {
      df_var_pert <- df_long_other_pert[df_long_other_pert$Variable == var, ]
      df_var_base <- df_long_other_base[df_long_other_base$Variable == var, ]
      
      var_unit <- if (var %in% names(units)) unit_to_label(units[[var]]) else ""
      
      ggplot() +
        geom_line(
          data = df_var_pert,
          aes(x = time, y = Value, group = interaction(Run, Label)),
          color = "grey70",
          linewidth = 0.35,
          alpha = 0.7
        ) +
        geom_line(
          data = df_var_base,
          aes(x = time, y = Value),
          color = "red",
          linewidth = 1
        ) +
        geom_point(
          data = df_var_base,
          aes(x = time, y = Value),
          color = "red",
          size = 2
        ) +
        labs(x = "t (days)", y = paste0(var, var_unit)) +
        theme_minimal(base_size = 9) +
        guides(color = "none") +
        theme(
          panel.grid = element_blank(),
          axis.line = element_line(color = "black"),
          axis.ticks = element_line(color = "black")
        )
    })
    c(list(p_B), panel_plots)
  }
  
  render_gg_inputs_ODEs <- function(plot_data, input_vars) {
    df_inputs  <- plot_data$df_inputs
    input_vars <- setdiff(
      input_vars,
      plot_data$state_names
    )
    
    if (is.null(df_inputs) || nrow(df_inputs) == 0 || length(input_vars) == 0) {
      return(list())
    }
    
    if ("Date" %in% names(df_inputs)) {
      x_vals <- df_inputs$Date
      if (!inherits(x_vals, "Date")) x_vals <- as.Date(x_vals)
      x_label <- "Date"
    } else if ("Days" %in% names(df_inputs)) {
      x_vals <- df_inputs$Days
      x_label <- "Days"
    } else {
      x_vals <- seq_len(nrow(df_inputs)) - 1   # 🔥 empieza en 0
      x_label <- "Index"
    }
    
    plots <- lapply(seq_along(input_vars), function(i) {
      param <- input_vars[i]
      
      if (!param %in% names(df_inputs)) return(NULL)
      
      y_vals <- as.numeric(df_inputs[[param]])
      if (length(y_vals) == 0 || all(is.na(y_vals))) return(NULL)
      
      param_unit <- if (param %in% names(units)) {
        unit_to_label(units[[param]])
      } else ""
      
      df_plot <- data.frame(x = x_vals, y = y_vals)
      
      ggplot(df_plot, aes(x = x, y = y)) +
        geom_line(color = "black", linewidth = 0.35) +
        labs(
          y = paste0(param, param_unit),
          x = ifelse(i == length(input_vars), x_label, "")
        ) +
        theme_classic(base_size = 9) +
        theme(
          axis.line = element_line(color = "black"),
          axis.ticks = element_line(color = "black"),
          panel.grid = element_blank()
        )
    })
    Filter(Negate(is.null), plots)
  }
  
  # Plotly inputs (app)
  render_plotly_inputs_ODEs <- function(plot_data, input_vars, max_points = 500) {
    df <- plot_data$df_inputs
    
    # No excel -> no need to plot
    if (is.null(df) || nrow(df) == 0 || length(input_vars) == 0) {
      #return(plotly::plotly_empty())
      return(NULL)
    }
    if ("Date" %in% colnames(df)) {
      x_data <- df$Date
      if (!inherits(x_data, "Date")) x_data <- as.Date(x_data)
      x_label <- "Date"
    } else if ("Days" %in% colnames(df)) {
      x_data <- df$Days
      x_label <- "Days"
    } else {
      x_data <- seq_len(nrow(df))
      x_label <- "Row"
    }
    
    n_rows <- nrow(df)
    if (n_rows > max_points) {
      idx    <- seq(1, n_rows, by = ceiling(n_rows / max_points))
      df     <- df[idx, , drop = FALSE]
      x_data <- x_data[idx]
    }
    
    plots <- lapply(seq_along(input_vars), function(i) {
      param <- input_vars[i]
      if (!param %in% colnames(df)) return(NULL)
      
      param_unit  <- if (param %in% names(units)) unit_to_label(units[[param]]) else ""
      param_label <- paste0(param, param_unit)
      
      plot_ly(
        x = x_data,
        y = df[[param]],
        type = "scattergl",
        mode = "lines",
        line = list(color = "gray40", width = 1),
        text = paste0(param, ": ", signif(df[[param]], 4)),
        hoverinfo = "text"
      ) %>%
        layout(
          yaxis = list(
            title     = param_label,
            showgrid  = FALSE,
            showline  = TRUE,
            zeroline  = FALSE,
            ticks     = "outside"
          ),
          xaxis = list(
            title     = if (i == length(input_vars)) x_label else "",
            showgrid  = FALSE,
            showline  = TRUE,
            zeroline  = FALSE,
            ticks     = "outside"
          ),
          showlegend    = FALSE,
          plot_bgcolor  = "white",
          paper_bgcolor = "white",
          margin        = list(l = 60, r = 10, t = 10, b = 30)
        )
    })
    
    plots <- Filter(Negate(is.null), plots)
    if (length(plots) == 0) return(plotly::plotly_empty())
    
    subplot(plots, nrows = length(plots), shareX = TRUE, titleY = TRUE)
  }
  
  # Outputs (app)
  output_ODEs$right_main_ODEs <- renderPlotly({
    req(sim_ready()) 
    
    sim <- sol_chain_data_ODEs()
    req(sim)
    
    plot_data <- prepare_plot_data_ODEs(sim)
    render_plotly_main_ODEs(plot_data)
  })
  
  output_ODEs$left_inputs_ODEs <- renderPlotly({
    req(sim_ready()) 
    
    sim <- sol_chain_data_ODEs()
    req(sim)
    
    plot_data <- prepare_plot_data_ODEs(sim)
    
    input_vars <- setdiff(
      intersect(
        colnames(plot_data$df_inputs),
        unique(unlist(lapply(ode_system_ODEs(), function(eq) all.vars(eq$expr))))
      ),
      plot_data$state_names
    )
    render_plotly_inputs_ODEs(plot_data, input_vars)
  })
  
  
  # ------------------------------------------------------------------ #
  # --------- Generate PDF report and Matlab file for AMIGO2 --------- #
  # ------------------------------------------------------------------ #
  observeEvent(input$run_chain_ODEs, {
    req(!isTRUE(rv$rendering))
    rv$rendering <- TRUE
    on.exit(rv$rendering <- FALSE, add = TRUE)
    
    progress <- shiny::Progress$new()
    progress$set(message = "⏳ Running simulations...", value = 0)
    
    start_time <- Sys.time()
    
    sim <- sol_chain_data_ODEs()
    req(sim)
    
    df <- sim$all_df
    df_inputs <- sim$df_inputs_subset

    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
      showNotification("Simulation returned empty data", type = "error")
      return(NULL)
    }
    
    if (is.null(df_inputs) || !is.data.frame(df_inputs) || nrow(df_inputs) == 0) {
      df_inputs <- data.frame(
        Date = seq_len(nrow(df))
      )
    }
    
    # ensure required columns
    if (!"time" %in% colnames(df)) {
      df$time <- seq_len(nrow(df))
    }
    if (!"Date" %in% colnames(df_inputs)) {
      df_inputs$Date <- seq_len(nrow(df_inputs))
    }
    if (!"Run" %in% colnames(df)) df$Run <- 1
    if (!"is_baseline" %in% colnames(df)) df$is_baseline <- df$Run == 1
    
    df$Run <- factor(df$Run)
    
    if (!"tooltip" %in% colnames(df)) {
      state_names <- sim$state_names
      
      df$tooltip <- apply(df[, state_names, drop = FALSE], 1, function(row) {
        paste(
          paste0(names(row), ": ", signif(row, 4)),
          collapse = "<br>"
        )
      })
    }
    
    progress$inc(0.2, detail = "Preparing data...")
    
    # build plots
    plot_data <- tryCatch({
      prepare_plot_data_ODEs(sim)
    }, error = function(e) {
      showNotification("Error preparing plot data", type = "error")
      return(NULL)
    })
    
    req(plot_data)
    ode_sys <- ode_system_ODEs()
    
    p_main <- tryCatch({
      render_gg_main_ODEs(plot_data)
    }, error = function(e) NULL)
    
    input_vars <- intersect(
      colnames(df_inputs),
      unique(unlist(lapply(ode_sys, function(eq) all.vars(eq$expr))))
    )
    
    input_plots <- tryCatch({
      render_gg_inputs_ODEs(plot_data, input_vars)
    }, error = function(e) list())

    # save heavy objects to .rds
    tmp_main <- tempfile(fileext = ".rds")
    tmp_inputs <- tempfile(fileext = ".rds")
    tmp_df <- tempfile(fileext = ".rds")
    tmp_df_inputs <- tempfile(fileext = ".rds")
    
    saveRDS(p_main, tmp_main)
    saveRDS(input_plots, tmp_inputs)
    saveRDS(df, tmp_df)
    saveRDS(df_inputs, tmp_df_inputs)
    
    progress$inc(0.6, detail = "Preparing PDF parameters...")
    
    # initial conditions
    state_vars <- sapply(ode_sys, function(eq) eq$var)
    initial_conditions <- setNames(
      lapply(state_vars, function(v) input[[paste0("IC_", v)]] %||% 0),
      state_vars
    )
    
    # prepare paths
    ts <- format(Sys.time(), "%Y%m%d%H%M%S")
    final_name <- paste0("report_changing_env_", ts, ".pdf")
    
    www_dir <- normalizePath("www", mustWork = TRUE)
    final_pdf_path <- file.path(www_dir, final_name)
    
    tmp_dir <- tempfile("pdf_tmp_")
    dir.create(tmp_dir, showWarnings = FALSE)
    tmp_pdf_path <- file.path(tmp_dir, final_name)
    
    temp_report <- tempfile(fileext = ".Rmd")
    file.copy("report_changing_env.Rmd", temp_report, overwrite = TRUE)
    
    progress$set(value = 0.8, detail = "Rendering PDF...")
    
    # background process
    job <- callr::r_bg(
      func = function(temp_report, tmp_pdf_path, params_list) {
        tryCatch({
          rmarkdown::render(
            input = temp_report,
            output_format = rmarkdown::pdf_document(
              latex_engine = "pdflatex"
            ),
            output_file = basename(tmp_pdf_path),
            output_dir  = dirname(tmp_pdf_path),
            params      = params_list,
            envir       = new.env(parent = globalenv())
          )
        }, error = function(e) {
          writeLines(as.character(e), file.path(dirname(tmp_pdf_path), "error_log.txt"))
        })
      },
      args = list(
        temp_report = temp_report,
        tmp_pdf_path = tmp_pdf_path,
        params_list = list(
          date = Sys.Date(),
          latex_equation = paste0(
            "\\begin{align*}\n",
            split_latex_system(equation_system_ODEs(), max_len = 110),
            "\n\\end{align*}"
          ),
          state_messages = state_check_latex(),
          final_unit = unit_check_latex(),
          initial_conditions = initial_conditions,
          
          bio_pars = unname(bio_store$pars),
          bio_vals = unname(bio_store$vals),
          bio_desc = unname(bio_store$descp),
          bio_vary = unname(bio_store$vary),
          bio_pct  = unname(bio_store$pct),
          
          env_pars = unname(env_store$pars),
          env_vals = unname(env_store$vals),
          env_desc = unname(env_store$descp),
          env_vary = unname(env_store$vary),
          env_pct  = unname(env_store$pct),
          
          inp_pars = unname(inp_store$pars),
          inp_vals = unname(inp_store$vals),
          inp_desc = unname(inp_store$descp),
          
          man_pars = unname(man_store$pars),
          man_vals = unname(man_store$vals),
          man_desc = unname(man_store$descp),
          man_vary = unname(man_store$vary),
          man_pct  = unname(man_store$pct),
          
          num_simulations_ODEs = input$num_simulations_ODEs %||% 1,
          int_methods = paste(unname(input$method), collapse = ", "),
          
          main_plot_path = tmp_main,
          input_plots_path = tmp_inputs,
          df_path = tmp_df,
          df_inputs_path = tmp_df_inputs
        )
      )
    )
    
    # polling until done
    obs_id <- observe({
      invalidateLater(1000, session)
      
      if (job$is_alive()) return()
      
      isolate({
        progress$close()
        
        if (file.exists(tmp_pdf_path)) {
          file.copy(tmp_pdf_path, final_pdf_path, overwrite = TRUE)
          
          shinyjs::runjs(sprintf(
            "window.open('%s?nocache=%s', '_blank')",
            final_name, ts
          ))
        } else {
          showNotification("PDF not generated", type = "error")
          
          err_file <- file.path(tmp_dir, "error_log.txt")
          if (file.exists(err_file)) {
            cat("---- ERROR LOG ----\n")
            cat(readLines(err_file), sep = "\n")
          }
        }
        
        end_time <- Sys.time()
        total_time <- round(difftime(end_time, start_time, units="secs"), 2)
        message("⏳ Total time: ", total_time, " seconds")
      })
      obs_id$destroy()
    })
    
    # ----------------------------------- #
    # --- Generate .m file for AMIGO2 --- #
    # ----------------------------------- #
    state_vars <- sapply(ode_sys, function(eq) eq$var)
    eq_exprs   <- sapply(ode_sys, function(eq) paste(deparse(eq$expr), collapse = ""))
    
    param_names <- c(
      unname(bio_store$pars),
      unname(env_store$pars),
      unname(inp_store$pars),
      unname(man_store$pars)
    )
    
    param_vals <- c(
      unname(bio_store$vals),
      unname(env_store$vals),
      unname(inp_store$vals),
      unname(man_store$vals)
    )
    
    # construct .m file
    m_lines <- c(
      "%============================",
      "% MODEL DEFINITION",
      "%============================",
      paste0("inputs.model.n_st = ", length(state_vars), ";"),
      paste0("inputs.model.n_par = ", length(param_names), ";"),
      "inputs.model.n_stimulus=0;",
      paste0("inputs.model.st_names = char('", paste(state_vars, collapse = "', '"), "');"),
      paste0("inputs.model.par_names = char('", paste(param_names, collapse = "', '"), "');"),
      "inputs.model.stimulus_names=[];",
      "",
      "inputs.model.eqns=... "
    )
    
    # add ODEs
    for (i in seq_along(ode_sys)) {
      var  <- ode_sys[[i]]$var
      expr <- paste(deparse(ode_sys[[i]]$expr), collapse = "")
      
      eq_line <- paste0("d", var, " = ", expr)
      if (i == 1) {
        line <- paste0("   char('", eq_line, "'")
      } else {
        line <- paste0("   '", eq_line, "'")
      }
      if (i < length(ode_sys)) {
        line <- paste0(line, ",...")
      } else {
        line <- paste0(line, ");")
      }
      m_lines <- c(m_lines, line)
    }
    
    m_lines <- c(m_lines, paste0("inputs.model.par = [", paste(param_vals, collapse = " "), "];"))
    
    #  save file
    m_file_path <- file.path(www_dir, paste0("model_changing_env_", ts, ".m"))
    writeLines(m_lines, m_file_path)
    
    matlab_file_path_ODEs(m_file_path)
  })
  
  output_ODEs$download_matlab_ODEs <- downloadHandler(
    filename = function() {
      paste0("model_changing_env_", format(Sys.time(), "%Y%m%d%H%M%S"), ".m")
    },
    content = function(file) {
      req(matlab_file_path_ODEs())
      file.copy(matlab_file_path_ODEs(), file)
    }
  )
  
  observe({
    toggleState("download_matlab_ODEs", !is.null(matlab_file_path_ODEs()))
  })
  
}
