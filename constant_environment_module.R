steady_state_varparsUI <- function() {
  tagList(
    useShinyjs(),
    titlePanel("📊 Constant Environment"),
    fluidRow(
      column(4,
        fluidRow(
          column(6,
            selectizeInput("new_expr_vp_ss", tags$span("Biogeochemical variables", style = "font-weight: bold; font-size: 18px;"), 
                           choices = vapply(ss_vp_expr_list, function(x) x$value, character(1)),
                           options = list(options = ss_vp_expr_list, render = I("{option: function(item, escape) {
                           return '<div title=\"' + item.tooltip + '\">' + escape(item.label) + '</div>';}}"))
            )
          ),
          column(6,
            selectizeInput("alt_expr_vp_ss", tags$span("Environmental functions", style = "font-weight: bold; font-size: 18px;"),
                           choices = vapply(ss_vp_expr_list2, function(x) x$value, character(1)),
                           options = list(options = ss_vp_expr_list2, render = I("{option: function(item, escape) {
                           return '<div title=\"' + item.tooltip + '\">' + escape(item.label) + '</div>';}}"))
            )
          )
        ),
        fluidRow(
          column(6, actionButton("add_expr_vp_ss", "➕ Add expression")),
          column(6, actionButton("add_alt_expr_vp_ss", "➕ Add function"))
        ),
        tags$span("Add by yourself", style = "font-weight: bold; font-size: 18px;"),
        fluidRow(
          column(6,
            tags$label("Your expression", class = "control-label", style = "font-size: 14px;"),
            textInput("manual_expr_vp_ss", NULL, placeholder = "e.g.: a*b+c")
          ),
          column(6,
            tags$label("Choose unit", class = "control-label", style = "font-size: 14px;"),
            # Numerator
            selectInput(
              "manual_unit_num",
              "Numerator",
              choices = c("unitless", "g", "L", "day", "C", "m", "s", "umolphotons", "PSU"),
              selected = "unitless"
            ),
            # Denominator
            selectInput(
              "manual_unit_den",
              "Denominator",
              choices = c("none", "g", "L", "day", "C", "m", "s", "umolphotons", "PSU"),
              selected = "none"
            ),
            # Exponent (para m², 1/m², etc.)
            numericInput(
              "manual_unit_exp",
              "Exponent",
              value = 1,
              min = -5,
              max = 5,
              step = 1
            )
          )
        ),
        actionButton("add_manual_expr_vp_ss", "➕ Add manually"),
        tags$hr(),
        
        actionButton("add_plus_vp_ss", "➕"),
        actionButton("add_minus_vp_ss", "➖"),
        actionButton("add_mult_vp_ss", "✖️"),
        actionButton("div_mult_vp_ss", "➗"),
        actionButton("add_open_paren_vp_ss", "("),
        actionButton("add_close_paren_vp_ss", ")"),
        tags$hr(),
        
        fluidRow(
          column(6,
                 actionButton("reset_all", "🔄 Reload")
          ),
          column(6,
                 downloadButton("download_matlab", "AMIGO2", disabled = TRUE)
          )
        ),
        tags$hr(),
        
        actionButton("run_ss", "▶️ Run simulation"),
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
        sliderInput("plot_range_vp_ss", "Time range (hours)", min = 0, max = 24, value = c(0, 24))
      ),
      
      column(8,
        tags$span("📝 Expression preview", style = "font-weight: bold; font-size: 18px;"),
        div(style = "overflow-x: auto; width: 100%; max-width: 100%; ", uiOutput("latex_output_tab1")),
        
        uiOutput("vp_ss_param_inputs"),
        
        uiOutput("b_check_alert"),
        uiOutput("unit_check_alert"),
        
        tags$span("🔢 Number of simulations", style = "font-weight: bold; font-size: 18px;"),
        div(style = "display: flex; align-items: center; gap: 10px;",
          numericInput("num_simulations", NULL, value = 10, min = 10, step = 1, width = "100px")#,
          #tags$span("⚠️ Be aware of the computational time!", style = "color: red; font-size: 0.8em; font-style: italic;")
          ),
        
        tags$span("⚙️ Initial condition", style = "font-weight: bold; font-size: 18px;"),
        numericInput("x0", "B(0)", value = 0.006),
        
        tags$span("📈 Solution B(t) in grams", style = "font-weight: bold; font-size: 18px;"),
        div(id = "sim_status_div", strong(textOutput("sim_status"))),
        plotlyOutput("vp_sol_plot")
      )
    )
  )
}


# ------------------------------------------------------------------ #
# ----------------------------- SERVER ----------------------------- #
# ------------------------------------------------------------------ #
steady_state_varparsServer <- function(input, output_vp_ss, session, 
                                       reset_trigger = reactiveVal(FALSE),
                                       num_simulations = reactive(input$num_simulations)) {
  params <- ss_vp_default_param_values
  methods <- c("lsoda", "rk4", "ode45", "euler")
  
  # Reactive values for timing
  start_time <- reactiveVal(NULL)
  end_time   <- reactiveVal(NULL)
  
  matlab_file_path <- reactiveVal(NULL)
  
  rv <- reactiveValues(rendering = FALSE)
  
  expr_parts_vp_ss <- reactiveVal(list())
  params <- reactiveVal(list())
  prev_expr_vp_ss   <- reactiveVal("")
  accum_latex_vp_ss <- reactiveVal("")
  B_message <- reactiveVal(NULL)
  unit_message <- reactiveVal(NULL)
  rv_vp <- reactiveValues(reset = FALSE)
  
  build_latex_dict <- function(...) {
    lists <- list(...)
    dict <- list()
    for (lst in lists) {
      for (item in lst) {
        dict[[item$value]] <- item$latex
      }
    }
    dict
  }
  
  latex_dict <- build_latex_dict(
    ss_vp_expr_list,
    ss_vp_expr_list2
  )
  
  observeEvent(reset_trigger(), {
    if (reset_trigger()) {
      reset_all_state()
      reset_trigger(FALSE)
    }
  })

  # Add operation parts
  observeEvent(input$add_plus_vp_ss,        { add_to_expr_vp_ss("op", "+") })
  observeEvent(input$add_minus_vp_ss,       { add_to_expr_vp_ss("op", "-") })
  observeEvent(input$add_mult_vp_ss,        { add_to_expr_vp_ss("op", "*") })
  observeEvent(input$div_mult_vp_ss,        { add_to_expr_vp_ss("op", "/") })
  observeEvent(input$add_open_paren_vp_ss,  { add_to_expr_vp_ss("paren", "(") })
  observeEvent(input$add_close_paren_vp_ss, { add_to_expr_vp_ss("paren", ")") })
  
  # Reset
  observeEvent(input$reset_all, {
    expr_parts_vp_ss(list())
    params(list())
    if (nzchar(accum_latex_vp_ss())){
      accum_latex_vp_ss("")}
    if (nzchar(prev_expr_vp_ss())){
      prev_expr_vp_ss("")}
    if (nzchar(expr_string_vp_ss())){
      expr_string_vp_ss("")}
  })
  
  # Reset all states
  reset_all_state <- function(clear_ui = TRUE) {
    expr_parts_vp_ss(list())
    params(list())
    prev_expr_vp_ss("")
    accum_latex_vp_ss("")
    
    # reset memory stores
    bio_store$pars <- list(); bio_store$vals <- list()
    bio_store$descp <- list(); bio_store$vary <- list(); bio_store$pct <- list()
    
    env_store$pars <- list(); env_store$vals <- list()
    env_store$descp <- list(); env_store$vary <- list(); env_store$pct <- list()
    
    inp_store$pars <- list(); inp_store$vals <- list(); inp_store$descp <- list()
    
    man_store$pars <- list(); man_store$vals <- list()
    man_store$descp <- list(); man_store$vary <- list(); man_store$pct <- list()
    
    int_methods_store$int_method <- list()
    
    B_message(NULL)
    unit_message(NULL)
    
    rv_vp$reset <- TRUE
    
    shinyjs::enable("run_ss")
  }
  
  # Reset all button
  observeEvent(input$reset_all, {
    reset_all_state(clear_ui = TRUE)  # clear memory + UI
  })
  
  observeEvent(input$run_ss, {
    rv_vp$reset <- FALSE
  })
  
  
  # ------------------------------------------------------------------ #
  # ------------- Generate symbolic and LaTex expression ------------- #
  # ------------------------------------------------------------------ #
  append_to_accum_latex <- function(latex_line) {
    current <- accum_latex_vp_ss()
    if (!nzchar(current)) {
      accum_latex_vp_ss(latex_line)
    } else {
      accum_latex_vp_ss(paste0(current, "\n", latex_line))
    }
  }
  
  # Assemble complete string
  expr_string_vp_ss <- reactive({
    paste(sapply(expr_parts_vp_ss(), function(e) e$value), collapse = " ")
  })
  
  # Detect parameters (letters other than math functions or "x")
  detect_parameters <- function(expr_text_vp_ss) {
    tokens <- unique(str_extract_all(expr_text_vp_ss, "\\b[a-zA-Z]\\w*\\b")[[1]])
    setdiff(tokens, c("x", "t", "sin", "cos", "log", "exp", "abs", "tan", "sqrt"))
  }
  
  observeEvent(expr_parts_vp_ss(), {
    vp_ss_expr <- expr_string_vp_ss()
    symbs <- detect_parameters(vp_ss_expr)
    current <- params()
    
    for (p in symbs) {
      if (is.null(current[[p]])) {
        current[[p]] <- if (!is.null(ss_vp_default_param_values[[p]])) ss_vp_default_param_values[[p]] else 1
      }
    }
    
    # Clear parameters that no longer appear
    current <- current[names(current) %in% symbs]
    params(current)
  })
  
  add_to_expr_vp_ss <- function(type, value, source = NULL) {
    current <- expr_parts_vp_ss()
    expr_parts_vp_ss(append(current, list(list(type = type, value = value, source = source))))
  }
  
  observeEvent(input$add_expr_vp_ss, {
    add_to_expr_vp_ss("vp_ss_expr", input$new_expr_vp_ss, source = "biogeo")
  })
  observeEvent(input$add_alt_expr_vp_ss, {
    add_to_expr_vp_ss("vp_ss_expr", input$alt_expr_vp_ss, source = "enviro")
  })
  
  expr_text_vp_ss <- reactive({
    vp_ss_expr <- expr_string_vp_ss()
    if (is.null(vp_ss_expr) || vp_ss_expr == "") return("Empty")
    paste("f(x) =", vp_ss_expr)
  })
  
  convert_expr_to_latex <- function(expr, latex_dict) {
    # Substitute complete expressions from the dictionary
    dict_keys <- names(latex_dict)
    dict_keys <- dict_keys[order(nchar(dict_keys), decreasing = TRUE)]
    
    latex_expr <- expr
    
    for (key in dict_keys) {
      # If the key is "x", replace only whole word
      if (key == "x") {
        latex_expr <- gsub(
          pattern = "\\bx\\b",
          replacement = latex_dict[[key]],
          x = latex_expr
        )
      } else {
        latex_expr <- gsub(
          fixed = TRUE,
          pattern = key,
          replacement = latex_dict[[key]],
          x = latex_expr
        )
      }
    }
    
    # Tokenize for words and operators
    tokens <- unlist(strsplit(latex_expr, "(?<=\\W)|(?=\\W)", perl = TRUE))
    
    convert_token <- function(tok) {
      if (grepl("^\\\\", tok)) return(tok)
      # Operators
      if (tok == "*") return(" \\cdot ")
      if (tok == "/") return("/")
      # Automatic subscripts
      if (grepl("^[A-Za-z]+[0-9]+$", tok)) {
        parts <- regmatches(tok, regexec("([A-Za-z]+)([0-9]+)", tok))[[1]]
        return(paste0(parts[2], "_{", parts[3], "}"))
      }
      return(tok)
    }
    converted <- vapply(tokens, convert_token, character(1))
    paste0(converted, collapse = "")
  }
  
  output_vp_ss$expr_preview_tab1 <- renderPrint({
    cat(expr_text_vp_ss())
  })
  
  output_vp_ss$latex_output_tab1 <- renderUI({
    req(expr_string_vp_ss())
    expr <- expr_string_vp_ss()
    
    latex_expr <- convert_expr_to_latex(expr, latex_dict)
    
    withMathJax(
      div(
        HTML(
          paste0("$$\\frac{dB}{dt} = ", latex_expr, "$$")
        )
      )
    )
  })
  
  observeEvent(input$run_ss, {
    expr <- expr_string_vp_ss()
    if (!nzchar(expr)) return()
    
    latex_expr <- convert_expr_to_latex(expr, latex_dict)
    
    # Construct full equation
    full_latex <- paste0(latex_expr, " \\\\")
    append_to_accum_latex(full_latex)
  })
  
  observe({
    req(expr_string_vp_ss())
  })
  
  
  # ------------------------------------------------------------------ #
  # ---- Split LaTex expression at a max_len for each line in pdf ---- #
  # ------------------------------------------------------------------ #
  split_latex <- function(expr, max_len = 300) {
    n <- nchar(expr)
    i <- 1
    brace_depth <- 0
    segments <- character(0)
    current <- ""
    while (i <= n) {
      ch <- substr(expr, i, i)
      # If backslash, read the name of the command
      if (ch == "\\") {
        j <- i + 1
        cmd <- ""
        while (j <= n) {
          c2 <- substr(expr, j, j)
          if (!grepl("[A-Za-z]", c2)) break
          cmd <- paste0(cmd, c2)
          j <- j + 1
        }
        full_cmd <- paste0("\\", cmd)
        
        # If \cdot and we are at a superior level -> we treat it as a safe operator
        if (brace_depth == 0 && identical(cmd, "cdot")) {
          # Flush current segment and start new segment with the operator
          segments <- c(segments, current)
          current <- full_cmd
          i <- j
          next
        } else {
          # Append whole command to current
          current <- paste0(current, full_cmd)
          i <- j
          next
        }
      }
      # If we are at a superior level, detect + or - as a cut-off point
      if (brace_depth == 0 && (ch == "+" || ch == "-")) {
        segments <- c(segments, current)
        current <- ch
        i <- i + 1
        next
      }
      # Append char y update {} depth (so as not to split inside)
      current <- paste0(current, ch)
      if (ch == "{") brace_depth <- brace_depth + 1
      if (ch == "}") brace_depth <- brace_depth - 1
      i <- i + 1
    }
    # Add last segment
    segments <- c(segments, current)
    # Group segments on lines that do not exceed max_len (respects full tokens)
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
    
    lines <- paste0("&", lines)
    lines[1] <- paste0("\\frac{dB}{dt} &= ", substring(lines[1], 2))
    
    paste(lines, collapse = " \\\\ ")
  }
  
  
  # ------------------------------------------------------------------ #
  # -------------- Store parameters in groups and vary --------------- #
  # ------------------------------------------------------------------ #
  # Persistent containers for parameters
  bio_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  inp_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  env_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  man_store <- reactiveValues(pars = list(), vals = list(), descp = list(), vary = list(), pct = list())
  
  classify_param <- function(p) {
    if (p %in% biogeo_names_ss) return("bio")
    if (p %in% env_names_ss) return("env")
    if (p %in% input_names_ss) return("input")
    return("manual")
  }
  
  # Render parameter inputs
  output_vp_ss$vp_ss_param_inputs <- renderUI({
    req(params())
    param_vals <- params()
    bio <- list(); inp <- list(); env <- list(); man <- list()
    
    for (p in names(param_vals)) {
      desc <- param_descriptions_ss[[p]] %||% paste("Manual parameter", p)
      
      param_input <- if (p %in% input_names_ss) {
        tags$div(
          title = paste0(desc, " (Default value: ", param_vals[[p]], ")"),
          style = "display:flex;flex-direction:column;align-items:flex-start;gap:2px;min-width:100px;margin-right:5px;",
          tags$label(strong(p)),
          numericInput(paste0("param_val_", p), NULL, param_vals[[p]], width = "90px", step = 0.1)
        )
      } else {
        tags$div(
          title = paste0(desc, " (Default value: ", param_vals[[p]], ")"),
          style = "display:flex;flex-direction:column;align-items:flex-start;gap:2px;min-width:120px;margin-right:5px;",
          tags$label(strong(p)),
          numericInput(paste0("param_val_", p), NULL, param_vals[[p]], width = "90px", step = 0.1),
          checkboxInput(paste0("param_var_", p), "Vary?", FALSE, width = "90px"),
          uiOutput(paste0("param_pct_ui_", p))
        )
      }
      
      group <- classify_param(p)
      
      if (group == "bio") bio[[p]] <- param_input
      if (group == "env") env[[p]] <- param_input
      if (group == "input") inp[[p]] <- param_input
      if (group == "manual") man[[p]] <- param_input
    }
    
    make_group <- function(elems, title) {
      if (length(elems) == 0) return(NULL)
      tags$div(
        tags$h5(title),
        tags$div(
          style = "display: flex; flex-wrap: wrap; gap: 5px; align-items: flex-start;",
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
    param_vals <- params()
    
    lapply(names(param_vals), function(param) {
      observeEvent(input[[paste0("param_var_", param)]], {
        show <- isTRUE(input[[paste0("param_var_", param)]])
        
        output_vp_ss[[paste0("param_pct_ui_", param)]] <- renderUI({
          if (!show) return(NULL)
          
          numericInput(
            inputId = paste0("param_pct_", param),
            label = "% [0, 1]",
            value = input[[paste0("param_pct_", param)]] %||% 0.1,
            min = 0.01,
            step = 0.01,
            width = "100px"
          )
        })
      }, ignoreInit = TRUE, ignoreNULL = FALSE)
    })
  })
  
  # Reactive value to hold the number of unique parameters
  param_count <- reactiveVal(0)
  
  # Observer to update param_count
  observe({
    req(params())
    
    tmp <- character(0) 
    for (p in names(params())) {
      # Determine which store to use
      store <- if (p %in% biogeo_names_ss) bio_store else
        if (p %in% env_names_ss) env_store else
          if (p %in% input_names_ss) inp_store else man_store
      
      # Store parameter name
      store$pars[[p]] <- p
      # Store description
      store$descp[[p]] <- param_descriptions_ss[[p]] %||% paste("Manual parameter", p)
      # Store value
      val <- input[[paste0("param_val_", p)]]
      if (!is.null(val)) {
        store$vals[[p]] <- val
      }
      # Store vary and pct only for non-input parameters
      if (!(p %in% input_names_ss)) {
        tmp <- unique(c(tmp, p))
        vary <- input[[paste0("param_var_", p)]]
        if (!is.null(vary)) {
          store$vary[[p]] <- vary
        }
        if (isTRUE(vary)) {
          pct <- input[[paste0("param_pct_", p)]]
          store$pct[[p]] <- if (!is.null(pct)) pct else store$pct[[p]] %||% 0.5
        } else {
          store$pct[[p]] <- NA
        }
      }
    }
    # Update the reactive count
    param_count(length(tmp))
  })
  
  # Return either a vector of num_sim values (if checked) or a single fixed value
  get_param_value <- function(p, default) {
    num_sim <- num_simulations()
    base_val <- input[[paste0("param_val_", p)]]
    if (is.null(base_val) || is.na(base_val)) base_val <- default

    if (isTRUE(input[[paste0("param_var_", p)]])) {
      pct <- input[[paste0("param_pct_", p)]]
      if (is.null(pct) || is.na(pct)) pct <- 0
      
      min_val <- base_val - base_val * (pct / 2)
      max_val <- base_val + base_val * (pct / 2)
      
      return(seq(min_val, max_val, length.out = num_sim))
    }
    return(base_val)
  }
  
  # Construct parameter sets (paired values, not full grid)
  build_param_sets <- function(param_vals) {
    param_list <- lapply(names(param_vals), function(p) get_param_value(p, param_vals[[p]]))
    names(param_list) <- names(param_vals)
    
    n_runs <- max(sapply(param_list, length))
    
    # Align all to same length (rep if necessary)
    param_list <- lapply(param_list, function(v) {
      if (length(v) == 1) rep(v, n_runs) else v
    })
    
    # Combine into a data.frame, row i = simulation i
    param_df <- as.data.frame(param_list, stringsAsFactors = FALSE)
    param_df$Run <- seq_len(n_runs)
    return(param_df)
  }
  
  
  # ------------------------------------------------------------------ #
  # ------------- Check equation consistency (B in dB/dt) ------------ #
  # ------------------------------------------------------------------ #
  contains_Biomass <- function(expr_string) {
    grepl("\\bx\\b", expr_string, perl = TRUE)
  }
  
  B_message <- reactiveVal("")
  
  observe({
    req(expr_string_vp_ss())
    expr <- expr_string_vp_ss()
    
    if (contains_Biomass(expr)) {
      B_message(
        "\\textbf{Variable check:} The state variable \\textbf{B} is correctly present in the equation."
      )
      shinyjs::enable("run_ss")
    } else {
      B_message(
        "\\textbf{Variable check:} ERROR: The state variable \\textbf{B} is missing from the equation."
      )
      shinyjs::disable("run_ss")
    }
  })
  
  output_vp_ss$b_check_alert <- renderUI({
    req(B_message())
    msg <- B_message()
    
    # Detect if error or correct
    is_error <- grepl("ERROR", msg)
    color <- if (is_error) "red" else "green"
    bg_color <- if (is_error) "#f8d7da" else "#d4edda"
    border_color <- if (is_error) "#f5c6cb" else "#c3e6cb"
    
    msg_html <- gsub("\\\\textbf\\{(.+?)\\}", "<b>\\1</b>", msg)
    div(
      style = paste0(
        "background-color:", bg_color, ";",
        "color:", color, ";",
        "border: 1px solid ", border_color, ";",
        "padding: 10px; border-radius: 5px; margin-top: 10px;"
      ),
      withMathJax(HTML(msg_html))
    )
  })
  
  
  # ------------------------------------------------------------------ #
  # ------------------------ Check dB/dt units ----------------------- #
  # ------------------------------------------------------------------ #
  # Add units for manually entered expression
  observeEvent(input$add_manual_expr_vp_ss, {
    expr <- trimws(input$manual_expr_vp_ss)
    
    if (!nzchar(expr)) {
      #message("Empty manual expression.")
      return()
    }
    
    num <- input$manual_unit_num
    den <- input$manual_unit_den
    exp <- input$manual_unit_exp
    
    u <- base_units_ss
    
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
    
    add_to_expr_vp_ss("vp_ss_expr", expr, source = "manual")
    
    parsed <- try(rlang::parse_expr(expr), silent = TRUE)
    if (!inherits(parsed, "try-error")) {
      result <- eval_units(parsed, units_ss)
    }
  })
  
  # Manual units 
  manual_units <- reactiveVal(list()) 
  check_units <- function(expr_string, unit_map) { 
    parsed <- rlang::parse_expr(expr_string) 
    u <- eval_units(parsed, unit_map) 
    unit_to_string(u) 
  }
  
  # General evaluate of dimensional expressions
  invalid_unit <- function() {
    u <- base_units_ss
    u[] <- NA
    return(u)
  }
  
  unit_mul <- function(u1, u2) u1 + u2
  unit_div <- function(u1, u2) u1 - u2
  
  unit_add <- function(u1, u2) {
    if (!all(u1 == u2)) {
      message("Unit mismatch in addition/subtraction.")
      return(invalid_unit())
    }
    u1
  }
  
  unit_pow <- function(u, n) u * n
  eval_units <- function(expr, unit_map) {
    # numeric = dimensionless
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
      #  return(base_units_ss)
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
        if (!all(arg_unit == 0)) {
          stop(paste("Function", op, "requires dimensionless argument."))
        }
        return(empty_unit())
      }
      stop(paste("Operator not supported:", op))
    }
    stop("Unsupported expression.")
  }
  
  # Pretty print units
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
    base_units_ss
  }
  
  check_units <- function(expr_string, unit_map) {
    parsed <- parse_expr(expr_string)
    u <- eval_units(parsed, unit_map)
    unit_to_string(u)
  }
  
  # For predefined expressions (expr_string_vp_ss)
  observe({
    expr <- expr_string_vp_ss()
    if (is.null(expr) || expr == "" || grepl("^\\s*$", expr)) {
      return()
    }
    parsed <- tryCatch(
      rlang::parse_expr(expr),
      error = function(e) return(NULL)
    )
    if (is.null(parsed)) return()
    
    result <- tryCatch(
      {
        eval_units(parsed, units_ss)
      },
      error = function(e) {
        showNotification(
          e$message,
          type = "error",
          duration = 5
        )
        return(NULL)
      }
    )
    if (!is.null(result)) {
      print(unit_to_string(result))
    }
  })
  
  # For manually entered expressions
  observeEvent(input$add_manual_expr_vp_ss, {
    expr <- input$manual_expr_vp_ss
    
    if (is.null(expr) || expr == "" || grepl("^\\s*$", expr)) {
      message("Empty manual expression.")
      return()
    }
    
    parsed <- try(rlang::parse_expr(expr), silent = TRUE)
    if (inherits(parsed, "try-error")) {
      message("Invalid manual expression.")
      return()
    }
    # Evaluate units with units + manual_units
    result <- tryCatch(
      {
        eval_units(parsed, units_ss)
      },
      error = function(e) {
        showNotification(
          e$message,
          type = "error",
          duration = 5
        )
        return(NULL)
      }
    )
    if (is.null(result)) return()
    
    # If the expression is a symbol and is not in units, record its manual unit
    if (is.symbol(parsed)) {
      name <- as.character(parsed)
      if (!name %in% names(units_ss)) {
        unit_name <- input$manual_expr_unit_vp_ss
        if (!is.null(unit_name) && nzchar(unit_name)) {
          chosen_vec <- do.call(make_unit_ss, setNames(list(1), unit_name))
          
          current <- manual_units()
          current[[name]] <- chosen_vec
          manual_units(current)
          
          message("Assigned unit '", unit_name, "' to symbol '", name, "'.")
          result <- chosen_vec
        }
      }
    }
  })

  observe({
    req(expr_string_vp_ss())
    expr_full <- expr_string_vp_ss()
    
    # If there is no expression
    if (is.null(expr_full) || !nzchar(trimws(expr_full))) {
      unit_message(NULL)
      shinyjs::enable("run_ss")
      return()
    }
    # Parse expression
    parsed <- try(rlang::parse_expr(expr_full), silent = TRUE)
    if (inherits(parsed, "try-error")) {
      unit_message("<b>Unit check:</b> ERROR: Invalid expression.")
      shinyjs::disable("run_ss")
      return()
    }
    # Evaluate units
    result <- tryCatch(
      {
        eval_units(parsed, units_ss)
      },
      error = function(e) {
        unit_message(paste0("<b>Unit check:</b> dB/dt : ERROR: Expected g/day but got ", e$message))
        shinyjs::disable("run_ss")
        return(NULL)
      }
    )
    if (is.null(result)) return()
    # Simple check if it is g/day
    if (unit_to_string(result) == "g/day") {
      unit_message("\\textbf{Unit check:} Units are consistent (g/day).")
      shinyjs::enable("run_ss")
    } else {
      unit_message(paste0(
        "\\textbf{Unit check:} ERROR: Expected g/day but got ", unit_to_string(result), "."))
      shinyjs::disable("run_ss")
    }
  })
  
  output_vp_ss$unit_check_alert <- renderUI({
    req(unit_message())
    msg <- unit_message()
    
    msg_html <- gsub("\\\\textbf\\{(.+?)\\}", "<b>\\1</b>", msg)
    
    is_error <- grepl("ERROR", msg)
    color <- if (is_error) "red" else "green"
    bg_color <- if (is_error) "#f8d7da" else "#d4edda"
    border_color <- if (is_error) "#f5c6cb" else "#c3e6cb"
    
    div(
      style = paste0(
        "background-color:", bg_color, ";",
        "color:", color, ";",
        "border: 1px solid ", border_color, ";",
        "padding: 10px; border-radius: 5px; margin-top: 10px;"
      ),
      withMathJax(HTML(msg_html))
    )
  })
  
  
  # ------------------------------------------------------------------ #
  # ----------------------- Simulation and plot ---------------------- #
  # ------------------------------------------------------------------ #
  int_methods_store <- reactiveValues(int_method = list())
  int_methods <- list()
  
  # Reactive time vector (depends only on slider)
  plot_range <- reactive({
    req(input$plot_range_vp_ss)
    seq(
      from = input$plot_range_vp_ss[1],
      to   = input$plot_range_vp_ss[2] / 24,  # hours → days
      length.out = 40
    )
  })
  
  # Reactive: generate static ggplot (for PDF and interactive)
  sol_plot_vp_gg <- eventReactive(input$run_ss, {
    
    req(input$plot_range_vp_ss)
    
    # Times will react to the slider
    times <- plot_range() 
    init <- c(x = input$x0)
    
    vp_ss_expr <- expr_string_vp_ss()
    req(!is.null(vp_ss_expr), vp_ss_expr != "")
    
    param_vals <- params()
    req(length(param_vals) > 0)
    
    # Build parameter sets
    param_grid <- build_param_sets(param_vals)
    
    # Time vector
    plot_range <- reactive({
      req(input$plot_range_vp_ss)
      seq(input$plot_range_vp_ss[1], input$plot_range_vp_ss[2]/24, length.out = 40)
    })
    
    times <- plot_range()
    init <- c(x = input$x0)
    
    deriv_func <- function(t, state, parameters, expr_text) {
      x <- state["x"]
      val <- tryCatch(
        eval(parse(text = expr_text), envir = c(as.list(parameters), list(x = x, t = t))),
        error = function(e) NA
      )
      list(c(val))
    }
    
    int_methods_store$int_method <- input$method
    
    # Perturbed simulations 
    results <- lapply(seq_len(nrow(param_grid)), function(i) {
      row_params <- as.list(param_grid[i, , drop = FALSE])
      expr_i <- vp_ss_expr
      for (p in names(row_params)) {
        expr_i <- gsub(paste0("\\b", p, "\\b"), as.character(row_params[[p]]), expr_i)
      }

      sol <- tryCatch({
        df <- as.data.frame(ode(
          y = init, times = times,
          func = function(t, state, parms) deriv_func(t, state, parms, expr_i),
          parms = row_params,
          method = input$method
        ))
        
        # Label only with Run number
        df$Label <- paste0("Run ", i)
        
        # Parameters listed vertically, no run number here
        df$Params <- paste(
          paste(names(row_params), "=", signif(unlist(row_params), 4)),
          collapse = "\n"
        )
        df
      }, error = function(e) NULL)
      
      if (!is.null(sol) && is.data.frame(sol)) sol else NULL
    })
    
    results <- results[!sapply(results, is.null)]
    
    # Baseline simulation
    baseline_params <- lapply(names(param_vals), function(p) {
      val <- input[[paste0("param_val_", p)]]
      if (is.null(val) || is.na(val)) val <- ss_vp_default_param_values[[p]]
      val
    })
    names(baseline_params) <- names(param_vals)
    
    base_sol <- tryCatch({
      df <- as.data.frame(ode(
        y = init, times = times,
        func = function(t, state, parms) deriv_func(t, state, parms, vp_ss_expr),
        parms = baseline_params,
        method = input$method
      ))
      df$Label <- "Baseline"
      df$Params <- paste(
        paste(names(baseline_params), "=", signif(unlist(baseline_params), 4)),
        collapse = "\n"
      )
      df
    }, error = function(e) NULL)
    
    # Combine baseline with perturbed
    all_df <- do.call(rbind, c(results, list(base_sol)))
    req(is.data.frame(all_df), all(c("time", "x") %in% colnames(all_df)))
    
    # Label order: Runs first, then Baseline
    run_labels <- paste0("Run ", seq_len(nrow(param_grid)))
    all_df$Label <- factor(all_df$Label, levels = c(run_labels, "Baseline"))
    
    # Tooltip formatting
    varied_params <- names(param_vals)[
      sapply(names(param_vals), function(p)
        isTRUE(input[[paste0("param_var_", p)]]))]
    
    # Generar tooltip
    all_df$Tooltip <- sapply(seq_len(nrow(all_df)), function(i) {
      lbl <- all_df$Label[i]
      time_txt <- paste0("time: ", round(all_df$time[i] * 24, 2), " h")
      biomass_txt <- paste0("B(t): ", signif(all_df$x[i], 5), " g")
      
      # If baseline, no parameters shown
      if (lbl == "Baseline" || length(varied_params) == 0) {
        paste0(time_txt, "<br>", biomass_txt)
      } else {
        # Info for each run
        run_num <- as.numeric(gsub("Run ", "", lbl))
        run_params <- param_grid[run_num, varied_params, drop = FALSE]
        
        params_txt <- paste(paste0(varied_params, " = ", signif(unlist(run_params), 4)),collapse = "<br>")
        paste0(time_txt, "<br>", biomass_txt, "<br>", params_txt)
      }
    })
    
    # ggplot
    p <- ggplot(all_df, aes(
      x = time * 24,
      y = x,
      group = interaction(Label, Params),
      color = Label,
      alpha = Label,
      linewidth = Label,   # ← reemplaza size por linewidth
      text = Tooltip
    )) +
      geom_line() +
      scale_color_manual(values = c(rep("grey70", length(run_labels)), "red")) +
      scale_alpha_manual(values = c(rep(0.4, length(run_labels)), 1)) +
      scale_linewidth_manual(values = c(rep(0.6, length(run_labels)), 1.2)) +  # ← reemplaza scale_size_manual
      labs(x = "t (hours)", y = "B (g)", title = "Seaweed growth B(t) in grams") +
      theme_minimal() +
      theme(
        panel.grid = element_blank(),
        axis.line = element_line(color = "black"),
        axis.ticks = element_line(color = "black"),
        axis.title.y = element_text(size = 9),
        axis.text = element_text(size = 9)
      ) +
      guides(color = "none", alpha = "none", linewidth = "none")  # ← reemplaza size="none"
    p
  })
  
  # Interactive plot 
  sol_plot_vp_obj <- reactive({ 
    p <- sol_plot_vp_gg() 
    req(p) 
    ggplotly(p, tooltip = "text") 
  }) 
  
  output_vp_ss$vp_sol_plot <- renderPlotly({
    if (isTRUE(rv_vp$reset)) {
      return(plotly::plotly_empty())
    }
    
    sol_plot_vp_obj()
  })
  
  
  # ------------------------------------------------------------------ #
  # --------- Generate PDF report and Matlab file for AMIGO2 --------- #
  # ------------------------------------------------------------------ #
  observeEvent(sol_plot_vp_gg(), {
    req(!isTRUE(rv$rendering))
    rv$rendering <- TRUE
    on.exit(rv$rendering <- FALSE, add = TRUE)
    
    progress <- shiny::Progress$new()
    progress$set(message = "⏳ Running simulations... please wait.", value = 0)
    
    start_time <- Sys.time()
    
    p <- sol_plot_vp_gg()
    req(p)
    
    # use final expression for pdf
    final_expr_latex <- convert_expr_to_latex(expr_string_vp_ss(), latex_dict)
    latex_eq <- paste0("\\[\n\\begin{aligned}\n", split_latex(final_expr_latex, max_len = 150),"\n\\end{aligned}\n\\]")
    
    B_msg      <- B_message()
    unit_msg   <- unit_message()
    x0_val     <- input$x0
    num_sim    <- input$num_simulations
    
    bio_pars   <- unname(bio_store$pars)
    bio_vals   <- unname(bio_store$vals)
    bio_desc   <- unname(bio_store$descp)
    bio_vary   <- unname(bio_store$vary)
    bio_pct    <- unname(bio_store$pct)
    
    env_pars   <- unname(env_store$pars)
    env_vals   <- unname(env_store$vals)
    env_desc   <- unname(env_store$descp)
    env_vary   <- unname(env_store$vary)
    env_pct    <- unname(env_store$pct)
    
    inp_pars   <- unname(inp_store$pars)
    inp_vals   <- unname(inp_store$vals)
    inp_desc   <- unname(inp_store$descp)
    
    man_pars   <- unname(man_store$pars)
    man_vals   <- unname(man_store$vals)
    man_desc   <- unname(man_store$descp)
    man_vary   <- unname(man_store$vary)
    man_pct    <- unname(man_store$pct)
    
    int_methods <- paste(unname(int_methods_store$int_method), collapse = ", ")
    
    # prepare files with absolute paths
    ts <- format(Sys.time(), "%Y%m%d%H%M%S")
    final_name <- paste0("report_constant_env_", ts, ".pdf")
    
    www_dir <- normalizePath("www")            
    pdf_path <- file.path(www_dir, final_name) 
    
    temp_report <- tempfile(fileext = ".Rmd")
    file.copy("report_constant_env.Rmd", temp_report, overwrite = TRUE)
    
    progress$set(value = 0.3, detail = "Launching background process...")
    
    # save the plot to a .rds file
    tmp_plot <- tempfile(fileext = ".rds")
    saveRDS(p, tmp_plot)
    
    # background process
    job <- callr::r_bg(
      func = function(temp_report, pdf_path, params_list) {
        rmarkdown::render(
          input = temp_report,
          output_format = rmarkdown::pdf_document(
            latex_engine = "pdflatex",
            dev = "pdf"
          ),
          output_file = basename(pdf_path),  
          output_dir  = dirname(pdf_path),   
          params      = params_list,
          envir       = new.env(parent = globalenv())
        )
      },
      args = list(
        temp_report = temp_report,
        pdf_path    = pdf_path,
        params_list = list(
          date            = Sys.Date(),
          latex_equation  = latex_eq,
          B_message       = B_msg,
          final_unit      = unit_msg,
          x0              = x0_val,
          
          bio_pars        = bio_pars,
          bio_vals        = bio_vals,
          bio_desc        = bio_desc,
          bio_vary        = bio_vary,
          bio_pct         = bio_pct,
          
          env_pars        = env_pars,
          env_vals        = env_vals,
          env_desc        = env_desc,
          env_vary        = env_vary,
          env_pct         = env_pct,
          
          inp_pars        = inp_pars,
          inp_vals        = inp_vals,
          inp_desc        = inp_desc,
          
          man_pars        = man_pars,
          man_vals        = man_vals,
          man_desc        = man_desc,
          man_vary        = man_vary,
          man_pct         = man_pct,
          
          int_methods     = int_methods,
          vp_sol_plot_path = tmp_plot,
          num_simulations = num_sim
        )
      )
    )
    
    progress$set(value = 0.8, detail = "Rendering PDF...")
    
    # polling until done
    obs_id <- observe({
      invalidateLater(1000, session)
      
      if (job$is_alive()) return()
      
      isolate({
        if (job$get_exit_status() != 0) {
          progress$close()
          showNotification("Error generating PDF", type = "error")
          
          cat(job$read_stderr(), sep = "\n")
        } else {
          if (file.exists(pdf_path)) {
            progress$close()
            shinyjs::runjs(sprintf(
              "window.open('%s?nocache=%s', '_blank')",
              final_name, ts
            ))
          } else {
            progress$close()
            showNotification("PDF not found", type = "warning")
          }
        }
        # total time
        end_time <- Sys.time()
        total_time <- round(difftime(end_time, start_time, units="secs"), 2)
        message("⏳ Total time (Shiny + PDF background): ", total_time, " seconds")
      })
      obs_id$destroy()
    })
    
    # ----------------------------------- #
    # --- Generate .m file for AMIGO2 --- #
    # ----------------------------------- #
    expr_str <- expr_string_vp_ss()
    req(expr_str)
    
    n_eq <- 1
    states <- "x"
    vars <- all.vars(parse(text = expr_str))
    params <- setdiff(vars, c("x", "t"))
    n_par <- length(params)
    param_vals <- sapply(params, function(p) {
      input[[paste0("param_val_", p)]] %||% NA
    })
    
    param_vals <- as.numeric(param_vals)
    
    # construct .m file
    lines <- c(
      "%============================",
      "% MODEL DEFINITION",
      "%============================",
      sprintf("inputs.model.n_st = %d;", n_eq),
      sprintf("inputs.model.n_par = %d;", n_par),
      "inputs.model.n_stimulus=0;",
      paste0("inputs.model.st_names = char('", states, "');"),
      paste0("inputs.model.par_names = char(", paste(sprintf("'%s'", params), collapse = ", "), ");"),
      "inputs.model.stimulus_names=[];",
      "",
      "inputs.model.eqns=...  ",
      paste0("char('dx = ", expr_str, "');"),
      paste0("inputs.model.par= = [", paste(param_vals, collapse = " "), "];")
    )
    
    # save file
    m_file <- file.path(www_dir, paste0("model_constant_env_", ts, ".m"))
    writeLines(lines, m_file)
    
    matlab_file_path(m_file)
    
  })
  
  output_vp_ss$download_matlab <- downloadHandler(
    filename = function() {
      paste0("model_constant_env_", format(Sys.time(), "%Y%m%d%H%M%S"), ".m")
    },
    content = function(file) {
      req(matlab_file_path())
      file.copy(matlab_file_path(), file)
    }
  )
  
  observe({
    toggleState("download_matlab", !is.null(matlab_file_path()))
  })
  
}
