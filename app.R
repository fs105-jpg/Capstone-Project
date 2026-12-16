
# ==================================================================
# Set up
# ==================================================================

# ---------------------------------------------- Loading packages

library(shiny)
library(tidyverse)

# ---------------------------------------------- Importing data

df <- readRDS("data/shiny_data.rds")

classes <- readRDS("data/shiny_classes.rds")

game_data <- readRDS("data/game_data.rds")


# ==================================================================
# Preparing Dropdown Options
# ==================================================================

# ---------------------------------------------- Active ingredient names

ingredients <- sort(unique(df$active_ingredient))

# ---------------------------------------------- Pharmacologic classes

class_choices <- sort(
  unique(classes$pharmacologic_class)
)

# ---------------------------------------------- Preparing medication search names

# Each active ingredient has one dropdown entry.
# FDA product names are included as searchable aliases.

medication_choices <- df %>%
  select(
    active_ingredient,
    product_name
  ) %>%
  distinct() %>%
  group_by(active_ingredient) %>%
  summarize(
    product_names = paste(
      sort(unique(product_name)),
      collapse = " "
    ),
    .groups = "drop"
  ) %>%
  transmute(
    choice_id = active_ingredient,
    search_name = str_to_title(active_ingredient),
    product_names
  ) %>%
  arrange(search_name)

# ---------------------------------------------- Formatting dollar values

dollars <- function(x) {
  
  paste0(
    "$",
    formatC(
      x,
      format = "f",
      digits = 4
    )
  )
}

# ---------------------------------------------- Graph colors

classification_colors <- c(
  "Generic" = "#147e83",
  "Brand" = "#173f50"
)

classification_labels <- c(
  "Generic" = "Generic-rate",
  "Brand" = "Brand-rate"
)


# ==================================================================
# User Interface
# ==================================================================

ui <- navbarPage(
  
  title = "Rx Cost Explorer",
  
  id = "tabs",
  
  
  # ---------------------------------------------- Styling
  
  header = tags$head(
    tags$style(HTML("
      
      .navbar-default {
        background-color: #173f50;
        border-color: #173f50;
      }
      
      .navbar-default .navbar-brand,
      .navbar-default .navbar-nav > li > a {
        color: white;
      }
      
      .navbar-default .navbar-nav > .active > a {
        background-color: #147e83;
        color: white;
      }
      
      .navbar-default .navbar-nav > li > a:hover {
        background-color: #147e83;
        color: white;
      }
      
      .well {
        background-color: #f3f6f7;
        border: 1px solid #dce4e8;
      }
      
      .stat-card {
        background-color: #f3f6f7;
        border-radius: 8px;
        padding: 18px;
        margin-bottom: 15px;
        border-left: 4px solid #147e83;
        overflow-wrap: anywhere;
        min-height: 110px;
      }
      
      .stat-value {
        color: #173f50;
        font-size: 26px;
        font-weight: bold;
      }
      
      .btn-primary {
        background-color: #147e83;
        border-color: #147e83;
      }
      
      h2, h3, h4 {
        color: #173f50;
      }
      
      table {
        font-size: 13px;
      }
      
    "))
  ),
  
  
  # ==================================================================
  # TAB 1: Explore
  # ==================================================================
  
  tabPanel(
    
    "Explore",
    
    h2("Explore Pharmaceutical Acquisition Costs"),
    
    p(
      "Search medications, discover pharmaceutical product
      information, and explore historical national
      acquisition costs."
    ),
    
    sidebarLayout(
      
      
      # ---------------------------------------------- Sidebar
      
      sidebarPanel(
        
        selectizeInput(
          "pharmacologic_class",
          "Pharmacologic Class:",
          choices = c("All", class_choices),
          selected = "All",
          options = list(maxOptions = 100)
        ),
        
        selectizeInput(
          "medication",
          "Search Medication:",
          choices = NULL,
          options = list(
            placeholder = "Search ingredient or product name...",
            maxOptions = 100,
            valueField = "choice_id",
            labelField = "search_name",
            searchField = c(
              "search_name",
              "product_names"
            )
          )
        ),
        
        helpText(
          "Search by active ingredient or FDA-listed
          product name. Results are displayed by
          active ingredient."
        ),
        
        hr(),
        
        uiOutput("strength_selector"),
        
        selectInput(
          "classification",
          "Rate-Setting Classification:",
          choices = c(
            "All" = "All",
            "Generic-rate" = "Generic",
            "Brand-rate" = "Brand"
          )
        ),
        
        selectInput(
          "dosage",
          "Dosage Form:",
          choices = c(
            "All",
            "Tablet",
            "Capsule"
          )
        ),
        
        selectInput(
          "release",
          "Release Type:",
          choices = c(
            "All",
            "Other",
            "Delayed",
            "Extended"
          )
        ),
        
        sliderInput(
          "years",
          "Year Range:",
          min = 2023,
          max = 2026,
          value = c(2023, 2026),
          step = 1,
          sep = ""
        ),
        
        hr(),
        
        helpText(
          "NADAC represents a national pharmacy acquisition
          cost benchmark. It does not represent a patient
          retail price or an individual pharmacy's
          acquisition cost."
        )
      ),
      
      
      # ---------------------------------------------- Main panel
      
      mainPanel(
        
        h2(
          textOutput("ingredient_title")
        ),
        
        h4(
          textOutput("ingredient_classes")
        ),
        
        
        # ---------------------------------------------- Summary statistics
        
        fluidRow(
          
          column(
            4,
            
            div(
              class = "stat-card",
              
              "Median Published NADAC",
              
              div(
                class = "stat-value",
                textOutput("median_cost")
              ),
              
              "Per unit"
            )
          ),
          
          column(
            4,
            
            div(
              class = "stat-card",
              
              "Mean Published NADAC",
              
              div(
                class = "stat-value",
                textOutput("mean_cost")
              ),
              
              "Per unit"
            )
          ),
          
          column(
            4,
            
            div(
              class = "stat-card",
              
              "Package-Month Observations",
              
              div(
                class = "stat-value",
                textOutput("observations")
              )
            )
          )
        ),
        
        fluidRow(
          
          column(
            6,
            
            div(
              class = "stat-card",
              
              "Distinct Package NDCs",
              
              div(
                class = "stat-value",
                textOutput("unique_ndcs")
              )
            )
          ),
          
          column(
            6,
            
            div(
              class = "stat-card",
              
              "FDA-Listed Labelers",
              
              div(
                class = "stat-value",
                textOutput("unique_labelers")
              )
            )
          )
        ),
        
        
        # ---------------------------------------------- Explore tabs
        
        tabsetPanel(
          
          
          # ---------------------------------------------- Cost vs strength
          
          tabPanel(
            
            "Cost vs. Strength",
            
            plotOutput(
              "strength_plot",
              height = "450px"
            ),
            
            helpText(
              "Each point represents one pharmaceutical
              package NDC in one reporting month.
              Overlapping points may represent multiple
              observations with the same acquisition cost."
            ),
            
            helpText(
              "Trendlines describe the relationship between
              strength and log-transformed acquisition cost
              separately for generic-rate and brand-rate
              products."
            ),
            
            helpText(
              "Trendlines are only displayed when multiple
              strengths are observed within a classification.
              These relationships are descriptive and do
              not establish causation."
            )
          ),
          
          
          # ---------------------------------------------- Cost over time
          
          tabPanel(
            
            "Cost Over Time",
            
            plotOutput(
              "time_plot",
              height = "450px"
            ),
            
            helpText(
              "Each point represents the monthly median
              published NADAC across the selected
              pharmaceutical packages."
            ),
            
            helpText(
              "Acquisition costs are displayed on a
              logarithmic scale. Gaps indicate months with
              no matching observations, not zero costs."
            ),
            
            helpText(
              "Changes in monthly medians may reflect both
              changes in published rates and changes in
              which pharmaceutical packages are represented."
            )
          ),
          
          
          # ---------------------------------------------- Medication information
          
          tabPanel(
            
            "Medication Information",
            
            h3("FDA Medication Information"),
            
            tableOutput("medication_profile"),
            
            h4("Established Pharmacologic Classes"),
            
            tableOutput("class_table"),
            
            helpText(
              "Pharmacologic classifications come from
              historical FDA product listings. An active
              ingredient may belong to multiple classes."
            ),
            
            h4("FDA-Listed Product Names"),
            
            uiOutput("product_names"),
            
            h4("FDA-Listed Labelers"),
            
            uiOutput("labeler_names")
          ),
          
          
          # ---------------------------------------------- Product directory
          
          tabPanel(
            
            "Product Directory",
            
            h3("FDA Product and Package Listings"),
            
            p(
              "Explore the pharmaceutical products and
              labelers associated with the selected
              active ingredient."
            ),
            
            selectizeInput(
              "labeler",
              "Search Labeler:",
              choices = NULL,
              options = list(
                placeholder = "Search company or labeler...",
                maxOptions = 100
              )
            ),
            
            textInput(
              "product_search",
              "Search Product Name or NDC:",
              placeholder = "Enter a product name or NDC..."
            ),
            
            textOutput("directory_count"),
            
            div(
              style = "overflow-x: auto;",
              tableOutput("product_directory")
            ),
            
            helpText(
              "Up to 100 distinct historical product
              listings are displayed."
            ),
            
            helpText(
              "FDA-listed labelers are not necessarily
              manufacturers or dispensing pharmacies."
            ),
            
            helpText(
              "The labeler filter applies only to the
              product directory. It does not change
              the national acquisition cost graphs."
            )
          ),
          
          
          # ---------------------------------------------- Summary table
          
          tabPanel(
            
            "Summary Table",
            
            h3("Acquisition Cost Summary"),
            
            tableOutput("summary_table"),
            
            helpText(
              "Only combinations with observed acquisition
              cost records are displayed. Missing combinations
              are not assigned a cost of zero."
            )
          )
        )
      )
    )
  ),
  
  
  # ==================================================================
  # TAB 2: Predict
  # ==================================================================
  
  tabPanel(
    
    "Predict",
    
    h2("Can You Beat the Model?"),
    
    p(
      "A randomly selected pharmaceutical observation from
      the 2026 testing dataset is displayed below. Guess
      its acquisition cost and compare your prediction
      with the two random forest models."
    ),
    
    fluidRow(
      
      
      # ---------------------------------------------- Game controls
      
      column(
        
        5,
        
        wellPanel(
          
          h3("Mystery Medication"),
          
          tableOutput("mystery_medication"),
          
          numericInput(
            "guess",
            "Your predicted cost per unit ($):",
            value = 0.10,
            min = 0,
            step = 0.01
          ),
          
          actionButton(
            "reveal",
            "Reveal Answer",
            class = "btn-primary"
          ),
          
          actionButton(
            "new_medication",
            "New Medication"
          ),
          
          actionButton(
            "reset_score",
            "Reset Game"
          )
        ),
        
        
        # ---------------------------------------------- Scoreboard
        
        div(
          class = "stat-card",
          
          h4("Scoreboard"),
          
          tableOutput("scoreboard")
        )
      ),
      
      
      # ---------------------------------------------- Prediction results
      
      column(
        
        7,
        
        uiOutput("game_results"),
        
        plotOutput(
          "prediction_plot",
          height = "450px"
        ),
        
        hr(),
        
        h4("Meet Your Competitors"),
        
        p(
          strong("Basic Random Forest:"),
          
          "Uses classification, OTC status, product age,
          dosage form, and release type."
        ),
        
        p(
          strong("Expanded Random Forest:"),
          
          "Uses the same five predictors, plus active
          ingredient group and strength."
        )
      )
    )
  ),
  
  
  # ---------------------------------------------- Footer
  
  footer = tagList(
    
    hr(),
    
    p(
      "Data Sources: CMS National Average Drug Acquisition
      Cost (NADAC) and FDA National Drug Code Directory."
    ),
    
    p(
      "829,576 package-month observations | 695 active
      ingredients | January 2023 - November 2026"
    ),
    
    helpText(
      "This application is for educational and analytical
      purposes. Acquisition costs are not patient retail
      prices or medication recommendations."
    )
  )
)


# ==================================================================
# Server
# ==================================================================

server <- function(input, output, session) {
  
  
  # ==================================================================
  # TAB 1: Explore
  # ==================================================================
  
  # ---------------------------------------------- Filtering available medications
  
  observeEvent(input$pharmacologic_class, {
    
    available_choices <- medication_choices
    
    # Restrict available ingredients to the selected
    # pharmacologic class.
    
    if (input$pharmacologic_class != "All") {
      
      available_ingredients <- classes %>%
        filter(
          pharmacologic_class ==
            input$pharmacologic_class
        ) %>%
        pull(active_ingredient) %>%
        unique()
      
      available_choices <- available_choices %>%
        filter(
          choice_id %in% available_ingredients
        )
    }
    
    # Preserve the current medication selection
    # when it remains available.
    
    selected <- isolate(input$medication)
    
    if (
      length(selected) != 1 ||
      !selected %in% available_choices$choice_id
    ) {
      
      if (
        "GABAPENTIN" %in%
          available_choices$choice_id
      ) {
        
        selected <- "GABAPENTIN"
        
      } else {
        
        selected <- head(
          available_choices$choice_id,
          1
        )
      }
    }
    
    updateSelectizeInput(
      session,
      "medication",
      choices = as.data.frame(available_choices),
      selected = selected,
      server = TRUE
    )
  })
  
  
  # ---------------------------------------------- Identifying selected ingredient
  
  selected_ingredient <- reactive({
    
    req(input$medication)
    
    input$medication
  })
  
  
  # ---------------------------------------------- Selected pharmacologic classes
  
  selected_classes <- reactive({
    
    classes %>%
      filter(
        active_ingredient == selected_ingredient()
      ) %>%
      pull(pharmacologic_class) %>%
      unique() %>%
      sort()
  })
  
  
  # ---------------------------------------------- Available strength options
  
  output$strength_selector <- renderUI({
    
    strengths <- df %>%
      filter(
        active_ingredient == selected_ingredient()
      ) %>%
      pull(strength_mg) %>%
      unique() %>%
      sort()
    
    selectInput(
      "strength",
      "Strength (mg):",
      choices = c("All", strengths),
      selected = "All"
    )
  })
  
  
  # ---------------------------------------------- Filtering medication data
  
  explore_data <- reactive({
    
    req(
      selected_ingredient(),
      input$strength,
      input$classification,
      input$dosage,
      input$release,
      input$years
    )
    
    data <- df %>%
      filter(
        active_ingredient == selected_ingredient(),
        year >= input$years[1],
        year <= input$years[2]
      )
    
    # Filter by NADAC rate-setting classification.
    
    if (input$classification != "All") {
      
      data <- data %>%
        filter(
          classification == input$classification
        )
    }
    
    # Filter by dosage form.
    
    if (input$dosage != "All") {
      
      data <- data %>%
        filter(
          dosage_group == input$dosage
        )
    }
    
    # Filter by release type.
    
    if (input$release != "All") {
      
      data <- data %>%
        filter(
          release_type == input$release
        )
    }
    
    # Filter by pharmaceutical strength.
    
    if (input$strength != "All") {
      
      data <- data %>%
        filter(
          strength_mg == as.numeric(input$strength)
        )
    }
    
    # Do not display nonexistent observations as zero.
    
    validate(
      need(
        nrow(data) > 0,
        "No matching observations. Try changing the filters."
      )
    )
    
    data
  })
  
  
  # ---------------------------------------------- Medication title
  
  output$ingredient_title <- renderText({
    
    str_to_title(
      selected_ingredient()
    )
  })
  
  
  # ---------------------------------------------- Pharmacologic class subtitle
  
  output$ingredient_classes <- renderText({
    
    current_classes <- selected_classes()
    
    if (length(current_classes) == 0) {
      
      "Established pharmacologic class not listed"
      
    } else {
      
      paste(
        current_classes,
        collapse = " | "
      )
    }
  })
  
  
  # ---------------------------------------------- Summary statistics
  
  output$median_cost <- renderText({
    
    dollars(
      median(explore_data()$price)
    )
  })
  
  output$mean_cost <- renderText({
    
    dollars(
      mean(explore_data()$price)
    )
  })
  
  output$observations <- renderText({
    
    format(
      nrow(explore_data()),
      big.mark = ","
    )
  })
  
  output$unique_ndcs <- renderText({
    
    format(
      n_distinct(explore_data()$ndc),
      big.mark = ","
    )
  })
  
  output$unique_labelers <- renderText({
    
    format(
      n_distinct(explore_data()$labelername),
      big.mark = ","
    )
  })
  
  
  # ---------------------------------------------- Acquisition cost vs strength
  
  output$strength_plot <- renderPlot({
    
    data <- explore_data()
    
    # Only fit trendlines for classifications
    # containing multiple distinct strengths.
    
    trend_data <- data %>%
      group_by(classification) %>%
      filter(
        n_distinct(strength_mg) > 1
      ) %>%
      ungroup()
    
    # Each point represents one package-month observation.
    #
    # The logarithmic y-axis allows comparatively small
    # and large acquisition costs to be displayed together.
    #
    # Separate linear regression trendlines are fitted
    # to log10 acquisition cost for each classification.
    
    ggplot(
      data,
      aes(
        x = strength_mg,
        y = price,
        color = classification
      )
    ) +
      geom_point(
        alpha = 0.25,
        size = 2
      ) +
      geom_smooth(
        data = trend_data,
        method = "lm",
        formula = y ~ x,
        se = FALSE,
        linewidth = 1.2
      ) +
      scale_y_log10(
        labels = scales::label_dollar(
          accuracy = 0.0001
        )
      ) +
      scale_color_manual(
        values = classification_colors,
        labels = classification_labels
      ) +
      labs(
        title = "Acquisition Cost vs. Strength",
        subtitle = paste(
          str_to_title(selected_ingredient()),
          "| Individual package-month observations"
        ),
        x = "Strength (mg)",
        y = "Acquisition Cost per Unit ($, Log Scale)",
        color = "Rate Classification"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "bottom"
      )
  })
  
  
  # ---------------------------------------------- Cost over time
  
  output$time_plot <- renderPlot({
    
    data <- explore_data()
    
    monthly_prices <- data %>%
      group_by(month, classification) %>%
      summarize(
        median_price = median(price),
        n = n(),
        .groups = "drop"
      ) %>%
      mutate(
        classification = as.character(classification)
      ) %>%
      complete(
        classification,
        month = seq.Date(
          as.Date(
            paste0(input$years[1], "-01-01")
          ),
          min(
            as.Date(
              paste0(input$years[2], "-12-01")
            ),
            max(df$month)
          ),
          by = "month"
        )
      ) %>%
      arrange(classification, month)
    
    # Missing months remain NA.
    # They are not replaced with zero acquisition costs.
    
    ggplot(
      monthly_prices,
      aes(
        x = month,
        y = median_price,
        color = classification,
        group = classification
      )
    ) +
      geom_line(
        linewidth = 1,
        na.rm = TRUE
      ) +
      geom_point(
        size = 2,
        na.rm = TRUE
      ) +
      scale_y_log10(
        labels = scales::label_dollar(
          accuracy = 0.0001
        )
      ) +
      scale_x_date(
        date_breaks = "6 months",
        date_labels = "%b %Y"
      ) +
      scale_color_manual(
        values = classification_colors,
        labels = classification_labels
      ) +
      labs(
        title = "Acquisition Cost Over Time",
        subtitle = paste(
          str_to_title(selected_ingredient()),
          "| Monthly median acquisition costs"
        ),
        x = "Reporting Month",
        y = "Median Acquisition Cost per Unit ($, Log Scale)",
        color = "Rate Classification"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        ),
        legend.position = "bottom"
      )
  })
  
  
  # ---------------------------------------------- Medication information profile
  
  output$medication_profile <- renderTable({
    
    data <- explore_data()
    
    data.frame(
      
      Characteristic = c(
        "Active Ingredient",
        "Administration Route",
        "Dosage Forms",
        "Available Strengths (mg)",
        "Release Types",
        "Product Types",
        "Marketing Categories",
        "Distinct Product Names",
        "Distinct Labelers",
        "Distinct Package NDCs",
        "First Reporting Month",
        "Last Reporting Month"
      ),
      
      Value = c(
        
        str_to_title(
          selected_ingredient()
        ),
        
        paste(
          sort(unique(data$routename)),
          collapse = "; "
        ),
        
        paste(
          sort(unique(data$dosageformname)),
          collapse = "; "
        ),
        
        paste(
          sort(unique(data$strength_mg)),
          collapse = ", "
        ),
        
        paste(
          sort(unique(data$release_type)),
          collapse = ", "
        ),
        
        paste(
          sort(unique(data$producttypename)),
          collapse = "; "
        ),
        
        paste(
          sort(unique(data$marketingcategoryname)),
          collapse = ", "
        ),
        
        n_distinct(data$product_name),
        
        n_distinct(data$labelername),
        
        n_distinct(data$ndc),
        
        format(
          min(data$month),
          "%B %Y"
        ),
        
        format(
          max(data$month),
          "%B %Y"
        )
      )
    )
  })
  
  
  # ---------------------------------------------- Pharmacologic class information
  
  output$class_table <- renderTable({
    
    current_classes <- selected_classes()
    
    if (length(current_classes) == 0) {
      
      current_classes <-
        "Not listed in matched FDA records"
    }
    
    data.frame(
      `Pharmacologic Class` = current_classes,
      check.names = FALSE
    )
  })
  
  
  # ---------------------------------------------- FDA product names
  
  output$product_names <- renderUI({
    
    product_names <- explore_data() %>%
      pull(product_name) %>%
      str_to_title() %>%
      unique() %>%
      sort()
    
    tags$details(
      
      tags$summary(
        paste(
          "View",
          length(product_names),
          "FDA-listed product names"
        )
      ),
      
      tags$ul(
        lapply(
          product_names,
          tags$li
        )
      )
    )
  })
  
  
  # ---------------------------------------------- FDA labeler names
  
  output$labeler_names <- renderUI({
    
    labeler_names <- explore_data() %>%
      pull(labelername) %>%
      unique() %>%
      sort()
    
    tags$details(
      
      tags$summary(
        paste(
          "View",
          length(labeler_names),
          "FDA-listed labelers"
        )
      ),
      
      tags$ul(
        lapply(
          labeler_names,
          tags$li
        )
      )
    )
  })
  
  
  # ---------------------------------------------- Available labeler options
  
  observe({
    
    labelers <- explore_data() %>%
      pull(labelername) %>%
      unique() %>%
      sort()
    
    selected <- isolate(input$labeler)
    
    if (
      length(selected) != 1 ||
      !selected %in% c("All", labelers)
    ) {
      
      selected <- "All"
    }
    
    updateSelectizeInput(
      session,
      "labeler",
      choices = c("All", labelers),
      selected = selected,
      server = TRUE
    )
  })
  
  
  # ---------------------------------------------- Filtering FDA product directory
  
  directory_data <- reactive({
    
    req(input$labeler)
    
    data <- explore_data()
    
    # Labeler filtering only affects the product directory.
    
    if (input$labeler != "All") {
      
      data <- data %>%
        filter(
          labelername == input$labeler
        )
    }
    
    # Searching by product name or NDC.
    
    if (
      !is.null(input$product_search) &&
      nzchar(input$product_search)
    ) {
      
      data <- data %>%
        filter(
          
          str_detect(
            product_name,
            fixed(
              input$product_search,
              ignore_case = TRUE
            )
          ) |
            
          str_detect(
            ndc,
            fixed(input$product_search)
          )
        )
    }
    
    data %>%
      select(
        ndc,
        product_name,
        labelername,
        strength_mg,
        dosageformname,
        classification,
        packagedescription,
        snapshot_year
      ) %>%
      distinct() %>%
      arrange(
        product_name,
        labelername,
        strength_mg
      )
  })
  
  
  # ---------------------------------------------- Product directory count
  
  output$directory_count <- renderText({
    
    paste(
      nrow(directory_data()),
      "distinct historical listings match your selection."
    )
  })
  
  
  # ---------------------------------------------- FDA product directory
  
  output$product_directory <- renderTable({
    
    data <- directory_data()
    
    validate(
      need(
        nrow(data) > 0,
        "No matching product listings."
      )
    )
    
    data %>%
      mutate(
        
        classification = recode(
          as.character(classification),
          "Generic" = "Generic-rate",
          "Brand" = "Brand-rate"
        ),
        
        snapshot_year = as.character(snapshot_year),
        
        strength_mg = format(
          strength_mg,
          scientific = FALSE,
          trim = TRUE
        )
      ) %>%
      rename(
        NDC = ndc,
        `Product Name` = product_name,
        Labeler = labelername,
        `Strength (mg)` = strength_mg,
        `Dosage Form` = dosageformname,
        Classification = classification,
        Packaging = packagedescription,
        `FDA Snapshot` = snapshot_year
      ) %>%
      head(100)
  })
  
  
  # ---------------------------------------------- Acquisition cost summary table
  
  output$summary_table <- renderTable({
    
    explore_data() %>%
      group_by(
        Strength = strength_mg,
        Classification = classification
      ) %>%
      summarize(
        
        Observations = n(),
        
        NDCs = n_distinct(ndc),
        
        Labelers = n_distinct(labelername),
        
        Mean = mean(price),
        
        Median = median(price),
        
        Minimum = min(price),
        
        Maximum = max(price),
        
        .groups = "drop"
      ) %>%
      mutate(
        
        Classification = recode(
          as.character(Classification),
          "Generic" = "Generic-rate",
          "Brand" = "Brand-rate"
        ),
        
        Strength = format(
          Strength,
          scientific = FALSE,
          trim = TRUE
        ),
        
        across(
          c(
            Mean,
            Median,
            Minimum,
            Maximum
          ),
          dollars
        )
      )
    
  }, digits = 0)
  
  
  # ==================================================================
  # TAB 2: Predict
  # ==================================================================
  
  # ---------------------------------------------- Game state
  
  game <- reactiveValues(
    
    row = sample(
      seq_len(nrow(game_data)),
      1
    ),
    
    revealed = FALSE,
    
    user_guess = NA_real_,
    
    rounds = 0,
    
    user_wins = 0,
    
    basic_wins = 0,
    
    expanded_wins = 0
  )
  
  
  # ---------------------------------------------- Current medication
  
  mystery <- reactive({
    
    game_data[game$row, ]
  })
  
  
  # ---------------------------------------------- Mystery medication characteristics
  
  output$mystery_medication <- renderTable({
    
    data <- mystery()
    
    data.frame(
      
      Characteristic = c(
        "Active Ingredient",
        "Strength",
        "Classification",
        "OTC",
        "Dosage Form",
        "Release Type",
        "Product Age"
      ),
      
      Value = c(
        
        str_to_title(
          data$active_ingredient
        ),
        
        paste(
          data$strength_mg,
          "mg"
        ),
        
        as.character(
          data$classification
        ),
        
        ifelse(
          data$otc == "Y",
          "Yes",
          "No"
        ),
        
        as.character(
          data$dosage_group
        ),
        
        as.character(
          data$release_type
        ),
        
        paste(
          round(data$product_age, 1),
          "years"
        )
      )
    )
  })
  
  
  # ---------------------------------------------- Revealing the answer
  
  observeEvent(input$reveal, {
    
    req(
      !is.na(input$guess),
      is.finite(input$guess),
      input$guess >= 0
    )
    
    # Prevent counting the same round multiple times.
    
    if (!game$revealed) {
      
      data <- mystery()
      
      game$user_guess <- input$guess
      
      errors <- c(
        abs(game$user_guess - data$price),
        abs(data$pred_rf_basic - data$price),
        abs(data$pred_rf - data$price)
      )
      
      winners <- which(
        errors == min(errors)
      )
      
      game$rounds <- game$rounds + 1
      
      if (1 %in% winners) {
        
        game$user_wins <- game$user_wins + 1
      }
      
      if (2 %in% winners) {
        
        game$basic_wins <- game$basic_wins + 1
      }
      
      if (3 %in% winners) {
        
        game$expanded_wins <- game$expanded_wins + 1
      }
      
      game$revealed <- TRUE
    }
  })
  
  
  # ---------------------------------------------- Selecting a new medication
  
  observeEvent(input$new_medication, {
    
    game$row <- sample(
      seq_len(nrow(game_data)),
      1
    )
    
    game$revealed <- FALSE
    
    game$user_guess <- NA_real_
    
    updateNumericInput(
      session,
      "guess",
      value = 0.10
    )
  })
  
  
  # ---------------------------------------------- Resetting the game
  
  observeEvent(input$reset_score, {
    
    game$rounds <- 0
    
    game$user_wins <- 0
    
    game$basic_wins <- 0
    
    game$expanded_wins <- 0
    
    game$revealed <- FALSE
    
    game$user_guess <- NA_real_
    
    game$row <- sample(
      seq_len(nrow(game_data)),
      1
    )
    
    updateNumericInput(
      session,
      "guess",
      value = 0.10
    )
  })
  
  
  # ---------------------------------------------- Scoreboard
  
  output$scoreboard <- renderTable({
    
    data.frame(
      
      Player = c(
        "You",
        "Basic RF",
        "Expanded RF",
        "Rounds Played"
      ),
      
      Score = c(
        game$user_wins,
        game$basic_wins,
        game$expanded_wins,
        game$rounds
      )
    )
    
  }, digits = 0)
  
  
  # ---------------------------------------------- Displaying game results
  
  output$game_results <- renderUI({
    
    if (!game$revealed) {
      
      return(
        
        div(
          class = "stat-card",
          
          h3("What do you think it costs?"),
          
          p(
            "Enter your prediction and reveal the
            answer to see how you compare with
            the models."
          )
        )
      )
    }
    
    data <- mystery()
    
    predictions <- c(
      game$user_guess,
      data$pred_rf_basic,
      data$pred_rf
    )
    
    errors <- abs(
      predictions - data$price
    )
    
    players <- c(
      "You",
      "Basic Random Forest",
      "Expanded Random Forest"
    )
    
    winners <- players[
      errors == min(errors)
    ]
    
    tagList(
      
      div(
        class = "stat-card",
        
        "Actual Published NADAC",
        
        div(
          class = "stat-value",
          dollars(data$price)
        ),
        
        p(data$ndc_description)
      ),
      
      h3(
        paste(
          "Closest prediction:",
          paste(
            winners,
            collapse = " and "
          )
        )
      ),
      
      h4(
        paste(
          "Your absolute error:",
          dollars(errors[1])
        )
      ),
      
      p(
        paste(
          "Basic RF absolute error:",
          dollars(errors[2])
        )
      ),
      
      p(
        paste(
          "Expanded RF absolute error:",
          dollars(errors[3])
        )
      )
    )
  })
  
  
  # ---------------------------------------------- Visualizing predictions
  
  output$prediction_plot <- renderPlot({
    
    req(game$revealed)
    
    data <- mystery()
    
    predictions <- data.frame(
      
      Model = factor(
        
        c(
          "Actual Cost",
          "Your Guess",
          "Basic RF",
          "Expanded RF"
        ),
        
        levels = c(
          "Actual Cost",
          "Your Guess",
          "Basic RF",
          "Expanded RF"
        )
      ),
      
      Price = c(
        data$price,
        game$user_guess,
        data$pred_rf_basic,
        data$pred_rf
      )
    )
    
    ggplot(
      predictions,
      aes(
        x = Model,
        y = Price,
        fill = Model
      )
    ) +
      geom_col(
        width = 0.65
      ) +
      geom_text(
        aes(
          label = dollars(Price)
        ),
        vjust = -0.5,
        size = 4
      ) +
      geom_hline(
        yintercept = data$price,
        linetype = "dashed",
        color = "red"
      ) +
      scale_fill_manual(
        values = c(
          "#173f50",
          "#d8a04c",
          "#9ebec5",
          "#147e83"
        )
      ) +
      scale_y_continuous(
        expand = expansion(
          mult = c(0, 0.15)
        )
      ) +
      labs(
        title = "How Did Your Prediction Compare?",
        x = NULL,
        y = "Acquisition Cost per Unit ($)"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none"
      )
  })
}


# ==================================================================
# Running Shiny Application
# ==================================================================

shinyApp(ui, server)
