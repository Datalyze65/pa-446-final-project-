
library(shiny)
library(tidycensus)
library(tidyverse)
library(jsonlite)
library(tidymodels)
library(rpart)
library(rpart.plot)
library(viridis)

readRenviron("~/.Renviron")



acs_variables <- c(
  median_income       = "B19013_001",
  total_population    = "B01003_001",
  poverty_total       = "B17001_001",
  poverty_below       = "B17001_002",
  white_population    = "B02008_001",
  black_population    = "B02009_001",
  asian_population    = "B02011_001",
  hispanic_population = "B03003_003"
)

acs_zip_codes_5_year_data <- get_acs(
  geography = "zcta",
  variables = acs_variables,
  year      = 2023,
  survey    = "acs5",
  output    = "wide"
)

cleaned_acs_dataset <- acs_zip_codes_5_year_data %>%
  transmute(
    ZIP              = GEOID,
    median_income    = median_incomeE,
    total_population = total_populationE,
    poverty_rate     = poverty_belowE / poverty_totalE,
    white_share      = white_populationE / total_populationE,
    black_share      = black_populationE / total_populationE,
    asian_share      = asian_populationE / total_populationE,
    hispanic_share   = hispanic_populationE / total_populationE
  )


cdc_url <- "https://data.cdc.gov/resource/qnzd-25i4.json?$limit=500000"

tabulation_area_raw <- fromJSON(cdc_url) %>%
  as.data.frame()

long_location2022 <- tabulation_area_raw %>%
  mutate(
    ZIP  = sprintf("%05d", as.integer(locationname)),
    year = as.integer(year)
  ) %>%
  filter(
    year == 2022,
    data_value_type == "Crude prevalence"
  )


obesity_zip <- tabulation_area_raw %>%
  mutate(
    ZIP  = sprintf("%05d", as.integer(locationname)),
    year = as.integer(year)
  ) %>%
  filter(
    data_value_type %in% c("Crude prevalence", "Age-adjusted prevalence"),
    str_detect(measure, regex("Obesity", ignore_case = TRUE))
  ) %>%
  group_by(ZIP) %>%
  filter(year == max(year, na.rm = TRUE)) %>%
  ungroup() %>%
  transmute(
    ZIP,
    pct_obesity = as.numeric(data_value)
  ) %>%
  distinct()

if (nrow(obesity_zip) == 0) {
  stop("No obesity data found in CDC dataset.")
}



public_health_fulldataset <- long_location2022 %>%
  select(ZIP) %>% distinct() %>%
  left_join(cleaned_acs_dataset, by = "ZIP") %>%
  left_join(obesity_zip,         by = "ZIP")

healthcare_analysis <- public_health_fulldataset %>%
  select(
    ZIP,
    median_income,
    poverty_rate,
    white_share,
    black_share,
    asian_share,
    hispanic_share,
    pct_obesity
  ) %>%
  drop_na() %>%
  mutate(
    high_obesity_flag = if_else(
      pct_obesity >= median(pct_obesity, na.rm = TRUE),
      "high", "lower"
    )
  )



set.seed(123)

obesity_split <- initial_split(
  healthcare_analysis,
  prop   = 0.8,
  strata = high_obesity_flag
)

obesity_train <- training(obesity_split)
obesity_test  <- testing(obesity_split)

tree_spec <- decision_tree(
  tree_depth      = 5,
  cost_complexity = 0.001
) %>%
  set_engine("rpart") %>%
  set_mode("classification")

tree_wf <- workflow() %>%
  add_model(tree_spec) %>%
  add_formula(
    as.factor(high_obesity_flag) ~
      median_income + poverty_rate +
      white_share + black_share + asian_share + hispanic_share
  )

tree_fit <- tree_wf %>%
  fit(data = obesity_train)

simple_tree <- tree_fit %>%
  extract_fit_parsnip() %>%
  purrr::pluck("fit")



ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto,
                     Helvetica, Arial, sans-serif;
      }
      .reflection-container {
        padding: 20px 30px;
        max-width: 1000px;
        margin: 10px auto 40px auto;
        font-size: 16px;
        line-height: 1.7;
        text-align: justify;
      }
    "))
  ),
  titlePanel("Neighborhood Inequality & Obesity Across ZIP Codes"),
  sidebarLayout(
    sidebarPanel(
      helpText("Filter ZIP codes by median household income."),
      sliderInput(
        "income_range",
        "Median household income range ($):",
        min   = floor(min(healthcare_analysis$median_income, na.rm = TRUE) / 1000) * 1000,
        max   = ceiling(max(healthcare_analysis$median_income, na.rm = TRUE) / 1000) * 1000,
        value = range(healthcare_analysis$median_income, na.rm = TRUE),
        step  = 5000,
        pre   = "$",
        sep   = ","
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Visualization 1: Income vs Obesity",
          br(),
          p("Scatterplot of ZIP codes showing how adult obesity prevalence changes across the income distribution. Points are colored by poverty rate to highlight structural disadvantage."),
          plotOutput("income_obesity_plot")
        ),
        tabPanel(
          "Visualization 2: Obesity by Racial/Ethnic Concentration",
          br(),
          p("Comparison of average obesity levels in ZIP codes that have the highest concentration of each racial/ethnic group."),
          plotOutput("race_obesity_plot")
        ),
        tabPanel(
          "Visualization 3: Income–Poverty Heatmap",
          br(),
          p("Heatmap showing how obesity varies across combinations of income and poverty quintiles, highlighting where structural disadvantage is most concentrated."),
          plotOutput("socio_heatmap")
        ),
        tabPanel(
          "Decision Tree (ML)",
          br(),
          h3("Decision Tree: Higher vs Lower Obesity ZIP Codes"),
          p("This decision tree uses median income, poverty rate, and racial composition to classify ZIP codes into higher versus lower obesity prevalence."),
          br(),
          plotOutput("obesity_tree_plot")
        ),
        tabPanel(
          "Ethics & Fairness Reflection",
          br(),
          div(
            class = "reflection-container",
            h3("Step 3 & Step 7: Data Quality, Ethics, and Fairness Reflection"),
            br(),
            tags$p(
              "Some biases and limitations in the dataset at hand would be that the ZIP codes used in the dataset are based on mail delivery routes. Multiple people who list an address for mail do not actually live there full-time. For example, my sister moved in with her fiancé and still visits us every week, which prompted her not to update her address. A second issue with this would be that ZIP codes used by the Census are approximations and not 100 percent accurate. This affects the outcomes in quality because these can artificially over-exaggerate or severely underestimate populations or obesity outcomes."
            ),
            tags$p(
              "There is also a concept I learned in Public Health 120 where ecological fallacy comes into play. We are analyzing relationships at the ZIP code level and not at the individual level. This essentially demonstrates area-level trends and not individual variability. There are also no social determinants in the dataset that capture important confounders such as access to healthy food options, healthcare facilities, transportation, or environmental conditions like air quality. My dataset only included variables such as income, racial makeup, poverty, and a handful of health indicators such as obesity."
            ),
            tags$p(
              "There also seems to be a temporal mismatch between datasets. The ACS 5-year estimates represent 2019–2023 averages and are not strictly from the present year. When the government collected the data, certain groups likely felt under-represented because of issues such as language barriers, culture, not responding to surveys, mistrust in government institutions, or concerns about data privacy and cyber theft. Many undocumented immigrants are scared to participate in government surveys, and many of these communities are marginalized or live in poor rural or urban areas."
            ),
            tags$p(
              "How I would responsibly present these findings to policymakers would be to avoid treating ZIP codes as if they perfectly represent individual-level diagnoses. Everyone is very different individually with different needs. I would make sure to highlight uncertainty as well as margins of error, especially because smaller population areas rely on survey samples and are more prone to sampling error. Moreover, I would communicate where investments might help reduce obesity and related chronic disease risk: improving access to healthy food, increasing community health clinics or mental health clinics, and expanding preventive screening programs."
            ),
            tags$p(
              "Moving forward, I would not push the blame on individuals but rather focus on structural issues and lack of resources in vulnerable communities. Many of these communities do not have enough clinics or healthy food options nearby, and these gaps can contribute to higher rates of obesity and chronic diseases like diabetes. I would also recommend that policymakers give analysts access to other forms of data such as grocery store density, transit data, crime data, and hospital access."
            ),
            tags$p(
              "An important factor in this analysis is that visual patterns in the graphs can look very clean, with clusters that appear to show very low prevalence or very strong associations. This can be misleading when some ZIP codes have missing data, which show up as blank spots and could be misinterpreted as 'no problem here.' This is a serious issue that has to be addressed carefully, and we should not assume that everything in the graph fully represents 100 percent of that community."
            )
          )
        )
      )
    )
  )
)


server <- function(input, output, session) {
  
  
  filtered_health <- reactive({
    healthcare_analysis %>%
      filter(
        median_income >= input$income_range[1],
        median_income <= input$income_range[2]
      )
  })
  
 
  output$income_obesity_plot <- renderPlot({
    df <- filtered_health()
    
    ggplot(
      df,
      aes(
        x = median_income,
        y = pct_obesity,
        color = poverty_rate
      )
    ) +
      geom_point(alpha = 0.6, size = 2) +
      scale_color_viridis_c(option = "plasma") +
      geom_smooth(method = "lm", se = FALSE, color = "white", linewidth = 1) +
      labs(
        x = "Median household income ($)",
        y = "Adult obesity prevalence (%)",
        color = "Poverty rate",
        title = "Income, Poverty, and Obesity Across ZIP Codes"
      ) +
      theme_minimal(base_size = 14)
  })
  
  # Visualization 2: Obesity by racial/ethnic concentration (multi-group comparison)
  output$race_obesity_plot <- renderPlot({
    race_groups <- healthcare_analysis %>%
      mutate(
        white_q    = ntile(white_share,    5),
        black_q    = ntile(black_share,    5),
        asian_q    = ntile(asian_share,    5),
        hispanic_q = ntile(hispanic_share, 5)
      ) %>%
      summarise(
        White    = mean(pct_obesity[white_q == 5],    na.rm = TRUE),
        Black    = mean(pct_obesity[black_q == 5],    na.rm = TRUE),
        Asian    = mean(pct_obesity[asian_q == 5],    na.rm = TRUE),
        Hispanic = mean(pct_obesity[hispanic_q == 5], na.rm = TRUE)
      ) %>%
      pivot_longer(
        cols      = everything(),
        names_to  = "Group",
        values_to = "Mean_Obesity"
      )
    
    ggplot(
      race_groups,
      aes(x = Group, y = Mean_Obesity, fill = Group)
    ) +
      geom_col() +
      labs(
        title = "Obesity in ZIP Codes with Highest Racial/Ethnic Concentration",
        x     = "Racial/Ethnic Group",
        y     = "Average adult obesity prevalence (%)"
      ) +
      theme_minimal(base_size = 14)
  })
  

  output$socio_heatmap <- renderPlot({
    socio_df <- healthcare_analysis %>%
      mutate(
        income_q  = ntile(median_income, 5),
        poverty_q = ntile(poverty_rate,   5)
      ) %>%
      group_by(income_q, poverty_q) %>%
      summarise(
        mean_obesity = mean(pct_obesity, na.rm = TRUE),
        .groups      = "drop"
      )
    
    ggplot(
      socio_df,
      aes(
        x    = income_q,
        y    = poverty_q,
        fill = mean_obesity
      )
    ) +
      geom_tile(color = "white") +
      scale_fill_viridis_c(option = "inferno") +
      labs(
        title = "Obesity Across Income and Poverty Quintiles",
        x     = "Income quintile (1 = lowest income, 5 = highest)",
        y     = "Poverty quintile (1 = lowest poverty, 5 = highest)",
        fill  = "Mean obesity (%)"
      ) +
      theme_minimal(base_size = 14)
  })
  

  output$obesity_tree_plot <- renderPlot({
    op <- par(no.readonly = TRUE)
    on.exit(par(op), add = TRUE)
    par(mar = c(4, 4, 2, 1))
    
    rpart.plot(
      simple_tree,
      type          = 3,
      extra         = 104,
      fallen.leaves = TRUE,
      roundint      = FALSE,
      main          = "Decision Tree: Higher vs Lower Obesity ZIP Codes"
    )
  })
}



shinyApp(ui = ui, server = server)


