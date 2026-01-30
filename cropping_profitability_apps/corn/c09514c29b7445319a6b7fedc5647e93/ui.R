# ==============================================================================
# ui.R
# Purpose: Define UI elements for Corn Profits App
# Author: Boersma, Nicholas
# Date: 2025 March 18
# ==============================================================================

library(shiny)
library(shinyjs)
library(plotly)


ui <- fluidPage(
  useShinyjs(),  # Initialize shinyjs
  
  titlePanel("Corn Profitability Calculator"),
  
  sidebarLayout(
    sidebarPanel(
      # Projected Profit Section
      h3("Projected Profit ($/ac)"),
      uiOutput("projected_profit"),
      
      # Revenue Projection Section
      h3("Revenue Projection"),
      sliderInput("corn_grain_price", "Corn Grain Price ($/bu)", 
                  min = 3.75, max = 6.15, value = 4.62, step = 0.02),
      sliderInput("yield", "Projected Yield (bu/ac)", 
                  min = 150, max = 300, value = 220, step = 1, width = "100%"),  # Keep this
      div(
        style = "border: 2px solid #28a745; background-color: #d4edda; padding: 10px; font-size: 16px; font-weight: bold; text-align: center;",
        textOutput("gross_revenue")
      ),
      div(
        style = "border: 2px solid #dc3545; background-color: #f8d7da; padding: 10px; font-size: 16px; font-weight: bold; text-align: center; margin-top: 10px;",
        textOutput("production_cost_total")
      ),
      
      # Profit Threshold Section with Sensitivity Slider
      h3("Profit Threshold"),
      div(
        style = "border: 2px solid #ffc107; background-color: #fff3cd; padding: 10px; font-size: 16px; font-weight: bold; text-align: center; position: relative;",
        
        # Gear Icon to Toggle Sensitivity Slider (Smaller, Upper Right Corner)
        actionButton("toggle_sensitivity", "⚙️",
                     style = "border: none; background: none; cursor: pointer; font-size: 14px; color: #555; 
                        position: absolute; top: 3px; right: 3px; padding: 2px;"),
        
        # Profit Threshold Label Above the Slider
        div(
          style = "font-size: 14px; font-weight: bold; color: #333; margin-bottom: 5px;",
          "$ / ac"
        ),
        
        # Profit Threshold Slider
        sliderInput("profit_threshold", label = NULL, 
                    min = 0, max = 600, value = 300, step = 10, width = "100%"),
        
        # Hidden Sensitivity Slider
        hidden(
          div(id = "sensitivity_settings",
              sliderInput("profit_sensitivity", label = "Color Scale Sensitivity (+/- bu/ac)", 
                          min = 10, max = 200, value = 140, step = 5, ticks = FALSE, width = "100%")
          )
        )
      )
      
      ,

      # Management Options Section (RESTORED!)
      h3("Management Options"),
      selectInput("crop_rotation", "Crop Rotation Strategy", choices = c("Corn/Corn", "Corn/Soy")),
      sliderInput("spray_passes", "Planned Spray Applications",
                  min = 0, max = 5, value = 2, step = 1, ticks = FALSE, width = "100%"),
      selectInput("fertilizer_form", "N Fertilizer Form", choices = c("UAN 32%", "Anhydrous Ammonia")),
      
      # Fertilizer Targets Section (RESTORED!)
      h3("Fertilizer Targets"),
      div(
        style = "font-size: 14px; font-weight: bold; margin-bottom: 5px;",
        "N Application Rate (lbs/ac)*"
      ),
      div(
        style = "padding: 10px; margin-bottom: 10px; border: 2px solid #0073e6;",
        uiOutput("total_n_applied"),
        textOutput("n_from_uan_anhydrous"),
        textOutput("n_from_dap")
      ),
      sliderInput("p_rate", "P Application Rate (lbs/ac)",
                  min = 0, max = 300, value = 80, step = 10, ticks = FALSE, width = "100%"),
      sliderInput("k_rate", "K Application Rate (lbs/ac)",
                  min = 0, max = 300, value = 60, step = 10, ticks = FALSE, width = "100%"),
      
      # Ag Products Costs Section
      h3("Ag Products Costs"),
      div(
        style = "border: 2px solid #dc3545; background-color: #f8d7da; padding: 10px; font-size: 16px; font-weight: bold; text-align: center; margin-bottom: 10px; position: relative;",
        
        # Gear Icon to Toggle ag costs (Smaller, Upper Right Corner)
        actionButton("toggle_ag_costs", "⚙️",
                     style = "border: none; background: none; cursor: pointer; font-size: 16px; color: #555; 
                        position: absolute; top: 5px; right: 5px; padding: 2px;"),
        
        textOutput("total_ag_products_cost")
      ),
      
     # actionButton("toggle_ag_costs", "View/Edit Ag Products Costs", 
     #               style = "background-color: #0073e6; color: white; border: none; padding: 10px; font-size: 14px; cursor: pointer;"),
      hidden(
        div(
          id = "ag_products_costs",
          h4("Nutrient Cost Summary"),
          div(
            style = "padding: 10px; border: 2px solid #0073e6; background-color: #e6f7ff; font-size: 14px;",
            strong(h4("Total Fertilizer Cost")),
            div(style = "font-size: 18px; font-weight: bold;", uiOutput("total_fertilizer_cost")),
            h4("Effective Nutrient Cost"),
            textOutput("n_cost_per_lb"),
            textOutput("p_cost_per_lb"),
            textOutput("k_cost_per_lb")
          ),
          h4("Assumed Product Costs"),
          
          #sliderInput("seed_corn", "Seed Corn ($/ac)",
          #            min = 90, max = 180, value = 135, step = 5, ticks = FALSE, width = "100%"),
          numericInput("seed_corn", "Seed Corn ($/ac)", value = 135, min = 0),
          #sliderInput("pesticide", "Pesticide ($/ac/pass)",
          #            min = 10, max = 50, value = 20, step = 1, ticks = FALSE, width = "100%"),
          numericInput("pesticide", "Pesticide ($/ac/pass)", value = 20, min = 0),
          #sliderInput("uan", "UAN 32% ($/ton)",
          #            min = 250, max = 450, value = 360, step = 5, ticks = FALSE, width = "100%"),
          numericInput("uan", "UAN 32% ($/ton)", value = 359.50, min = 0),
          #sliderInput("anhydrous", "Anhydrous Ammonia ($/ton)",
          #            min = 650, max = 900, value = 730, step = 10, ticks = FALSE, width = "100%"),
          numericInput("anhydrous", "Anhydrous Ammonia ($/ton)", value = 730.86, min = 0),
          #sliderInput("dap", "DAP (18:46:0) ($/ton)",
          #            min = 590, max = 800, value = 645, step = 10, ticks = FALSE, width = "100%"),
          numericInput("dap", "DAP ($/ton)", value = 642.51, min = 0),
          #sliderInput("potash", "Potash ($/ton)",
          #            min = 375, max = 600, value = 450, step = 10, ticks = FALSE, width = "100%"),
          numericInput("potash", "Potash ($/ton)", value = 446.43, min = 0)
        )
      ),
      
      # Management Costs Section (RESTORED!)
      h3("Management Costs"),
      div(
        style = "border: 2px solid #dc3545; background-color: #f8d7da; padding: 10px; font-size: 16px; font-weight: bold; text-align: center; margin-bottom: 10px; position: relative",
        actionButton("toggle_management_costs", "⚙️",
                     style = "border: none; background: none; cursor: pointer; font-size: 16px; color: #555; 
                        position: absolute; top: 5px; right: 5px; padding: 2px;"),
        textOutput("total_management_costs")
      ),
      #actionButton("toggle_management_costs", "View/Edit Management Costs", style = "background-color: #0073e6; color: white; border: none; padding: 10px; font-size: 14px; cursor: pointer;"),
      hidden(
        div(
          id = "management_costs",
          numericInput("tillage_cost", "Tillage ($/ac)", value = 20, min = 0),
          numericInput("spray_application_cost", "Spray Application ($/pass/ac)", value = 9, min = 0),
          numericInput("pk_fertilizer_application_cost", "P&K Fertilizer Application ($/ac)", value = 9, min = 0),
          numericInput("n_fertilizer_application_cost", "N Fertilizer Application ($/ac)", value = 9, min = 0),
          numericInput("planting_cost", "Planting ($/ac)", value = 25, min = 0),
          numericInput("corn_combining_cost", "Corn Combining ($/ac)", value = 48, min = 0),
          numericInput("grain_hauling_in_field_cost", "In-Field Grain Hauling ($/ac)", value = 8, min = 0),
          numericInput("grain_hauling_to_market_cost", "To-Market Grain Hauling ($/bu)", value = 0.10, min = 0)
        )
      ),
      
      # Land & Misc Costs Section
      h3("Land & Misc Costs"),
      div(
        style = "border: 2px solid #dc3545; background-color: #f8d7da; padding: 10px; font-size: 16px; font-weight: bold; text-align: center; margin-bottom: 10px; position: relative",
        actionButton("toggle_misc_costs", "⚙️",
                     style = "border: none; background: none; cursor: pointer; font-size: 16px; color: #555; 
                        position: absolute; top: 5px; right: 5px; padding: 2px;"),
        textOutput("total_land_misc_cost")
      ),
      #actionButton("toggle_misc_costs", "View/Edit Land & Misc Costs", style = "background-color: #0073e6; color: white; border: none; padding: 10px; font-size: 14px; cursor: pointer;"),
      hidden(
        div(
          id = "misc_costs",
          numericInput("land_cost", "Land Cost ($/ac)", value = 200, min = 0),
          numericInput("misc_cost_1", "Insurance Cost ($/ac)", value = 0, min = 0),
          numericInput("misc_cost_2", "Soil Sampling Cost ($/ac)", value = 0, min = 0),
          numericInput("misc_cost_3", "Taxes ($/ac)", value = 0, min = 0),
          numericInput("misc_cost_4", "Other Costs ($/ac)", value = 0, min = 0)
        )
      )
    ),
    mainPanel(
      h4("Corn Profitability Projection"),
      
      # Display ONLY the new interactive Plotly graph
      plotlyOutput("profitability_plotly2", height = "500px")
    )
    
    
  )
)

