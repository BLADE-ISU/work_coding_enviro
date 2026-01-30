# ==============================================================================
# server.R
# Purpose: Define server logic for Corn profits App
# Author: Boersma, Nicholas
# Date: 2025 March 18
# ==============================================================================

server <- function(input, output, session) {
  # ---- Toggle UI Sections ----
  observeEvent(input$toggle_sensitivity, {
    toggle("sensitivity_settings")
  })
  
  observeEvent(input$toggle_ag_costs, {
    toggle("ag_products_costs")
  })
  
  observeEvent(input$toggle_management_costs, {
    toggle("management_costs")
  })
  
  observeEvent(input$toggle_misc_costs, {
    toggle("misc_costs")
  })
  
  # ---- Toggle Gradient Settings UI Section ----
  observeEvent(input$toggle_gradient_settings, {
    toggle("gradient_settings")
  })
  
  # Automatically collapse gradient menu when a selection is made
  observeEvent(input$profit_gradient_percent, {
    hide("gradient_settings")
  })
  
  observe({
    print(paste("Profit Threshold Input:", input$profit_threshold))
    print(paste("Profit Gradient % Input:", input$profit_gradient_percent))
  })
  

  
  # Prevent crashes when backspacing in the profit threshold box
  observe({
    if (is.null(input$profit_threshold) || input$profit_threshold == "" || is.na(input$profit_threshold)) {
      updateNumericInput(session, "profit_threshold", value = 300)  # Set safe default
    }
  })
  
  # ---- Click Event to Update Sliders ----
  observeEvent(event_data("plotly_click", source = "profitability_plot"), {
    click_data <- event_data("plotly_click", source = "profitability_plot")
    
    if (!is.null(click_data)) {
      # Round values to the nearest allowed step
      new_yield <- round(click_data$x, 0)  # Round to nearest 1 bu/ac
      new_price <- round(click_data$y, 2)  # Round to nearest $0.02
      
      # **Ensure values are within allowed ranges**
      if (new_yield >= 125 && new_yield <= 300) {
        updateSliderInput(session, "yield", value = new_yield)
      }
      
      if (new_price >= 3.75 && new_price <= 6.15) {
        updateSliderInput(session, "corn_grain_price", value = new_price)
      }
    }
  })
  
  
  # ---- Dynamic Calculation: N lbs applied per acre ----
  output$total_n_applied <- renderUI({
    n_applied <- if (input$crop_rotation == "Corn/Corn") {
      input$yield * 1  # 1 lb N per bushel for Corn/Corn
    } else {
      input$yield * 0.85  # 0.85 lb N per bushel for Corn/Soy
    }
    
    # Use <strong> tags for bold formatting
    HTML(paste0("<strong>Total N applied:</strong> <strong>", round(n_applied, 2), " lbs/acre</strong>"))
  })
  
  # ---- Display N from each source ----
  output$n_from_dap <- renderText({
    calc <- fertilizer_calculations()
    paste("DAP N:", round(calc$n_from_dap, 2), "lbs/acre")
  })
  
  output$n_from_uan_anhydrous <- renderText({
    calc <- fertilizer_calculations()
    paste("N from", input$fertilizer_form, ":", round(calc$n_from_uan_anhydrous, 2), "lbs/acre")
  })
  
  output$n_from_uan_anhydrous <- renderText({
    calc <- fertilizer_calculations()
    
    # Shortened labels
    n_source <- if (input$fertilizer_form == "UAN 32%") "UAN N:" else "Anhydrous N:"
    
    paste(n_source, round(calc$n_from_uan_anhydrous, 2), "lbs/acre")
  })
  
  
  # ---- Reactive Fertilizer Calculations ----
  fertilizer_calculations <- reactive({
    # Total N needed based on crop rotation
    total_n_needed <- if (input$crop_rotation == "Corn/Corn") {
      input$yield * 1
    } else {
      input$yield * 0.85
    }
    
    # P and K requirements
    dap_needed <- input$p_rate / 0.46  # DAP provides 46% P
    n_from_dap <- dap_needed * 0.18    # DAP also provides 18% N
    potash_needed <- input$k_rate / 0.60  # Potash contains 60% K
    
    # Remaining N needed (subtract N from DAP contribution)
    remaining_n_needed <- max(0, total_n_needed - n_from_dap)
    
    # Calculate N from selected fertilizer
    n_from_uan_anhydrous <- 0
    
    if (input$fertilizer_form == "UAN 32%") {
      uan_needed <- remaining_n_needed / 0.32  # UAN contains 32% N
      n_from_uan_anhydrous <- uan_needed * 0.32
    } else if (input$fertilizer_form == "Anhydrous Ammonia") {
      anhydrous_needed <- remaining_n_needed / 0.82  # Anhydrous contains 82% N
      n_from_uan_anhydrous <- anhydrous_needed * 0.82
    }
    
    # Total N Applied
    total_n_applied <- n_from_dap + n_from_uan_anhydrous
    
    # Calculate amount of main N source required
    uan_needed <- 0
    anhydrous_needed <- 0
    uan_cost <- 0
    anhydrous_cost <- 0
    
    if (input$fertilizer_form == "UAN 32%") {
      uan_needed <- remaining_n_needed / 0.32  # UAN contains 32% N
      uan_cost <- uan_needed * (input$uan / 2000)  # Convert from per-ton cost
    } else if (input$fertilizer_form == "Anhydrous Ammonia") {
      anhydrous_needed <- remaining_n_needed / 0.82  # Anhydrous contains 82% N
      anhydrous_cost <- anhydrous_needed * (input$anhydrous / 2000)
    }
    
    # Total fertilizer cost
    dap_cost <- dap_needed * (input$dap / 2000)
    potash_cost <- potash_needed * (input$potash / 2000)
    total_fertilizer_cost <- uan_cost + anhydrous_cost + dap_cost + potash_cost
    
    # Adjusted Cost per lb of N (only from primary N source)
    effective_n_cost_per_lb <- if (remaining_n_needed > 0) {
      (uan_cost + anhydrous_cost) / total_n_needed  # Cost per lb of all applied N
    } else {
      0
    }
    
    # Ensure nutrient cost breakdown sums to total fertilizer cost
    effective_n_cost_per_ac <- if (total_fertilizer_cost > 0) (uan_cost + anhydrous_cost) else 0
    effective_p_cost_per_ac <- if (total_fertilizer_cost > 0) dap_cost else 0
    effective_k_cost_per_ac <- if (total_fertilizer_cost > 0) potash_cost else 0
    
    # Check sum to ensure accuracy
    total_check <- effective_n_cost_per_ac + effective_p_cost_per_ac + effective_k_cost_per_ac
    
    return(list(
      total_fertilizer_cost = total_fertilizer_cost,
      effective_n_cost_per_ac = effective_n_cost_per_ac,
      effective_p_cost_per_ac = effective_p_cost_per_ac,
      effective_k_cost_per_ac = effective_k_cost_per_ac,
      total_check = total_check,
      total_n_applied = total_n_applied,
      n_from_dap = n_from_dap,
      n_from_uan_anhydrous = n_from_uan_anhydrous
    ))
  })
  
  # ---- Ag Products Cost Calculation (Uses Fertilizer Cost Results) ----
  ag_products_calculations <- reactive({
    fert_calc <- fertilizer_calculations()  # Get fertilizer calculations
    
    pesticide_cost <- input$pesticide * input$spray_passes  # Pesticide cost
    seed_corn_cost <- input$seed_corn  # Seed corn cost
    
    # **Total Ag Products Cost = Fertilizer Cost + Pesticide Cost + Seed Corn Cost**
    total_ag_products_cost <- fert_calc$total_fertilizer_cost + pesticide_cost + seed_corn_cost
    
    return(list(
      total_ag_products_cost = total_ag_products_cost,
      total_fertilizer_cost = fert_calc$total_fertilizer_cost
    ))
  })
  
  # ---- Display Fertilizer Costs in UI ----
  output$total_fertilizer_cost <- renderText({
    calc <- fertilizer_calculations()
    paste0("$", format(round(calc$total_fertilizer_cost, 2), nsmall = 2, big.mark = ","), " ($/ac)")
  })
  
  # ---- Display Ag Products Costs in UI ----
  output$total_ag_products_cost <- renderText({
    calc <- ag_products_calculations()
    paste0("$", format(round(calc$total_ag_products_cost, 2), nsmall = 2, big.mark = ","), " ($/ac)")
  })
  
  # ---- Display N Breakdown in Fertilizer Targets ----
  output$total_n_applied <- renderUI({
    calc <- fertilizer_calculations()
    tagList(
      tags$strong("Total N applied: "), 
      tags$strong(paste0(round(calc$total_n_applied, 2), " lbs/acre"))
    )
  })
  
  output$n_from_dap <- renderText({
    calc <- fertilizer_calculations()
    paste("DAP N:", round(calc$n_from_dap, 2), "lbs/acre")
  })
  
  output$n_from_uan_anhydrous <- renderText({
    calc <- fertilizer_calculations()
    n_source <- if (input$fertilizer_form == "UAN 32%") "UAN N:" else "Anhydrous N:"
    paste(n_source, round(calc$n_from_uan_anhydrous, 2), "lbs/acre")
  })
  
  # Debugging: Check if values match up
  output$total_check <- renderText({
    calc <- fertilizer_calculations()
    paste("Check Sum ($/ac): $", format(round(calc$total_check, 2), nsmall = 2, big.mark = ","))
  })
  
  
  # ---- Display Updated Fertilizer Cost & Nutrient Costs in UI ----
  output$total_fertilizer_cost <- renderText({
    calc <- fertilizer_calculations()
    paste0("$", format(round(calc$total_fertilizer_cost, 2), nsmall = 2, big.mark = ","), " ($/ac)")
  })
  
  output$n_cost_per_lb <- renderText({
    calc <- fertilizer_calculations()
    paste("N Cost ($/ac): $", format(round(calc$effective_n_cost_per_ac, 2), nsmall = 2, big.mark = ","))
  })
  output$p_cost_per_lb <- renderText({
    calc <- fertilizer_calculations()
    paste("P Cost ($/ac): $", format(round(calc$effective_p_cost_per_ac, 2), nsmall = 2, big.mark = ","))
  })
  output$k_cost_per_lb <- renderText({
    calc <- fertilizer_calculations()
    paste("K Cost ($/ac): $", format(round(calc$effective_k_cost_per_ac, 2), nsmall = 2, big.mark = ","))
  })
  
  # ---- Reactive Management Cost Calculation ----
  management_cost_calculations <- reactive({
    
    # Spray Application Cost (User input * spray passes)
    spray_cost <- input$spray_application_cost * input$spray_passes
    
    # P&K Fertilizer Application Cost (Only applies if P or K > 0)
    pk_fertilizer_application_cost <- if (input$p_rate > 0 || input$k_rate > 0) input$pk_fertilizer_application_cost else 0
    
    # N Fertilizer Application Cost Logic
    n_fertilizer_application_cost <- if (input$spray_passes > 0 && input$fertilizer_form == "UAN 32%") {
      0  # No cost if UAN 32% is selected AND spray passes > 0
    } else if (input$fertilizer_form == "Anhydrous Ammonia" || input$spray_passes == 0) {
      input$n_fertilizer_application_cost  # Apply cost if Anhydrous OR if no spray passes
    } else {
      0  # Safety net: No unexpected extra cost
    }
    
    # Grain Hauling to Market Cost (Target bushels/acre * hauling rate)
    grain_hauling_to_market_cost <- input$yield * input$grain_hauling_to_market_cost
    
    # Total Management Cost (Sum of calculated values + direct input values)
    total_management_costs <- (
      spray_cost +
        pk_fertilizer_application_cost +
        n_fertilizer_application_cost +  # Ensuring this follows new rule
        grain_hauling_to_market_cost +
        input$tillage_cost +
        input$planting_cost +
        input$corn_combining_cost +
        input$grain_hauling_in_field_cost
    )
    
    return(list(
      total_management_costs = total_management_costs,
      spray_cost = spray_cost,
      pk_fertilizer_application_cost = pk_fertilizer_application_cost,
      n_fertilizer_application_cost = n_fertilizer_application_cost,
      grain_hauling_to_market_cost = grain_hauling_to_market_cost
    ))
  })
  
  # ---- Output: Display Total Management Costs in UI ----
  output$total_management_costs <- renderText({
    calc <- management_cost_calculations()
    paste0("$", format(round(calc$total_management_costs, 2), nsmall = 2, big.mark = ","), " ($/ac)")
  })
  
  
  # ---- Output: Display Total Management Costs in UI ----
  output$total_management_costs <- renderText({
    calc <- management_cost_calculations()
    paste0("$", format(round(calc$total_management_costs, 2), nsmall = 2, big.mark = ","), " ($/ac)")
  })
  
  # ---- Trying desperatly to fix the backspacing problem ----

  
  land_misc_cost_calculations <- reactive({
    
    # Convert inputs to numeric safely
    land_cost    <- as.numeric(ifelse(is.null(input$land_cost)    || input$land_cost    == "" || is.na(input$land_cost),    0, input$land_cost))
    misc_cost_1  <- as.numeric(ifelse(is.null(input$misc_cost_1)  || input$misc_cost_1  == "" || is.na(input$misc_cost_1),  0, input$misc_cost_1))
    misc_cost_2  <- as.numeric(ifelse(is.null(input$misc_cost_2)  || input$misc_cost_2  == "" || is.na(input$misc_cost_2),  0, input$misc_cost_2))
    misc_cost_3  <- as.numeric(ifelse(is.null(input$misc_cost_3)  || input$misc_cost_3  == "" || is.na(input$misc_cost_3),  0, input$misc_cost_3))
    misc_cost_4  <- as.numeric(ifelse(is.null(input$misc_cost_4)  || input$misc_cost_4  == "" || is.na(input$misc_cost_4),  0, input$misc_cost_4))
    
    # Debugging prints to see what values are being processed
    print(paste("Land Cost:", land_cost))
    print(paste("Misc Cost 1:", misc_cost_1))
    print(paste("Misc Cost 2:", misc_cost_2))
    print(paste("Misc Cost 3:", misc_cost_3))
    print(paste("Misc Cost 4:", misc_cost_4))
    
    # Sum all land & misc costs
    total_land_misc_costs <- sum(land_cost, misc_cost_1, misc_cost_2, misc_cost_3, misc_cost_4)
    
    print(paste("Total Land & Misc Costs:", total_land_misc_costs))  # Debugging output
    
    return(list(total_land_misc_costs = total_land_misc_costs))
  })
  
  
  # ---- Output: Display Total Land & Misc Costs in UI ----
  output$total_land_misc_cost <- renderText({
    calc <- land_misc_cost_calculations()
    paste0("$", format(round(calc$total_land_misc_costs, 2), nsmall = 2, big.mark = ","), " ($/ac)")
  })
  
  # ---- Reactive Total Production Cost Calculation ----
  total_production_cost_calculations <- reactive({
    
    # Fetch individual cost calculations
    land_misc_costs <- land_misc_cost_calculations()$total_land_misc_costs
    management_costs <- management_cost_calculations()$total_management_costs
    
    # Extract Total Ag Products Cost from ag_products_calculations()
    ag_products_costs <- ag_products_calculations()$total_ag_products_cost
    
    # Calculate total production cost
    total_production_cost <- land_misc_costs + management_costs + ag_products_costs
    
    return(list(
      total_production_cost = total_production_cost
    ))
  })
  
  # ---- Output: Display Total Production Cost in UI ----
  output$production_cost_total <- renderText({
    calc <- total_production_cost_calculations()
    paste("Production Costs:", paste0("$", format(round(calc$total_production_cost, 2), nsmall = 2, big.mark = ","), "/ac"))
  })
  
  # ---- Reactive Gross Revenue Calculation ----
  gross_revenue_calculations <- reactive({
    
    # Calculate Gross Revenue
    gross_revenue <- input$yield * input$corn_grain_price
    
    return(list(
      gross_revenue = gross_revenue
    ))
  })
  
  # ---- Output: Display Gross Revenue in UI ----
  output$gross_revenue <- renderText({
    calc <- gross_revenue_calculations()
    paste("Gross Revenue:", paste0("$", format(round(calc$gross_revenue, 2), nsmall = 2, big.mark = ","), "/ac"))
  })
  
  # ---- Reactive Projected Profit Calculation ----
  projected_profit_calculations <- reactive({
    
    # Fetch calculated values
    gross_revenue <- gross_revenue_calculations()$gross_revenue
    total_production_cost <- total_production_cost_calculations()$total_production_cost
    
    # Calculate Projected Profit
    projected_profit <- gross_revenue - total_production_cost
    
    return(list(
      projected_profit = projected_profit
    ))
  })
  
  # ---- Reactive Color Gradient Calculation ----
  color_gradient_calculations <- reactive({
    threshold <- input$profit_threshold  # User-defined profit threshold
    sensitivity <- as.numeric(input$profit_sensitivity) / 100  # Convert to decimal
    
    # Ensure we allow a threshold of 0 without breaking calculations
    gradient_offset <- ifelse(threshold == 0, 100 * sensitivity, abs(threshold * sensitivity))
    
    profit_range_max <- threshold + gradient_offset  
    profit_range_min <- threshold - gradient_offset  
    
    return(list(
      profit_range_max = profit_range_max,
      profit_range_min = profit_range_min
    ))
  })
  
  
  
  output$projected_profit <- renderUI({
    calc <- projected_profit_calculations()
    projected_profit <- calc$projected_profit
    threshold <- input$profit_threshold  # User-defined profit threshold
    
    # Get dynamic gradient range from `color_gradient_calculations`
    gradient_calc <- color_gradient_calculations()
    min_profit <- gradient_calc$profit_range_min
    max_profit <- gradient_calc$profit_range_max
    
    # Normalize profit within defined range
    clamped_profit <- max(min_profit, min(max_profit, projected_profit))
    norm_profit <- (clamped_profit - min_profit) / (max_profit - min_profit)
    
    # Define gradient colors
    gradient_colors <- colorRampPalette(c("red", "yellow", "green"))(100)
    
    # Map normalized profit to gradient index
    gradient_index <- round(norm_profit * 99) + 1
    profit_color <- gradient_colors[gradient_index]
    
    # Adjust text color: White for red/green, Black for yellow transition
    text_color <- ifelse(gradient_index > 30 & gradient_index < 70, "black", "white")
    
    div(
      style = paste(
        "background-color:", profit_color, 
        "; border: 2px solid", profit_color, 
        "; padding: 20px; font-size: 20px; text-align: center; border-radius: 5px; color:", text_color, ";"
      ),
      tags$strong("$", format(round(projected_profit, 2), nsmall = 2, big.mark = ","))
    )
  })
  # ---- Reactive Profitability Plot Data ----
  profitability_plot_data <- reactive({
    
    # Get user inputs
    projected_yield <- input$yield
    grain_price <- input$corn_grain_price
    profit_threshold <- input$profit_threshold
    sensitivity <- input$profit_sensitivity / 100  # Convert % to decimal
    
    # Generate a range of values for Yield and Corn Price
    yield_seq <- seq(150, 300, length.out = 20)  # Absolute bounds set
    price_seq <- seq(3.75, 8.25, length.out = 20)  # Absolute price bounds
    
    # Create a grid of all yield-price combinations
    grid_data <- expand.grid(Yield = yield_seq, Corn_Price = price_seq)
    
    # Compute projected revenue for each combination
    grid_data$Gross_Revenue <- grid_data$Yield * grid_data$Corn_Price
    
    # Fetch calculated total production cost
    total_cost <- total_production_cost_calculations()$total_production_cost
    
    # Compute profit
    grid_data$Profit <- grid_data$Gross_Revenue - total_cost
    
    # Ensure at least some variation in Profit values (avoid contour errors)
    if (length(unique(grid_data$Profit)) < 2) {
      grid_data$Profit <- grid_data$Profit + runif(nrow(grid_data), -0.01, 0.01)  
    }
    
    return(grid_data)
  })
  
  
  
  # ---- Render Profitability Plot ----
  output$profitability_plot <- renderPlotly({
    
    # Fetch calculated values
    calc <- projected_profit_calculations()
    projected_profit <- calc$projected_profit
    threshold <- input$profit_threshold  
    sensitivity <- input$profit_sensitivity / 100  
    
    # **Fixed Axes Based on Slider Inputs**
    yield_range <- seq(125, 300, length.out = 20)  
    price_range <- seq(3.75, 6.15, length.out = 20)  
    grid <- expand.grid(Yield = yield_range, Price = price_range)
    
    # **Compute Profit**
    grid$Profit <- with(grid, Yield * Price - total_production_cost_calculations()$total_production_cost)
    
    # **Prevent Single-Value Errors in Contouring**
    if (length(unique(grid$Profit)) == 1) {
      grid$Profit <- grid$Profit + runif(nrow(grid), -0.01, 0.01)  
    }
    
    # **🔹 Gradient Breaks Calculation**
    color_shift <- threshold * sensitivity  
    
    breaks <- c(
      min(grid$Profit),  
      threshold - color_shift,  
      threshold,  
      threshold + color_shift,  
      max(grid$Profit)  
    )
    
    colors <- c("red", "orange", "yellow", "green", "darkgreen")
    
    # **🔹 Ensure Breaks Scale Correctly**
    break_values <- scales::rescale(breaks, from = range(grid$Profit))
    
    # **🔹 Create the Profitability Plot**
    plot <- ggplot(grid, aes(x = Yield, y = Price, fill = Profit)) +
      geom_tile() +
      geom_point(aes(x = input$yield, y = input$corn_grain_price), color = "black", size = 3) +
      geom_contour(aes(z = Profit), breaks = threshold, color = "black", size = 0.8, linetype = "dashed") +
      scale_fill_gradientn(
        colors = colors,
        values = break_values,
        limits = c(min(grid$Profit), max(grid$Profit)),
        breaks = c(min(grid$Profit), threshold - color_shift, threshold, threshold + color_shift, max(grid$Profit)),
        labels = c("Min ($0)", paste0("$", round(threshold - color_shift, 0)), "Profit Threshold",
                   paste0("$", round(threshold + color_shift, 0)), paste0("$", round(max(grid$Profit), 0)))
      ) +
      labs(
        title = "Profitability Projection",
        x = "Yield (bu/ac)",
        y = "Corn Price ($/bu)",
        fill = "Profit ($/ac)"
      ) +
      theme_minimal()
    
    # **🔹 Convert to Plotly & Move Legend Below Graph**
    plotly_fig <- ggplotly(plot) %>%
      layout(
        legend = list(orientation = "h", y = -0.3),  
        margin = list(b = 60)  
      )
    
    return(plotly_fig)
  })
  
  output$profitability_plotly <- renderPlotly({
    # Fetch calculated values
    calc <- projected_profit_calculations()
    projected_profit <- calc$projected_profit
    threshold <- input$profit_threshold  
    sensitivity <- input$profit_sensitivity / 100  
    
    # Define Yield and Price ranges
    yield_range <- seq(125, 300, length.out = 20)  
    price_range <- seq(3.75, 6.15, length.out = 20)  
    grid <- expand.grid(Yield = yield_range, Price = price_range)
    
    # Compute Profit
    grid$Profit <- with(grid, Yield * Price - total_production_cost_calculations()$total_production_cost)
    
    # Gradient breaks for colors
    color_shift <- threshold * sensitivity
    break_values <- c(
      min(grid$Profit),
      threshold - color_shift,
      threshold,
      threshold + color_shift,
      max(grid$Profit)
    )
    
    colors <- c("red", "orange", "yellow", "green", "darkgreen")
    
    # Create interactive Plotly figure
    plotly_fig <- plot_ly(
      data = grid,
      x = ~Yield,
      y = ~Price,
      z = ~Profit,
      type = "heatmap",
      colorscale = list(
        list(0, "red"), 
        list(0.25, "orange"), 
        list(0.5, "yellow"), 
        list(0.75, "green"), 
        list(1, "darkgreen")
      ),
      colorbar = list(
        title = "Profit ($/ac)",
        titleside = "top",
        tickvals = break_values,
        ticktext = c("Min", paste0("$", round(threshold - color_shift, 0)), "Threshold",
                     paste0("$", round(threshold + color_shift, 0)), "Max")
      )
    ) %>%
      layout(
        title = "Profitability Projection (Plotly)",
        xaxis = list(title = "Yield (bu/ac)"),
        yaxis = list(title = "Corn Price ($/bu)"),
        margin = list(t = 50, l = 60, b = 60, r = 20),
        legend = list(orientation = "h", y = -0.2)
      )
    
    return(plotly_fig)
  })
  
  # Click figure to determine yields and grain pricing
  observeEvent(event_data("plotly_click", source = "profitability_plotly2"), {
    click_data <- event_data("plotly_click", source = "profitability_plotly2")
    
    if (!is.null(click_data)) {
      new_yield <- round(click_data$x, 0)  
      new_price <- round(click_data$y, 2)
      
      if (new_yield >= 125 && new_yield <= 300) {
        updateSliderInput(session, "yield", value = new_yield)
      }
      
      if (new_price >= 3.75 && new_price <= 6.15) {
        updateSliderInput(session, "corn_grain_price", value = new_price)
      }
    }
  })
  
  # Create BETTER interactive Plotly figure
  
  output$profitability_plotly2 <- renderPlotly({
    # Fetch calculated values
    calc <- projected_profit_calculations()
    projected_profit <- calc$projected_profit
    threshold <- input$profit_threshold  
    sensitivity <- input$profit_sensitivity  
    total_production_cost <- total_production_cost_calculations()$total_production_cost  
    
    # Get dynamic gradient range from `color_gradient_calculations`
    gradient_calc <- color_gradient_calculations()
    min_profit <- gradient_calc$profit_range_min
    max_profit <- gradient_calc$profit_range_max
    
    # Define Yield and Price ranges
    yield_range <- seq(125, 300, length.out = 20)  
    price_range <- seq(3.75, 6.15, length.out = 20)  
    grid <- expand.grid(Yield = yield_range, Price = price_range)
    
    # Compute Profit for Each Combination
    grid$Profit <- with(grid, Yield * Price - total_production_cost)
    
    # **✅ Recalculate Threshold Line**
    threshold_yield <- seq(min(yield_range), max(yield_range), length.out = 20)
    threshold_price <- (threshold + total_production_cost) / threshold_yield  
    
    # Filter out unrealistic values
    valid_indices <- threshold_price >= min(price_range) & threshold_price <= max(price_range)
    threshold_yield <- threshold_yield[valid_indices]
    threshold_price <- threshold_price[valid_indices]
    
    # **✅ Restore the heatmap gradient**
    break_values <- scales::rescale(
      c(min(grid$Profit), threshold - sensitivity, threshold, threshold + sensitivity, max(grid$Profit)), 
      from = range(grid$Profit)
    )
    
    color_scale <- list(
      list(break_values[1], "red"), 
      list(break_values[2], "orange"), 
      list(break_values[3], "yellow"),  
      list(break_values[4], "greenyellow"),  
      list(break_values[5], "green")
    )
    
    # **✅ Dynamic Text Color Logic**
    lower_limit <- threshold - (sensitivity + 200)  # Extended lower range for white text
    upper_limit <- threshold + sensitivity  
    
    text_color <- ifelse(projected_profit > upper_limit | projected_profit <= lower_limit, "white", "black")
    
    # **✅ Dynamic Positioning for Label**
    text_position <- ifelse(
      input$yield > 275, "left center",   # Move text left if yield is high
      ifelse(input$corn_grain_price > 5.5, "bottom center", "top right")  # Move below if price is high
    )
    
    # **✅ Create Plotly Heatmap**
    plotly2 <- plot_ly(source = "profitability_plotly2") %>%
      add_trace(
        data = grid, 
        x = ~Yield, 
        y = ~Price, 
        z = ~Profit, 
        type = "heatmap",
        colorscale = color_scale,  
        zmin = min(grid$Profit),  
        zmax = max(grid$Profit),
        colorbar = list(title = "Profit ($/ac)", titleside = "top", orientation = "h", y = -0.18)  
      ) %>%
      add_trace(
        x = ~input$yield,  
        y = ~input$corn_grain_price,  
        type = "scatter", 
        mode = "markers+text",  
        text = ~paste0("Profit: $", round(projected_profit, 2), "/ac\n",
                       input$yield, " bu/ac\n$", input$corn_grain_price, "/bu"),
        textposition = text_position,   # ✅ Dynamically Adjusted Position
        marker = list(color = "black", size = 10, symbol = "x"),  
        showlegend = FALSE,  
        textfont = list(size = 14, color = text_color)  
      ) %>%
      add_trace(
        x = ~threshold_yield,  
        y = ~threshold_price,
        type = "scatter",
        mode = "lines",
        line = list(color = "black", dash = "dash"),
        name = "Profit Threshold",
        showlegend = FALSE  
      ) %>%
      layout(
        title = "Profitability Projection (Plotly)",
        xaxis = list(
          title = "Yield (bu/ac)", 
          dtick = 50
        ),  
        yaxis = list(
          title = "Corn Price ($/bu)", 
          dtick = 0.5,
          tickformat = ".2f",  
          tickprefix = "$"      
        ),  
        margin = list(t = 50, l = 60, b = 50, r = 20)
      )
    
    return(plotly2)
  })
  
}
