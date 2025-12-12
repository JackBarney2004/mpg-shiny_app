#
# Jack Barney
# Final Project
# MPG Shiny App
#


# Libraries
library(shiny)
library(tidyverse)
library(plotly)
library(shinyWidgets)
library(DT)
library(tools)

# Input Data
mpg_clean <- read_csv("mpg_clean.csv")

# Pre-calc columns for UI
numeric_vars <- names(mpg_clean)[sapply(mpg_clean, is.numeric)] %>% 
  setdiff(c("id", "engId"))
categorical_vars <- names(mpg_clean)[!sapply(mpg_clean, is.numeric)]

# Create Clean Labels
clean_label <- function(x) {
  x %>% 
    gsub("_", " ", .) %>% 
    toTitleCase()
}

color_labels <- setNames(clean_label(numeric_vars), numeric_vars)

# ----------------------UI----------------------
ui <- fluidPage(
  
  titlePanel("Fuel Economy Explorer"),
  
  tabsetPanel(
    
    # ----------------------Search Tab---------------------- 
    tabPanel(
      "Vehical Search",
      h3("Select Your Desired Vehicle"),
      br(),
      
      fluidRow(
        column(
          width = 2,
               pickerInput("make", "Select Make:",
                           choices = unique(mpg_clean$make),
                           options = list('live-search' = TRUE)
               )
        ),
        column(
          width = 2,
               pickerInput("model", "Select Model:",
                           choices = NULL,
                           options = list('live-search' = TRUE)
               )
        ),
        column(
          width = 2,
               pickerInput("year", "Select Year:",
                           choices = NULL,
                           options = list('live-search' = TRUE)
               )
        ),
        column(
          width = 2,
               pickerInput("interface_choice", "Choose a graph:",
                           choices = c("MPG Barplot" = "mpg_barplot",
                                       "ID Table" = "mpg_id")
               )
        ),
        column(
          width = 2,
               div(style = "width:100%; padding-top:25px;",
                   actionButton("search", "Search", width = "100%"))
        )
      ),
      
      br(), br(),
      uiOutput("interface_output")
    ),
    
    # ----------------------Compare Tab---------------------- 
    tabPanel(
      "Compare",
      h3("Compare Variables"),
      br(),
      fluidRow(
        column(
          width = 2,
               pickerInput("x_choice", "X-Axis:",
                           choices = setNames(numeric_vars, clean_label(numeric_vars)),
                           selected = "city_mpg"
               )
        ),
        column(
          width = 2,
               pickerInput("y_choice", "Y-Axis:",
                           choices = setNames(numeric_vars, clean_label(numeric_vars)),
                           selected = "highway_mpg"
               )
        ),
        column(
          width = 2,
               uiOutput("color_choice_ui")
        ),
        column(
          width = 2,
               uiOutput("color_filter_ui"),
               uiOutput("cat_filter_ui")
        )
      ),
      column(
        width = 10,
             plotlyOutput("mpg_scatter")
      )
    ),
# ----------------------Id Search Tab---------------------- 
    tabPanel(
      "Vehicle List",
      h3("Search The Data Set"),
      br(),
      fluidRow(
        column(
          width = 12,
          DTOutput("id_table")
        )
      )
    ),
# ----------------------Id Search Tab---------------------- 
    tabPanel(
      "App Information",
      h3("Learn More About The App"),
      br(),
      fluidRow(
        column(
          width = 3,
          pickerInput(
            "text_choice", "Choose Information: ",
            choices = c("Vehicle Search",
                        "Compare",
                        "Vehicle List",
                        "Variable Explanations")
          )
        ),
        column(
          width = 9,
          uiOutput("text_paragraph")
        )
      )
    )
  ) # end tabset
) # end UI


# ----------------------SERVER----------------------
server <- function(input, output, session) {
  
  # ----------------------Search Tab Logic----------------------
  
  observeEvent(input$make, {
    req(input$make)
    
    # Filter Make Based Off Model
    updatePickerInput(session, "model",
                      choices = mpg_clean %>%
                        filter(make == input$make) %>%
                        pull(model) %>%
                        unique() %>%
                        sort(),
                      selected = NULL
    )
    
    updatePickerInput(session, "year", choices = NULL)
  })
  
  # Filter Year Based Off Make
  observeEvent(input$model, {
    req(input$make, input$model)
    
    updatePickerInput(session, "year",
                      choices = mpg_clean %>%
                        filter(make == input$make, model == input$model) %>%
                        pull(year) %>%
                        unique() %>%
                        sort(),
                      selected = NULL
    )
  })
  
  # Make Reactive Function
  car_data <- eventReactive(input$search, {
    mpg_clean %>% filter(
      make == input$make,
      model == input$model,
      year == input$year
    )
  })
  
  # Allow Choice Between Graph and Table
  output$interface_output <- renderUI({
    switch(input$interface_choice,
           "mpg_barplot" = plotlyOutput("mpg_barplot"),
           "mpg_id" = DTOutput("mpg_id"))
  })
  
  # Output For Bar plot
  output$mpg_barplot <- renderPlotly({
    req(input$interface_choice == "mpg_barplot")
    
    car <- car_data()
    req(nrow(car) > 0)
    
    mpg_df <- tibble(
      ID = rep(car$id, each = 3),
      Type = rep(c("City MPG", "Highway MPG", "Combined MPG"), nrow(car)),
      MPG = c(rbind(car$city_mpg, car$highway_mpg, car$combo_mpg))
    )
    
    plot_ly(
      data = mpg_df,
      x = ~ID,
      y = ~MPG,
      type = "bar",
      color = ~Type,
      text = ~paste0("ID:", ID, "<br>", Type, "=", MPG),
      textfont = list(color = "black"),
      textposition = "outside",
      hoverinfo = "text"
    ) %>% layout(
      title = paste(input$make, input$model, input$year),
      yaxis = list(
        title = "MPG",
        range = c(0, max(mpg_df$MPG) * 1.15)
        ),
      xaxis = list(title = "Vehicle ID"),
      barmode = "group"
    )
  })
  
  # Output For Table
  output$mpg_id <- renderDT({
    req(input$interface_choice == "mpg_id")
    req(nrow(car_data()) > 0)
    car_data()
  }, options = list(pageLength = 10))
  
  # ----------------------Compare Tab Logic----------------------
  
  # Build A List Of Color Variables And Drop Down Menu
  output$color_choice_ui <- renderUI({
    req(input$x_choice, input$y_choice)
    
    vars <- c(
      setdiff(numeric_vars, c(input$x_choice, input$y_choice)),
      categorical_vars
    )
    
    pickerInput(
      "color_choice",
      "Color points by:",
      choices = setNames(vars, clean_label(vars))
    )
  })
  
  # Changes Layout Based On Numeric and Categorical
  observeEvent(input$color_choice, {
    req(input$color_choice)
    
    col_data <- mpg_clean[[input$color_choice]]
    
    if (!is.numeric(col_data)) {
      updatePickerInput(session, "cat_filter",
                        choices = sort(unique(col_data)),
                        selected = head(sort(unique(col_data)), 2)
      )
    } else {
      updatePickerInput(session, "cat_filter", choices = NULL, selected = NULL)
    }
  })
  
  # Filters If Numeric
  output$color_filter_ui <- renderUI({
    req(input$color_choice)
    column_data <- mpg_clean[[input$color_choice]]
    
    if (is.numeric(column_data)) {
      sliderInput(
        "color_filter",
        paste("Filter", color_labels[input$color_choice]),
        min = min(column_data, na.rm = TRUE),
        max = max(column_data, na.rm = TRUE),
        value = range(column_data, na.rm = TRUE)
      )
    } else {
      return(NULL)
    }
  })
  
  # Filters If Categorical
  output$cat_filter_ui <- renderUI({
    req(input$color_choice)
    column_data <- mpg_clean[[input$color_choice]]
    
    if (!is.numeric(column_data)) {
      pickerInput(
        "cat_filter",
        paste("Filter", clean_label(input$color_choice)),
        choices = sort(unique(column_data)),
        multiple = TRUE,
        options = list("live-search" = TRUE)
      )
    } else {
      return(NULL)
    }
  })
  
  # Outputs Scatter Plot
  output$mpg_scatter <- renderPlotly({
    req(input$color_choice)
    
    df <- mpg_clean
    col_data <- df[[input$color_choice]]
    
    if (is.numeric(col_data)) {
      df <- df %>% filter(
        .data[[input$color_choice]] >= input$color_filter[1],
        .data[[input$color_choice]] <= input$color_filter[2]
      )
      color_vals <- df[[input$color_choice]]
    } else {
      req(input$cat_filter)
      df <- df %>% filter(.data[[input$color_choice]] %in% input$cat_filter)
      color_vals <- as.factor(df[[input$color_choice]])
    }
    
    x_vals <- df[[input$x_choice]]
    y_vals <- df[[input$y_choice]]
    text_vals <- paste0(
      "ID: ", df$id,
      "<br>", clean_label(input$x_choice), ": ", x_vals,
      "<br>", clean_label(input$y_choice), ": ", y_vals,
      "<br>", clean_label(input$color_choice), ": ", df[[input$color_choice]]
    )
    
    plt <- plot_ly(
      x = x_vals,
      y = y_vals,
      type = "scatter",
      mode = "markers",
      color = color_vals,
      marker = list(size = 12),
      text = text_vals,
      hoverinfo = "text"
    )
    
    # layout labels use clean labels
    plt %>% layout(
      title = "MPG Comparison",
      xaxis = list(title = clean_label(input$x_choice)),
      yaxis = list(title = clean_label(input$y_choice)),
      colorbar = if (is.numeric(col_data)) list(title = clean_label(input$color_choice)) else NULL,
      legend = if (!is.numeric(col_data)) list(title = list(text = clean_label(input$color_choice))) else NULL
    )
  })
  
  # ----------------------Compare Tab Logic----------------------
  
  output$id_table <- renderDT({
    mpg_clean
  }, options = list(pageLength = 10))
  
  # ----------------------App Info Logic----------------------
  output$text_paragraph <- renderUI ({
    req(input$text_choice)
    
    if(input$text_choice == "Vehicle Search"){
      HTML("
        <h3>Vehicle Search</h3>
        <p>
          This tab allows the user to select a specific
          type of vehicle by make, model, and year and
          observe the vehicles miles per gallon in a city,
          highway,and a combination of the two in a
          grouped bar chart. Note there may be multiple
          vehicles in the data set with your description.
          Thus This tab also allows the option to change
          the interface from a grouped bar chart to a
          table to observe variables that may differ in
          the data set.
        </p>
        <h4> How to Use Vehicle Search: </h4>
        <p>
          Step 1: Select A Vehicle <br>
          Click the button <b> Select Make: </b>. This will
          allow you to search for a make of a vehicle. In
          this case select Chevrolet. The buttons for model
          and year work exactly the same as make but are
          filtered based on your previous choices. We will
          select Camaro for the model and 1990 for the
          year.
        </p>
        <p>
          Step 2: Choose An Interface <br>
          Now click the button <b> Choose a Graph: </b>.
          This will give you two options MPG Barplot or
          ID Table. Choose one and hit the button that
          says <b> Search </b>. Now you can investigate
          your Camaro!
        </p>
      ")
    } else if(input$text_choice == "Compare"){
      HTML("
        <h3>Compare</h3>
        <p>
          This tab allows the user to select a numeric
          variable for the x and y axes. It also allows
          for a color to be selected from the remaining
          numeric variables and the catagorical variables.
          If a numeric variable is selected a filter bar
          will appear to allow the user to choose the
          range of numbers. If a catagorical variable is
          chosen a search bar will appear with two 
          catagories automatically applyed. The user may
          choose to keep those catagories or deselect them
          and choose their own variables. They may choose
          as many catagories to graph as they desire.
        </p>
        <h4> How to Use Compare: </h4>
        <p>
          Step 1: Select The Axes <br>
          Click the button <b> X-Axis: </b>. This is a drop
          down menu where you may select your desired.
          numeric variable. In this case select Fuel Cost.
          The button for Y-Axis works exactly the same. We will
          select City Mpg for the model and 1990 for the
          year.
        </p>
        <p>
          Step 2: Choose An Color<br>
          Now click the button <b> Color point by: </b>.
          This will allow you to choose a how to color
          the points. Now Choose a variable to
          investigate!
        </p>
        ")
    } else if(input$text_choice == "Vehicle List"){
      HTML("
        <h3>Vehical List</h3>
        <p>
          This tab allows the user to search the entire
          data set to look for certain characterists or
          values you are interested in.
        </p>
        <h4> How to Use Vehicle List: </h4>
        <p>
          Click the search bar and begin your
          investigation!
        </p>
        ")
    } else if(input$text_choice == "Variable Explanations"){
      HTML("
        <h3> Variable Explanations </h3>
        <h4> Fuel Economy </h4>
        
        city_mpg – City MPG for model year 2008+
        test standards. <br>
        
        highway_mpg – Highway MPG under the same
        standards. <br>
        
        comb_mpg – Combined MPG (city/highway weighted
        average). <br>
        
        <h4> Vehicle Details </h4>
        
        cylinders – Number of engine cylinders. <br>
        
        engId – Internal engine identification
        code used by EPA. <br>
        
        fuel_type – Type of fuel the vehicle uses
        (e.g., Regular Gasoline, Diesel). <br>
        
        trany – Transmission type (e.g., Automatic
        6-speed, Manual 5-speed). <br>
        
        VClass – Vehicle class/category (e.g., Compact Car,
        SUV, Minivan). <br>
        
        <h4> Identification </h4>
        
        id – Unique vehicle record ID in the dataset.<br>
        
        make – Vehicle manufacturer (e.g., Ford,
        Honda).<br>
        
        model – Specific model name (e.g., Accord,
        F-150).<br>
        
        year – Model year of the vehicle. <br>
        ")
    } 
  })
}


shinyApp(ui, server)
