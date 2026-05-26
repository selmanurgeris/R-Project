library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(leaflet)

#company & product data

company_name <- "GlowUp Cosmetics"

products_data <- data.frame(
  ID = 1:5,
  Name = c("Mascara", "Eyeliner", "Eyeshadow Palette", "Eyebrow Pencil", "False Eyelashes"),
  Description = c(
    "Mascara that provides volume and length",
    "Waterproof black eyeliner",
    "12-color professional eyeshadow palette",
    "Eyebrow pencil for a natural look",
    "Silk false eyelashes with a natural appearance"
  ),
  Price = c(450, 300, 1200, 250, 350),
  Stock = c(20, 15, 10, 25, 18),
  Rating = c(4.6, 4.4, 4.8, 4.2, 4.5),
  stringsAsFactors = FALSE
)

#User interface

ui <- dashboardPage(
  dashboardHeader(title = company_name),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("About Us", tabName = "about", icon = icon("info-circle")),
      menuItem("Products", tabName = "products", icon = icon("eye")),
      menuItem("Shopping Cart", tabName = "cart", icon = icon("shopping-cart")),
      menuItem("Contact", tabName = "contact", icon = icon("envelope")),
      menuItem("Dashboard", tabName = "dashboard", icon = icon("chart-bar")),
      menuItem("Data Analysis", tabName = "analysis", icon = icon("chart-line"))
    )
  ),
  
  dashboardBody(
    tabItems(
      
      #home
      tabItem(
        tabName = "home",
        h2(paste("Welcome to", company_name)),
        p("This application is a dynamic e-commerce system developed using R Shiny."),
        fluidRow(
          valueBoxOutput("totalProducts"),
          valueBoxOutput("cartCount"),
          valueBoxOutput("totalRevenue")
        )
      ),
      
      #about
      tabItem(
        tabName = "about",
        box(
          title = "About Us",
          width = 12,
          p("GlowUp Cosmetics aims to provide high-quality eye makeup products."),
          p("Our mission is to combine beauty with technology."),
          p("Our vision is to become a technology-driven cosmetic brand that combines beauty with data-driven decision making, offering a transparent, interactive, and user-friendly online shopping experience.")
        )
      ),
      
      # products
      tabItem(
        tabName = "products",
        box(
          title = "Product List",
          width = 12,
          dataTableOutput("productsTable"),
          br(),
          actionButton("add_to_cart", "Add to Cart", icon = icon("cart-plus"))
        )
      ),
      
      #cart
      tabItem(
        tabName = "cart",
        box(
          title = "Shopping Cart",
          width = 12,
          dataTableOutput("cartTable"),
          actionButton("remove_item", "Remove Selected Item"),
          actionButton("clear_cart", "Clear Cart"),
          h4("Total Price"),
          textOutput("totalPrice")
        )
      ),
      
      #contact
      tabItem(
        tabName = "contact",
        box(
          title = "Contact Form",
          width = 12,
          textInput("name", "Name"),
          textInput("email", "Email"),
          textAreaInput("message", "Message"),
          actionButton("send", "Send")
        ),
        box(
          title = "Company Location",
          width = 12,
          leafletOutput("map")
        )
      ),
      
      #dashboard
      tabItem(
        tabName = "dashboard",
        box(
          title = "Stock vs Price Scatter Plot",
          width = 12,
          plotOutput("stockPriceScatter")
        )
      ),
      
      #data analysis
      tabItem(
        tabName = "analysis",
        box(
          title = "Price Analysis",
          width = 12,
          plotOutput("pricePlot")
        )
      )
    )
  )
)

#server

server <- function(input, output, session) {
  
  products <- reactiveVal(products_data)
  
  cart <- reactiveVal(
    data.frame(ID = integer(), Name = character(), Price = numeric(),
               stringsAsFactors = FALSE)
  )
  
  output$productsTable <- renderDataTable({
    datatable(products(), selection = "single")
  })
  
  output$cartTable <- renderDataTable({
    datatable(cart(), selection = "single")
  })
  
  # add to cart(stock-1)
  observeEvent(input$add_to_cart, {
    row <- input$productsTable_rows_selected
    if (length(row) == 0) return()
    
    df <- products()
    
    if (df$Stock[row] <= 0) return()
    if (df$ID[row] %in% cart()$ID) return()
    
    cart(rbind(cart(), df[row, c("ID", "Name", "Price")]))
    df$Stock[row] <- df$Stock[row] - 1
    products(df)
  })
  
  #remove cart(stock+1)
  observeEvent(input$remove_item, {
    row <- input$cartTable_rows_selected
    if (length(row) == 0) return()
    
    removed_id <- cart()$ID[row]
    cart(cart()[-row, ])
    
    df <- products()
    df$Stock[df$ID == removed_id] <- df$Stock[df$ID == removed_id] + 1
    products(df)
  })
  
  # clear cart(restore cart)
  observeEvent(input$clear_cart, {
    df <- products()
    for (id in cart()$ID) {
      df$Stock[df$ID == id] <- df$Stock[df$ID == id] + 1
    }
    products(df)
    cart(cart()[0, ])
  })
  
  output$totalPrice <- renderText({
    paste(sum(cart()$Price), "TL")
  })
  
  output$totalProducts <- renderValueBox({
    valueBox(nrow(products()), "Total Products", color = "purple")
  })
  
  output$cartCount <- renderValueBox({
    valueBox(nrow(cart()), "Items in Cart", color = "blue")
  })
  
  output$totalRevenue <- renderValueBox({
    valueBox(paste(sum(cart()$Price), "TL"), "Cart Total", color = "green")
  })
  
  output$map <- renderLeaflet({
    leaflet() %>% addTiles() %>%
      setView(lng = 27.1287, lat = 38.4192, zoom = 12)
  })
  
  #scatter
  output$stockPriceScatter <- renderPlot({
    ggplot(products(), aes(x = Stock, y = Price, label = Name)) +
      geom_point(size = 4) +
      geom_text(vjust = -1) +
      labs(x = "Stock", y = "Price (TL)") +
      theme_minimal()
  })
  
  output$pricePlot <- renderPlot({
    ggplot(products(), aes(Name, Price)) +
      geom_col() +
      theme_minimal()
  })
}

shinyApp(ui, server)
