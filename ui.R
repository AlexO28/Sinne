library(shiny)

listofassets <- list("NA" = 1, "USD000UTSTOM@CETS" = 2, "SIM6@FORTS" = 3, "SIU6@FORTS" = 4, "SIZ6@FORTS" = 4.1, 
                               "EUR_RUB__TOM@CETS" = 5, "EUM6@FORTS" = 6, "EUU6@FORTS" = 7, "EUZ6@FORTS" = 7.1,
                               "SBER@TQBR" = 8, "SRM6@FORTS" = 9, "SRU6@FORTS" = 10,
                               "GAZP@TQBR" = 11, "GZM6@FORTS" = 12, "GZU6@FORTS" = 13,
                               "LKOH@TQBR" = 14, "LKM6@FORTS" = 15, "LKU6@FORTS" = 16,
                               "VTBR@TQBR" = 17, "VBM6@FORTS" = 18, "VBU6@FORTS" = 19
                    )

shinyUI(fluidPage(
       headerPanel("Sinne"),
       sidebarPanel(width = 15,
		fluidRow(
			column(2,
				checkboxInput("OnOff", label = "On", value = FALSE),
                                selectInput("Time", label = "Time", choices = list("1min" = 1, "1sec" = 2))              
  			),
                        column(2, numericInput("Num", label = "Size of window in days", value = 7),
                                  numericInput("Spread", label = "Half of spread", value = 10)
                        ),
			column(2,
			          dateInput("DateStart", label = "Start date", value = Sys.Date()-30),
                                  dateInput("DateEnd", label = "End date", value = Sys.Date()-1)
			      ),
                        column(2,
                          selectInput("Asset1", choices = listofassets, label = "Asset 1"),
                          selectInput("Asset2", choices = listofassets, label = "Asset 2")
                        ),
                        column(2, numericInput("num1", label = "num1", value = 1),
                                  numericInput("num2", label = "num2", value = 1000)
                        ),
                        column(2, 
                          dateInput("Expir", label = "Expiration + 1 day", value = as.Date("2016-09-16")),
                          dateInput("NextDay", label = "Next day.", value = Sys.Date()) 
                        )		
                )
       ),
       mainPanel(
         imageOutput("Sinne")
       )
))