library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)

# Read saved scores so opening the dashboard never retrains the model.
read_summary <- function(name) {
  path <- paste0(name, ".csv")
  if (!file.exists(path)) path <- file.path("summary", path)
  if (!file.exists(path)) stop("Missing ",path,". Download the complete repository.")
  read.csv(path)
}
with_clock <- function(d) {
  d$time <- as.POSIXct(d$time, tz="UTC")
  d$day <- format(d$time,"%b %d",tz="UTC")
  d$hour <- format(d$time,"%H",tz="UTC")
  d
}
month <- with_clock(read_summary("monthly"))
month$day <- format(month$time,"%d",tz="UTC")
month$hour <- as.integer(month$hour)
scores <- with_clock(read_summary("test"))
groups <- read_summary("groups")
weather <- list(temperature=read_summary("temperature"),humidity=read_summary("humidity"))
stopifnot(n_distinct(month$time)==744,n_distinct(scores$time)==168,nrow(month)==744,nrow(scores)==168,sum(groups$observations)==34224,
          all(scores$cases==46),all(with(scores, cases==missed+detected+false_alarms+correct_low)))
days <- unique(scores$day)
navy <- "#15334D"
teal <- "#00796E"
rust <- "#AE4724"
number <- function(n) format(n, big.mark = ",", scientific = FALSE)
percent <- function(x) if (is.finite(x)) sprintf("%.1f%%", 100*x) else "N/A"

ui <- page_fluid(
  title = "GridScope | Electricity demand",
  theme = bs_theme(version = 5, bg = "#F2F5F8", fg = navy, primary = teal,
                   base_font = "Arial", "card-bg" = "#FFFFFF"),
  div(class = "pt-3 px-2",
      strong("GRIDSCOPE   /   JULY 2018   /   AGGREGATED RESULTS"),
      h2("Electricity demand review")),
  navset_underline(
    nav_panel("Executive overview",
      div(class="py-3", strong("July 1–31   •   46 buildings   •   744 hours   •   34,224 building-hours")),
      uiOutput("monthly_metrics"),
      layout_columns(col_widths = c(8,4),
        card(card_header("Daily demand per building"),
          card_body(plotlyOutput("daily", height="300px"), strong(textOutput("monthly_peak")))),
        card(card_header("Typical day"),
          card_body(plotOutput("profile", height="300px"), textOutput("busy")))),
      card(card_header("Mean demand by day and hour"),
           plotOutput("calendar", height="300px"),
           "Darker cells indicate higher demand. Values are unweighted sample means. Each value is the mean electricity use per building during one hour (kWh).")),
    nav_panel("Demand analysis",
      layout_columns(col_widths=c(6,3,3),
        div(class="py-3", strong(textOutput("analysis_scope")),
          "July 1–31 • Weather bins with fewer than five readings per size group are excluded."),
        selectInput("size","Floor area (ft²)", c("All sizes","Under 1,500","1,500 to 2,499","2,500 or more"), selectize=FALSE),
        selectInput("segment","Compare buildings by", c("Occupants","Floor area"), selectize=FALSE)),
      layout_columns(
        card(card_header("Temperature and demand · 2 °C intervals"),plotOutput("temp",height="270px")),
        card(card_header("Humidity and demand · 5 percentage point intervals"),plotOutput("humid",height="270px"))),
      card(card_header("Mean demand by building group"),plotOutput("groups",height="220px"),
           "Each group label includes the number of buildings. Differences do not establish causation."),
      card(card_header("July group summaries · floor area (ft²) and mean hourly use (kWh)"),downloadButton("raw_export","Export group summaries"),DTOutput("raw_table"))),
    nav_panel("Model performance",
      layout_columns(col_widths=c(9,3),
        div(class="py-3", strong("July 25–31   /   Test period"),textOutput("scope")),
        selectInput("period","Evaluation period", c("Full week", days), selectize=FALSE)),
      uiOutput("metrics"),
      navset_underline(
        nav_panel("Forecast",
      layout_columns(col_widths = c(8,4),
        card(card_header("Hourly demand per building"),
             card_body(plotlyOutput("trend", height = "315px"), textOutput("peak"))),
        card(card_header("High-demand alerts"),
             card_body(plotOutput("alerts", height = "210px"), strong(textOutput("finding")),
                       textOutput("baseline")))),
      card(card_header("Missed high-demand cases by hour"),
           card_body(plotOutput("misses", height = "235px"),
                     "Each cell counts missed building-hours. Times follow the source clock."))),
    nav_panel("Diagnostics",
      layout_columns(col_widths = c(6,6),
        card(card_header("Hourly means • actual vs predicted"), plotOutput("scatter", height = "340px")),
        card(card_header("Hourly means • density"), plotOutput("density", height = "340px"))),
      card(card_header("Confusion matrix"), tableOutput("matrix"), textOutput("accuracy"))),
    nav_panel("Predictions",
      card(card_header("Hourly prediction summaries · mean use (kWh) and case counts"),
           downloadButton("export", "Export hourly CSV"),
           DTOutput("records"))),
    nav_panel("Method",
      card(card_header("Reading the forecast"),
           p("Each hourly row summarizes 46 buildings. Classification counts and RMSE use individual building-hours. The trend averages buildings at each hour. These observations cannot establish total grid load. The class presentation reports electricity use in kilowatt-hours (kWh) for each hourly interval."),
           p(
             "R XGBoost estimates demand one hour ahead using building attributes, calendar features, previous weather and prior meter readings. The model was fitted on July 1–24 and evaluated on July 25–31 for the same buildings."),
           p("High demand exceeds 1.453 kWh using the unrounded cutoff from the original weather model’s upper quartile of weekly predictions. This retrospective threshold stays fixed when filtering. A missed case is actual high demand without an alert."),
           p("Recall is the share of actual high cases detected. RMSE is the square root of mean squared prediction error. Validate on another month before operational use."))))))
)

server <- function(input, output, session) {
  # The first two tabs use actual readings for all 31 days.
  hourly_month <- month
  daily <- hourly_month |> group_by(day) |> summarise(average=mean(load), peak=max(load), .groups="drop")
  profile <- hourly_month |> group_by(hour) |> summarise(load=mean(load), .groups="drop")
  peak_row <- hourly_month[which.max(hourly_month$load), ]
  output$monthly_metrics <- renderUI({
    box <- function(label, value, color) value_box(label, value, theme=value_box_theme(bg=color,fg="white"))
    layout_columns(col_widths=c(3,3,3,3),
      box("Mean use per building-hour (kWh)", sprintf("%.3f",mean(month$load)),navy),
      box("Peak hourly mean (kWh)",sprintf("%.3f",peak_row$load),teal),
      box("Peak day",paste("Jul",peak_row$day),navy),
      box("Peak time",sprintf("%02d:00",peak_row$hour),rust))
  })
  output$daily <- renderPlotly({
    plot_ly(daily, x=~as.integer(day)) |>
      add_lines(y=~average,name="Daily mean",line=list(color=teal,width=3)) |>
      add_lines(y=~peak,name="Highest hourly mean",line=list(color=rust,width=2)) |>
      layout(hovermode="x unified",legend=list(orientation="h", y=1.2),
             xaxis=list(title="Day in July", tickvals=seq(1,31,3)),
             yaxis=list(title="Hourly use (kWh)",rangemode="tozero")) |> config(displayModeBar=FALSE)
  })
  output$monthly_peak <- renderText(sprintf("The peak hour was %.0f%% above the July average.",
    100*(peak_row$load/mean(month$load)-1)))
  output$profile <- renderPlot({
    ggplot(profile,aes(hour,load)) + geom_col(fill=teal) +
      scale_x_continuous(breaks=seq(0,23,4)) + labs(x="Hour of day",y="Mean hourly use (kWh)") + theme_minimal()
  })
  output$busy <- renderText(sprintf("Demand was highest on average at %02d:00.",profile$hour[which.max(profile$load)]))
  output$calendar <- renderPlot({
    ggplot(hourly_month,aes(as.integer(day),hour,fill=load)) + geom_tile(color="white",linewidth=.15) +
      scale_fill_gradient(low="#EDF7F4",high="#00564E",name="Mean (kWh)") +
      scale_x_continuous(breaks=1:31) + scale_y_reverse(breaks=seq(0,23,4)) +
      labs(x="Day in July",y="Hour of day") + theme_minimal()
  })
  by_area <- function(d) {
    req(input$size)
    if(input$size == "All sizes") d else filter(d,area==input$size)
  }
  observations <- reactive(by_area(groups))
  output$analysis_scope <- renderText(paste(number(sum(observations()$observations)), "building-hours across",
    sum(observations()$buildings),"buildings"))
  weather_plot <- function(field, width, label) {
    bins <- by_area(weather[[field]]) |> group_by(bin) |>
      summarise(load=weighted.mean(load,observations), observations=sum(observations), .groups="drop")
    if (field == "humidity") bins$bin <- pmin(100,bins$bin)
    ggplot(bins,aes(bin,load)) + geom_line(color=navy) + geom_point(aes(size=observations),color=teal) +
      labs(x=label,y="Mean hourly use (kWh)",size="Observations") + theme_minimal()
  }
  output$temp <- renderPlot(weather_plot("temperature",2,"Dry-bulb temperature (°C)"))
  output$humid <- renderPlot(weather_plot("humidity",5,"Relative humidity (%)"))
  output$groups <- renderPlot({
    summary <- observations() |> mutate(group=if(input$segment=="Occupants") paste(occupants,ifelse(occupants==1,"occupant","occupants")) else area) |>
      group_by(group) |> summarise(load=weighted.mean(load,observations), buildings=sum(buildings), .groups="drop")
    ggplot(summary,aes(load,reorder(paste0(group," (n=",buildings,")"),load))) +
      geom_col(fill=teal,width=.65) + labs(x="Mean hourly use (kWh)",y=if(input$segment=="Occupants") "Occupancy" else "Floor area (ft²)") + theme_minimal()
  })
  output$raw_table <- renderDT(datatable(observations(),style="default",rownames=FALSE,
    options=list(scrollX=TRUE, searching=FALSE)))
  output$raw_export <- downloadHandler(filename="july-observations.csv",
    content=function(file) write.csv(observations(),file,row.names=FALSE))

  # Only the third tab uses held-out predictions.
  selected <- reactive({
    req(input$period)
    if (input$period == "Full week") scores else filter(scores, day == input$period)
  })
  hourly <- reactive(transmute(selected(),time,Actual=actual_mean,Predicted=predicted_mean))
  output$scope <- renderText(paste("One hour ahead  •  46 buildings  • ", number(sum(selected()$cases)), "building-hours"))
  output$metrics <- renderUI({
    d <- selected()
    caught <- sum(d$detected)
    missed <- sum(d$missed)
    layout_columns(col_widths = c(3,3,3,3),
      value_box("Peak hourly mean (kWh)", sprintf("%.2f", max(hourly()$Actual)), theme = value_box_theme(bg = navy, fg = "white")),
      value_box("High demand caught", percent(caught/(caught + missed)), paste(number(caught), "of", number(caught+missed), "cases"), theme = value_box_theme(bg = teal, fg = "white")),
      value_box("Missed cases", number(missed), theme = value_box_theme(bg = rust, fg = "white")),
      value_box("RMSE (kWh)", sprintf("%.3f", sqrt(sum(d$squared_error)/sum(d$cases))), theme = value_box_theme(bg = navy, fg = "white")))
  })
  output$trend <- renderPlotly({
    plot_ly(hourly(), x = ~time) |>
      add_lines(y = ~Actual, name = "Actual", line = list(color = teal, width = 2.5)) |>
      add_lines(y = ~Predicted, name = "Predicted", line = list(color = "#5964AD", dash = "dot")) |>
      layout(hovermode = "x unified", legend = list(orientation = "h", y = 1.17),
             xaxis = list(title = if (nrow(hourly()) > 24) "Date in July" else "Time of day", tickformat = if (nrow(hourly()) > 24) "%b %d" else "%H:%M"),
             yaxis = list(title = "Mean hourly use (kWh)"), margin = list(t = 30, b = 65)) |>
      config(displayModeBar = FALSE)
  })
  output$peak <- renderText({
    p <- hourly()[which.max(hourly()$Actual), ]
    sprintf("Peak on %s  •  Actual %.2f kWh  /  Predicted %.2f kWh",
            format(p$time, "%b %d at %H:%M", tz = "UTC"), p$Actual, p$Predicted)
  })
  output$alerts <- renderPlot({
    d <- selected()
    a <- data.frame(outcome=c("Detected","Missed","False alarm"),
                    n=c(sum(d$detected),sum(d$missed),sum(d$false_alarms)))
    ggplot(a, aes(x = n, y = outcome, fill = outcome)) +
      geom_col(width = .55) + geom_text(aes(label = n), hjust = -.15, color = navy) +
      scale_fill_manual(values = c(Detected = teal, Missed = rust, "False alarm" = "#788BA2")) +
      scale_x_continuous(expand = expansion(mult = c(0,.27))) +
      theme_minimal(base_size = 13) + labs(x = "Building-hours (count)", y = NULL) +
      theme(legend.position = "none", axis.text.x = element_blank(), panel.grid = element_blank())
  })
  output$finding <- renderText({
    m <- filter(selected(),missed>0) |> count(hour,wt=missed,sort=TRUE)
    if (!nrow(m)) return("No missed cases.")
    sprintf("Most misses at %s:00 (%d cases).", m$hour[1], m$n[1])
  })
  output$baseline <- renderText({
    d <- selected()

    paste("Using the previous reading alone would miss", sum(d$baseline_missed), "cases.")
  })
  output$misses <- renderPlot({
    counts <- selected() |> group_by(day, hour) |> summarise(n = sum(missed), .groups = "drop")
    ggplot(counts, aes(hour, day, fill = n)) + geom_tile(color = "white") +
      geom_text(aes(label = n, color = n > max(n)*.55), size = 3) +
      scale_color_manual(values = c("FALSE" = navy, "TRUE" = "white")) +
      scale_fill_gradient(low = "#FFF5E9", high = rust, limits = c(0, max(1,counts$n))) +
      scale_y_discrete(limits = rev(unique(counts$day))) + labs(x = "Hour of day", y = "Date") +
      theme_minimal() + theme(legend.position = "none", panel.grid = element_blank())
  })
  comparison <- reactive(ggplot(selected(), aes(actual_mean, predicted_mean)) +
      labs(x = "Actual hourly use (kWh)", y = "Predicted hourly use (kWh)") + theme_minimal(base_size = 13))
  output$scatter <- renderPlot(comparison() + geom_point(color = teal, alpha = .22) +
      geom_abline(slope = 1, intercept = 0, color = navy))
  output$density <- renderPlot(comparison() + geom_bin_2d(bins = 35) +
      scale_fill_gradient(low = "#D9F4EF", high = teal, trans = "sqrt", name = "Cases"))
  output$matrix <- renderTable({
    d <- selected()
    data.frame(Actual=c("Low","High"),Predicted_low=c(sum(d$correct_low),sum(d$missed)),
               Predicted_high=c(sum(d$false_alarms),sum(d$detected)))
  }, digits=0)
  output$accuracy <- renderText({
    d <- selected()
    paste("Classification accuracy",percent(sum(d$correct_low+d$detected)/sum(d$cases)))
  })
  filtered <- reactive(select(selected(),time,actual_mean,predicted_mean,detected,missed,false_alarms,correct_low))
  output$records <- renderDT(datatable(filtered(), style="default",rownames=FALSE,
    options=list(pageLength=10,searching=FALSE,scrollX=TRUE)) |> formatRound(c("actual_mean","predicted_mean"),3))
  output$export <- downloadHandler(filename = "demand.csv", content = function(file) write.csv(filtered(), file, row.names = FALSE))
}
shinyApp(ui, server)
