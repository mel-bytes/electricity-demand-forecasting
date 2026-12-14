library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)
get_csv <- function(n) read.csv(paste0(n,".csv"),fileEncoding="UTF-8",check.names=FALSE)
h <- get_csv("hourly")
h$date <- as.POSIXct(h$time,tz="UTC")
h$day <- as.integer(format(h$date,"%d",tz="UTC"))
h$hour <- as.integer(format(h$date,"%H",tz="UTC"))
s <- get_csv("segments")
perf <- get_csv("scores")
valid <- get_csv("validation")
reg <- get_csv("regression")
hh <- get_csv("households")
cmp <- get_csv("comparisons")
gain <- get_csv("gain")
audit <- get_csv("audit")
limits <- get_csv("limits")
peak <- which.max(h$observed)
best <- perf$model[which.min(perf$hourly_rmse)]
navy <- "#14344D"
teal <- "#00776C"
orange <- "#B74B24"
box <- function(label,value,color=navy) value_box(label,value,theme=value_box_theme(bg=color,fg="white"))
fmt <- function(v) formatC(v,format="f",digits=2,big.mark=",")
stamp <- function(i) format(h$date[i],"Jul %d, %H:%M",tz="UTC")
theme_set(theme_minimal(base_size=12))
panel <- function(label,id,height=260) card(card_header(label),plotOutput(id,height=height))
ui <- page_fluid(title="eSC | July electricity demand",
 theme=bs_theme(version=5,bg="#F2F5F8",fg=navy,primary=teal,base_font="Arial","card-bg"="#FFFFFF"),
 layout_columns(col_widths=c(9,3),
   div(class="pt-3",strong("eSC   /   SOUTH CAROLINA   •   5,710 HOMES"),h2("July electricity demand")),
   div(class="pt-3",selectInput("warming","Future temperature change",c("+5 °C (+9 °F)"="C","+5 °F (+2.78 °C)"="F"),selectize=FALSE))),
 navset_underline(
  nav_panel("Overview",
   div(class="py-3","July 2018   •   744 hours   •   4,248,240 readings   •   Electricity before rooftop solar"),
   layout_columns(col_widths=c(3,3,3,3),
    box("Observed peak (kWh)",fmt(max(h$observed))),box("Peak hour",stamp(peak),teal),
    box("Cooling at peak",sprintf("%.1f%%",100*h$cooling[peak]/h$observed[peak]),orange),
    box("July electricity (kWh)",fmt(sum(h$observed)))),
   layout_columns(col_widths=c(8,4),
    card(card_header("Daily peak and average across 5,710 homes"),plotlyOutput("daily",height="290px")),
    panel("Average day","profile",290)),
   card(card_header("Total electricity use by hour"),plotOutput("calendar",height="230px"),
    "Each cell sums the 5,710 homes at the same hour. All 46 South Carolina counties are included. Times are local.")),
  nav_panel("Demand analysis",
   navset_underline(
    nav_panel("Weather and housing",
      layout_columns(panel("Temperature and hourly use","weather"),panel("Relative humidity and hourly use","humidity")),
      card(card_header("Hourly use per home"),tableOutput("households"),"For occupancy of 10 or more, per-person estimates use 10 residents.")),
    nav_panel("Regression",card(card_header("Differences in hourly electricity use"),
      "Compare homes at the same hour. An adjusted p-value below 0.05 indicates a statistically significant association.",tableOutput("regtable"),
      "Standard errors are clustered by county. The Holm correction accounts for multiple tests.")),
    nav_panel("Feature importance",card(card_header("XGBoost training gain"),plotOutput("importance"),
      "Gain measures the contribution of splits during training. Hour of day combines four time features.")))),
  nav_panel("Model comparison",
   div(class="py-3",strong("July 25–31   /   168 hours   •   959,280 readings")),
   card(card_header("Forecast error in kWh"),tableOutput("scores"),
     "We selected the model with the lowest RMSE for the combined hourly demand of all 5,710 homes."),
   card(card_header("Observed and predicted hourly totals"),
     radioButtons("model","Model",choices=setNames(c("linear","forest","boost"),perf$model),selected=c("linear","forest","boost")[which.min(perf$hourly_rmse)],inline=TRUE),
     plotlyOutput("pred",height="260px"),textOutput("err")),
   layout_columns(panel("Actual vs predicted","scatter"),card(card_header("Test week by hour"),DTOutput("testtable")))),
  nav_panel("Future demand",
   div(class="py-2",strong(textOutput("intro"))),uiOutput("future_boxes"),
   card(card_header("Peak electricity use by day"),plotlyOutput("future",height="245px")),
   card(card_header("Where does demand peak?"),
    radioButtons("split","Group by",unique(s$dimension),inline=TRUE),tableOutput("regions"),
    "Group peaks may occur at different times. The last column shows each group’s use at the combined peak.",
    textOutput("range"),downloadButton("export","Export hourly totals"))),
  nav_panel("Energy conservation",
   div(class="py-3",strong(textOutput("scenario"))),
   card(card_header("One change at a time"),tableOutput("actions"),
     "Negative values mean a lower modeled peak. Each row changes one feature for the full month. Actual savings require a field test."),
   layout_columns(
     card(card_header("Cooling setpoints"),sprintf("Test 72 °F in the %s homes with cooling set at 70 °F. Compare peak use and comfort on similar hot days.",format(audit$eligible,big.mark=","))),
     card(card_header("HVAC efficiency"),sprintf("%d homes with SEER 10 air conditioners used %s kWh for cooling in July.",audit$ac,fmt(audit$ac_cooling))),
     card(card_header("Ceiling insulation"),sprintf("%d homes had low ceiling insulation and above-average use at peak. They accounted for %.1f%% of peak demand.",audit$target,100*audit$target_share)),
     card(card_header("Smart thermostats"),"Test afternoon scheduling and record comfort.")),
   card(card_header("Observed and adjusted differences between homes"),tableOutput("pairs"),
    "Second group minus first in kWh per home per hour. These historical comparisons differ from the warmer July simulations."))))
server <- function(input,output,session) {
  days <- h |> group_by(day) |> summarise(high=max(observed),avg=mean(observed),base=max(baseline),C=max(C),F=max(F))
  lines <- function(x,a,b,l1,l2,axis) {
    plot_ly(x=x) |> add_lines(y=a,name=l1,line=list(color=teal,width=2.5)) |>
      add_lines(y=b,name=l2,line=list(color=orange,width=2)) |>
      layout(hovermode="x unified",legend=list(orientation="h",y=1.18),xaxis=list(title=axis),
             yaxis=list(title="Electricity (kWh)",rangemode="tozero"),margin=list(b=48,t=25)) |>
      config(displayModeBar=FALSE)
  }
  output$daily <- renderPlotly(lines(days$day,days$avg,days$high,"Mean hour","Peak hour","Day in July"))
  output$profile <- renderPlot(ggplot(h,aes(hour,observed))+stat_summary(fun=mean,geom="col",fill=teal)+
    labs(x="Hour of day",y="Mean hourly total (kWh)"))
  output$calendar <- renderPlot(ggplot(h,aes(day,hour,fill=observed))+geom_tile(color="white",linewidth=.15)+
    scale_fill_gradient(low="#EBF8F3",high="#00564E",name="kWh")+scale_y_reverse(breaks=seq(0,23,4))+
    scale_x_continuous(breaks=1:31)+labs(x="Day in July",y="Hour"))
  weather_plot <- function(x,label) ggplot(h,aes(x=.data[[x]],y=observed))+geom_point(alpha=.38,color=teal)+
     labs(x=label,y="Hourly total (kWh)")
  output$weather <- renderPlot(weather_plot("temperature","Mean temperature (°C)"))
  output$humidity <- renderPlot(weather_plot("humidity","Mean relative humidity (%)"))
  output$households <- renderTable(data.frame(Group=hh$variable,Category=hh$category,Homes=hh$buildings,
      "kWh per home"=hh$mean_kwh,"kWh per person"=hh$per_person,check.names=FALSE),digits=3)
  output$regtable <- renderTable(data.frame(Variable=reg$term,"Change (kWh)"=reg$estimate,
      "95% interval"=sprintf("%.3f to %.3f",reg$lower,reg$upper),"Raw p"=format.pval(reg$p_value,digits=3),
      "Holm p"=format.pval(reg$holm,digits=3),check.names=FALSE),digits=3)
  output$importance <- renderPlot(ggplot(gain,aes(Gain*100,reorder(group,Gain)))+
       geom_col(fill=teal)+labs(x="Gain (%)",y=NULL))
  output$scores <- renderTable(data.frame(Model=perf$model,"Home RMSE"=perf$rmse,"Home MAE"=perf$mae,
    "Combined RMSE"=perf$hourly_rmse,"Predicted peak"=perf$predicted_peak,"Peak error"=perf$peak_error,check.names=FALSE),digits=3)
  output$pred <- renderPlotly(lines(h$date[h$day>=25],valid$actual,valid[[input$model]],"Observed","Predicted","Test week"))
  output$err <- renderText(sprintf("Observed peak %.2f kWh   •   Predicted peak %.2f kWh",max(valid$actual),max(valid[[input$model]])))
  output$scatter <- renderPlot(ggplot(valid,aes(actual,.data[[input$model]]))+geom_point(color=teal,alpha=.6)+
     geom_abline(slope=1,intercept=0,color=orange)+labs(x="Observed (kWh)",y="Predicted (kWh)"))
  output$testtable <- renderDT(datatable(data.frame(Time=substr(h$time[h$day>=25],6,16),Actual=fmt(valid$actual),
     Predicted=fmt(valid[[input$model]])),rownames=FALSE,style="default",options=list(pageLength=4,searching=FALSE,lengthChange=FALSE)))
  warm <- reactive(h[[input$warming]])
  unit <- reactive(if(input$warming=="C") "+5 °C" else "+5 °F")
  output$intro <- renderText(paste(best,unit(),"• 5,710 homes and July weather pattern"))
  output$future_boxes <- renderUI({
    p <- max(warm()); b <- max(h$baseline)
    layout_columns(col_widths=c(3,3,3,3),box("Modeled baseline (kWh)",fmt(b)),
      box("Warmer peak (kWh)",fmt(p),orange),box("Change from baseline",sprintf("%+.1f%%",100*(p/b-1)),teal),
      box("Warmer peak hour",stamp(which.max(warm()))))
  })
  output$future <- renderPlotly(lines(days$day,days$base,days[[input$warming]],"Modeled baseline",unit(),"Day in July"))
  output$regions <- renderTable({
    r <- s[s$dimension==input$split,]
    do.call(rbind,lapply(split(r,r$segment),function(z) {
      a <- z[[input$warming]]
      data.frame(Group=z$segment[1],Homes=z$homes[1],"Baseline peak (kWh)"=max(z$baseline),
        "Warmer peak (kWh)"=max(a),"Peak time"=stamp(which.max(a)),
        "At combined peak (kWh)"=a[which.max(warm())],check.names=FALSE)
    }))
  },digits=2)
  output$range <- renderText(sprintf("%.1f%% of warmer readings exceed July’s maximum temperature.",
    100*limits[[paste0("above_",input$warming)]]))
  output$export <- downloadHandler(filename="hourly.csv",content=function(file) write.csv(h[,1:14],file,row.names=FALSE))
  output$scenario <- renderText(paste("Modeled peak at",unit(),"•",fmt(max(warm())),"kWh before changes"))
  output$actions <- renderTable({
    z <- h[paste0(input$warming,c("_set","_ac","_ins"))]
    p <- sapply(z,max)
    data.frame(Change=c("70 to 72 °F","AC SEER 10 to 15","Low insulation to R-30"),Homes=c(audit$eligible,audit$ac,audit$low),
      "New peak (kWh)"=p,"Peak change (kWh)"=p-max(warm()),"July change (kWh)"=colSums(z)-sum(warm()),check.names=FALSE)
  },digits=3)
  output$pairs <- renderTable(data.frame(Comparison=paste(cmp$first,"→",cmp$second),
    Observed=cmp$difference,Adjusted=cmp$adjusted),digits=3)
}
shinyApp(ui,server)
