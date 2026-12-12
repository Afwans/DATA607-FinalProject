library(shiny)
library(bslib)
library(tidyverse)
library(lubridate)
library(plotly)
library(DT)
library(scales)

housing <- read_csv('data/processed/housing_affordability_data.csv', show_col_types=FALSE) |> arrange(date)
regression <- read_csv('data/results/regression_coefficients.csv', show_col_types=FALSE)
lag_results <- read_csv('data/results/lag_regression_results.csv', show_col_types=FALSE)
prediction_metrics <- read_csv('data/results/time_series_prediction_metrics.csv', show_col_types=FALSE)
decomposition <- read_csv('data/results/mortgage_payment_decomposition.csv', show_col_types=FALSE)
latest <- tail(housing, 1)
stopifnot(nrow(housing)==310, !anyDuplicated(housing$date))
money <- function(x) dollar(x, accuracy=1)
calculate_payment <- function(price, rate, down, years) {
  principal <- price*(1-down/100); r <- rate/1200; n <- years*12
  ifelse(r==0, principal/n, principal*r/(1-(1+r)^(-n)))
}
finish <- function(p, x='', y='', prefix='', suffix='') {
  plotly::layout(p, xaxis=list(title=x, automargin=TRUE),
    yaxis=list(title=y, tickprefix=prefix, ticksuffix=suffix, automargin=TRUE),
    legend=list(orientation='h', x=0, y=-0.22), margin=list(l=65,r=20,t=20,b=85),
    paper_bgcolor='white', plot_bgcolor='white', hovermode='closest') |>
    config(displaylogo=FALSE)
}
line_chart <- function(x,y,ylab,prefix='',suffix='',color='#2563EB',xlab='') {
  plot_ly(x=x,y=y,type='scatter',mode='lines',line=list(color=color,width=2)) |>
    finish(xlab,ylab,prefix,suffix)
}
coef_chart <- function(d,x,xlab) {
  plot_ly(x=x,y=d$estimate,type='scatter',mode='markers',marker=list(color='#2563EB',size=9),
    error_y=list(type='data',symmetric=FALSE,array=d$conf_high-d$estimate,arrayminus=d$estimate-d$conf_low,visible=TRUE)) |>
    finish(xlab,'Coefficient (95% HAC interval)')
}
chart <- function(title,id,height='350px') card(card_header(title),plotlyOutput(id,height=height))
kpi <- function(title,value,theme='primary') value_box(title,value,theme=theme)
make_table <- function(d) datatable(d,rownames=FALSE,options=list(pageLength=10,scrollX=TRUE))

ui <- page_navbar(title='Housing Analytics',fillable=FALSE,
 theme=bs_theme(version=5,bootswatch='flatly',primary='#2563EB',secondary='#64748B',success='#059669',bg='#F5F7FB',fg='#172033'),
 header=tags$style(HTML('.navbar{background:#14243b!important}.navbar-brand,.navbar .nav-link{color:white!important}.card{border-radius:12px;border:1px solid #e2e8f0}.section-note{color:#64748b;font-size:14px}')),
 nav_panel('Market Overview',h2('U.S. Housing & Mortgage Analytics'),p('Historical analysis, 2000-2025.'),
  layout_columns(kpi('Typical home value',money(latest$home_value)),kpi('Mortgage rate',paste0(round(latest$mortgage_rate,2),'%'),'secondary'),kpi('Monthly payment',money(latest$monthly_payment),'success'),kpi('Monthly observations',nrow(housing),'dark'),col_widths=c(3,3,3,3)),
  p('Indicators reflect December 2025, not live data.',class='section-note'),
  card(card_header('Historical date range'),sliderInput('date_range','Select years',2000,2025,c(2000,2025),step=1,sep='',width='100%')),
  layout_columns(chart('Typical U.S. home values','home_trend'),chart('30-year mortgage rates','rate_trend')),chart('Annual home value growth','growth_trend')),
 nav_panel('Statistical Analysis',h2('Mortgage Rates and Housing Growth'),p('Associations, not causal effects.'),
  layout_columns(chart('Annual mortgage rate coefficients','regression_plot','420px'),chart('Mortgage changes versus housing growth','scatter_plot','420px')),
  card(card_header('Regression results'),DTOutput('regression_table')),
  card(card_header('Interpretation'),p('Results depend on economic controls and model specification. Newey-West inference accounts for serial dependence and heteroskedasticity; residual autocorrelation and nonstationarity remain limitations.'))),
 nav_panel('Time Series',h2('Delayed Mortgage Rate Associations'),
  layout_columns(kpi('Lags tested',13),kpi('Common sample','297 months','secondary'),kpi('Holdout sample','48 months','dark')),
  chart('Individual lag regression estimates','lag_plot','420px'),
  layout_columns(chart('Chronological evaluation','prediction_plot'),card(card_header('Key findings'),p('Negative associations were strongest around 3-4 months. No individual lag remained significant after Holm correction. RMSE improved slightly but MAE worsened. This is conditional evaluation, not live forecasting.'))),
  card(card_header('Detailed lag regression results'),DTOutput('lag_table'))),
 nav_panel('Affordability',h2('The Changing Cost of Home Financing'),p('20% down, 30-year fixed mortgage.'),
  layout_columns(kpi('December 2025 payment',money(latest$monthly_payment)),kpi('Down payment',money(latest$down_payment),'secondary'),kpi('Illustrative income needed',money(latest$required_annual_income),'dark')),
  chart('Nominal and inflation-adjusted payments','payment_trend','400px'),
  layout_columns(chart('Payment increase decomposition: 2019-2025','decomposition_plot'),chart('Illustrative annual income needed','income_trend')),
  p('Income threshold assumes 28% of gross income for principal and interest only.')),
 nav_panel('Mortgage Calculator',h2('Interactive Mortgage Scenario Simulator'),
  layout_sidebar(sidebar=sidebar(width=320,
    numericInput('price','Home value ($)',round(latest$home_value),min=1000,max=10000000,step=5000),
    sliderInput('rate','Annual mortgage rate (%)',0,15,round(latest$mortgage_rate,2),step=.05),
    sliderInput('down','Down payment (%)',0,90,20,step=5),
    selectInput('years','Loan term',c('15 years'=15,'20 years'=20,'30 years'=30),selected=30),
    sliderInput('income_share','Income allocated to payment (%)',10,50,28),
    numericInput('budget','Monthly payment budget ($)',2000,min=100,max=100000,step=100),actionButton('reset','Reset assumptions')),
   layout_columns(kpi('Monthly payment',textOutput('calc_payment')),kpi('Loan amount',textOutput('calc_loan'),'secondary'),kpi('Annual income needed',textOutput('calc_income'),'success')),
   layout_columns(chart('Principal and total interest','loan_breakdown'),chart('Payment sensitivity to interest rates','scenario_plot')),
   chart('Purchasing power under a fixed budget','power_plot'),p('Excludes taxes, insurance, PMI, HOA fees and closing costs.'))),
 nav_panel('Data & Methodology',h2('Research Data and Methodology'),
  layout_columns(card(card_header('Data sources'),tags$ul(
   tags$li(tags$a('Freddie Mac mortgage rates',href='https://fred.stlouisfed.org/series/MORTGAGE30US')),
   tags$li(tags$a('Zillow Home Value Index',href='https://www.zillow.com/research/data/')),
   tags$li(tags$a('Consumer Price Index',href='https://fred.stlouisfed.org/series/CPIAUCSL')),
   tags$li(tags$a('Unemployment',href='https://fred.stlouisfed.org/series/UNRATE')),
   tags$li(tags$a('Housing starts',href='https://fred.stlouisfed.org/series/HOUST')))),
   card(card_header('OSEMN framework'),tags$ol(tags$li('Obtain: FRED API and Zillow CSV'),tags$li('Scrub: monthly alignment and missing data'),tags$li('Explore: trends and correlations'),tags$li('Model: regression and distributed lags'),tags$li('Interpret: financing costs and limitations')))),
  card(card_header('Limitations'),tags$ul(tags$li('Observational associations are not causal.'),tags$li('ZHVI measures typical values, not transaction prices.'),tags$li('National data conceal regional differences.'),tags$li('Residual autocorrelation and mixed stationarity results remain.'),tags$li('October 2025 CPI and unemployment were interpolated.'),tags$li('Financing estimates exclude actual household incomes and other ownership costs.'))),
  card(card_header('Processed research dataset'),downloadButton('download_data','Download CSV'),br(),DTOutput('data_table')),p('Mohd Afwan Shaikh | CUNY SPS | DATA 607')))

server <- function(input,output,session) {
 filtered <- reactive(housing |> filter(year(date)>=input$date_range[1],year(date)<=input$date_range[2]))
 output$home_trend <- renderPlotly({d<-filtered();line_chart(d$date,d$home_value,'Home value','$')})
 output$rate_trend <- renderPlotly({d<-filtered();line_chart(d$date,d$mortgage_rate,'Mortgage rate',suffix='%',color='#EA580C')})
 output$growth_trend <- renderPlotly({d<-filtered() |> drop_na(home_growth_yoy);validate(need(nrow(d)>0,'No annual growth observations in this range.'));line_chart(d$date,d$home_growth_yoy,'Annual growth',suffix='%')})
 output$regression_plot <- renderPlotly({d<-regression |> filter(term=='mortgage_change_yoy');coef_chart(d,d$model,'Model')})
 output$scatter_plot <- renderPlotly({d<-housing |> drop_na(mortgage_change_yoy,home_growth_yoy); fit<-lm(home_growth_yoy~mortgage_change_yoy,data=d); x<-sort(d$mortgage_change_yoy); y<-predict(fit,newdata=data.frame(mortgage_change_yoy=x));plot_ly(x=d$mortgage_change_yoy,y=d$home_growth_yoy,type='scatter',mode='markers',name='Observations',marker=list(color='#2563EB',opacity=.45)) |> add_trace(x=x,y=y,type='scatter',mode='lines',name='OLS fit',line=list(color='#EA580C'),inherit=FALSE) |> finish('Annual rate change (pp)','Annual housing growth',suffix='%')})
 output$regression_table <- renderDT({make_table(regression) |> formatRound(c('estimate','std_error','conf_low','conf_high'),4) |> formatSignif('p_value',4)})
 output$lag_plot <- renderPlotly({coef_chart(lag_results,lag_results$lag_months,'Lag (months)')})
 output$prediction_plot <- renderPlotly({d<-prediction_metrics |> mutate(model=recode(model,baseline_prediction='Economic baseline',mortgage_prediction='Mortgage lag',persistence_prediction='Persistence'));plot_ly(x=d$model,y=d$rmse,type='bar',name='RMSE',marker=list(color='#2563EB')) |> add_trace(x=d$model,y=d$mae,type='bar',name='MAE',marker=list(color='#EA580C'),inherit=FALSE) |> finish('','Error (pp)') |> plotly::layout(barmode='group')})
 output$lag_table <- renderDT({make_table(lag_results) |> formatRound(c('estimate','std_error','conf_low','conf_high'),4) |> formatSignif(c('p_value','adjusted_p_value'),4)})
 output$payment_trend <- renderPlotly({plot_ly(x=housing$date,y=housing$monthly_payment,type='scatter',mode='lines',name='Nominal',line=list(color='#2563EB')) |> add_trace(x=housing$date,y=housing$real_monthly_payment,type='scatter',mode='lines',name='December 2025 dollars',line=list(color='#EA580C'),inherit=FALSE) |> finish('','Monthly principal and interest','$')})
 output$decomposition_plot <- renderPlotly({plot_ly(labels=decomposition$component,values=decomposition$contribution,type='pie',hole=.55,textinfo='label+percent',marker=list(colors=c('#2563EB','#EA580C'))) |> config(displaylogo=FALSE)})
 output$income_trend <- renderPlotly({line_chart(housing$date,housing$required_annual_income,'Illustrative annual income','$')})
 mortgage <- reactive({req(input$price,input$years,input$income_share);validate(need(is.finite(input$price)&&input$price>0,'Enter a positive home value.'));years<-as.numeric(input$years);loan<-input$price*(1-input$down/100);payment<-calculate_payment(input$price,input$rate,input$down,years);list(loan=loan,payment=payment,income=payment*12/(input$income_share/100),interest=max(0,payment*years*12-loan))})
 output$calc_payment <- renderText(money(mortgage()$payment))
 output$calc_loan <- renderText(money(mortgage()$loan))
 output$calc_income <- renderText(money(mortgage()$income))
 output$loan_breakdown <- renderPlotly({m<-mortgage();plot_ly(labels=c('Principal','Total interest'),values=c(m$loan,m$interest),type='pie',hole=.55,textinfo='label+percent',marker=list(colors=c('#2563EB','#EA580C'))) |> config(displaylogo=FALSE)})
 output$scenario_plot <- renderPlotly({m<-mortgage();r<-seq(0,15,.25);p<-calculate_payment(input$price,r,input$down,as.numeric(input$years));plot_ly(x=r,y=p,type='scatter',mode='lines',name='Payment',line=list(color='#2563EB')) |> add_trace(x=input$rate,y=m$payment,type='scatter',mode='markers',name='Selected rate',marker=list(color='#EA580C',size=10),inherit=FALSE) |> finish('Mortgage rate (%)','Monthly payment','$')})
 output$power_plot <- renderPlotly({req(input$budget>0,input$years);r<-seq(0,15,.25);m<-r/1200;n<-as.numeric(input$years)*12;loan<-ifelse(m==0,input$budget*n,input$budget*(1-(1+m)^(-n))/m);line_chart(r,loan/(1-input$down/100),'Illustrative home value','$',color='#059669',xlab='Mortgage rate (%)')})
 observeEvent(input$reset,{updateNumericInput(session,'price',value=round(latest$home_value));updateSliderInput(session,'rate',value=round(latest$mortgage_rate,2));updateSliderInput(session,'down',value=20);updateSelectInput(session,'years',selected='30');updateSliderInput(session,'income_share',value=28);updateNumericInput(session,'budget',value=2000)})
 output$data_table <- renderDT({housing |> select(date,home_value,mortgage_rate,home_growth_yoy,inflation_yoy,unemployment_rate,housing_starts,monthly_payment,required_annual_income) |> make_table() |> formatRound(c('home_value','mortgage_rate','home_growth_yoy','inflation_yoy','unemployment_rate','monthly_payment','required_annual_income'),2)})
 output$download_data <- downloadHandler(filename=function() 'US_Housing_Mortgage_2000_2025.csv',content=function(file) write_csv(housing,file))
}
shinyApp(ui,server)
