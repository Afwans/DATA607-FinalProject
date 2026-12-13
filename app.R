library(shiny)
library(bslib)
library(readr)
library(dplyr)
library(lubridate)
library(plotly)
library(scales)

housing <- read_csv('data/processed/housing_affordability_data.csv', show_col_types=FALSE) |> arrange(date)
stopifnot(nrow(housing)==310, !anyDuplicated(housing$date))
latest <- tail(housing,1)
money <- function(x) dollar(x, accuracy=1)
blue <- '#2563EB'; teal <- '#0D9488'; orange <- '#D97706'; navy <- '#14243B'
factor_payment <- function(rate, years) {
  r <- rate/1200; n <- years*12
  ifelse(r==0, 1/n, r/(-expm1(-n*log1p(r))))
}
finish <- function(p, y='', prefix='', suffix='', x='', legend=FALSE) {
  p |> plotly::layout(xaxis=list(title=x,automargin=TRUE),
    yaxis=list(title=y,tickprefix=prefix,ticksuffix=suffix,automargin=TRUE),
    margin=list(l=55,r=15,t=8,b=if(legend) 65 else 35),
    legend=list(orientation='h',x=0,y=-.22),showlegend=legend,
    paper_bgcolor='white',plot_bgcolor='white',font=list(size=12,color=navy),hovermode='closest') |>
    config(displaylogo=FALSE, responsive=TRUE)
}
line <- function(x,y,label,prefix='',suffix='',color=blue,xlabel='') {
  plot_ly(x=x,y=y,type='scatter',mode='lines',line=list(color=color,width=2)) |>
    finish(label,prefix,suffix,xlabel)
}
metric <- function(label,value,note=NULL) div(class='metric',div(class='metric-label',label),div(class='metric-value',value),div(class='muted',note))
chart <- function(label,id,height='270px',class='') card(class=class,card_header(label),plotlyOutput(id,height=height))
heading <- function(title,subtitle) div(class='page-heading',h2(title),p(subtitle,class='muted'))
source_link <- function(label,url) tags$a(label,href=url,target='_blank',rel='noopener noreferrer')
source_card <- function(title,method,description,url) card(card_header(title),div(class='method',method),p(description),source_link('Official source',url))
css <- '
.navbar{background:#14243b!important;min-height:48px}.navbar-brand,.navbar .nav-link{color:white!important}
body{background:#f5f7fb;color:#172033}.page-heading h2{font-size:1.65rem;margin:0 0 3px}.page-heading p{margin:0 0 10px}
.card{border:1px solid #e2e8f0;border-radius:12px;box-shadow:0 2px 7px #14243b08;margin-bottom:0}.card-header{background:white;font-weight:600;color:#14243b;padding:8px 12px}.card-body{padding:12px}
.metric{background:white;border:1px solid #e2e8f0;border-left:4px solid #2563eb;border-radius:10px;padding:10px 14px;min-width:0}.metric-label{font-size:.83rem;color:#475569}.metric-value{font-size:1.65rem;font-weight:700;color:#14243b;line-height:1.2}.metric-value .shiny-text-output{margin:0}.muted{font-size:.82rem;color:#64748b}.method{font-weight:600;color:#0d9488;margin-bottom:8px}.section-gap{margin-top:12px}.compact-filter .form-group{margin:0}.compact-filter .card-body{padding:5px 12px}.market-chart .plotly{height:clamp(150px,calc((100vh - 330px)/2),360px)!important}.market-chart .card-body{padding:4px 8px}.market-chart .card-header{padding:5px 12px}.market-page .metric{padding:9px 12px}.market-page .metric-value{font-size:1.85rem}.market-page .page-heading p{margin-bottom:6px}.market-page .section-gap{margin-top:7px}.market-page .irs{margin-top:-6px}.status{padding:12px;border-radius:8px;font-weight:600}.within{background:#e6f5ef;color:#065f46}.over{background:#fff1ed;color:#9a3412}.step-box{border-left:3px solid #0d9488;padding:8px 12px;margin:8px 0;background:#f8fafc}.footer-note{text-align:center;color:#64748b;font-size:11px;padding:6px}.small-note{font-size:.82rem;color:#475569;margin:6px 0}.budget-bar{height:10px;background:#e2e8f0;border-radius:8px;overflow:hidden}.budget-fill{height:100%;border-radius:8px}.bslib-sidebar-layout .sidebar{background:#eef2f7}.sidebar .form-group{margin-bottom:10px}
.year-picker{background:white;border:1px solid #e2e8f0;border-radius:12px;padding:16px 20px;margin:12px 0 18px;overflow:visible}.year-picker .form-group{margin:0}.year-picker select{min-height:42px}.year-picker label{font-weight:600;margin-bottom:8px}
@media(max-width:900px),(max-height:650px){.market-chart .plotly{height:230px!important}.metric-value{font-size:1.35rem}}
'
ui <- page_navbar(title='Housing Analytics',fillable=FALSE,
  theme=bs_theme(version=5,bootswatch='flatly',primary=blue,success=teal,bg='#F5F7FB',fg='#172033'),
  header=tags$style(HTML(css)),
  footer=div(class='footer-note','Data Provided by Zillow Group | Freddie Mac PMMS via FRED | Academic research, 2000-2025'),
  nav_panel('Market Overview',div(class='market-page',
    heading('U.S. Housing Market Overview','March 2000 - December 2025 | National historical data'),
    layout_columns(metric('Typical home value',money(latest$home_value),'December 2025'),metric('Mortgage rate',sprintf('%.2f%%',latest$mortgage_rate),'December 2025'),metric('Monthly principal & interest',money(latest$monthly_payment),'20% down, 30 years'),metric('Monthly observations',nrow(housing),'Full research dataset'),col_widths=c(3,3,3,3)),
    div(class='section-gap',card(class='compact-filter',sliderInput('date_range','Historical chart range',2000,2025,c(2000,2025),step=1,sep='',width='100%'))),
    div(class='section-gap',layout_columns(chart('Typical U.S. home values','home_trend','200px','market-chart'),chart('30-year mortgage rates','rate_trend','200px','market-chart'))),
    div(class='section-gap',chart('Annual home value growth (year over year)','growth_trend','200px','market-chart')))),
  nav_panel('Housing Affordability',
    heading('How has home financing changed?','Compare December observations. All historical payments assume 20% down and a 30-year fixed loan.'),
    div(class='year-picker',layout_columns(selectInput('from_year','Compare from',choices=2000:2025,selected=2019,width='100%',selectize=FALSE),selectInput('to_year','Compare to',choices=2000:2025,selected=2025,width='100%',selectize=FALSE))),
    uiOutput('aff_metrics'),
    div(class='section-gap',layout_columns(chart('Monthly payment comparison','payment_compare'),card(card_header('What changed?'),uiOutput('aff_details')))),
    div(class='section-gap',layout_columns(chart('Historical financing costs','payment_trend','235px'),card(card_header(textOutput('contribution_title')),plotlyOutput('decomposition_plot',height='220px'),p('Arithmetic contributions, not causal effects.',class='small-note')))),
    div(class='section-gap',card(card_header('What can a $2,000 monthly budget buy?'),plotlyOutput('aff_power',height='190px'),p('Illustrative home price with 20% down and a 30-year loan. Higher rates reduce purchasing power.',class='small-note'))),
    p('Income estimates allocate 28% of gross income to principal and interest. Taxes, insurance, PMI, HOA fees and closing costs are excluded.',class='small-note')),
  nav_panel('Mortgage Calculator',
    heading('Mortgage & Affordability Calculator','Explore a home purchase using your own income and loan assumptions.'),
    layout_sidebar(sidebar=sidebar(width=310,
      numericInput('income','Annual household income ($)',100000,min=0,max=100000000,step=5000),
      numericInput('savings','Available down payment savings ($)',100000,min=0,step=5000),
      numericInput('price','Home price ($)',500000,min=1000,max=10000000,step=5000),
      sliderInput('rate','Annual interest rate (%)',0,15,6.2,step=.05),
      sliderInput('down','Down payment (%)',0,90,20,step=5),
      selectInput('years','Loan term',c('10 years'=10,'15 years'=15,'20 years'=20,'30 years'=30),selected=30),
      sliderInput('income_share','Income allocated to mortgage (%)',10,50,28,step=1),
      actionButton('reset','Reset assumptions',class='btn-outline-primary w-100')),
      layout_columns(metric('Monthly budget',textOutput('budget'),'Income x allocation / 12'),metric('Monthly payment',textOutput('payment'),'Principal and interest'),metric('Illustrative maximum price',textOutput('max_price'),'Limited by income and available cash'),col_widths=c(4,4,4)),
      uiOutput('budget_status'),
      layout_columns(metric('Loan amount',textOutput('loan')),metric('Cash down payment',textOutput('cash_down')),metric('Annual income needed',textOutput('income_needed')),metric('Total interest',textOutput('interest')),col_widths=c(3,3,3,3)),
      layout_columns(chart('Payment at different interest rates','scenario_plot','260px'),chart('Purchasing power at different rates','power_plot','260px')),
      layout_columns(card(card_header('Loan repayment totals'),uiOutput('repayment_totals'),plotlyOutput('loan_breakdown',height='170px')),card(card_header('Compare loan terms'),tableOutput('term_comparison'))),
      p('Illustrative principal and interest only; not a loan approval or a complete affordability assessment. Excludes taxes, insurance, PMI, HOA fees and closing costs.',class='small-note'))),
  nav_panel('Data & Methodology',
    heading('Data Sources & Research Process','How five historical datasets were collected, cleaned and combined in R.'),
    layout_columns(metric('Source datasets','5'),metric('Acquisition methods','2'),metric('Monthly observations','310')),
    div(class='section-gap',layout_columns(
      source_card('Zillow Home Value Index','CSV download | Monthly','Downloaded the metro ZHVI CSV, selected the United States row and reshaped monthly date columns into observations.','https://www.zillow.com/research/data/'),
      source_card('Freddie Mac mortgage rates','FRED JSON API | Weekly','Retrieved MORTGAGE30US observations and averaged weekly rates within each calendar month.','https://fred.stlouisfed.org/series/MORTGAGE30US'))),
    div(class='section-gap',layout_columns(
      source_card('Consumer Price Index','FRED JSON API | Monthly','CPIAUCSL: inflation and conversion to December 2025 dollars.','https://fred.stlouisfed.org/series/CPIAUCSL'),
      source_card('Unemployment rate','FRED JSON API | Monthly','UNRATE: labor market conditions used in the research models.','https://fred.stlouisfed.org/series/UNRATE'),
      source_card('Housing starts','FRED JSON API | Monthly','HOUST: new residential construction activity.','https://fred.stlouisfed.org/series/HOUST'))),
    div(class='section-gap',layout_columns(card(card_header('Data collection and preparation'),
      div(class='step-box',strong('1. Obtain'),p('FRED API and Zillow CSV; historical window 2000-2025.')),
      div(class='step-box',strong('2. Scrub'),p('Standardize dates, aggregate weekly rates, join by month, check duplicates and missing observations. October 2025 CPI and unemployment were interpolated and flagged.')),
      div(class='step-box',strong('3. Explore'),p('Compare trends, calculate annual growth and examine correlations.')),
      div(class='step-box',strong('4. Model'),p('Regression, robust inference, lag analysis and chronological holdout evaluation.')),
      div(class='step-box',strong('5. Interpret'),p('Mortgage financing scenarios, purchasing power and research limitations.'))),
      card(card_header('Research documentation'),p('Final dataset: 310 consecutive months, March 2000 through December 2025.'),
        p(source_link('GitHub repository','https://github.com/Afwans/DATA607-FinalProject')),
        p(source_link('Full research report','https://rpubs.com/AfwanS/DATA607-Housing-FinalProject')),
        p(source_link('Research presentation','https://rpubs.com/AfwanS/DATA607-Housing-Presentation')),
        h5('Limitations'),tags$ul(tags$li('Observational associations are not causal.'),tags$li('ZHVI is a typical home value index, not transaction prices.'),tags$li('National averages conceal regional variation.'),tags$li('Residual autocorrelation and mixed stationarity remain.'),tags$li('Financing estimates exclude actual household income and other ownership costs.')),
        p('Mohd Afwan Shaikh | CUNY SPS | DATA 607'))))))

server <- function(input,output,session) {
  filtered <- reactive({req(input$date_range);housing |> filter(year(date)>=input$date_range[1],year(date)<=input$date_range[2])})
  output$home_trend <- renderPlotly({d<-filtered();line(d$date,d$home_value,'Home value','$')})
  output$rate_trend <- renderPlotly({d<-filtered();line(d$date,d$mortgage_rate,'Mortgage rate',suffix='%',color=orange)})
  output$growth_trend <- renderPlotly({d<-filtered() |> filter(!is.na(home_growth_yoy));validate(need(nrow(d)>0,'No annual growth observations in this range.'));line(d$date,d$home_growth_yoy,'Annual growth',suffix='%')})
  comparison <- reactive({req(input$from_year,input$to_year);f<-as.integer(input$from_year);t<-as.integer(input$to_year);a<-housing |> filter(year(date)==f,month(date)==12);b<-housing |> filter(year(date)==t,month(date)==12);list(a=a,b=b,from=f,to=t,change=b$monthly_payment-a$monthly_payment,pct=100*(b$monthly_payment/a$monthly_payment-1))})
  output$aff_metrics <- renderUI({d<-comparison();layout_columns(metric(paste(d$from,'monthly payment'),money(d$a$monthly_payment)),metric(paste(d$to,'monthly payment'),money(d$b$monthly_payment)),metric('Payment change',sprintf('%+.1f%%',d$pct),paste(money(abs(d$change)),if(d$change>0) 'increase' else if(d$change<0) 'decrease' else 'change')))})
  output$payment_compare <- renderPlotly({d<-comparison();plot_ly(x=c('From','To'),y=c(d$a$monthly_payment,d$b$monthly_payment),type='bar',marker=list(color=c('#64748b',blue)),text=money(c(d$a$monthly_payment,d$b$monthly_payment)),textposition='auto') |> finish('Monthly payment','$') |> plotly::layout(xaxis=list(tickvals=c('From','To'),ticktext=c(d$from,d$to)))})
  output$aff_details <- renderUI({d<-comparison();tags$div(p(strong('Typical home value: '),money(d$a$home_value),' to ',money(d$b$home_value)),p(strong('Mortgage rate: '),sprintf('%.2f%% to %.2f%%',d$a$mortgage_rate,d$b$mortgage_rate)),p(strong('Down payment: '),money(d$a$down_payment),' to ',money(d$b$down_payment)),p(strong('Illustrative annual income needed: '),money(d$a$required_annual_income),' to ',money(d$b$required_annual_income)),p(strong('Inflation-adjusted monthly payment: '),money(d$a$real_monthly_payment),' to ',money(d$b$real_monthly_payment),' (December 2025 dollars)'))})
  output$payment_trend <- renderPlotly({plot_ly(x=housing$date,y=housing$monthly_payment,type='scatter',mode='lines',name='Nominal',line=list(color=blue)) |> add_trace(x=housing$date,y=housing$real_monthly_payment,type='scatter',mode='lines',name='December 2025 dollars',line=list(color=orange),inherit=FALSE) |> finish('Monthly payment','$',legend=TRUE)})
  output$contribution_title <- renderText({d<-comparison();paste('Payment change:',d$from,'to',d$to)})
  output$decomposition_plot <- renderPlotly({d<-comparison();fa<-factor_payment(d$a$mortgage_rate,30);fb<-factor_payment(d$b$mortgage_rate,30);v<-c(.8*(d$b$home_value-d$a$home_value)*(fa+fb)/2,.8*(d$a$home_value+d$b$home_value)*(fb-fa)/2);plot_ly(x=v,y=c('Home value change','Mortgage rate change'),type='bar',orientation='h',marker=list(color=c(blue,orange)),text=money(v),textposition='auto') |> finish(x='Contribution ($)') |> plotly::layout(margin=list(l=130,r=15,t=8,b=40))})
  output$aff_power <- renderPlotly({r<-c(3,5,7);v<-2000/factor_payment(r,30)/.8;plot_ly(x=paste0(r,'%'),y=v,type='bar',marker=list(color=c(teal,blue,orange)),text=money(v),textposition='auto') |> finish('Illustrative home price','$',x='Mortgage rate')})
  cash_limit <- reactive({validate(need(is.finite(input$savings)&&input$savings>=0,"Enter nonnegative savings."));if(input$down==0) Inf else input$savings/(input$down/100)})
  mortgage <- reactive({req(input$years,input$income_share);validate(need(is.finite(input$income)&&input$income>=0,'Enter a nonnegative annual income.'),need(is.finite(input$price)&&input$price>0,'Enter a positive home price.'));years<-as.numeric(input$years);f<-factor_payment(input$rate,years);loan<-input$price*(1-input$down/100);payment<-loan*f;budget<-input$income*input$income_share/1200;list(loan=loan,payment=payment,budget=budget,max_price=min(budget/f/(1-input$down/100),cash_limit()),cash_down=input$price-loan,income_needed=payment*1200/input$income_share,interest=max(0,payment*years*12-loan))})
  for(nm in c('budget','payment','max_price','loan','cash_down','income_needed','interest')) local({id<-nm;output[[id]]<-renderText(money(mortgage()[[id]]))})
  output$repayment_totals <- renderUI({m<-mortgage();tagList(p(strong('Borrowed: '),money(m$loan),' | ',strong('Interest: '),money(m$interest),' | ',strong('Total: '),money(m$loan+m$interest)),p('Interest accumulates over the entire loan term.',class='small-note'))})
  output$term_comparison <- renderTable({m<-mortgage();y<-c(10,15,20,30);p<-m$loan*factor_payment(input$rate,y);data.frame(Term=paste(y,'years'),Payment=money(p),Interest=money(pmax(0,p*y*12-m$loan)),Total=money(p*y*12),check.names=FALSE)},striped=TRUE)
  output$budget_status <- renderUI({m<-mortgage();ok<-m$payment<=m$budget;used<-if(m$budget>0) 100*m$payment/m$budget else Inf;div(class=paste('status',if(ok)'within' else 'over'),if(ok) paste(money(m$budget-m$payment),'remaining in your monthly mortgage budget') else paste(money(m$payment-m$budget),'above your monthly mortgage budget'),div(class='budget-bar',div(class='budget-fill',style=sprintf('width:%.1f%%;background:%s',min(100,used),if(ok)teal else orange))),div(class='small-note',if(m$cash_down>input$savings) paste('Down payment shortfall:',money(m$cash_down-input$savings)) else 'Down payment covered by selected savings.'),div(class='small-note',if(is.finite(used)) sprintf('%.1f%% of selected budget used',used) else 'No monthly budget available'))})
  output$scenario_plot <- renderPlotly({m<-mortgage();r<-seq(0,15,.25);p<-m$loan*factor_payment(r,as.numeric(input$years));plot_ly(x=r,y=p,type='scatter',mode='lines',name='Payment',line=list(color=blue)) |> add_trace(x=c(0,15),y=rep(m$budget,2),type='scatter',mode='lines',name='Budget',line=list(color=teal,dash='dash'),inherit=FALSE) |> add_trace(x=input$rate,y=m$payment,type='scatter',mode='markers',name='Selected rate',marker=list(color=orange,size=10),inherit=FALSE) |> finish('Monthly payment','$',x='Mortgage rate (%)',legend=TRUE)})
  output$power_plot <- renderPlotly({m<-mortgage();r<-seq(0,15,.25);v<-pmin(m$budget/factor_payment(r,as.numeric(input$years))/(1-input$down/100),cash_limit());plot_ly(x=r,y=v,type='scatter',mode='lines',line=list(color=teal)) |> add_trace(x=input$rate,y=m$max_price,type='scatter',mode='markers',marker=list(color=orange,size=10),inherit=FALSE) |> finish('Illustrative home price','$',x='Mortgage rate (%)')})
  output$loan_breakdown <- renderPlotly({m<-mortgage();plot_ly(x=m$loan,y='Loan repayments',type='bar',orientation='h',name='Principal',marker=list(color=blue),text=money(m$loan),textposition='auto') |> add_trace(x=m$interest,y='Loan repayments',name='Interest',marker=list(color=orange),text=money(m$interest),textposition='auto') |> finish(x='Total dollars',legend=TRUE) |> plotly::layout(barmode='stack')})
  observeEvent(input$reset,{updateNumericInput(session,'income',value=100000);updateNumericInput(session,'savings',value=100000);updateNumericInput(session,'price',value=500000);updateSliderInput(session,'rate',value=6.2);updateSliderInput(session,'down',value=20);updateSelectInput(session,'years',selected='30');updateSliderInput(session,'income_share',value=28)})
}
shinyApp(ui,server)
