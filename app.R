library(shiny)
library(ggplot2)
library(DT)
library(plotly)

# Resolve data relative to the app script as well as the working directory.
# This supports shiny::runApp() and source('/path/to/app.R').
script_dirs <- unlist(lapply(sys.frames(), function(frame) {
  f <- frame$ofile
  if (is.null(f) || !is.character(f)) return(NULL)
  dirname(normalizePath(f, winslash = '/', mustWork = FALSE))
}), use.names = FALSE)
args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep('^--file=', args, value = TRUE)
if (length(script_arg)) {
  script_dirs <- c(script_dirs, dirname(normalizePath(
    sub('^--file=', '', script_arg), winslash = '/', mustWork = FALSE)))
}
roots <- unique(c(rev(script_dirs), getwd(), file.path(getwd(), 'iowa-shiny')))
# Prefer train.csv beside app.R; also support the original data subfolder.
candidates <- as.vector(rbind(file.path(roots, 'train.csv'),
                              file.path(roots, 'data', 'train.csv')))
# Optional explicit location for installations with a separate data directory.
override <- Sys.getenv('IOWA_TRAIN_CSV', unset = '')
if (nzchar(override)) candidates <- c(override, candidates)
available <- candidates[file.exists(candidates) & !dir.exists(candidates)]
if (!length(available)) stop(paste0(
  'Training CSV not found. Include train.csv beside app.R or in data/train.csv. ',
  'Working directory: ', getwd(), '\nFiles visible to this deployment:\n',
  paste(list.files('.', recursive = TRUE), collapse = '\n')
), call. = FALSE)
path <- available[[1]]
message('Iowa dashboard original-style CSV-loader v5; reading: ', normalizePath(path))
houses <- read.csv(path, stringsAsFactors = FALSE)
required <- c('Id', 'Neighborhood', 'GrLivArea', 'SalePrice', 'GarageCars', 'TotalBsmtSF', 'YearBuilt')
if (!all(required %in% names(houses))) stop('Training data must contain: ', paste(required, collapse=', '))
if (!is.numeric(houses$SalePrice) || !is.numeric(houses$GrLivArea)) stop('Price and living area must be numeric.')
keep <- complete.cases(houses[, required]) & houses$SalePrice > 0 & houses$GrLivArea > 0
removed <- sum(!keep)
houses <- houses[keep & houses$Id != 1299, ]
outlier_note <- function() p(class='footnote', 'Observation 1299 was omitted as being an outlier that was not representative of the overall data set.')
hover_text <- function(d) paste0('ID: ', d$Id, '<br>Neighborhood: ', d$Neighborhood,
  '<br>SalePrice: ', money(d$SalePrice), '<br>GrLivArea: ', d$GrLivArea, ' sq ft',
  '<br>GarageCars: ', d$GarageCars, '<br>TotalBsmtSF: ', d$TotalBsmtSF, ' sq ft',
  '<br>YearBuilt: ', d$YearBuilt)
targets <- c('NAmes', 'BrkSide', 'Edwards')
if (!all(targets %in% houses$Neighborhood)) stop('One or more target neighborhoods are missing.')
choices <- sort(unique(houses$Neighborhood))
money <- function(x) paste0('$', format(round(x), big.mark=',', scientific=FALSE, trim=TRUE))
rankings <- do.call(rbind, lapply(split(houses, houses$Neighborhood), function(d) {
  data.frame(Neighborhood=d$Neighborhood[1], Homes=nrow(d),
             Median=median(d$SalePrice), Mean=mean(d$SalePrice),
             MedianSqFt=median(d$GrLivArea), stringsAsFactors=FALSE)
}))
rownames(rankings) <- NULL

scatter <- function(d, fit, facets=FALSE) {
  d$Hover <- hover_text(d)
  p <- ggplot(d, aes(GrLivArea, SalePrice, color=Neighborhood)) +
    geom_point(aes(text=Hover), alpha=.65, size=2) +
    scale_x_continuous(labels=scales::label_comma()) +
    scale_y_continuous(labels=scales::label_dollar()) +
    labs(x='Above-ground living area (sq ft)', y='Sale price (USD)', color='Neighborhood') +
    theme_minimal(base_size=13) + theme(legend.position='bottom')
  if (fit) p <- p + geom_smooth(method='lm', formula=y~x, se=FALSE, linewidth=.8)
  if (facets) p <- p + facet_wrap(~Neighborhood, nrow=1) + theme(legend.position='none')
  ggplotly(p, tooltip='text')
}
metrics <- function(d) {
  r <- if (nrow(d) > 2 && sd(d$GrLivArea)>0 && sd(d$SalePrice)>0)
    sprintf('%.2f', cor(d$GrLivArea,d$SalePrice)) else 'N/A'
  fluidRow(
    column(4, div(class='metric', tags$small('HOMES'), tags$h3(format(nrow(d),big.mark=',')))),
    column(4, div(class='metric', tags$small('MEDIAN SALE PRICE'), tags$h3(money(median(d$SalePrice))))),
    column(4, div(class='metric', tags$small('PEARSON CORRELATION'), tags$h3(r)))
  )
}
ui <- fluidPage(
  tags$head(tags$style(HTML('
    body {background:#f5f7fb;color:#18283e;} .container-fluid {max-width:1450px;}
    h2 {font-weight:700;} .lead-note {color:#53647c;margin-bottom:22px;}
    .metric {background:white;border-left:4px solid #168c91;padding:16px;margin:18px 0;min-height:112px;}
    .metric h3 {margin-top:10px;} .well {background:#edf1f7;border:0;}
    .tab-content {padding-top:18px;} .footnote {color:#53647c;font-size:13px;margin:15px 0;}
  '))),
  titlePanel('Iowa homes | Price & living area'),
  p(class='lead-note', 'Explore the Ames training sample: above-ground living area (GrLivArea) and sale price (SalePrice).'),
  tabsetPanel(
    tabPanel('Target neighborhoods',
      p('North Ames (NAmes), Brookside (BrkSide), and Edwards. Separate panels use identical axis scales.'),
      checkboxInput('target_fit','Show a linear trend for each neighborhood',TRUE),
      uiOutput('target_metrics'), plotlyOutput('target_plot',height='470px'), outlier_note(),
      p(class='footnote','Each point is one sale. Trend lines are descriptive, not adjusted price predictions. Correlation above pools the three neighborhoods.'),
      DTOutput('target_summary')
    ),
    tabPanel('All neighborhoods',
      sidebarLayout(
        sidebarPanel(width=3,
          selectizeInput('neighborhoods','Neighborhoods',choices=choices,selected=choices,multiple=TRUE),
          actionButton('reset','Reset filters'),
          sliderInput('area','Living area (sq ft)',min=min(houses$GrLivArea),max=max(houses$GrLivArea),
                      value=range(houses$GrLivArea),step=1,sep=','),
          checkboxInput('all_fit','Show neighborhood trend lines',FALSE),
          downloadButton('download','Download filtered rows')
        ),
        mainPanel(width=9,uiOutput('all_metrics'),plotlyOutput('all_plot',height='550px'),outlier_note(),DTOutput('all_rows'))
      )
    ),
    tabPanel('Neighborhood boxplots',
      sidebarLayout(
        sidebarPanel(width=3,
          checkboxGroupInput('adjust_vars', 'Adjust sale prices for:',
            choices=c('GrLivArea', 'GarageCars', 'TotalBsmtSF', 'YearBuilt'), selected=character(0)),
          helpText('No toggles: observed prices. Select one or more variables to adjust jointly to the full-sample mean of each selected variable.'),
          selectizeInput('box_neighborhoods', 'Display neighborhoods', choices=choices,
                         selected=choices, multiple=TRUE),
          checkboxInput('box_points', 'Show individual sales (hover for ID)', TRUE)
        ),
        mainPanel(width=9,
          p('Compare observed prices with covariate-adjusted prices. The model includes neighborhood and the selected variables as additive terms; this is descriptive adjustment, not a causal effect.'),
          uiOutput('adjust_info'),
          plotlyOutput('box_plot', height='780px'), outlier_note(),
          p(class='footnote', 'Whiskers extend to 1.5 IQR. When individual sales are hidden, outlying points remain visible. Adjusted prices may be negative. Hover prices always include the original SalePrice; adjusted prices are labeled separately.'),
          DTOutput('adjust_coefficients')
        )
      )
    ),
    tabPanel('Top 10 neighborhoods',
      fluidRow(column(5,selectInput('rank_by','Rank by',choices=c('Median sale price'='Median','Mean sale price'='Mean'),selected='Median')),
               column(4,numericInput('min_n','Minimum homes per neighborhood',value=1,min=1,max=max(rankings$Homes),step=1))),
      p('Rankings use the complete training sample, independently of the All neighborhoods filters. Ties are broken alphabetically.'),
      plotOutput('rank_plot',height='450px'), outlier_note(),
      h4('Sale-price distributions in the selected top 10'),
      plotlyOutput('distribution',height='450px'), outlier_note(), DTOutput('rank_table'),
      p(class='footnote','Rank is descriptive: differences may reflect house size, quality, and other factors, not a neighborhood effect. Small samples can produce unstable rankings. Boxplot whiskers extend to 1.5 IQR; points beyond them remain visible.')
    )
  ),
  tags$hr(),
  p(class='footnote',paste0('Source: Kaggle House Prices: Advanced Regression Techniques, Ames, Iowa (2006–2010). ',
    nrow(houses),' usable sales; ',removed,' invalid/incomplete rows excluded. Observation 1299 excluded from all plots, models, summaries, rankings, and downloads. Prices are nominal historical USD.')),
  p(class='footnote','GrLivArea is the exercise variable corresponding to “grlivsf.” Neighborhood codes follow the Kaggle file.')
)
server <- function(input, output, session) {
  target_data <- houses[houses$Neighborhood %in% targets, ]
  output$target_metrics <- renderUI(metrics(target_data))
  output$target_plot <- renderPlotly(scatter(target_data,input$target_fit,TRUE))
  output$target_summary <- renderDT({
    datatable(rankings[match(targets,rankings$Neighborhood),],rownames=FALSE,
              colnames=c('Neighborhood','Homes','Median price','Mean price','Median sq ft'),
              options=list(dom='t',ordering=FALSE)) |>
      formatCurrency(c('Median','Mean'),digits=0) |> formatRound('MedianSqFt',digits=0)
  })
  observeEvent(input$reset, {
    updateSelectizeInput(session,'neighborhoods',selected=choices)
    updateSliderInput(session,'area',value=range(houses$GrLivArea))
  })
  filtered <- reactive({
    d <- houses[houses$Neighborhood %in% input$neighborhoods &
                  houses$GrLivArea >= input$area[1] & houses$GrLivArea <= input$area[2], ]
    validate(need(nrow(d)>0,'No matching homes. Select a neighborhood or widen the area range.'))
    d
  })
  output$all_metrics <- renderUI(metrics(filtered()))
  output$all_plot <- renderPlotly(scatter(filtered(), input$all_fit))
  output$all_rows <- renderDT({
    datatable(filtered()[,required],rownames=FALSE,options=list(pageLength=10,scrollX=TRUE)) |>
      formatCurrency('SalePrice',digits=0) |> formatRound('GrLivArea',digits=0)
  })
  output$download <- downloadHandler(filename=function() 'filtered_iowa_homes.csv',
    content=function(file) write.csv(filtered()[,required],file,row.names=FALSE))
  top <- reactive({
    req(input$rank_by,input$min_n)
    d <- rankings[rankings$Homes >= input$min_n,]
    validate(need(nrow(d)>0,'No neighborhoods meet this minimum sample size.'))
    d <- d[order(-d[[input$rank_by]],d$Neighborhood),]
    head(d,10)
  })
  output$rank_plot <- renderPlot({
    d <- top(); d$Value <- d[[input$rank_by]]
    d$Neighborhood <- factor(d$Neighborhood,levels=rev(d$Neighborhood))
    ggplot(d,aes(Value,Neighborhood)) + geom_col(fill='#168c91',width=.7) +
      geom_text(aes(label=paste0('n = ',Homes)),hjust=-.15,size=3.8) +
      scale_x_continuous(labels=scales::label_dollar(),expand=expansion(mult=c(0,.2))) +
      labs(x=paste(input$rank_by,'sale price (USD)'),y=NULL,
           title=paste('Top',nrow(d),'neighborhoods')) + theme_minimal(base_size=13)
  })
  box_chart <- function(d, label, points=TRUE) {
    # Deterministic jitter keeps each observation's position stable between updates.
    d$Hover <- paste0(hover_text(d), '<br>', label, ': ', money(d$PlotPrice))
    p <- ggplot(d, aes(Neighborhood, PlotPrice)) +
      geom_boxplot(fill='#bce2e1', outlier.shape=NA) +
      scale_y_continuous(labels=scales::label_dollar()) +
      coord_flip() + labs(x=NULL, y=paste0(label, ' (USD)')) + theme_minimal(base_size=13)
    if (!points) {
      groups <- split(d$PlotPrice, d$Neighborhood)
      bounds <- lapply(groups, function(v) {
        q <- quantile(v, c(.25, .75)); c(q[1]-1.5*diff(q), q[2]+1.5*diff(q))
      })
      d <- d[vapply(seq_len(nrow(d)), function(i) {
        b <- bounds[[as.character(d$Neighborhood[i])]]
        d$PlotPrice[i] < b[1] || d$PlotPrice[i] > b[2]
      }, logical(1)), ]
    }
    p <- p + geom_point(data=d, aes(text=Hover), color='#246e91', alpha=.45, size=1.6,
                         position=position_jitter(width=.18, height=0, seed=42))
    ggplotly(p, tooltip='text')
  }
  output$distribution <- renderPlotly({
    t <- top(); d <- houses[houses$Neighborhood %in% t$Neighborhood,]
    d$Neighborhood <- factor(d$Neighborhood,levels=rev(t$Neighborhood))
    d$PlotPrice <- d$SalePrice
    box_chart(d, 'Sale price')
  })
  adjustment <- reactive({
    vars <- intersect(c('GrLivArea', 'GarageCars', 'TotalBsmtSF', 'YearBuilt'), input$adjust_vars)
    d <- houses; d$PlotPrice <- d$SalePrice
    coefficients <- data.frame()
    reference <- ''
    if (length(vars)) {
      fit <- lm(reformulate(c('Neighborhood', vars), response='SalePrice'), data=d)
      beta <- coef(fit)[vars]
      validate(need(all(is.finite(beta)), 'The selected model cannot be estimated with this data.'))
      means <- colMeans(d[, vars, drop=FALSE])
      centered <- sweep(as.matrix(d[, vars, drop=FALSE]), 2, means, '-')
      d$PlotPrice <- d$SalePrice - as.vector(centered %*% beta)
      coefficients <- data.frame(Variable=vars, ReferenceMean=as.numeric(means),
        DollarsPerUnit=as.numeric(beta), row.names=NULL)
      reference <- paste(paste0(vars, ' = ', format(round(means, 2), trim=TRUE)), collapse='; ')
    }
    list(data=d, coefficients=coefficients, reference=reference, adjusted=length(vars)>0)
  })
  output$adjust_info <- renderUI({
    a <- adjustment()
    if (!a$adjusted) p('Showing observed SalePrice; no adjustment selected.') else
      p(paste0('Adjusted price = observed price minus the fitted contributions of deviations from reference means. ',
        'Reference: ', a$reference, '. Model fitted on all ', nrow(houses),
        ' retained sales; display filters do not refit the model.'))
  })
  output$box_plot <- renderPlotly({
    a <- adjustment(); d <- a$data[a$data$Neighborhood %in% input$box_neighborhoods, ]
    validate(need(nrow(d)>0, 'Select at least one neighborhood.'))
    med <- sort(tapply(d$PlotPrice, d$Neighborhood, median))
    d$Neighborhood <- factor(d$Neighborhood, levels=names(med))
    box_chart(d, if (a$adjusted) 'Adjusted sale price' else 'Sale price', input$box_points)
  })
  output$adjust_coefficients <- renderDT({
    a <- adjustment()
    if (!a$adjusted) return(NULL)
    datatable(a$coefficients, rownames=FALSE,
      colnames=c('Selected variable', 'Reference mean', 'Fitted USD per unit'),
      options=list(dom='t', ordering=FALSE)) |>
      formatRound(c('ReferenceMean', 'DollarsPerUnit'), digits=2)
  })
  output$rank_table <- renderDT({
    d <- top(); d <- cbind(Rank=seq_len(nrow(d)),d)
    datatable(d,rownames=FALSE,colnames=c('Rank','Neighborhood','Homes','Median price','Mean price','Median sq ft'),
              options=list(dom='t',ordering=FALSE)) |>
      formatCurrency(c('Median','Mean'),digits=0) |> formatRound('MedianSqFt',digits=0)
  })
}
shinyApp(ui,server)

