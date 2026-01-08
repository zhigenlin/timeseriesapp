library(fpp3)
# library(shiny)
# library(tibble)
# library(tsibble)
# library(dplyr)
# library(tsibbledata)
# library(tidyr)
# library(feasts)
# library(lubridate)
# library(fable)
# library(ggplot2)
# library(urca)

ui <- fluidPage(
  
  titlePanel("Time Series Outlier Detection"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      fileInput("file1", "CSV file with univariate time series (no header)",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      #numericInput("freq", "Attempt number", value = 1, min = 1, max = 400),
      selectInput("freq", "Choose a frequency:",
                c("Monthly" = "month", "Quarterly" = "quarter","Yearly"="year"),selected = "month"),
      textInput("startdate", 'Enter start date of the series in form dd/mm/yyyy', "01/07/1991"),
      #numericInput("seasonal", "How many of the first few picks to fix?", value = 7, min = 1, max = 400),
      checkboxInput("seasonal", "Seasonality", value = TRUE, width = NULL),
      #numericInput("outliers1", "How many teams in the league?", value = 14, min = 1, max = 400),
      numericInput("testperiod", "Number of most recent observations to make as test observations", value = 12, min = 1, max = 10000),
      numericInput("plotperiods", "Number of periods in plot", value = 3, min = 1, max = 10000),
      checkboxInput("outliers1", "Adjust for outliers (not used for this app)", value = TRUE, width = NULL),
      #numericInput("increment1", "Increment in randomness", value = 4, min = 1, max = 400)
      numericInput("bootstraps", "Bootstrap replications for prediction interval", value = 100, min = 0, max = 10^8),
      numericInput("weight1", "Weight on point accuracy", value = 1/3, min = 0, max = 1),
      numericInput("weight2", "Weight on interval accuracy", value = 1/3, min = 0, max = 1),
      numericInput("weight3", "Weight on distribution accuracy", value = 1/3, min = 0, max = 1),
    ),
    
    mainPanel(
      
      plotOutput(outputId = "distPlot"),
      plotOutput(outputId = "distPlot2"),
      #tableOutput("table1"),
      #p("The dates of outlier(s) are listed (see the Time column) along with potential replacement value(s) (see the Value column) based on STL (Seasonal and Trend decomposition using Loess) with seasonal ARIMA interpolation for the replacement values."),
      #p("Outliers defined here as 3 interquartile ranges from the central 50% of the observations (Hyndman & Athanasopolous, 2022). Note if the final value of the time series is an outlier, the method is unable to suggest an alternative value."),
      p("Hyndman and Athanasopoulos (2021) give a warning in their book: [Start quote] As with most prediction interval calculations, ARIMA-based intervals tend to be too narrow. This occurs because only the variation in the errors has been accounted for. There is also variation in the parameter estimates, and in the model order, that has not been included in the calculation. In addition, the calculation assumes that the historical patterns that have been modelled will continue into the forecast period. [End quote]"),
      p("Note: Large Ljung-Box p-value indicates the residuals are similar to white noise"),
      # the p -values are relatively large and hence the residuals cannot
      # be distinguished from white noise
      p("Outliers adjusted by default, see outliers app."),
      p("This app makes use of the packages shiny, tibble, tsibble, dplyr, tsibbledata, tidyr, feasts, lubridate, fable, ggplot2 and fpp3, though this does not imply that the authors of these packages endorse my work."),
      p("Reference: Hyndman, R.J., & Athanasopoulos, G. (2021) Forecasting: principles and practice, 3rd edition, OTexts: Melbourne, Australia. OTexts.com/fpp3. Accessed on 15/04/2022.")
      
      
    )
    
  )
)

server <- function(input, output) {
  
  filedefault <- reactive({
    if (is.null(input$file1)) {
      theseries1 = c(0.429795,0.400906,0.432159,0.492543,0.502369,0.602652,0.660119,0.33622,0.351348,0.379808,0.361801,0.410534,0.48338867,0.47546342,0.53476104,0.56860613,0.59522329,0.77125778,0.7515028,0.38755434,0.42728322,0.41389018,0.42885882,0.47012642,0.50920969,0.558443,0.60151406,0.6329471,0.69960539,0.96308051,0.81932534,0.4376698,0.50612127,0.47049117,0.51069626,0.54051379,0.55811892,0.67285206,0.68589738,0.68969198,0.74130358,0.81330763,0.80311257,0.47525824,0.5525723,0.52710782,0.56124982,0.58897764,0.62313362,0.74083723,0.72537176,0.81580302,0.81400947,0.92665305,0.93727594,0.52876165,0.55933994,0.57787166,0.61492741,0.59418877,0.70775844,0.71950195,0.74432369,0.80485511,0.78854235,0.9710894,0.84683354,0.46382252,0.48527317,0.5280586,0.56233647,0.5885704,0.66948036,0.67799365,0.76299549,0.79972374,0.77052192,0.99438934,0.80054443,0.49055721,0.52440799,0.53664948,0.55209054,0.60336564,0.68124538,0.67807535,0.79489265,0.7846239,0.8130087,0.9777323,0.89308148,0.51269597,0.65299589,0.5739764,0.63923842,0.70387188,0.77064824,0.84618588,0.89272889,0.89789988,0.94728069,1.05070727,0.96965567,0.57329151,0.61850684,0.61899573,0.66520922,0.72652015,0.85586494,0.86598429,0.82524883,0.95542102,0.93859596,1.01302442,1.04380535,0.51064725,0.67256901,0.64847006,0.70411469,0.69943075,0.85192587,0.9077052,0.86744447,1.02429281,1.10959022,1.01231323,1.14586761,0.57558438,0.64116459,0.67986207,0.7679384,0.75209591,0.91806359,0.92436753,1.01319767,1.02697609,1.00679597,1.10277568,1.07814487,0.57829619,0.64333332,0.66336735,0.750516,0.80074564,0.91636103,0.91688682,1.08465893,1.15064822,1.05083821,1.22323454,1.13012521,0.66798867,0.74901428,0.73998602,0.79512863,0.85680282,1.00159317,0.99486433,1.134432,1.181011,1.216037,1.257238,1.17069,0.597639,0.65259,0.670505,0.695248,0.842263,0.874336,1.006497,1.094736,1.027043,1.149232,1.160712,1.230691,0.587135,0.706959,0.639641,0.807405,0.79797,0.884312,1.049648,0.995709,1.168253,1.108038,1.120053,1.223319,0.597753,0.704398,0.56176,0.745258,0.837934,0.954144,1.07821949,1.11098161,1.10997914,1.1635343,1.176589,1.219941,0.761822,0.649435,0.827887,0.816255,0.762137)
      theseries1[52] = 3
      theseries1
    } else {
      read.csv(input$file1$datapath,header=F)[,1]
      #read.csv(input$file1$datapath,header=F)
    }
  })
  
  
  
  output$distPlot <- renderPlot({
    
    theseries =  filedefault()
    theseries = ts(theseries)
    
    thefreq=input$freq
    freq = 12
    if (thefreq=="day") {
      freq=0
    } else if (thefreq=="week") {
      freq=0
    } else if (thefreq=="quarter") {
      freq=4
    } else if (thefreq=="year") {
      freq=1
    }
    startdate = as.Date(input$startdate,c("%d/%m/%Y"))
    seasonal = input$seasonal
    adjust = input$outliers1
    testperiod = input$testperiod
    plotperiods = input$plotperiods
    
    
    # In my bayes project I just used as.Date
    #startdate2 = as.POSIXct(input$startdate,tz = "",c("%d/%m/%Y"))
    # POSIXlt is a 'list type' with components you can access as you do
    # POSIXct is a 'compact type' that is essentially just a number
    
    class(startdate)
    #orig.series = (us_employment %>% filter(Title == "Leisure and Hospitality", year(Month) > 2000) %>% mutate(Employed = Employed/1000) %>% select(Month, Employed))
    # orig.series = PBS %>% filter(ATC2 == "H02") %>% summarise(Cost = sum(Cost)/1e6)
    # theseries = as.numeric(orig.series$Cost)
    # write.table(t(theseries),sep=",",row.names=FALSE,file="theseries2.csv")
    # theseries = read.csv("theseries.csv",header=F)[,1]
    # theseries[180]=100
    #theseries = c(0.429795,0.400906,0.432159,0.492543,0.502369,0.602652,0.660119,0.33622,0.351348,0.379808,0.361801,0.410534,0.48338867,0.47546342,0.53476104,0.56860613,0.59522329,0.77125778,0.7515028,0.38755434,0.42728322,0.41389018,0.42885882,0.47012642,0.50920969,0.558443,0.60151406,0.6329471,0.69960539,0.96308051,0.81932534,0.4376698,0.50612127,0.47049117,0.51069626,0.54051379,0.55811892,0.67285206,0.68589738,0.68969198,0.74130358,0.81330763,0.80311257,0.47525824,0.5525723,0.52710782,0.56124982,0.58897764,0.62313362,0.74083723,0.72537176,0.81580302,0.81400947,0.92665305,0.93727594,0.52876165,0.55933994,0.57787166,0.61492741,0.59418877,0.70775844,0.71950195,0.74432369,0.80485511,0.78854235,0.9710894,0.84683354,0.46382252,0.48527317,0.5280586,0.56233647,0.5885704,0.66948036,0.67799365,0.76299549,0.79972374,0.77052192,0.99438934,0.80054443,0.49055721,0.52440799,0.53664948,0.55209054,0.60336564,0.68124538,0.67807535,0.79489265,0.7846239,0.8130087,0.9777323,0.89308148,0.51269597,0.65299589,0.5739764,0.63923842,0.70387188,0.77064824,0.84618588,0.89272889,0.89789988,0.94728069,1.05070727,0.96965567,0.57329151,0.61850684,0.61899573,0.66520922,0.72652015,0.85586494,0.86598429,0.82524883,0.95542102,0.93859596,1.01302442,1.04380535,0.51064725,0.67256901,0.64847006,0.70411469,0.69943075,0.85192587,0.9077052,0.86744447,1.02429281,1.10959022,1.01231323,1.14586761,0.57558438,0.64116459,0.67986207,0.7679384,0.75209591,0.91806359,0.92436753,1.01319767,1.02697609,1.00679597,1.10277568,1.07814487,0.57829619,0.64333332,0.66336735,0.750516,0.80074564,0.91636103,0.91688682,1.08465893,1.15064822,1.05083821,1.22323454,1.13012521,0.66798867,0.74901428,0.73998602,0.79512863,0.85680282,1.00159317,0.99486433,1.134432,1.181011,1.216037,1.257238,1.17069,0.597639,0.65259,0.670505,0.695248,0.842263,0.874336,1.006497,1.094736,1.027043,1.149232,1.160712,1.230691,0.587135,0.706959,0.639641,0.807405,0.79797,0.884312,1.049648,0.995709,1.168253,1.108038,1.120053,1.223319,0.597753,0.704398,0.56176,0.745258,0.837934,0.954144,1.07821949,1.11098161,1.10997914,1.1635343,1.176589,1.219941,0.761822,0.649435,0.827887,0.816255,0.762137);theseries[52] = 3
    #theseries = ts(theseries)
    #seq(as.Date("1990-01-01"), length.out=10, by="1 day")
    #Time = seq(startdate, length.out=length(theseries), by="1 month")
    Time = seq.Date(startdate,length.out=length(theseries),by=thefreq)
    #"day", "week", "month", "quarter" or "year"
    #?seq
    #?seq.Date
    
    #Time = as.Date(Time, "%Y-%m-%d")
    class(theseries)
    #yearmonth(startdate)
    #timeseries = ts(theseries, start = decimal_date(startdate), frequency = freq)
    #(as.numeric(time(timeseries)))
    
    length(theseries)
    length(Time)
    cbind(theseries,Time)
    
    #series = as_tsibble(ts(theseries, start = decimal_date(startdate), frequency = freq))
    #theseries %>% index_by(Time=yearmonth(Time))
    #theseries %>% as_tsibble(index = yearmonth(Time))
    #theseries %>% as_tsibble %>% index_by(Time=yearmonth(Time)) %>% as_tsibble(index = Time) %>% select(Time,value)
    series = theseries %>% as_tsibble %>% index_by(Time=yearmonth(Time)) %>% summarise(value=sum(value))
    #series = theseries %>% as_tsibble(index = decimal_date(Time))
    series = series %>% mutate(Value=value) %>% select(Time,Value)
    #series = series %>% mutate(Time = yearmonth(as.character(index))) %>% as_tsibble(index = Time) %>% select(Time,Value)
    #series = series %>% index_by(Time = yearmonth(index)) %>% as_tsibble(index = Time) %>% select(Time,Value)
    #series = series %>% mutate(Time = yearmonth(index)) %>% as_tsibble(index = Time) %>% select(Time,Value)
    
    #For a tbl_ts of regular interval, a choice of index representation has to be made. For example, a monthly data should correspond to time index created by yearmonth or zoo::yearmon, instead of Date or POSIXct.
    
    series
    series %>% autoplot()
    
    series.full=series
    
    # check for outliers1
    #a %>% fabletools::model(STL(Cost)) %>% components() %>% filter(remainder < quantile(remainder, 0.25) - 4*IQR(remainder) | remainder > quantile(remainder, 0.75) + 4*IQR(remainder))
    #series_decomp <- series.full %>% fabletools::model(STL(Value)) %>% components()
    #series_decomp %>% filter(remainder < quantile(remainder, 0.25) - 3*IQR(remainder) | remainder > quantile(remainder, 0.75) + 3*IQR(remainder))
    
    # series_decomp <- series.full %>%
    #   # Fit a non-seasonal STL decomposition (period=1)
    #   #model(stl = STL(Value ~ season(period=1), robust=TRUE)) %>%
    #   model(STL(Value ~ trend(window=21) + season(window='periodic'),
    #             robust = TRUE)) %>%
    #   components()
    # #Note: STL(trend=21) may not be the default
    # #series_decomp %>% autoplot() # outlier clear
    # 
    # outliers1 <- series_decomp %>%
    #   filter(remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
    #            remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
    #   )
    # outliers1 # outlier is identified
    
    # Most recent: April 2022
    if (adjust==T) {
      if (seasonal==F) {
        series_decomp <- series.full %>%
          # Fit a non-seasonal STL decomposition
          model(
            stl = STL(Value ~ season(period = 1), robust = TRUE)
          ) %>%
          components()
        series_decomp %>% autoplot()
        outliers1 <- series_decomp %>%
          filter(
            remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
              remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
          )
      } else {
        series_decomp <- series.full %>%
          # Fit a non-seasonal STL decomposition
          model(
            stl = STL(Value ~ season(period = freq), robust = TRUE)
          ) %>%
          components()
        series_decomp %>% autoplot()
        outliers1 <- series_decomp %>%
          filter(
            remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
              remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
          )
      }
      
      outliers1
      #outliers1 = outliers1[outliers1$Time!=series.full$Time[length(series.full$Time)],]
      
      series_miss <- series.full %>% anti_join(outliers1) %>% fill_gaps()
      series_fill <- series_miss %>% model(ARIMA(Value)) %>% interpolate(series_miss)
      table1a = series_fill %>% right_join(outliers1 %>% select(-Value))
      series = series_fill
    }
    
    
    # ==============================
    # Methods
    # ==============================
    # adjust for heteroskedasticity
    (lambda.series1 <- series %>% features(Value, guerrero) %>% pull(lambda_guerrero))
    #(lambda.series2=round(lambda.series1))
    #(lambda.series=0)
    lambda.series = lambda.series1
    # Something wrong with original box-cox lambda value?
    # I couldn't get the predictions to work
    
    # series.fast = series %>% model(mod = ARIMA(box_cox(Value,lambda.series)))
    # series.fast %>% report()
    # series.fast %>% forecast()
    # 
    # # series.exhaust = series %>% model(mod = ARIMA(box_cox(Value,lambda.series),stepwise=F))
    # # series.exhaust %>% report()
    # # 
    # # series.slow = series %>% model(mod = ARIMA(box_cox(Value,lambda.series),stepwise=F,approximation=F))
    # # series.slow %>% report()
    # #save(sf.buda,file = "data/buda3.RData")
    # 
    # # the other boxcox lambda doesn't work with ETS either
    # # series.ets = series %>% model(mod = ETS(box_cox(Value,lambda.series1)))
    # # series.ets %>% report()
    # # series.ets %>% forecast()
    # 
    # # I believe you're not necessary supposed to transform for ETS (correct!)
    # # see forecast combinations article
    # # series.ets = series %>% model(mod = ETS(box_cox(Value,lambda.series)))
    # # series.ets %>% report()
    # # series.ets %>% forecast()
    # 
    # series.ets2 = series %>% model(mod = ETS(Value))
    # series.ets2 %>% report()
    # series.ets2 %>% forecast()
    # 
    # arima.model = series.fast
    # plot(as.numeric(series$Value),type='o')
    # lines(as.numeric(fitted(arima.model)$.fitted),type='l',col='red')
    # lines(as.numeric(fitted(series.ets)$.fitted),type='l',col='red')
    # lines(as.numeric(fitted(series.ets2)$.fitted),type='l',col='red')
    # 
    # # ===================================
    # # SEACF
    # # ===================================
    # z = ts(series$Value,freq=freq)
    # ddz = diff(z) #diff(diff(z),s)
    # #TSA::eacf(ddz)#,ar.max=15, ma.max=15)
    # # Note: x on MA11-13 and AR11-13 confirms s=12
    
    # ==============================
    # 5a. Training and test data
    # ==============================
    # Filter the year of interest
    #cutoff = "2013-01-01"
    #series.training <- series %>% filter(date(dates)<cutoff)
    #series.test <- series %>% filter(date(dates)>=cutoff)
    series.training = series[1:(length(series$Value)-testperiod),]
    series.test = series[(length(series$Value)-testperiod+1):length(series$Value),]
    
    # ==============================
    # 5b. Accuracy
    # ==============================
    
    # Because both methods have exactly the same number of
    # parameters to estimate, we can compare the training RMSE
    # from both models.
    
    
    # It's not a big deal for snaive, box_cox transformations don't
    # allow for trend - you need differencing or a polynomial
    # term for that
    
    # set up for STL model
    STLF <- decomposition_model(
      STL(box_cox(Value,lambda.series) ~ season(window = Inf)),
      ETS(season_adjust ~ season("N"))
    )
    # It should always be season("N") because we use ETS
    # to model the series with seasonality removed ('adjusted')
    # In the example, they do adjsut for heteroskediacitiy
    # so STLF is probs better
    STLF2 <- decomposition_model(
      STL(Value ~ season(window = Inf)),
      ETS(season_adjust ~ season("N"))
    )
    
    STLF3 <- decomposition_model(
      STL(box_cox(Value,lambda.series) ~ season(window = Inf)),
      ETS(season_adjust ~ season("N")), SNAIVE(season_year)
    )
    
    if (seasonal==T) {
      series_fit <- series.training %>%
        model(
          arima = ARIMA(box_cox(Value,lambda.series)),
          stlf = STLF,
          stlf2 = STLF2,
          stlf3 = STLF3,
          ## stlf4 = STLF4,
          ## stlf5 = STLF5,
          ## stlf6 = STLF6,
          ## stlf7 = STLF7,
          ## stlf8 = STLF8,
          ## stlf9 = STLF9,
          ## stlf10 = STLF10,
          ## stlf11 = STLF11,
          ## stlf12 = STLF12,
          ## arima1 and arima 2 provide identical results
          ##arima1 = ARIMA(box_cox(Value,lambda.series) ~ pdq(0,1,2) + PDQ(0,0,1)),
          ##arima2 = ARIMA(box_cox(Value,lambda.series) ~ 0 + pdq(0,1,2) + PDQ(0,0,1)),
          ets = ETS(Value),
          snaive = SNAIVE(Value),
          #snaive2 = SNAIVE(box_cox(Value,lambda.series)),
          ## 3 and 4 don't produce point estimates
          ##snaive3 = SNAIVE(box_cox(Value,lambda.series1)),
          ##snaive4 = SNAIVE(box_cox(Value,lambda.series2)),
          ## if more than one seasonal period: snaive %>% model(SNAIVE(Value ~ lag("something")))
          #Drift = RW(Value ~ drift()),
          ## Drift and Drift2 are identical
          ##Drift2 = NAIVE(Value ~ drift()),
          #mean = MEAN(Value),
          #naive = NAIVE(Value)
        ) %>%
        mutate(arimaets = (arima+ets)/2)
    } else {
      series_fit <- series.training %>%
        model(
          arima = ARIMA(box_cox(Value,lambda.series)),
          stlf = STLF,
          stlf2 = STLF2,
          stlf3 = STLF3,
          ## stlf4 = STLF4,
          ## stlf5 = STLF5,
          ## stlf6 = STLF6,
          ## stlf7 = STLF7,
          ## stlf8 = STLF8,
          ## stlf9 = STLF9,
          ## stlf10 = STLF10,
          ## stlf11 = STLF11,
          ## stlf12 = STLF12,
          ## arima1 and arima 2 provide identical results
          ##arima1 = ARIMA(box_cox(Value,lambda.series) ~ pdq(0,1,2) + PDQ(0,0,1)),
          ##arima2 = ARIMA(box_cox(Value,lambda.series) ~ 0 + pdq(0,1,2) + PDQ(0,0,1)),
          ets = ETS(Value),
          #snaive = SNAIVE(Value),
          #snaive2 = SNAIVE(box_cox(Value,lambda.series)),
          ## 3 and 4 don't produce point estimates
          ##snaive3 = SNAIVE(box_cox(Value,lambda.series1)),
          ##snaive4 = SNAIVE(box_cox(Value,lambda.series2)),
          ## if more than one seasonal period: snaive %>% model(SNAIVE(Value ~ lag("something")))
          #Drift = RW(Value ~ drift()),
          ## Drift and Drift2 are identical
          ##Drift2 = NAIVE(Value ~ drift()),
          #mean = MEAN(Value),
          naive = NAIVE(Value)
        ) %>%
        mutate(arimaets = (arima+ets)/2)  
    }
    
    # use 2004 data to forecast 2006
    series_fc <- series_fit %>%
      forecast(series.test) # just that one year
    
    
    # Accuracy measures:
    (a1 = series_fc %>% accuracy(series, measures =  point_accuracy_measures, level=95) %>% select(.model,.type,RMSE,MAE,MAPE,MASE) %>% arrange(RMSE))
    (a2 = series_fc %>% accuracy(series, measures = interval_accuracy_measures, level=95) %>% arrange(winkler))
    (a3 = series_fc %>% accuracy(series, measures =  distribution_accuracy_measures, level=95) %>% arrange(CRPS))
    
    models = a1$.model
    score = numeric(length(models))
    
    weight1 = input$weight1
    weight2 = input$weight2
    weight3 = input$weight3
    weights = c(weight1,weight2,weight3)
    for(i in 1:nrow(a1)){
      existingscore = score[models==a1$.model[i]]
      score[models==a1$.model[i]]=existingscore+weights[1]*i
      existingscore = score[models==a2$.model[i]]
      score[models==a2$.model[i]]=existingscore+weights[2]*i
      existingscore = score[models==a3$.model[i]]
      score[models==a3$.model[i]]=existingscore+weights[3]*i
    }
    
    (chosen = models[which(score==min(score))])
    
    if (chosen=="arima") {
      series.model = series.training %>% model(ARIMA(box_cox(Value,lambda.series)))
    } else if (chosen=="stlf") {
      series.model = series.training %>% model(STLF)
    } else if (chosen=="stlf2") {
      series.model = series.training %>% model(STLF2)
    } else if (chosen=="stlf3") {
      series.model = series.training %>% model(STLF3)
    } else if (chosen=="ets") {
      series.model = series.training %>% model(ETS(Value))
    } else if (chosen=="naive") {
      series.model = series.training %>% model(NAIVE(Value))
    } else if (chosen=="snaive") {
      series.model = series.training %>% model(SNAIVE(Value))
    }
    
    # ===================================
    # 4cii. The Ljung-Box test
    # ===================================
    test=testperiod
    timeframe = nrow(series.training)-test; threshold = timeframe/5
    if (seasonal) {lag.series = 2*freq} else {lag.series = 10}
    if (lag.series>threshold) {lag.series = round(threshold)} # can also try floor(threshold)
    
    if (chosen=="arima") {
      dof1 = series.model %>% coef() %>% nrow()
    } else if (chosen=="stlf") {
      dof1 = 0
    } else if (chosen=="stlf2") {
      dof1 = 0
    } else if (chosen=="stlf3") {
      dof1 = 0
    } else if (chosen=="ets") {
      dof1 = series.model %>% coef() %>% nrow()
    } else if (chosen=="naive") {
      dof1 = 0
    } else if (chosen=="snaive") {
      dof1 = 0
    }
    
    
    (ljungbox = augment(series.model) %>% features(.innov, ljung_box, lag=lag.series, dof=dof1))
    
    words = ""
    if (chosen=="arima") {
      words = paste0("ARIMA: Box-Cox adjustment factor is ",round(lambda.series,2),".")
    }
    
    bootstraps = input$bootstraps
    
    #h = freq?
    fc2 <- series.model %>% forecast(h = testperiod, bootstrap = TRUE, times=bootstraps, point_forecast = list(.mean = mean))
    fc2 %>% autoplot(slice(series.training, (n()-(plotperiods*freq)):n()), level=95) +
      ggtitle(paste0("95%  bootstrapped prediction intervals under ",chosen," model."))  +
      xlab(paste0("Ljung-Box p-value: ",ljungbox$lb_pvalue)) + ylab(words)
    
  })
  
  output$distPlot2 <- renderPlot({
    
    theseries =  filedefault()
    theseries = ts(theseries)
    
    thefreq=input$freq
    freq = 12
    if (thefreq=="day") {
      freq=0
    } else if (thefreq=="week") {
      freq=0
    } else if (thefreq=="quarter") {
      freq=4
    } else if (thefreq=="year") {
      freq=1
    }
    startdate = as.Date(input$startdate,c("%d/%m/%Y"))
    seasonal = input$seasonal
    adjust = input$outliers1
    testperiod = input$testperiod
    plotperiods = input$plotperiods
    
    
    # In my bayes project I just used as.Date
    #startdate2 = as.POSIXct(input$startdate,tz = "",c("%d/%m/%Y"))
    # POSIXlt is a 'list type' with components you can access as you do
    # POSIXct is a 'compact type' that is essentially just a number
    
    class(startdate)
    #orig.series = (us_employment %>% filter(Title == "Leisure and Hospitality", year(Month) > 2000) %>% mutate(Employed = Employed/1000) %>% select(Month, Employed))
    # orig.series = PBS %>% filter(ATC2 == "H02") %>% summarise(Cost = sum(Cost)/1e6)
    # theseries = as.numeric(orig.series$Cost)
    # write.table(t(theseries),sep=",",row.names=FALSE,file="theseries2.csv")
    # theseries = read.csv("theseries.csv",header=F)[,1]
    # theseries[180]=100
    #theseries = c(0.429795,0.400906,0.432159,0.492543,0.502369,0.602652,0.660119,0.33622,0.351348,0.379808,0.361801,0.410534,0.48338867,0.47546342,0.53476104,0.56860613,0.59522329,0.77125778,0.7515028,0.38755434,0.42728322,0.41389018,0.42885882,0.47012642,0.50920969,0.558443,0.60151406,0.6329471,0.69960539,0.96308051,0.81932534,0.4376698,0.50612127,0.47049117,0.51069626,0.54051379,0.55811892,0.67285206,0.68589738,0.68969198,0.74130358,0.81330763,0.80311257,0.47525824,0.5525723,0.52710782,0.56124982,0.58897764,0.62313362,0.74083723,0.72537176,0.81580302,0.81400947,0.92665305,0.93727594,0.52876165,0.55933994,0.57787166,0.61492741,0.59418877,0.70775844,0.71950195,0.74432369,0.80485511,0.78854235,0.9710894,0.84683354,0.46382252,0.48527317,0.5280586,0.56233647,0.5885704,0.66948036,0.67799365,0.76299549,0.79972374,0.77052192,0.99438934,0.80054443,0.49055721,0.52440799,0.53664948,0.55209054,0.60336564,0.68124538,0.67807535,0.79489265,0.7846239,0.8130087,0.9777323,0.89308148,0.51269597,0.65299589,0.5739764,0.63923842,0.70387188,0.77064824,0.84618588,0.89272889,0.89789988,0.94728069,1.05070727,0.96965567,0.57329151,0.61850684,0.61899573,0.66520922,0.72652015,0.85586494,0.86598429,0.82524883,0.95542102,0.93859596,1.01302442,1.04380535,0.51064725,0.67256901,0.64847006,0.70411469,0.69943075,0.85192587,0.9077052,0.86744447,1.02429281,1.10959022,1.01231323,1.14586761,0.57558438,0.64116459,0.67986207,0.7679384,0.75209591,0.91806359,0.92436753,1.01319767,1.02697609,1.00679597,1.10277568,1.07814487,0.57829619,0.64333332,0.66336735,0.750516,0.80074564,0.91636103,0.91688682,1.08465893,1.15064822,1.05083821,1.22323454,1.13012521,0.66798867,0.74901428,0.73998602,0.79512863,0.85680282,1.00159317,0.99486433,1.134432,1.181011,1.216037,1.257238,1.17069,0.597639,0.65259,0.670505,0.695248,0.842263,0.874336,1.006497,1.094736,1.027043,1.149232,1.160712,1.230691,0.587135,0.706959,0.639641,0.807405,0.79797,0.884312,1.049648,0.995709,1.168253,1.108038,1.120053,1.223319,0.597753,0.704398,0.56176,0.745258,0.837934,0.954144,1.07821949,1.11098161,1.10997914,1.1635343,1.176589,1.219941,0.761822,0.649435,0.827887,0.816255,0.762137);theseries[52] = 3
    #theseries = ts(theseries)
    #seq(as.Date("1990-01-01"), length.out=10, by="1 day")
    #Time = seq(startdate, length.out=length(theseries), by="1 month")
    Time = seq.Date(startdate,length.out=length(theseries),by=thefreq)
    #"day", "week", "month", "quarter" or "year"
    #?seq
    #?seq.Date
    
    #Time = as.Date(Time, "%Y-%m-%d")
    class(theseries)
    #yearmonth(startdate)
    #timeseries = ts(theseries, start = decimal_date(startdate), frequency = freq)
    #(as.numeric(time(timeseries)))
    
    length(theseries)
    length(Time)
    cbind(theseries,Time)
    
    #series = as_tsibble(ts(theseries, start = decimal_date(startdate), frequency = freq))
    #theseries %>% index_by(Time=yearmonth(Time))
    #theseries %>% as_tsibble(index = yearmonth(Time))
    #theseries %>% as_tsibble %>% index_by(Time=yearmonth(Time)) %>% as_tsibble(index = Time) %>% select(Time,value)
    series = theseries %>% as_tsibble %>% index_by(Time=yearmonth(Time)) %>% summarise(value=sum(value))
    #series = theseries %>% as_tsibble(index = decimal_date(Time))
    series = series %>% mutate(Value=value) %>% select(Time,Value)
    #series = series %>% mutate(Time = yearmonth(as.character(index))) %>% as_tsibble(index = Time) %>% select(Time,Value)
    #series = series %>% index_by(Time = yearmonth(index)) %>% as_tsibble(index = Time) %>% select(Time,Value)
    #series = series %>% mutate(Time = yearmonth(index)) %>% as_tsibble(index = Time) %>% select(Time,Value)
    
    #For a tbl_ts of regular interval, a choice of index representation has to be made. For example, a monthly data should correspond to time index created by yearmonth or zoo::yearmon, instead of Date or POSIXct.
    
    series
    series %>% autoplot()
    
    series.full=series
    
    # check for outliers1
    #a %>% fabletools::model(STL(Cost)) %>% components() %>% filter(remainder < quantile(remainder, 0.25) - 4*IQR(remainder) | remainder > quantile(remainder, 0.75) + 4*IQR(remainder))
    #series_decomp <- series.full %>% fabletools::model(STL(Value)) %>% components()
    #series_decomp %>% filter(remainder < quantile(remainder, 0.25) - 3*IQR(remainder) | remainder > quantile(remainder, 0.75) + 3*IQR(remainder))
    
    # series_decomp <- series.full %>%
    #   # Fit a non-seasonal STL decomposition (period=1)
    #   #model(stl = STL(Value ~ season(period=1), robust=TRUE)) %>%
    #   model(STL(Value ~ trend(window=21) + season(window='periodic'),
    #             robust = TRUE)) %>%
    #   components()
    # #Note: STL(trend=21) may not be the default
    # #series_decomp %>% autoplot() # outlier clear
    # 
    # outliers1 <- series_decomp %>%
    #   filter(remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
    #            remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
    #   )
    # outliers1 # outlier is identified
    
    # Most recent: April 2022
    if (adjust==T) {
      if (seasonal==F) {
        series_decomp <- series.full %>%
          # Fit a non-seasonal STL decomposition
          model(
            stl = STL(Value ~ season(period = 1), robust = TRUE)
          ) %>%
          components()
        series_decomp %>% autoplot()
        outliers1 <- series_decomp %>%
          filter(
            remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
              remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
          )
      } else {
        series_decomp <- series.full %>%
          # Fit a non-seasonal STL decomposition
          model(
            stl = STL(Value ~ season(period = freq), robust = TRUE)
          ) %>%
          components()
        series_decomp %>% autoplot()
        outliers1 <- series_decomp %>%
          filter(
            remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
              remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
          )
      }
      
      outliers1
      #outliers1 = outliers1[outliers1$Time!=series.full$Time[length(series.full$Time)],]
      
      series_miss <- series.full %>% anti_join(outliers1) %>% fill_gaps()
      series_fill <- series_miss %>% model(ARIMA(Value)) %>% interpolate(series_miss)
      table1a = series_fill %>% right_join(outliers1 %>% select(-Value))
      series = series_fill
    }
    
    
    # ==============================
    # Methods
    # ==============================
    # adjust for heteroskedasticity
    (lambda.series1 <- series %>% features(Value, guerrero) %>% pull(lambda_guerrero))
    #(lambda.series2=round(lambda.series1))
    #(lambda.series=0)
    lambda.series = lambda.series1
    # Something wrong with original box-cox lambda value?
    # I couldn't get the predictions to work
    
    # series.fast = series %>% model(mod = ARIMA(box_cox(Value,lambda.series)))
    # series.fast %>% report()
    # series.fast %>% forecast()
    # 
    # # series.exhaust = series %>% model(mod = ARIMA(box_cox(Value,lambda.series),stepwise=F))
    # # series.exhaust %>% report()
    # # 
    # # series.slow = series %>% model(mod = ARIMA(box_cox(Value,lambda.series),stepwise=F,approximation=F))
    # # series.slow %>% report()
    # #save(sf.buda,file = "data/buda3.RData")
    # 
    # # the other boxcox lambda doesn't work with ETS either
    # # series.ets = series %>% model(mod = ETS(box_cox(Value,lambda.series1)))
    # # series.ets %>% report()
    # # series.ets %>% forecast()
    # 
    # # I believe you're not necessary supposed to transform for ETS (correct!)
    # # see forecast combinations article
    # # series.ets = series %>% model(mod = ETS(box_cox(Value,lambda.series)))
    # # series.ets %>% report()
    # # series.ets %>% forecast()
    # 
    # series.ets2 = series %>% model(mod = ETS(Value))
    # series.ets2 %>% report()
    # series.ets2 %>% forecast()
    # 
    # arima.model = series.fast
    # plot(as.numeric(series$Value),type='o')
    # lines(as.numeric(fitted(arima.model)$.fitted),type='l',col='red')
    # lines(as.numeric(fitted(series.ets)$.fitted),type='l',col='red')
    # lines(as.numeric(fitted(series.ets2)$.fitted),type='l',col='red')
    # 
    # # ===================================
    # # SEACF
    # # ===================================
    # z = ts(series$Value,freq=freq)
    # ddz = diff(z) #diff(diff(z),s)
    # #TSA::eacf(ddz)#,ar.max=15, ma.max=15)
    # # Note: x on MA11-13 and AR11-13 confirms s=12
    
    # ==============================
    # 5a. Training and test data
    # ==============================
    # Filter the year of interest
    #cutoff = "2013-01-01"
    #series.training <- series %>% filter(date(dates)<cutoff)
    #series.test <- series %>% filter(date(dates)>=cutoff)
    series.training = series[1:(length(series$Value)-testperiod),]
    series.test = series[(length(series$Value)-testperiod+1):length(series$Value),]
    
    # ==============================
    # 5b. Accuracy
    # ==============================
    
    # Because both methods have exactly the same number of
    # parameters to estimate, we can compare the training RMSE
    # from both models.
    
    
    # It's not a big deal for snaive, box_cox transformations don't
    # allow for trend - you need differencing or a polynomial
    # term for that
    
    # set up for STL model
    STLF <- decomposition_model(
      STL(box_cox(Value,lambda.series) ~ season(window = Inf)),
      ETS(season_adjust ~ season("N"))
    )
    # It should always be season("N") because we use ETS
    # to model the series with seasonality removed ('adjusted')
    # In the example, they do adjsut for heteroskediacitiy
    # so STLF is probs better
    STLF2 <- decomposition_model(
      STL(Value ~ season(window = Inf)),
      ETS(season_adjust ~ season("N"))
    )
    
    STLF3 <- decomposition_model(
      STL(box_cox(Value,lambda.series) ~ season(window = Inf)),
      ETS(season_adjust ~ season("N")), SNAIVE(season_year)
    )
    
    if (seasonal==T) {
      series_fit <- series.training %>%
        model(
          arima = ARIMA(box_cox(Value,lambda.series)),
          stlf = STLF,
          stlf2 = STLF2,
          stlf3 = STLF3,
          ## stlf4 = STLF4,
          ## stlf5 = STLF5,
          ## stlf6 = STLF6,
          ## stlf7 = STLF7,
          ## stlf8 = STLF8,
          ## stlf9 = STLF9,
          ## stlf10 = STLF10,
          ## stlf11 = STLF11,
          ## stlf12 = STLF12,
          ## arima1 and arima 2 provide identical results
          ##arima1 = ARIMA(box_cox(Value,lambda.series) ~ pdq(0,1,2) + PDQ(0,0,1)),
          ##arima2 = ARIMA(box_cox(Value,lambda.series) ~ 0 + pdq(0,1,2) + PDQ(0,0,1)),
          ets = ETS(Value),
          snaive = SNAIVE(Value),
          #snaive2 = SNAIVE(box_cox(Value,lambda.series)),
          ## 3 and 4 don't produce point estimates
          ##snaive3 = SNAIVE(box_cox(Value,lambda.series1)),
          ##snaive4 = SNAIVE(box_cox(Value,lambda.series2)),
          ## if more than one seasonal period: snaive %>% model(SNAIVE(Value ~ lag("something")))
          #Drift = RW(Value ~ drift()),
          ## Drift and Drift2 are identical
          ##Drift2 = NAIVE(Value ~ drift()),
          #mean = MEAN(Value),
          #naive = NAIVE(Value)
        ) %>%
        mutate(arimaets = (arima+ets)/2)
    } else {
      series_fit <- series.training %>%
        model(
          arima = ARIMA(box_cox(Value,lambda.series)),
          stlf = STLF,
          stlf2 = STLF2,
          stlf3 = STLF3,
          ## stlf4 = STLF4,
          ## stlf5 = STLF5,
          ## stlf6 = STLF6,
          ## stlf7 = STLF7,
          ## stlf8 = STLF8,
          ## stlf9 = STLF9,
          ## stlf10 = STLF10,
          ## stlf11 = STLF11,
          ## stlf12 = STLF12,
          ## arima1 and arima 2 provide identical results
          ##arima1 = ARIMA(box_cox(Value,lambda.series) ~ pdq(0,1,2) + PDQ(0,0,1)),
          ##arima2 = ARIMA(box_cox(Value,lambda.series) ~ 0 + pdq(0,1,2) + PDQ(0,0,1)),
          ets = ETS(Value),
          #snaive = SNAIVE(Value),
          #snaive2 = SNAIVE(box_cox(Value,lambda.series)),
          ## 3 and 4 don't produce point estimates
          ##snaive3 = SNAIVE(box_cox(Value,lambda.series1)),
          ##snaive4 = SNAIVE(box_cox(Value,lambda.series2)),
          ## if more than one seasonal period: snaive %>% model(SNAIVE(Value ~ lag("something")))
          #Drift = RW(Value ~ drift()),
          ## Drift and Drift2 are identical
          ##Drift2 = NAIVE(Value ~ drift()),
          #mean = MEAN(Value),
          naive = NAIVE(Value)
        ) %>%
        mutate(arimaets = (arima+ets)/2)  
    }
    
    # use 2004 data to forecast 2006
    series_fc <- series_fit %>%
      forecast(series.test) # just that one year
    
    
    # Accuracy measures:
    (a1 = series_fc %>% accuracy(series, measures =  point_accuracy_measures, level=95) %>% select(.model,.type,RMSE,MAE,MAPE,MASE) %>% arrange(RMSE))
    (a2 = series_fc %>% accuracy(series, measures = interval_accuracy_measures, level=95) %>% arrange(winkler))
    (a3 = series_fc %>% accuracy(series, measures =  distribution_accuracy_measures, level=95) %>% arrange(CRPS))
    
    models = a1$.model
    score = numeric(length(models))
    
    weight1 = input$weight1
    weight2 = input$weight2
    weight3 = input$weight3
    weights = c(weight1,weight2,weight3)
    for(i in 1:nrow(a1)){
      existingscore = score[models==a1$.model[i]]
      score[models==a1$.model[i]]=existingscore+weights[1]*i
      existingscore = score[models==a2$.model[i]]
      score[models==a2$.model[i]]=existingscore+weights[2]*i
      existingscore = score[models==a3$.model[i]]
      score[models==a3$.model[i]]=existingscore+weights[3]*i
    }
    
    (chosen = models[which(score==min(score))])
    
    if (chosen=="arima") {
      series.model = series.training %>% model(ARIMA(box_cox(Value,lambda.series)))
    } else if (chosen=="stlf") {
      series.model = series.training %>% model(STLF)
    } else if (chosen=="stlf2") {
      series.model = series.training %>% model(STLF2)
    } else if (chosen=="stlf3") {
      series.model = series.training %>% model(STLF3)
    } else if (chosen=="ets") {
      series.model = series.training %>% model(ETS(Value))
    } else if (chosen=="naive") {
      series.model = series.training %>% model(NAIVE(Value))
    } else if (chosen=="snaive") {
      series.model = series.training %>% model(SNAIVE(Value))
    }
    
    series.model %>% gg_tsresiduals()
    
  })
}

shinyApp(ui = ui, server = server)
