library(shiny)
library(tidyquant)
library(dplyr)
library(ggplot2)
library(TTR)
library(gridExtra)

# 1b. LENGTH-SAFE WRAPPERS FOR TTR ROLLING FUNCTIONS ----------------------
# Return missing values when a symbol has too little history for an indicator.
safe_SMA <- function(x, n) if (length(x) >= n) TTR::SMA(x, n) else rep(NA_real_, length(x))
safe_RSI <- function(x, n) if (length(x) >  n) TTR::RSI(x, n) else rep(NA_real_, length(x))
safe_MACD <- function(x, ...) {
  if (length(x) >= 35) {
    out <- tryCatch(TTR::MACD(x, ...), error = function(e) NULL)
    if (!is.null(out)) return(as.data.frame(out))
  }
  data.frame(macd = rep(NA_real_, length(x)), signal = rep(NA_real_, length(x)))
}

# 2. DEFINING THE ALGORITHMS (Functions) ----------------------------------

# Function: ZigZag + K-Means + Weighted Merge S/R Algorithm
get_best_levels <- function(data, change_pct = 5, k_calc = 8, k_show = 4, merge_threshold = 0.085) {

  # A. Detect ZigZag Turns (Using High/Low)
  hl_matrix <- data %>% select(high, low) %>% as.matrix()

  # Fail-safe for insufficient data
  if(nrow(hl_matrix) < 20) return(data.frame(Level = numeric(0), Strength = numeric(0)))

  zz <- tryCatch({
    ZigZag(hl_matrix, change = change_pct, percent = TRUE)
  }, error = function(e) return(NULL))

  if(is.null(zz)) return(data.frame(Level = numeric(0), Strength = numeric(0)))

  zz_diff <- diff(zz)
  turn_points <- which(diff(sign(zz_diff)) != 0) + 1
  raw_levels <- zz[turn_points]

  # Safety Check: No turns found
  if(length(raw_levels) == 0) return(data.frame(Level = numeric(0), Strength = numeric(0)))

  # B. Cluster (K-Means)
  if(length(raw_levels) >= k_calc) {
    set.seed(123)
    km_result <- tryCatch({
      kmeans(raw_levels, centers = k_calc)
    }, error = function(e) NULL)

    if(is.null(km_result)) {
      result_df <- data.frame(Level = raw_levels, Strength = rep(1, length(raw_levels)))
    } else {
      result_df <- data.frame(Level = as.numeric(km_result$centers), Strength = km_result$size)
    }
  } else {
    result_df <- data.frame(Level = raw_levels, Strength = rep(1, length(raw_levels)))
  }

  # C. Filter Top N
  if(nrow(result_df) > 0) {
    result_df <- result_df %>% arrange(desc(Strength)) %>% slice_head(n = k_show) %>% arrange(Level)
  }

  # D. Weighted Merge Loop
  repeat {
    if (nrow(result_df) < 2) break
    levels <- result_df$Level
    diffs <- diff(levels)
    means <- (levels[1:(length(levels)-1)] + levels[2:length(levels)]) / 2
    pct_diffs <- diffs / means

    min_idx <- which.min(pct_diffs)
    min_val <- pct_diffs[min_idx]

    if (min_val > merge_threshold) break

    row1 <- result_df[min_idx, ]
    row2 <- result_df[min_idx+1, ]

    new_strength <- row1$Strength + row2$Strength
    new_level <- (row1$Level * row1$Strength + row2$Level * row2$Strength) / new_strength

    new_row <- data.frame(Level = new_level, Strength = new_strength)
    result_df <- result_df[-c(min_idx, min_idx+1), ]
    result_df <- rbind(result_df, new_row) %>% arrange(Level)
  }

  return(result_df)
}

# Input must be ordered oldest to newest, with one row per trading day.
detect_pullbacks <- function(prices) {
  rsi <- safe_RSI(prices$close, 14)
  sma <- safe_SMA(prices$close, 10)

  confirmed <- rep(FALSE, nrow(prices))
  signal_low <- rep(NA_real_, nrow(prices))
  state_at_close <- integer(nrow(prices))

  # State 0 waits for momentum, 1 waits for a pullback, and 2 tracks the low.
  state <- 0L
  pullback_low <- NA_real_
  for (i in seq_len(nrow(prices))) {
    if (!is.na(rsi[i]) && !is.na(sma[i])) {
      if (state == 0L && rsi[i] > 70) {
        state <- 1L
      } else if (state == 1L && rsi[i] < 50) {
        state <- 2L
        pullback_low <- prices$low[i]
      } else if (state == 2L) {
        pullback_low <- min(pullback_low, prices$low[i])
      }

      # A pullback can confirm on the same bar that RSI falls below 50.
      if (state == 2L && prices$close[i] > sma[i]) {
        confirmed[i] <- TRUE
        signal_low[i] <- pullback_low
        state <- 0L
      }
    }
    state_at_close[i] <- state
  }
  data.frame(rsi_14 = rsi, sma_10 = sma, buy_signal = confirmed,
             signal_level = signal_low, state = state_at_close)
}

# 3. UI DEFINITION --------------------------------------------------------
ui <- fluidPage(
  theme = bslib::bs_theme(bootswatch = "darkly"), # Use a dark theme for financial look

  titlePanel("RSI Pullback Explorer"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      textInput("ticker", "Ticker Symbol", value = "NBIS", placeholder = "e.g. NBIS, HIMS"),

      numericInput("days", "Visual History (Days)", value = 365, min = 30, max = 2000),

      dateInput("end_date", "Chart End Date", value = Sys.Date(), max = Sys.Date()),

      helpText("Enter a Yahoo Finance symbol and select Analyze Ticker."),

      hr(),

      h4("Algorithm Settings"),
      sliderInput("merge_thresh", "Merge Threshold (%)", min = 1, max = 15, value = 8.5, step = 0.5),

      hr(),

      # New Radio Button for Extra MA
      radioButtons("extra_ma", "Extra Moving Average",
                   choices = c("None", "25 Day", "30 Day", "33 Day"),
                   selected = "None"),

      actionButton("analyze", "Analyze Ticker", class = "btn-success", width = "100%"),

      hr(),
      h4("Chart legend"),
      tags$ul(
        tags$li("Candles: Heikin Ashi (Smoothed)"),
        tags$li("Purple dashed lines: support and resistance"),
        tags$li("Green triangles: confirmed RSI pullbacks"),
        tags$li("Pale green dotted line: 10-day SMA of the raw close"),
        tags$li("MACD bars: momentum")
      )
    ),

    mainPanel(
      width = 9,
      # Use a tall plot area so the graphs aren't squished
      plotOutput("combinedPlot", height = "1040px")
    )
  )
)

fetch_prices <- function(ticker, from, to = Sys.Date()) {
  tidyquant::tq_get(ticker, get = "stock.prices", from = from, to = to + 1)
}

# 4. SERVER LOGIC ---------------------------------------------------------
server <- function(input, output, session) {

  request <- eventReactive(input$analyze, {
    ticker <- toupper(trimws(sub("^[$]", "", trimws(input$ticker))))
    validate(
      need(nzchar(ticker), "Enter a ticker symbol."),
      need(is.finite(input$days) && input$days >= 30 && input$days <= 2000,
           "Enter a chart window between 30 and 2,000 days."),
      need(length(input$end_date) == 1 && !is.na(input$end_date) &&
             as.Date(input$end_date) <= Sys.Date(), "Choose a chart end date through today.")
    )
    list(ticker = ticker, days = input$days, today = as.Date(input$end_date))
  }, ignoreNULL = FALSE)

  stock_data <- reactive({
    query <- request()
    withProgress(message = "Fetching daily prices...", value = 0.2, {
      raw <- tryCatch(
        fetch_prices(query$ticker, query$today - (query$days + 730), to = query$today),
        error = function(e) NULL
      )
      validate(need(
        !is.null(raw) && nrow(raw) > 0,
        paste("No prices returned for", query$ticker, "— check the symbol and your connection.")
      ))
      raw <- raw %>%
        filter(if_all(c(open, high, low, close), is.finite), !is.na(date),
               date <= query$today) %>%
        arrange(date)
      validate(need(nrow(raw) > 0, "The price history contains no usable rows."))
      raw
    })
  })

  # Reactive Processing
  processed_data <- reactive({
    raw <- stock_data()
    withProgress(message = 'Calculating Indicators...', value = 0.5, {

      # B. Heikin Ashi Transform
      ha_data <- raw %>%
        mutate(ha_close = (open + high + low + close) / 4)

      ha_data$ha_open <- 0
      ha_data$ha_open[1] <- (raw$open[1] + raw$close[1]) / 2

      for (i in seq_len(nrow(ha_data))[-1]) {
        ha_data$ha_open[i] <- (ha_data$ha_open[i-1] + ha_data$ha_close[i-1]) / 2
      }

      ha_data <- ha_data %>%
        mutate(
          ha_high = pmax(high, ha_open, ha_close),
          ha_low  = pmin(low,  ha_open, ha_close)
        ) %>%
        mutate(open = ha_open, high = ha_high, low = ha_low, close = ha_close)

      # C. MACD & Momentum Logic
      macd_data <- safe_MACD(raw$close, nFast = 12, nSlow = 26, nSig = 9, maType = "EMA", percent = TRUE)

      ha_data <- ha_data %>%
        bind_cols(as.data.frame(macd_data)) %>%
        mutate(
          histogram = macd - signal,
          prev_hist = lag(histogram),
          bar_color = case_when(
            histogram >= 0 & histogram >= prev_hist ~ "Bullish_Strong",
            histogram >= 0 & histogram < prev_hist  ~ "Bullish_Weak",
            histogram < 0  & histogram <= prev_hist ~ "Bearish_Strong",
            histogram < 0  & histogram > prev_hist  ~ "Bearish_Weak",
            TRUE ~ "Neutral"
          )
        )

      signals <- detect_pullbacks(raw)
      bind_cols(ha_data, signals, raw_close = raw$close)
    })
  })

  # Reactive S/R Calculation (Unchanged)
  sr_levels_df <- reactive({
    raw <- stock_data()
    withProgress(message = 'Detecting Support/Resistance...', value = 0.8, {
      sr_calc_data <- raw %>% filter(date >= request()$today - 175)

      thresholds <- c(10, 5, 3.5)
      final_levels <- data.frame(Level = numeric(0), Strength = numeric(0))
      merge_val <- input$merge_thresh / 100

      for (pct in thresholds) {
        try_levels <- get_best_levels(sr_calc_data, change_pct = pct, k_calc = 8, k_show = 4, merge_threshold = merge_val)
        if (nrow(try_levels) > 0) {
          final_levels <- try_levels
          break
        }
      }
      return(final_levels)
    })
  })


  # Rendering the Plot
  output$combinedPlot <- renderPlot({

    ha_df <- processed_data()
    sr_df <- sr_levels_df()

    # 1. Pre-calculate Standard MAs (50/200) -- length-safe
    ha_df <- ha_df %>%
      mutate(
        sma_50  = safe_SMA(close, n = 50),
        sma_200 = safe_SMA(close, n = 200)
      )

    # 1.5 Handle Extra Moving Average Logic
    extra_ma_len <- switch(input$extra_ma,
                           "25 Day" = 25,
                           "30 Day" = 30,
                           "33 Day" = 33,
                           "None" = 0)

    if (extra_ma_len > 0) {
      ha_df <- ha_df %>% mutate(sma_extra = safe_SMA(close, n = extra_ma_len))
    }

    # 2. Filter for view & Create Continuous Index
    visual_days <- request()$days
    plot_start_date <- request()$today - visual_days

    visible_data <- ha_df %>%
      filter(date >= plot_start_date) %>%
      mutate(x_idx = row_number())
    validate(need(nrow(visible_data) > 0, "No prices in this window. Try increasing the number of days."))

    # 3. Generate Breaks for X-Axis based on timeframe
    if (visual_days > 450) {
      month_starts <- visible_data %>%
        mutate(ym = format(date, "%Y-%m")) %>%
        group_by(ym) %>%
        slice(1) %>%
        ungroup() %>%
        arrange(date) %>%
        slice(seq.int(1, n(), by = 3))

      idx_breaks <- month_starts$x_idx
      date_labels <- month_starts$date

    } else if (visual_days <= 175) {
      dt_starts <- visible_data %>%
        mutate(ym = format(date, "%Y-%m")) %>%
        group_by(ym) %>%
        slice(1) %>%
        ungroup()

      dt_mids <- visible_data %>%
        mutate(ym = format(date, "%Y-%m"), day = as.numeric(format(date, "%d"))) %>%
        group_by(ym) %>%
        arrange(abs(day - 15)) %>%
        slice(1) %>%
        ungroup()

      combined_breaks <- bind_rows(dt_starts, dt_mids) %>%
        distinct(x_idx, .keep_all = TRUE) %>%
        arrange(x_idx)

      idx_breaks <- combined_breaks$x_idx
      date_labels <- combined_breaks$date

    } else {
      month_starts <- visible_data %>%
        mutate(ym = format(date, "%Y-%m")) %>%
        group_by(ym) %>%
        slice(1) %>%
        ungroup() %>%
        arrange(date)

      if (nrow(month_starts) > 1) {
        idx_breaks <- month_starts$x_idx
        date_labels <- month_starts$date
      } else {
        idx_breaks <- pretty(visible_data$x_idx, n = 8)
        idx_breaks <- idx_breaks[idx_breaks > 0 & idx_breaks <= max(visible_data$x_idx)]
        date_labels <- visible_data$date[idx_breaks]
      }
    }

    # 4. Calculate TRIGGER PRICE for Next Day
    current_state <- tail(ha_df$state, 1)

    if (current_state == 2) {
      target_val <- tail(safe_SMA(ha_df$raw_close, n = 9), 1)
      trigger_msg <- paste("Next close above", scales::dollar(target_val), "confirms")
      trigger_color <- "#00E676"
    } else {
      trigger_msg <- ""
      trigger_color <- "grey"
    }

    # --- PLOT 1: PRICE ---
    p1 <- visible_data %>%
      ggplot(aes(x = x_idx, y = close)) +

      geom_candlestick(aes(open = open, high = high, low = low, close = close),
                       colour_up = "#26a69a", colour_down = "#ef5350",
                       fill_up   = "#26a69a", fill_down   = "#ef5350") +

      geom_line(aes(y = sma_50), color = "white", linewidth = 0.5, na.rm = TRUE) +
      geom_line(aes(y = sma_200), color = "orange", linewidth = 0.8, na.rm = TRUE) +

      # S/R Lines
      geom_hline(data = sr_df, aes(yintercept = Level, alpha = Strength),
                 color = "#d580ff", linetype = "dashed", linewidth = 0.8) +

      geom_text(data = sr_df,
                aes(x = max(visible_data$x_idx), y = Level,
                    label = paste0("$", round(Level, 2), " (x", Strength, ")")),
                color = "#d580ff", size = 5, hjust = 1, vjust = -0.4, fontface = "bold") +

      geom_line(aes(y = sma_10), color = "#b5d9ae", linewidth = 0.75,
                linetype = "dotted", na.rm = TRUE) +

      # Mark the confirmation date at the lowest raw price of the pullback.
      geom_point(data = subset(visible_data, buy_signal),
                 aes(x = x_idx, y = signal_level),
                 shape = 24, size = 4, fill = "#00E676", color = "darkgreen") +

      labs(title = paste(request()$ticker, "daily price"),
           subtitle = "Green triangle: confirmation date at the pullback low",
           y = "Price", x = "") +
      theme_tq() +
      theme(
        axis.text.x = element_blank(),
        plot.background = element_rect(fill = "#222222", color = NA),
        panel.background = element_rect(fill = "#222222", color = NA),
        text = element_text(color = "white", size = 14),
        axis.text = element_text(color = "white", size = 12),
        panel.grid.major = element_line(color = "#444444"),
        panel.grid.minor = element_line(color = "#333333"),
        legend.position = "none",
        plot.margin = margin(b = 2, l = 10, r = 10, t = 10)
      ) +
      scale_y_continuous(labels = scales::dollar) +
      scale_x_continuous(breaks = idx_breaks, labels = NULL, expand = c(0, 0)) +
      coord_cartesian(xlim = c(1, max(visible_data$x_idx)),
                      ylim = range(c(visible_data$low, visible_data$high, visible_data$signal_level), na.rm = TRUE))

    if (extra_ma_len > 0) {
      p1 <- p1 + geom_line(aes(y = sma_extra), color = "#FFFF00", linewidth = 1.2, alpha = 0.8, na.rm = TRUE)
    }

    # --- PLOT 2: MACD ---
    p2 <- visible_data %>%
      ggplot(aes(x = x_idx)) +
      geom_col(aes(y = histogram, fill = bar_color), alpha = 0.9, na.rm = TRUE) +

      geom_line(aes(y = macd, color = "MACD Line"), linewidth = 0.8, na.rm = TRUE) +
      geom_line(aes(y = signal, color = "Signal Line"), linewidth = 0.8, na.rm = TRUE) +

      scale_fill_manual(values = c(
        "Bullish_Strong" = "#26a69a", "Bullish_Weak" = "#80cbc4",
        "Bearish_Strong" = "#ef5350", "Bearish_Weak" = "#e57373",
        "Neutral" = "grey"
      ), guide = "none") +

      scale_color_manual(name = "", values = c("MACD Line" = "#cab8ec", "Signal Line" = "#ffb74d")) +

      labs(y = "MACD (%)", x = "") +
      theme_tq() +
      theme(
        axis.text.x = element_blank(),
        legend.position = "top",
        plot.margin = margin(t = 2, l = 10, r = 10, b = 2),
        plot.background = element_rect(fill = "#222222", color = NA),
        panel.background = element_rect(fill = "#222222", color = NA),
        text = element_text(color = "white", size = 14),
        axis.text = element_text(color = "white", size = 12),
        panel.grid.major = element_line(color = "#444444"),
        panel.grid.minor = element_line(color = "#333333"),
        legend.background = element_rect(fill = "#222222"),
        legend.key = element_rect(fill = "#222222"),
        legend.text = element_text(color = "white", size = 12)
      ) +
      scale_x_continuous(breaks = idx_breaks, labels = NULL, expand = c(0, 0)) +
      coord_cartesian(xlim = c(1, max(visible_data$x_idx)))

    # --- PLOT 3: RSI ---
    p3 <- visible_data %>%
      ggplot(aes(x = x_idx, y = rsi_14)) +

      # Green Trap Zone (0-50)
      annotate("rect", xmin = 1, xmax = max(visible_data$x_idx),
               ymin = 0, ymax = 50, alpha = 0.1, fill = "green") +

      geom_hline(yintercept = 70, color = "#ef5350", linetype = "dotted") +
      geom_hline(yintercept = 50, color = "white", linetype = "dashed") +

      geom_line(color = "#d580ff", linewidth = 0.8, na.rm = TRUE) +

      # NEXT DAY TRIGGER LABEL
      annotate("text", x = max(visible_data$x_idx), y = 5,
               label = trigger_msg, color = trigger_color,
               size = 5, hjust = 1, fontface = "bold") +

      labs(y = "RSI (14)", x = "Date") +
      theme_tq() +
      theme(
        plot.margin = margin(t = 2, l = 10, r = 10, b = 10),
        plot.background = element_rect(fill = "#222222", color = NA),
        panel.background = element_rect(fill = "#222222", color = NA),
        text = element_text(color = "white", size = 14),
        axis.text = element_text(color = "white", size = 12),
        panel.grid.major = element_line(color = "#444444"),
        panel.grid.minor = element_line(color = "#333333")
      ) +
      scale_x_continuous(breaks = idx_breaks, labels = format(date_labels, "%b %d"),
                         expand = c(0, 0), guide = guide_axis(check.overlap = TRUE)) +
      coord_cartesian(xlim = c(1, max(visible_data$x_idx)), ylim = c(0, 100))

    # Arrange 3 Plots vertically
    panels <- lapply(list(p1, p2, p3), ggplotGrob)
    widths <- do.call(grid::unit.pmax, lapply(panels, function(panel) panel$widths))
    for (i in seq_along(panels)) {
      panels[[i]]$widths <- widths
    }
    grid.arrange(grobs = panels, ncol = 1, heights = c(3.5, 1.2, 1.1),
                 padding = grid::unit(0, "pt"))

  })
}

# 5. RUN APP --------------------------------------------------------------
shinyApp(ui = ui, server = server)
