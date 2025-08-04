library(shiny)
library(plotly)
library(DT)
library(quantmod)
library(TTR)
library(dplyr)
library(tidyr)
library(lubridate)

# 定义指数代码映射表
index_map <- list(
  "技术指标分析" = "000001.SS"
)

# 创建安全的英文ID映射
index_id_map <- list(
  "技术指标分析" = "shanghai"
)

# 创建标签页UI的函数
create_tab_ui <- function(index_name) {
  id <- index_id_map[[index_name]]

  # 修改标题
  title_text <- if (index_name == "技术指标分析") {
    "技术指标分析系统"
  } else {
    paste0(index_name, "监控系统")
  }

  fluidPage(
    titlePanel(title_text),
    sidebarLayout(
      sidebarPanel(
        textInput(paste0("symbol_", id), "股票/指数代码:",
          value = index_map[[index_name]], placeholder = "例如: 000001.SS"
        ),
        dateRangeInput(paste0("dateRange_", id),
          "选择日期范围:",
          start = Sys.Date() - 365,
          end = Sys.Date()
        ),
        h4("主图指标（可多选）"),
        checkboxGroupInput(paste0("overlay_indicators_", id),
          label = NULL,
          choices = c("SMA", "EMA", "BBands"),
          selected = NULL
        ),
        # 主图指标参数设置
        conditionalPanel(
          condition = paste0("input.overlay_indicators_", id, " && input.overlay_indicators_", id, ".indexOf('SMA') > -1"),
          numericInput(paste0("sma_period_", id), "SMA周期:", value = 20, min = 5, max = 200)
        ),
        conditionalPanel(
          condition = paste0("input.overlay_indicators_", id, " && input.overlay_indicators_", id, ".indexOf('EMA') > -1"),
          numericInput(paste0("ema_period_", id), "EMA周期:", value = 20, min = 5, max = 200)
        ),
        conditionalPanel(
          condition = paste0("input.overlay_indicators_", id, " && input.overlay_indicators_", id, ".indexOf('BBands') > -1"),
          numericInput(paste0("bb_n_", id), "周期数:", value = 20, min = 5, max = 100),
          numericInput(paste0("bb_sd_", id), "标准差倍数:", value = 2, min = 1, max = 3, step = 0.1)
        ),
        br(),
        # 增加四个副图指标选择
        h4("副图指标 1"),
        selectInput(paste0("subchart_indicator1_", id), "选择技术指标:",
          choices = c("无", "MACD", "KDJ", "ADX", "RSI", "OBV", "ROC"),
          selected = "无"
        ),
        # 技术指标参数设置
        conditionalPanel(
          condition = paste0("input.subchart_indicator1_", id, " == 'MACD'"),
          numericInput(paste0("macd_fast1_", id), "快线周期:", value = 12, min = 5, max = 50),
          numericInput(paste0("macd_slow1_", id), "慢线周期:", value = 26, min = 10, max = 100),
          numericInput(paste0("macd_signal1_", id), "信号线周期:", value = 9, min = 3, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator1_", id, " == 'KDJ'"),
          numericInput(paste0("kdj_n1_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator1_", id, " == 'ADX'"),
          numericInput(paste0("adx_n1_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator1_", id, " == 'RSI'"),
          numericInput(paste0("rsi_n1_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator1_", id, " == 'ROC'"),
          numericInput(paste0("roc_n1_", id), "周期数:", value = 12, min = 5, max = 30)
        ),
        h4("副图指标 2"),
        selectInput(paste0("subchart_indicator2_", id), "选择技术指标:",
          choices = c("无", "MACD", "KDJ", "ADX", "RSI", "OBV", "ROC"),
          selected = "无"
        ),
        # 技术指标参数设置
        conditionalPanel(
          condition = paste0("input.subchart_indicator2_", id, " == 'MACD'"),
          numericInput(paste0("macd_fast2_", id), "快线周期:", value = 12, min = 5, max = 50),
          numericInput(paste0("macd_slow2_", id), "慢线周期:", value = 26, min = 10, max = 100),
          numericInput(paste0("macd_signal2_", id), "信号线周期:", value = 9, min = 3, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator2_", id, " == 'KDJ'"),
          numericInput(paste0("kdj_n2_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator2_", id, " == 'ADX'"),
          numericInput(paste0("adx_n2_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator2_", id, " == 'RSI'"),
          numericInput(paste0("rsi_n2_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator2_", id, " == 'ROC'"),
          numericInput(paste0("roc_n2_", id), "周期数:", value = 12, min = 5, max = 30)
        ),
        h4("副图指标 3"),
        selectInput(paste0("subchart_indicator3_", id), "选择技术指标:",
          choices = c("无", "MACD", "KDJ", "ADX", "RSI", "OBV", "ROC"),
          selected = "无"
        ),
        # 技术指标参数设置
        conditionalPanel(
          condition = paste0("input.subchart_indicator3_", id, " == 'MACD'"),
          numericInput(paste0("macd_fast3_", id), "快线周期:", value = 12, min = 5, max = 50),
          numericInput(paste0("macd_slow3_", id), "慢线周期:", value = 26, min = 10, max = 100),
          numericInput(paste0("macd_signal3_", id), "信号线周期:", value = 9, min = 3, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator3_", id, " == 'KDJ'"),
          numericInput(paste0("kdj_n3_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator3_", id, " == 'ADX'"),
          numericInput(paste0("adx_n3_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator3_", id, " == 'RSI'"),
          numericInput(paste0("rsi_n3_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator3_", id, " == 'ROC'"),
          numericInput(paste0("roc_n3_", id), "周期数:", value = 12, min = 5, max = 30)
        ),
        h4("副图指标 4"),
        selectInput(paste0("subchart_indicator4_", id), "选择技术指标:",
          choices = c("无", "MACD", "KDJ", "ADX", "RSI", "OBV", "ROC"),
          selected = "无"
        ),
        # 技术指标参数设置
        conditionalPanel(
          condition = paste0("input.subchart_indicator4_", id, " == 'MACD'"),
          numericInput(paste0("macd_fast4_", id), "快线周期:", value = 12, min = 5, max = 50),
          numericInput(paste0("macd_slow4_", id), "慢线周期:", value = 26, min = 10, max = 100),
          numericInput(paste0("macd_signal4_", id), "信号线周期:", value = 9, min = 3, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator4_", id, " == 'KDJ'"),
          numericInput(paste0("kdj_n4_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator4_", id, " == 'ADX'"),
          numericInput(paste0("adx_n4_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator4_", id, " == 'RSI'"),
          numericInput(paste0("rsi_n4_", id), "周期数:", value = 14, min = 5, max = 30)
        ),
        conditionalPanel(
          condition = paste0("input.subchart_indicator4_", id, " == 'ROC'"),
          numericInput(paste0("roc_n4_", id), "周期数:", value = 12, min = 5, max = 30)
        ),
        actionButton(paste0("run_", id), "运行分析"),
        br(), br(),
        helpText("注意：数据来自Yahoo Finance，可能需要几秒钟加载")
      ),
      mainPanel(
        conditionalPanel(
          condition = paste0("input.run_", id, " == 0"),
          wellPanel(h4("请点击'运行分析'按钮加载数据"))
        ),
        plotlyOutput(paste0("candlePlot_", id), height = "400px"),
        plotlyOutput(paste0("volumePlot_", id), height = "150px"),
        # 增加四个副图
        plotlyOutput(paste0("indicatorPlot1_", id), height = "300px"),
        plotlyOutput(paste0("indicatorPlot2_", id), height = "300px"),
        plotlyOutput(paste0("indicatorPlot3_", id), height = "300px"),
        plotlyOutput(paste0("indicatorPlot4_", id), height = "300px"),
        br(),
        DTOutput(paste0("stockTable_", id))
      )
    )
  )
}

# 自定义布局主题 - 添加黑色边框
bw_theme <- list(
  plot_bgcolor = "white",
  paper_bgcolor = "white",
  font = list(color = "black"),
  xaxis = list(
    showline = TRUE,
    linecolor = "black",
    linewidth = 1,
    mirror = TRUE,
    gridcolor = "#e0e0e0",
    zerolinecolor = "#e0e0e0"
  ),
  yaxis = list(
    showline = TRUE,
    linecolor = "black",
    linewidth = 1,
    mirror = TRUE,
    gridcolor = "#e0e0e0",
    zerolinecolor = "#e0e0e0"
  ),
  legend = list(
    x = 0.01,
    y = 0.99,
    xanchor = "left",
    yanchor = "top",
    bgcolor = "rgba(255,255,255,0.5)",
    bordercolor = "rgba(0,0,0,0.2)",
    borderwidth = 1
  )
)

ui <- navbarPage(
  "Forturn-hunter",
  tabPanel("TTR-hunter", create_tab_ui("技术指标分析"))
)

server <- function(input, output) {
  # 为技术指标分析创建监控逻辑
  lapply(names(index_map), function(index_name) {
    id <- index_id_map[[index_name]]

    observeEvent(input[[paste0("run_", id)]], {
      # 显示加载提示
      showNotification(paste0("正在加载", index_name, "数据..."), duration = NULL, id = "loading")

      symbol <- input[[paste0("symbol_", id)]]
      date_range <- input[[paste0("dateRange_", id)]]
      overlay_indicators <- input[[paste0("overlay_indicators_", id)]]

      # 获取四个副图指标
      subchart_indicators <- c(
        input[[paste0("subchart_indicator1_", id)]],
        input[[paste0("subchart_indicator2_", id)]],
        input[[paste0("subchart_indicator3_", id)]],
        input[[paste0("subchart_indicator4_", id)]]
      )

      # 获取指数数据
      index_data <- tryCatch(
        {
          data <- getSymbols(symbol,
            src = "yahoo",
            from = date_range[1],
            to = date_range[2],
            auto.assign = FALSE
          )
          # 检查是否获取到数据
          if (nrow(data) == 0) {
            showNotification(paste0(index_name, "没有获取到数据"), type = "warning")
            return(NULL)
          }
          data
        },
        error = function(e) {
          showNotification(paste0("获取", index_name, "数据失败: ", e$message), type = "error")
          return(NULL)
        }
      )

      # 移除加载提示
      removeNotification("loading")

      if (!is.null(index_data)) {
        # 转换为数据框
        df <- data.frame(Date = index(index_data), coredata(index_data))
        colnames(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")

        # 计算日收益率
        df$DayReturn <- ifelse(df$Open != 0, (df$Close - df$Open) / df$Open * 100, NA)

        # 绘制蜡烛图（主图）
        output[[paste0("candlePlot_", id)]] <- renderPlotly({
          # 创建基础蜡烛图
          p <- plot_ly(
            data = df, type = "candlestick",
            x = ~Date, open = ~Open, high = ~High,
            low = ~Low, close = ~Close, name = "K线",
            increasing = list(line = list(color = "#d62728", width = 1)),
            decreasing = list(line = list(color = "#2ca02c", width = 1))
          )

          # 添加SMA（如果勾选）
          if ("SMA" %in% overlay_indicators) {
            period <- input[[paste0("sma_period_", id)]]
            if (!is.na(period) && period > 0 && period < nrow(df)) {
              sma <- SMA(df$Close, n = period)
              p <- p %>% add_lines(
                x = ~Date, y = sma, name = paste0("SMA(", period, ")"),
                line = list(color = "#1f77b4", width = 1.5)
              )
            }
          }

          # 添加EMA（如果勾选）
          if ("EMA" %in% overlay_indicators) {
            period <- input[[paste0("ema_period_", id)]]
            if (!is.na(period) && period > 0 && period < nrow(df)) {
              ema <- EMA(df$Close, n = period)
              p <- p %>% add_lines(
                x = ~Date, y = ema, name = paste0("EMA(", period, ")"),
                line = list(color = "#ff7f0e", width = 1.5)
              )
            }
          }

          # 添加BBands（如果勾选）- 使用带状区域
          if ("BBands" %in% overlay_indicators) {
            n <- input[[paste0("bb_n_", id)]]
            sd <- input[[paste0("bb_sd_", id)]]
            if (!is.na(n) && !is.na(sd) && n > 0 && n < nrow(df)) {
              bb <- BBands(df[, c("High", "Low", "Close")], n = n, sd = sd)

              # 添加中轨线
              p <- p %>% add_lines(
                x = ~Date, y = bb[, "mavg"], name = "中轨",
                line = list(color = "#1f77b4", width = 1.5)
              )

              # 添加上轨和下轨之间的带状区域（透明度0.5的绿色）
              p <- p %>% add_ribbons(
                x = ~Date,
                ymin = bb[, "dn"],
                ymax = bb[, "up"],
                name = "布林带",
                fillcolor = "rgba(44, 160, 44, 0.2)", # 半透明绿色
                line = list(color = "rgba(0,0,0,0)") # 透明边框
              )
            }
          }

          # 设置布局
          title_text <- if (index_name == "技术指标分析") {
            "技术指标分析系统"
          } else {
            paste0(index_name, "监控系统")
          }

          p <- p %>%
            layout(
              title = list(
                text = paste0(
                  title_text, " (", format(date_range[1], "%Y-%m-%d"), " 至 ",
                  format(date_range[2], "%Y-%m-%d"), ")"
                ),
                x = 0.05,
                font = list(size = 14)
              ),
              xaxis = list(
                title = "",
                rangeslider = list(visible = TRUE, thickness = 0.05),
                showticklabels = TRUE
              ),
              yaxis = list(title = "价格"),
              showlegend = TRUE,
              legend = list(
                orientation = "h",
                x = 0.01,
                y = 0.99,
                xanchor = "left",
                yanchor = "top"
              ),
              margin = list(t = 50, b = 30, l = 50, r = 30)
            ) %>%
            layout(bw_theme) # 应用BW主题

          # 添加黑色边框
          p %>% layout(
            xaxis = list(
              mirror = TRUE,
              showline = TRUE,
              linecolor = "black",
              linewidth = 1
            ),
            yaxis = list(
              mirror = TRUE,
              showline = TRUE,
              linecolor = "black",
              linewidth = 1
            )
          )
        })

        # 绘制交易量副图
        output[[paste0("volumePlot_", id)]] <- renderPlotly({
          # 创建交易量柱状图
          p <- plot_ly(
            data = df,
            x = ~Date,
            y = ~Volume,
            type = "bar",
            name = "成交量",
            marker = list(
              color = ~ ifelse(Close > Open, "rgba(214, 39, 40, 0.8)", "rgba(44, 160, 44, 0.8)"),
              line = list(width = 0)
            )
          ) %>%
            layout(
              title = list(text = "成交量", x = 0.05, font = list(size = 14)),
              xaxis = list(title = "", showgrid = FALSE, rangeslider = list(visible = FALSE)),
              yaxis = list(title = "成交量", showgrid = FALSE),
              showlegend = FALSE,
              margin = list(t = 30, b = 30, l = 50, r = 30)
            ) %>%
            layout(bw_theme) # 应用BW主题

          # 添加黑色边框
          p %>% layout(
            xaxis = list(
              mirror = TRUE,
              showline = TRUE,
              linecolor = "black",
              linewidth = 1
            ),
            yaxis = list(
              mirror = TRUE,
              showline = TRUE,
              linecolor = "black",
              linewidth = 1
            )
          )
        })

        # 绘制四个技术指标图
        # 副图1
        output[[paste0("indicatorPlot1_", id)]] <- renderPlotly({
          render_indicator_plot(
            df = df,
            indicator = subchart_indicators[1],
            n = input[[paste0("kdj_n1_", id)]],
            fast = input[[paste0("macd_fast1_", id)]],
            slow = input[[paste0("macd_slow1_", id)]],
            signal = input[[paste0("macd_signal1_", id)]],
            id = id
          )
        })

        # 副图2
        output[[paste0("indicatorPlot2_", id)]] <- renderPlotly({
          render_indicator_plot(
            df = df,
            indicator = subchart_indicators[2],
            n = input[[paste0("kdj_n2_", id)]],
            fast = input[[paste0("macd_fast2_", id)]],
            slow = input[[paste0("macd_slow2_", id)]],
            signal = input[[paste0("macd_signal2_", id)]],
            id = id
          )
        })

        # 副图3
        output[[paste0("indicatorPlot3_", id)]] <- renderPlotly({
          render_indicator_plot(
            df = df,
            indicator = subchart_indicators[3],
            n = input[[paste0("kdj_n3_", id)]],
            fast = input[[paste0("macd_fast3_", id)]],
            slow = input[[paste0("macd_slow3_", id)]],
            signal = input[[paste0("macd_signal3_", id)]],
            id = id
          )
        })

        # 副图4
        output[[paste0("indicatorPlot4_", id)]] <- renderPlotly({
          render_indicator_plot(
            df = df,
            indicator = subchart_indicators[4],
            n = input[[paste0("kdj_n4_", id)]],
            fast = input[[paste0("macd_fast4_", id)]],
            slow = input[[paste0("macd_slow4_", id)]],
            signal = input[[paste0("macd_signal4_", id)]],
            id = id
          )
        })

        # 显示数据表格
        output[[paste0("stockTable_", id)]] <- renderDT({
          # 创建显示用数据框
          df_display <- df
          colnames(df_display) <- c("日期", "开盘价", "最高价", "最低价", "收盘价", "成交量", "调整收盘价", "日收益率(%)")

          datatable(
            df_display,
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              autoWidth = TRUE,
              columnDefs = list(
                list(width = "100px", targets = 0), # 日期列
                list(width = "80px", targets = 1), # 开盘价
                list(width = "80px", targets = 2), # 最高价
                list(width = "80px", targets = 3), # 最低价
                list(width = "80px", targets = 4), # 收盘价
                list(width = "100px", targets = 5), # 成交量
                list(width = "90px", targets = 6), # 调整收盘价
                list(width = "90px", targets = 7) # 日收益率
              )
            ),
            rownames = FALSE,
            caption = paste0(index_name, "历史数据")
          ) %>%
            formatRound(columns = c("开盘价", "最高价", "最低价", "收盘价", "调整收盘价"), digits = 2) %>%
            formatCurrency(columns = c("开盘价", "最高价", "最低价", "收盘价", "调整收盘价"), currency = "", interval = 3, mark = ",") %>%
            formatRound(columns = "成交量", digits = 0) %>%
            formatRound(columns = "日收益率(%)", digits = 2) %>%
            formatStyle(
              "日收益率(%)",
              color = styleInterval(0, c("red", "green")),
              fontWeight = "bold"
            )
        })
      }
    })
  })
}

# 绘制技术指标图的函数
render_indicator_plot <- function(df, indicator, n, fast, slow, signal, id) {
  p <- plot_ly(type = "scatter", mode = "lines") %>%
    layout(
      xaxis = list(title = "", rangeslider = list(visible = FALSE)),
      yaxis = list(title = "指标值"),
      showlegend = TRUE,
      margin = list(t = 30, b = 30, l = 50, r = 30),
      legend = list(
        x = 0.01,
        y = 0.99,
        xanchor = "left",
        yanchor = "top"
      )
    ) %>%
    layout(bw_theme) # 应用BW主题

  if (indicator == "MACD") {
    if (!is.na(fast) && !is.na(slow) && !is.na(signal) &&
      fast > 0 && slow > 0 && signal > 0 &&
      fast < nrow(df) && slow < nrow(df)) {
      macd <- MACD(df$Close, nFast = fast, nSlow = slow, nSig = signal)
      macd_diff <- macd[, "macd"] - macd[, "signal"]

      # 确保没有NA值
      macd_diff[is.na(macd_diff)] <- 0

      # 创建MACD图表
      p <- plot_ly(data = df) %>%
        add_lines(
          x = ~Date, y = macd[, "macd"], name = "MACD",
          line = list(color = "#1f77b4", width = 1.5)
        ) %>%
        add_lines(
          x = ~Date, y = macd[, "signal"], name = "信号线",
          line = list(color = "#ff7f0e", width = 1.5)
        )

      # 添加柱状图，根据涨跌着色
      if (length(macd_diff) > 0) {
        colors <- ifelse(macd_diff >= 0, "rgba(214, 39, 40, 0.8)", "rgba(44, 160, 44, 0.8)")
        p <- p %>% add_bars(
          x = ~Date, y = macd_diff,
          name = "柱状图",
          marker = list(color = colors, line = list(width = 0))
        )
      }

      p <- p %>%
        layout(
          title = list(text = "MACD指标", x = 0.05, font = list(size = 14)),
          xaxis = list(title = "", rangeslider = list(visible = FALSE)),
          yaxis = list(title = "MACD值"),
          showlegend = TRUE,
          legend = list(
            x = 0.01,
            y = 0.99,
            xanchor = "left",
            yanchor = "top"
          ),
          margin = list(t = 30, b = 30, l = 50, r = 30)
        ) %>%
        layout(bw_theme) # 应用BW主题
    }
  } else if (indicator == "KDJ") {
    if (!is.na(n) && n > 0 && n < nrow(df)) {
      stoch <- stoch(df[, c("High", "Low", "Close")], nFastK = n)
      k <- stoch[, "fastK"] * 100
      d <- stoch[, "fastD"] * 100
      j <- 3 * k - 2 * d

      # 创建KDJ图表
      p <- plot_ly(data = df) %>%
        add_lines(
          x = ~Date, y = k, name = "K值",
          line = list(color = "#1f77b4", width = 1.5)
        ) %>%
        add_lines(
          x = ~Date, y = d, name = "D值",
          line = list(color = "#ff7f0e", width = 1.5)
        ) %>%
        add_lines(
          x = ~Date, y = j, name = "J值",
          line = list(color = "#2ca02c", width = 1.5)
        )

      # 添加超买超卖区域背景
      p <- p %>%
        layout(
          title = list(text = "KDJ指标", x = 0.05, font = list(size = 14)),
          xaxis = list(title = "", rangeslider = list(visible = FALSE)),
          yaxis = list(title = "KDJ值", range = c(-100, 200)),
          shapes = list(
            # 超买区域 (80以上)
            list(
              type = "rect",
              x0 = min(df$Date), x1 = max(df$Date),
              y0 = 80, y1 = 200,
              fillcolor = "rgba(214, 39, 40, 0.1)",
              line = list(width = 0)
            ),
            # 超卖区域 (20以下)
            list(
              type = "rect",
              x0 = min(df$Date), x1 = max(df$Date),
              y0 = -100, y1 = 20,
              fillcolor = "rgba(44, 160, 44, 0.1)",
              line = list(width = 0)
            ),
            # 辅助线
            list(
              type = "line", x0 = min(df$Date), x1 = max(df$Date),
              y0 = 20, y1 = 20,
              line = list(color = "rgba(0,0,0,0.5)", dash = "dot", width = 1)
            ),
            list(
              type = "line", x0 = min(df$Date), x1 = max(df$Date),
              y0 = 80, y1 = 80,
              line = list(color = "rgba(0,0,0,0.5)", dash = "dot", width = 1)
            )
          ),
          showlegend = TRUE,
          legend = list(
            x = 0.01,
            y = 0.99,
            xanchor = "left",
            yanchor = "top"
          ),
          margin = list(t = 30, b = 30, l = 50, r = 30)
        ) %>%
        layout(bw_theme) # 应用BW主题
    }
  } else if (indicator == "ADX") {
    if (!is.na(n) && n > 0 && n < nrow(df)) {
      adx_data <- ADX(df[, c("High", "Low", "Close")], n = n)
      p <- plot_ly(data = df) %>%
        add_lines(
          x = ~Date, y = adx_data[, "ADX"], name = "ADX",
          line = list(color = "#1f77b4", width = 2)
        ) %>%
        add_lines(
          x = ~Date, y = adx_data[, "DIp"], name = "+DI",
          line = list(color = "#2ca02c", width = 1.5)
        ) %>%
        add_lines(
          x = ~Date, y = adx_data[, "DIn"], name = "-DI",
          line = list(color = "#d62728", width = 1.5)
        ) %>%
        layout(
          title = list(text = "ADX指标", x = 0.05, font = list(size = 14)),
          xaxis = list(title = "", rangeslider = list(visible = FALSE)),
          yaxis = list(title = "ADX值"),
          showlegend = TRUE,
          legend = list(
            x = 0.01,
            y = 0.99,
            xanchor = "left",
            yanchor = "top"
          ),
          margin = list(t = 30, b = 30, l = 50, r = 30)
        ) %>%
        layout(bw_theme) # 应用BW主题
    }
  } else if (indicator == "RSI") {
    if (!is.na(n) && n > 0 && n < nrow(df)) {
      rsi <- RSI(df$Close, n = n)
      p <- plot_ly(data = df) %>%
        add_lines(
          x = ~Date, y = rsi, name = "RSI",
          line = list(color = "#9467bd", width = 2)
        ) %>%
        layout(
          title = list(text = paste0("RSI(", n, ")"), x = 0.05, font = list(size = 14)),
          xaxis = list(title = "", rangeslider = list(visible = FALSE)),
          yaxis = list(title = "RSI值", range = c(0, 100)),
          shapes = list(
            list(
              type = "line", x0 = min(df$Date), x1 = max(df$Date),
              y0 = 30, y1 = 30,
              line = list(color = "rgba(0,0,0,0.5)", dash = "dot", width = 1)
            ),
            list(
              type = "line", x0 = min(df$Date), x1 = max(df$Date),
              y0 = 70, y1 = 70,
              line = list(color = "rgba(0,0,0,0.5)", dash = "dot", width = 1)
            )
          ),
          showlegend = TRUE,
          legend = list(
            x = 0.01,
            y = 0.99,
            xanchor = "left",
            yanchor = "top"
          ),
          margin = list(t = 30, b = 30, l = 50, r = 30)
        ) %>%
        layout(bw_theme) # 应用BW主题
    }
  } else if (indicator == "OBV") {
    obv <- OBV(df$Close, df$Volume)
    p <- plot_ly(data = df) %>%
      add_lines(
        x = ~Date, y = obv, name = "OBV",
        line = list(color = "#ff7f0e", width = 2)
      ) %>%
      layout(
        title = list(text = "能量潮指标 (OBV)", x = 0.05, font = list(size = 14)),
        xaxis = list(title = "", rangeslider = list(visible = FALSE)),
        yaxis = list(title = "OBV值"),
        showlegend = TRUE,
        legend = list(
          x = 0.01,
          y = 0.99,
          xanchor = "left",
          yanchor = "top"
        ),
        margin = list(t = 30, b = 30, l = 50, r = 30)
      ) %>%
      layout(bw_theme) # 应用BW主题
  } else if (indicator == "ROC") {
    if (!is.na(n) && n > 0 && n < nrow(df)) {
      roc <- ROC(df$Close, n = n)
      p <- plot_ly(data = df) %>%
        add_lines(
          x = ~Date, y = roc * 100, name = paste0("ROC(", n, ")"),
          line = list(color = "#8c564b", width = 2)
        ) %>%
        layout(
          title = list(text = paste0("变动率指标 (ROC ", n, ")"), x = 0.05, font = list(size = 14)),
          xaxis = list(title = "", rangeslider = list(visible = FALSE)),
          yaxis = list(title = "ROC值 (%)"),
          showlegend = TRUE,
          legend = list(
            x = 0.01,
            y = 0.99,
            xanchor = "left",
            yanchor = "top"
          ),
          margin = list(t = 30, b = 30, l = 50, r = 30)
        ) %>%
        layout(bw_theme) # 应用BW主题
    }
  } else if (indicator != "无") {
    p <- plot_ly(type = "scatter", mode = "lines") %>%
      layout(
        xaxis = list(title = "", rangeslider = list(visible = FALSE)),
        yaxis = list(title = "值"),
        annotations = list(
          text = "请选择有效的技术指标参数",
          xref = "paper", yref = "paper",
          x = 0.5, y = 0.5, showarrow = FALSE
        ),
        margin = list(t = 30, b = 30, l = 50, r = 30)
      ) %>%
      layout(bw_theme) # 应用BW主题
  }

  # 确保所有边框可见
  p %>% layout(
    xaxis = list(
      mirror = TRUE,
      showline = TRUE,
      linecolor = "black",
      linewidth = 1
    ),
    yaxis = list(
      mirror = TRUE,
      showline = TRUE,
      linecolor = "black",
      linewidth = 1
    )
  )
}

shinyApp(ui = ui, server = server)
