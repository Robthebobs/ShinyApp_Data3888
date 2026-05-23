# Realised Volatility Forecast Explorer
# install.packages(c("shiny","bslib","dplyr","tidyr","readr","plotly","DT"))

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(readr)
library(plotly)
library(DT)

# ── Load & normalise ──────────────────────────────────────────────────────────

garch <- read_csv("garch_predictions_fold0.csv", show_col_types = FALSE) |>
  transmute(
    stock_id  = sub("^stock_", "", stock_id),
    time_id   = as.integer(time_id),
    actual    = true_rv,
    predicted = pred_rv,
    model     = "GARCH"
  )

gnn <- read_csv("gnn_predictions.csv", show_col_types = FALSE) |>
  transmute(
    stock_id  = as.character(stock_id),
    time_id   = as.integer(time_id),
    actual    = true_rv,
    predicted = pred_rv,
    model     = "GNN"
  )

lgb <- read_csv("qlike_lgb_fold0_predictions.csv", show_col_types = FALSE) |>
  transmute(
    stock_id  = as.character(stock_id),
    time_id   = as.integer(time_id),
    actual    = actual_rv,
    predicted = predicted_rv,
    model     = "LightGBM"
  )

all_preds <- bind_rows(garch, gnn, lgb) |>
  mutate(stock_id = factor(
    stock_id,
    levels = as.character(sort(as.integer(unique(stock_id))))
  ))

STOCKS <- levels(all_preds$stock_id)
MODELS <- c("GARCH", "GNN", "LightGBM")
COLORS <- c(GARCH = "#E07B54", GNN = "#4472C4", LightGBM = "#70AD47")

# ── Metrics ───────────────────────────────────────────────────────────────────

rmspe_fn <- function(a, p) sqrt(mean(((p - a) / a)^2, na.rm = TRUE))
qlike_fn  <- function(a, p) mean(a / p - log(a / p) - 1, na.rm = TRUE)

global_metrics <- all_preds |>
  group_by(model) |>
  summarise(RMSPE = rmspe_fn(actual, predicted),
            QLIKE = qlike_fn(actual, predicted),
            .groups = "drop")

stock_metrics <- all_preds |>
  group_by(stock_id, model) |>
  summarise(RMSPE = rmspe_fn(actual, predicted),
            QLIKE = qlike_fn(actual, predicted),
            .groups = "drop")

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- page_navbar(
  title    = "RV Forecast Explorer",
  selected = "Forecast Explorer",
  theme    = bs_theme(bootswatch = "flatly", primary = "#2C3E50"),

  # ── 1. FORECAST EXPLORER (landing) ─────────────────────────────────────────
  nav_panel(
    "Forecast Explorer",
    layout_sidebar(
      sidebar = sidebar(
        width = 270,
        selectInput("sel_stock", "Stock ID", choices = STOCKS, selected = STOCKS[1]),
        checkboxGroupInput("sel_models", "Models", choices = MODELS, selected = MODELS),
        hr(),
        helpText("Select a stock and toggle models to compare
                  predicted vs. actual realised volatility over time.")
      ),
      card(plotlyOutput("ts_plot", height = "420px")),
      card(
        card_header("Metrics — Selected Stock"),
        DTOutput("stock_tbl")
      )
    )
  ),

  # ── 2. MODEL PERFORMANCE ────────────────────────────────────────────────────
  nav_panel(
    "Model Performance",
    layout_columns(
      col_widths = c(4, 4, 4),
      value_box("Best RMSPE",      textOutput("vb_rmspe"), theme = "primary"),
      value_box("Best QLIKE",      textOutput("vb_qlike"), theme = "success"),
      value_box("Stocks Evaluated", length(STOCKS),         theme = "secondary")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header(
          div(
            style = "display:flex; justify-content:space-between; align-items:center;",
            strong("Overall Performance — lower is better"),
            radioButtons("bar_metric", NULL,
                         choices = c("RMSPE", "QLIKE"), selected = "RMSPE", inline = TRUE)
          )
        ),
        plotlyOutput("bar_plot", height = "280px")
      ),
      card(
        card_header("Summary Table"),
        DTOutput("global_tbl")
      )
    )
  ),

  # ── 3. STOCK HEATMAP ────────────────────────────────────────────────────────
  nav_panel(
    "Stock Heatmap",
    card(
      card_header(
        div(
          style = "display:flex; justify-content:space-between; align-items:center;",
          strong("Metric by Stock x Model — green = better, red = worse"),
          radioButtons("hm_metric", NULL,
                       choices = c("RMSPE", "QLIKE"), selected = "RMSPE", inline = TRUE)
        )
      ),
      plotlyOutput("heatmap", height = "700px")
    )
  ),

  # ── 4. PIPELINE ─────────────────────────────────────────────────────────────
  nav_panel(
    "Pipeline",
    card(
      card_header("Realised Volatility Forecast Pipeline Overview"),
      tags$img(
        src   = "pipeline.png",
        style = "max-width:100%; height:auto; display:block; margin:0 auto; padding:1rem;"
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  sel_data <- reactive({
    all_preds |>
      filter(stock_id == input$sel_stock, model %in% input$sel_models) |>
      arrange(time_id)
  })

  # Time series ----------------------------------------------------------------
  output$ts_plot <- renderPlotly({
    df <- sel_data()
    req(nrow(df) > 0, length(input$sel_models) > 0)

    actual_df <- df |> filter(model == input$sel_models[[1]])

    p <- plot_ly() |>
      add_lines(
        data = actual_df, x = ~time_id, y = ~actual,
        name = "Actual RV",
        line = list(color = "#2C3E50", width = 2.5, dash = "dot")
      )

    for (m in input$sel_models) {
      mdf <- filter(df, model == m)
      p <- add_lines(p, data = mdf, x = ~time_id, y = ~predicted,
                     name = m, line = list(color = unname(COLORS[m]), width = 1.8))
    }

    layout(p,
           title     = paste0("Stock ", input$sel_stock, " — Predicted vs. Actual RV"),
           xaxis     = list(title = "Time ID"),
           yaxis     = list(title = "Realised Volatility"),
           legend    = list(orientation = "h", y = -0.22),
           hovermode = "x unified",
           margin    = list(t = 50))
  })

  # Per-stock metrics table ----------------------------------------------------
  output$stock_tbl <- renderDT({
    req(input$sel_stock)
    df <- stock_metrics |>
      filter(stock_id == input$sel_stock) |>
      select(Model = model, RMSPE, QLIKE) |>
      mutate(across(c(RMSPE, QLIKE), \(x) round(x, 6)))

    datatable(df, rownames = FALSE,
              options = list(dom = "t", pageLength = 3, ordering = TRUE)) |>
      formatStyle("RMSPE",
                  background        = styleColorBar(range(df$RMSPE), "#4472C4"),
                  backgroundSize    = "90% 70%",
                  backgroundRepeat  = "no-repeat",
                  backgroundPosition = "center") |>
      formatStyle("QLIKE",
                  background        = styleColorBar(range(df$QLIKE), "#70AD47"),
                  backgroundSize    = "90% 70%",
                  backgroundRepeat  = "no-repeat",
                  backgroundPosition = "center")
  })

  # Value boxes ----------------------------------------------------------------
  output$vb_rmspe <- renderText(
    global_metrics |> slice_min(RMSPE, n = 1) |> pull(model)
  )
  output$vb_qlike <- renderText(
    global_metrics |> slice_min(QLIKE, n = 1) |> pull(model)
  )

  # Bar chart ------------------------------------------------------------------
  output$bar_plot <- renderPlotly({
    m  <- input$bar_metric
    df <- global_metrics |>
      arrange(.data[[m]]) |>
      mutate(model = factor(model, levels = model))

    yvals <- df[[m]]

    plot_ly(df, x = ~model, y = yvals, type = "bar",
            color = ~model, colors = COLORS,
            text = round(yvals, 5), textposition = "outside") |>
      layout(xaxis      = list(title = ""),
             yaxis      = list(title = m),
             showlegend = FALSE,
             margin     = list(t = 20, b = 10))
  })

  # Global metrics table -------------------------------------------------------
  output$global_tbl <- renderDT({
    df <- global_metrics |>
      mutate(across(c(RMSPE, QLIKE), \(x) round(x, 6))) |>
      rename(Model = model)
    datatable(df, rownames = FALSE,
              options = list(dom = "t", pageLength = 3))
  })

  # Heatmap --------------------------------------------------------------------
  output$heatmap <- renderPlotly({
    m <- input$hm_metric

    df_w <- stock_metrics |>
      select(stock_id, model, val = .data[[m]]) |>
      pivot_wider(names_from = model, values_from = val)

    z  <- as.matrix(df_w[, MODELS, drop = FALSE])
    ys <- as.character(df_w$stock_id)

    colorscale <- list(
      list(0,   "#3CB371"),
      list(0.5, "#FFF176"),
      list(1,   "#E53935")
    )

    plot_ly(
      x = MODELS, y = ys, z = z,
      type          = "heatmap",
      colorscale    = colorscale,
      colorbar      = list(title = m),
      hovertemplate = paste0("Stock: %{y}<br>Model: %{x}<br>",
                             m, ": %{z:.5f}<extra></extra>")
    ) |>
      layout(
        title  = paste(m, "by Stock and Model"),
        xaxis  = list(title = "Model"),
        yaxis  = list(title = "Stock ID", tickfont = list(size = 9), dtick = 1),
        margin = list(l = 60)
      )
  })
}

shinyApp(ui, server)
