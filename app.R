library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(tidyr)
library(scales)

# --- Data Loading ---
raw <- read.csv("data/vehicle_sales.csv", stringsAsFactors = FALSE)

df <- raw %>%
  select(year, metric, value) %>%
  pivot_wider(names_from = metric, values_from = value)

# CPI-U annual averages (BLS via Minneapolis Fed, 1982-84=100)
cpi <- data.frame(
  year = 1990:2024,
  cpi = c(130.7, 136.2, 140.3, 144.5, 148.2, 152.4, 156.9, 160.5, 163.0, 166.6,
          172.2, 177.1, 179.9, 184.0, 188.9, 195.3, 201.6, 207.3, 215.3, 214.5,
          218.1, 224.9, 229.6, 233.0, 236.7, 237.0, 240.0, 245.1, 251.1, 255.7,
          258.8, 271.0, 292.7, 304.7, 313.7)
)
base_cpi <- cpi$cpi[cpi$year == 2024]  # deflate to 2024 dollars

df <- df %>% left_join(cpi, by = "year") %>%
  mutate(
    adj_factor = base_cpi / cpi,
    avg_price_new_real    = avg_price_new * adj_factor,
    avg_price_used_real   = avg_price_used * adj_factor,
    avg_price_total_real  = avg_price_total * adj_factor,
    new_value_real        = new_value_billions * adj_factor,
    used_value_real       = used_value_billions * adj_factor,
    total_value_real      = total_value_billions * adj_factor
  )

# Recession periods
recessions <- data.frame(
  start = c(2001, 2007.75, 2020),
  end   = c(2001.75, 2009.5, 2020.5),
  label = c("2001\nRecession", "Great\nRecession", "COVID-19")
)

# --- Color Palette ---
teal       <- "#008080"
teal_light <- "#20B2AA"
burgundy   <- "#722F37"
bg_card    <- "#161b22"
text_color <- "#e6edf3"
text_muted <- "#8b949e"
grid_color <- "rgba(139,148,158,0.15)"

# Plotly layout helper
plot_layout <- function(p, title = "", ylab = "", xlab = "Year") {
  p %>% layout(
    title = list(text = title, font = list(color = text_color, size = 16, family = "Georgia")),
    xaxis = list(
      title = list(text = xlab, font = list(color = text_muted, size = 12)),
      color = text_muted, gridcolor = grid_color, tickfont = list(size = 11)
    ),
    yaxis = list(
      title = list(text = ylab, font = list(color = text_muted, size = 12)),
      color = text_muted, gridcolor = grid_color, tickfont = list(size = 11)
    ),
    plot_bgcolor  = "rgba(0,0,0,0)",
    paper_bgcolor = "rgba(0,0,0,0)",
    legend = list(
      font = list(color = text_color, size = 11), bgcolor = "rgba(0,0,0,0)",
      orientation = "h", x = 0.5, xanchor = "center", y = -0.15
    ),
    margin = list(t = 50, b = 80, l = 70, r = 30),
    hoverlabel = list(
      bgcolor = bg_card, font = list(color = text_color, size = 12), bordercolor = teal
    )
  )
}

# Add recession shapes helper
add_rec_shapes <- function(p) {
  shapes <- lapply(seq_len(nrow(recessions)), function(i) {
    list(type = "rect", x0 = recessions$start[i], x1 = recessions$end[i],
         y0 = 0, y1 = 1, yref = "paper",
         fillcolor = "rgba(114,47,55,0.12)", line = list(width = 0), layer = "below")
  })
  annotations <- lapply(seq_len(nrow(recessions)), function(i) {
    list(x = (recessions$start[i] + recessions$end[i]) / 2, y = 1, yref = "paper",
         text = recessions$label[i], showarrow = FALSE,
         font = list(size = 9, color = text_muted), yanchor = "bottom")
  })
  p %>% layout(shapes = shapes, annotations = annotations)
}

# --- CSS ---
app_css <- "
  body { background-color: #080c10; color: #e6edf3; font-family: Georgia, 'EB Garamond', serif; }
  .section-card { background: rgba(0,128,128,0.06); border: 1px solid rgba(255,255,255,0.10);
                   border-radius: 16px; padding: 28px 32px; margin-bottom: 32px; }
  .stat-row { display: flex; gap: 12px; margin-bottom: 16px; flex-wrap: wrap; }
  .stat-box { background: rgba(0,128,128,0.1); border: 1px solid rgba(255,255,255,0.08);
              border-radius: 12px; padding: 14px 18px; text-align: center; flex: 1; min-width: 120px; }
  .stat-value { font-size: 24px; font-weight: 700; color: #20B2AA; font-family: Georgia, serif; }
  .stat-label { font-size: 11px; color: #8b949e; margin-top: 3px; text-transform: uppercase;
                letter-spacing: 0.5px; }
  .stat-sublabel { font-size: 10px; color: #8b949e; margin-top: 1px; }
  .insight-box { background: rgba(114,47,55,0.1); border: 1px solid rgba(114,47,55,0.25);
                 border-radius: 12px; padding: 14px 18px; margin-top: 16px;
                 font-size: 14px; line-height: 1.5; }
  .insight-box strong { color: #8B3A42; }
  h2.section-title { color: #e6edf3; font-family: Georgia, serif; font-size: 22px;
                      margin: 0 0 4px 0; }
  p.section-subtitle { color: #8b949e; font-size: 14px; margin: 0 0 20px 0; }
  .source-footer { color: #8b949e; font-size: 11px; margin-top: 8px; padding-top: 12px;
                    border-top: 1px solid rgba(255,255,255,0.06); text-align: center; }
  .source-footer a { color: #20B2AA; }
  .separator { border: none; border-top: 1px solid rgba(255,255,255,0.06); margin: 0 0 32px 0; }
  .inflation-toggle { display: flex; align-items: center; gap: 10px; margin-bottom: 16px; }
  .inflation-toggle label { color: #8b949e; font-size: 13px; cursor: pointer; margin: 0; }
  .inflation-toggle .form-check-input { background-color: rgba(255,255,255,0.1);
      border-color: rgba(255,255,255,0.2); cursor: pointer; }
  .inflation-toggle .form-check-input:checked { background-color: #008080; border-color: #008080; }
  .inflation-badge { display: inline-block; font-size: 11px; color: #20B2AA;
      background: rgba(0,128,128,0.15); border: 1px solid rgba(0,128,128,0.3);
      border-radius: 6px; padding: 2px 8px; margin-left: 8px; vertical-align: middle; }
"

# Stat box helper
stat_box_tag <- function(value, label, sublabel = NULL) {
  tags$div(class = "stat-box",
    tags$div(class = "stat-value", value),
    tags$div(class = "stat-label", label),
    if (!is.null(sublabel)) tags$div(class = "stat-sublabel", sublabel)
  )
}

# --- UI: Single scrollable page ---
ui <- page_fluid(
  theme = bs_theme(
    version = 5, bootswatch = "darkly",
    bg = "#080c10", fg = "#e6edf3",
    primary = "#008080", secondary = "#722F37",
    base_font = font_google("EB Garamond"),
    heading_font = font_google("EB Garamond")
  ),
  tags$head(
    tags$style(HTML(app_css)),
    tags$script(HTML("
      function postHeight() {
        var h = document.documentElement.scrollHeight;
        window.parent.postMessage({type: 'shiny-height', height: h}, '*');
      }
      window.addEventListener('load', function() { setTimeout(postHeight, 1000); });
      new MutationObserver(postHeight).observe(document.body, {childList: true, subtree: true});
      window.addEventListener('resize', postHeight);
    "))
  ),

  tags$div(
    style = "max-width: 960px; margin: 0 auto; padding: 40px 20px;",

    # --- Header ---
    tags$div(
      style = "text-align: center; margin-bottom: 40px;",
      tags$h1(
        style = "color: #e6edf3; font-size: 34px; margin-bottom: 8px;",
        "The Death of the American Car"
      ),
      tags$p(
        style = "color: #8b949e; font-size: 15px; max-width: 680px; margin: 0 auto;",
        "35 years of U.S. vehicle sales data reveal a dramatic transformation: ",
        "Americans abandoned passenger cars for trucks, SUVs, and crossovers."
      )
    ),

    # === Section 1: Market Composition ===
    tags$div(class = "section-card",
      tags$h2(class = "section-title", "The Truck Takeover"),
      tags$p(class = "section-subtitle",
             "New vehicle sales by type (thousands). Passenger cars collapsed from 63% to 19% of the market."),
      uiOutput("composition_stats"),
      plotlyOutput("composition_plot", height = "400px"),
      plotlyOutput("pct_plot", height = "300px"),
      tags$div(class = "insight-box",
        HTML("<strong>Key Insight:</strong> Light trucks (SUVs, pickups, minivans) overtook
              passenger cars in 2002 and never looked back. By 2024, trucks outsold cars
              more than 4-to-1, reflecting shifting consumer preferences, low gas prices,
              and automakers' higher profit margins on trucks.")
      )
    ),

    # === Section 2: Sales vs Leases ===
    tags$div(class = "section-card",
      tags$h2(class = "section-title", "The Lease Economy"),
      tags$p(class = "section-subtitle",
             "How Americans acquire new vehicles: outright purchase vs lease (thousands)."),
      uiOutput("lease_stats"),
      plotlyOutput("lease_plot", height = "400px"),
      plotlyOutput("lease_type_plot", height = "300px"),
      tags$div(class = "insight-box",
        HTML("<strong>Key Insight:</strong> Leasing surged from 8% of new vehicle transactions
              in 1990 to 29% by 1998 as automakers used subsidized leases to move inventory.
              Recessions crush leasing first \u2014 it dropped to 17% in 2009 and 15% in 2021
              during inventory shortages. Truck leases grew from nearly zero to dominating
              the lease market.")
      )
    ),

    # === Section 3: Pricing ===
    tags$div(class = "section-card",
      tags$div(style = "display: flex; align-items: baseline; gap: 12px; flex-wrap: wrap;",
        tags$h2(class = "section-title", style = "margin: 0;", "The Affordability Crisis"),
        uiOutput("price_badge")
      ),
      uiOutput("price_subtitle"),
      tags$div(class = "inflation-toggle",
        checkboxInput("inflate_prices", "Adjust for inflation (2024 dollars)", value = FALSE)
      ),
      uiOutput("price_stats"),
      plotlyOutput("price_plot", height = "400px"),
      plotlyOutput("premium_plot", height = "300px"),
      tags$div(class = "insight-box",
        HTML("<strong>Key Insight:</strong> New vehicle prices nearly tripled from $16,350 in
              1990 to $47,640 in 2024. Used prices more than tripled from $5,857 to $20,600
              (2019), making affordable transportation increasingly scarce. The new-to-used
              price gap actually narrowed, compressing the traditional value proposition of
              buying used.")
      )
    ),

    # === Section 4: Total Market ===
    tags$div(class = "section-card",
      tags$div(style = "display: flex; align-items: baseline; gap: 12px; flex-wrap: wrap;",
        tags$h2(class = "section-title", style = "margin: 0;", "The Big Picture"),
        uiOutput("total_badge")
      ),
      uiOutput("total_subtitle"),
      tags$div(class = "inflation-toggle",
        checkboxInput("inflate_total", "Adjust for inflation (2024 dollars)", value = FALSE)
      ),
      uiOutput("total_stats"),
      plotlyOutput("total_plot", height = "400px"),
      plotlyOutput("value_plot", height = "400px"),
      tags$div(class = "insight-box",
        HTML("<strong>Key Insight:</strong> Despite unit sales being roughly flat over 35 years
              (~55\u201360M vehicles/year through 2019), the dollar value of the market exploded.
              New vehicle sales value more than tripled from $227B to $761B, driven entirely
              by rising prices and the shift toward expensive trucks and SUVs.")
      )
    ),

    # Footer
    tags$div(class = "source-footer",
      HTML("Data: Bureau of Transportation Statistics, ",
           "<a href='https://www.bts.gov/content/new-and-used-passenger-car-sales-and-leases-thousands-vehicles' target='_blank'>",
           "Table 1-17a</a> (1990\u20132024). Sources: CNW Research (1990\u20132009), Edmunds (2010\u20132024), ",
           "Manheim Consulting (used vehicle data).")
    )
  )
)

# --- Server ---
server <- function(input, output, session) {

  # No filtering needed - show all data
  d <- df

  # ==========================================
  # Section 1: Market Composition
  # ==========================================
  output$composition_plot <- renderPlotly({
    plot_ly(d, x = ~year) %>%
      add_trace(y = ~new_sales_and_leases_cars, type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = "rgba(0,128,128,0.5)",
                name = "Passenger Cars",
                hovertemplate = "Year: %{x}<br>Cars: %{y:,.0f}K<extra></extra>") %>%
      add_trace(y = ~new_sales_and_leases_trucks, type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = "rgba(114,47,55,0.5)",
                name = "Light Trucks",
                hovertemplate = "Year: %{x}<br>Trucks: %{y:,.0f}K<extra></extra>") %>%
      plot_layout(title = "", ylab = "New Vehicle Sales & Leases (thousands)") %>%
      add_rec_shapes()
  })

  output$pct_plot <- renderPlotly({
    pct <- d %>%
      mutate(car_pct = new_sales_and_leases_cars / new_sales_and_leases * 100,
             truck_pct = new_sales_and_leases_trucks / new_sales_and_leases * 100)

    plot_ly(pct, x = ~year) %>%
      add_trace(y = ~car_pct, type = "scatter", mode = "lines+markers",
                line = list(color = teal, width = 2.5),
                marker = list(color = teal, size = 5), name = "Car Share %",
                hovertemplate = "Year: %{x}<br>Car Share: %{y:.1f}%<extra></extra>") %>%
      add_trace(y = ~truck_pct, type = "scatter", mode = "lines+markers",
                line = list(color = burgundy, width = 2.5),
                marker = list(color = burgundy, size = 5), name = "Truck Share %",
                hovertemplate = "Year: %{x}<br>Truck Share: %{y:.1f}%<extra></extra>") %>%
      plot_layout(title = "Market Share: Cars vs Trucks (%)", ylab = "Share (%)") %>%
      add_rec_shapes() %>%
      layout(yaxis = list(range = c(0, 100)))
  })

  output$composition_stats <- renderUI({
    earliest <- head(d, 1)
    latest   <- tail(d, 1)
    car_pct_start <- round(earliest$new_sales_and_leases_cars / earliest$new_sales_and_leases * 100)
    car_pct_end   <- round(latest$new_sales_and_leases_cars / latest$new_sales_and_leases * 100)

    tags$div(class = "stat-row",
      stat_box_tag(paste0(car_pct_start, "%"), "Car Share", as.character(earliest$year)),
      stat_box_tag(paste0(car_pct_end, "%"), "Car Share", as.character(latest$year)),
      stat_box_tag(paste0(comma(round(latest$new_sales_and_leases_trucks)), "K"),
                   "Trucks Sold", as.character(latest$year)),
      stat_box_tag(paste0(comma(round(latest$new_sales_and_leases_cars)), "K"),
                   "Cars Sold", as.character(latest$year))
    )
  })

  # ==========================================
  # Section 2: Sales vs Leases
  # ==========================================
  output$lease_plot <- renderPlotly({
    plot_ly(d, x = ~year) %>%
      add_trace(y = ~new_sales, type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = "rgba(0,128,128,0.5)",
                name = "Sales (purchased)",
                hovertemplate = "Year: %{x}<br>Sales: %{y:,.0f}K<extra></extra>") %>%
      add_trace(y = ~new_leases, type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = "rgba(114,47,55,0.5)",
                name = "Leases",
                hovertemplate = "Year: %{x}<br>Leases: %{y:,.0f}K<extra></extra>") %>%
      plot_layout(title = "", ylab = "New Vehicles (thousands)") %>%
      add_rec_shapes()
  })

  output$lease_type_plot <- renderPlotly({
    pct <- d %>%
      mutate(lease_pct = new_leases / new_sales_and_leases * 100)

    plot_ly(pct, x = ~year) %>%
      add_trace(y = ~lease_pct, type = "scatter", mode = "lines+markers",
                line = list(color = teal, width = 2.5),
                marker = list(color = teal, size = 5), name = "Lease Share of New Vehicles",
                hovertemplate = "Year: %{x}<br>Lease Share: %{y:.1f}%<extra></extra>") %>%
      plot_layout(title = "Lease Penetration Rate (%)", ylab = "Lease Share (%)") %>%
      add_rec_shapes() %>%
      layout(yaxis = list(range = c(0, 40)))
  })

  output$lease_stats <- renderUI({
    earliest <- head(d, 1)
    latest   <- tail(d, 1)
    lease_pct_start <- round(earliest$new_leases / earliest$new_sales_and_leases * 100, 1)
    lease_pct_end   <- round(latest$new_leases / latest$new_sales_and_leases * 100, 1)
    peak_row <- d %>% mutate(lp = new_leases / new_sales_and_leases * 100) %>%
      filter(lp == max(lp, na.rm = TRUE))

    tags$div(class = "stat-row",
      stat_box_tag(paste0(lease_pct_start, "%"), "Lease Share", as.character(earliest$year)),
      stat_box_tag(paste0(lease_pct_end, "%"), "Lease Share", as.character(latest$year)),
      stat_box_tag(paste0(round(peak_row$lp[1], 1), "%"), "Peak Lease Share",
                   as.character(peak_row$year[1])),
      stat_box_tag(paste0(comma(round(latest$new_leases)), "K"), "Vehicles Leased",
                   as.character(latest$year))
    )
  })

  # ==========================================
  # Section 3: Pricing
  # ==========================================
  output$price_badge <- renderUI({
    if (input$inflate_prices) tags$span(class = "inflation-badge", "2024 dollars")
  })

  output$price_subtitle <- renderUI({
    if (input$inflate_prices) {
      tags$p(class = "section-subtitle", "Average transaction prices adjusted for inflation (2024 dollars).")
    } else {
      tags$p(class = "section-subtitle", "Average transaction prices in current (nominal) dollars.")
    }
  })

  output$price_plot <- renderPlotly({
    real <- input$inflate_prices
    new_col  <- if (real) "avg_price_new_real"  else "avg_price_new"
    used_col <- if (real) "avg_price_used_real" else "avg_price_used"
    ylab     <- if (real) "Average Price (2024 $)" else "Average Price (current $)"

    plot_ly(d, x = ~year) %>%
      add_trace(y = d[[new_col]], type = "scatter", mode = "lines+markers",
                line = list(color = teal, width = 2.5),
                marker = list(color = teal, size = 6), name = "New Vehicle Avg Price",
                hovertemplate = paste0("Year: %{x}<br>New: $%{y:,.0f}",
                                       if (real) " (2024$)" else "", "<extra></extra>")) %>%
      add_trace(y = d[[used_col]], type = "scatter", mode = "lines+markers",
                line = list(color = burgundy, width = 2.5),
                marker = list(color = burgundy, size = 6), name = "Used Vehicle Avg Price",
                hovertemplate = paste0("Year: %{x}<br>Used: $%{y:,.0f}",
                                       if (real) " (2024$)" else "", "<extra></extra>")) %>%
      plot_layout(title = "", ylab = ylab) %>%
      add_rec_shapes() %>%
      layout(yaxis = list(tickprefix = "$", tickformat = ","))
  })

  output$premium_plot <- renderPlotly({
    # Ratio is the same regardless of inflation adjustment
    prem <- d %>%
      filter(!is.na(avg_price_new), !is.na(avg_price_used)) %>%
      mutate(premium = avg_price_new / avg_price_used)

    plot_ly(prem, x = ~year) %>%
      add_trace(y = ~premium, type = "scatter", mode = "lines+markers",
                line = list(color = teal_light, width = 2.5),
                marker = list(color = teal_light, size = 5),
                name = "New/Used Price Ratio",
                hovertemplate = "Year: %{x}<br>Ratio: %{y:.2f}x<extra></extra>") %>%
      plot_layout(title = "New-to-Used Price Ratio", ylab = "Price Multiple (x)") %>%
      add_rec_shapes()
  })

  output$price_stats <- renderUI({
    real <- input$inflate_prices
    new_col  <- if (real) "avg_price_new_real"  else "avg_price_new"
    used_col <- if (real) "avg_price_used_real" else "avg_price_used"
    suffix   <- if (real) " (2024$)" else ""

    earliest <- head(d %>% filter(!is.na(.data[[new_col]])), 1)
    latest   <- tail(d %>% filter(!is.na(.data[[new_col]])), 1)
    used_earliest <- head(d %>% filter(!is.na(.data[[used_col]])), 1)
    used_latest   <- tail(d %>% filter(!is.na(.data[[used_col]])), 1)

    tags$div(class = "stat-row",
      stat_box_tag(dollar(earliest[[new_col]], accuracy = 1),
                   paste0("New Price", suffix), as.character(earliest$year)),
      stat_box_tag(dollar(latest[[new_col]], accuracy = 1),
                   paste0("New Price", suffix), as.character(latest$year)),
      stat_box_tag(dollar(used_earliest[[used_col]], accuracy = 1),
                   paste0("Used Price", suffix), as.character(used_earliest$year)),
      stat_box_tag(dollar(used_latest[[used_col]], accuracy = 1),
                   paste0("Used Price", suffix), as.character(used_latest$year))
    )
  })

  # ==========================================
  # Section 4: Total Market
  # ==========================================
  output$total_badge <- renderUI({
    if (input$inflate_total) tags$span(class = "inflation-badge", "2024 dollars")
  })

  output$total_subtitle <- renderUI({
    if (input$inflate_total) {
      tags$p(class = "section-subtitle", "Total U.S. vehicle market volume and value (inflation-adjusted to 2024 dollars).")
    } else {
      tags$p(class = "section-subtitle", "Total U.S. vehicle market volume and value.")
    }
  })

  output$total_plot <- renderPlotly({
    plot_ly(d, x = ~year) %>%
      add_trace(y = ~new_sales_and_leases, type = "scatter", mode = "lines+markers",
                line = list(color = teal, width = 2.5),
                marker = list(color = teal, size = 5), name = "New Vehicles",
                hovertemplate = "Year: %{x}<br>New: %{y:,.0f}K<extra></extra>") %>%
      add_trace(y = ~used_sales, type = "scatter", mode = "lines+markers",
                line = list(color = burgundy, width = 2.5),
                marker = list(color = burgundy, size = 5), name = "Used Vehicles",
                hovertemplate = "Year: %{x}<br>Used: %{y:,.0f}K<extra></extra>") %>%
      plot_layout(title = "", ylab = "Vehicle Sales (thousands)") %>%
      add_rec_shapes()
  })

  output$value_plot <- renderPlotly({
    real <- input$inflate_total
    new_col  <- if (real) "new_value_real"  else "new_value_billions"
    used_col <- if (real) "used_value_real" else "used_value_billions"
    ylab     <- if (real) "Value (2024 $ billions)" else "Value ($ billions)"
    title    <- if (real) "Market Value (2024 $ Billions)" else "Market Value ($ Billions)"

    plot_ly(d, x = ~year) %>%
      add_trace(y = d[[new_col]], type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = "rgba(0,128,128,0.5)",
                name = "New Vehicle Value",
                hovertemplate = paste0("Year: %{x}<br>New: $%{y:,.1f}B",
                                       if (real) " (2024$)" else "", "<extra></extra>")) %>%
      add_trace(y = d[[used_col]], type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = "rgba(114,47,55,0.5)",
                name = "Used Vehicle Value",
                hovertemplate = paste0("Year: %{x}<br>Used: $%{y:,.1f}B",
                                       if (real) " (2024$)" else "", "<extra></extra>")) %>%
      plot_layout(title = title, ylab = ylab) %>%
      add_rec_shapes() %>%
      layout(yaxis = list(tickprefix = "$"))
  })

  output$total_stats <- renderUI({
    real <- input$inflate_total
    val_col <- if (real) "new_value_real" else "new_value_billions"
    suffix  <- if (real) " (2024$)" else ""

    earliest <- head(d, 1)
    latest   <- tail(d, 1)
    val_earliest <- head(d %>% filter(!is.na(.data[[val_col]])), 1)
    val_latest   <- tail(d %>% filter(!is.na(.data[[val_col]])), 1)

    tags$div(class = "stat-row",
      stat_box_tag(paste0(comma(round(earliest$new_sales_and_leases)), "K"),
                   "New Sales", as.character(earliest$year)),
      stat_box_tag(paste0(comma(round(latest$new_sales_and_leases)), "K"),
                   "New Sales", as.character(latest$year)),
      stat_box_tag(paste0("$", round(val_earliest[[val_col]], 0), "B"),
                   paste0("Market Value", suffix), as.character(val_earliest$year)),
      stat_box_tag(paste0("$", round(val_latest[[val_col]], 0), "B"),
                   paste0("Market Value", suffix), as.character(val_latest$year))
    )
  })
}

shinyApp(ui, server)
