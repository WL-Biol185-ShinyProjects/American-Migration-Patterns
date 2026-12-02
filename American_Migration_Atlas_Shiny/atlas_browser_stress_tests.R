# American Migration Atlas — external browser stress tests
# DOES NOT EDIT app.R, atlas_server.R, atlas_ui.R, or the original CSV data.
# Place this file in the Shiny project folder and run:
#   source("atlas_browser_stress_tests.R")
# New testing-only requirement: shinytest2 (and its Chromium/chromote runtime).
# All results are written to atlas_browser_stress_results.csv.
# Some true Plotly map/scatter point clicks, legends, and hover hit-testing
# still require manual verification (see the 87-case checklist).

if (!requireNamespace("shinytest2", quietly = TRUE)) {
  stop("Install the testing-only package first: install.packages('shinytest2')")
}
if (!file.exists("app.R")) {
  stop("Run this script from your Shiny project directory, alongside app.R")
}

browser_test_main <- function() {
  app <- shinytest2::AppDriver$new(app_dir = ".", width = 1280, height = 900,
                                   expect_values_screenshot_args = FALSE)
  on.exit(app$stop(), add = TRUE)
  results <- data.frame(test = character(), status = character(), detail = character(),
                        stringsAsFactors = FALSE)
  result_file <- "atlas_browser_stress_results.csv"
  check <- function(name, expr) {
    cat("[RUN]", name, "\n")
    problem <- tryCatch({force(expr); NULL}, error = function(e) conditionMessage(e))
    passed <- is.null(problem)
    results <<- rbind(results, data.frame(test = name,
                                          status = if (passed) "PASS" else "FAIL",
                                          detail = if (passed) "" else problem,
                                          stringsAsFactors = FALSE))
    write.csv(results, result_file, row.names = FALSE)
    cat(if (passed) "[PASS] " else "[FAIL] ", name,
        if (passed) "" else paste0(": ", problem), "\n", sep = "")
    invisible(passed)
  }
  expect <- function(ok, reason) if (!isTRUE(ok)) stop(reason, call. = FALSE)
  page <- function(button, expected_page) {
    app$click(input = button, wait_ = FALSE)
    app$wait_for_idle()
    value <- app$get_value(input = "page")
    expect(identical(as.character(value), expected_page),
           paste("Expected page", expected_page, "but got", as.character(value)))
  }
  set_and_wait <- function(...) {
    app$set_inputs(..., wait_ = FALSE)
    app$wait_for_idle()
  }
  visible_error_free <- function() {
    isTRUE(app$get_js("(() => { return Array.from(document.querySelectorAll('.shiny-output-error')).filter(el => { const r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0; }).length === 0; })()"))
  }
  has_chart <- function(id) {
    js <- sprintf("(() => { const el = document.getElementById('%s'); return !!(el && el.data && el.data.length > 0); })()", id)
    isTRUE(app$get_js(js))
  }
  has_dom <- function(selector) {
    js <- sprintf("document.querySelector(%s) !== null", jsonlite::toJSON(selector, auto_unbox = TRUE))
    isTRUE(app$get_js(js))
  }
  check("Homepage navigation initializes on Overview", {
    app$wait_for_idle()
    expect(identical(as.character(app$get_value(input = "page")), "overview"),
           "Initial tab is not Overview")
    expect(has_dom("#state_map"), "Missing state_map DOM element")
    expect(visible_error_free(), "A visible Shiny output error is present")
  })
  check("Map renders Plotly data", {
    page("go_overview", "overview")
    expect(has_chart("state_map"), "Map has no rendered Plotly traces (or DOM probe differs)")
  })
  check("Seven actual sidebar buttons navigate to correct tabs", {
    targets <- c(go_overview="overview", go_explore="explore", go_routes="routes",
                 go_compare="compare", go_trends="trends", go_about="about",
                 go_methods="methods")
    for (button in names(targets)) {
      page(button, targets[[button]])
      expect(visible_error_free(), paste("Visible Shiny error on", targets[[button]]))
    }
  })
  check("Repeated navigation returns to proper active tab", {
    for (i in 1:3) {
      page("go_overview", "overview")
      page("go_explore", "explore")
      page("go_routes", "routes")
      page("go_trends", "trends")
    }
    page("go_overview", "overview")
  })
  check("Active sidebar highlight matches displayed page", {
    page("go_trends", "trends")
    expect(isTRUE(app$get_js("document.getElementById('go_trends').classList.contains('atlas-active')")),
           "Trends tab visible but Trends sidebar button is not active")
    page("go_overview", "overview")
  })
  check("Overview: four IRS periods redraw without visible errors", {
    page("go_overview", "overview")
    for (period in c("1920","2021","2122","2223")) {
      set_and_wait(irs_period=period)
      expect(identical(as.character(app$get_value(input="irs_period")), period),
             paste("IRS selector does not reflect", period))
      expect(visible_error_free(), paste("Visible error for IRS period",period))
    }
  })
  check("Overview: six ACS years redraw without visible errors", {
    page("go_overview", "overview")
    set_and_wait(map_metric="median_household_income")
    for (yr in as.character(2019:2024)) {
      set_and_wait(acs_year=yr)
      expect(identical(as.character(app$get_value(input="acs_year")), yr),
             paste("ACS selector does not reflect", yr))
      expect(visible_error_free(), paste("Visible error for ACS year",yr))
    }
  })
  check("Overview: all 10 map metrics render", {
    page("go_overview", "overview")
    keys <- c("net_per_1000", "net_exemptions", "inflow_per_1000", "outflow_per_1000",
              "population_growth_pct", "median_household_income", "median_home_value",
              "unemployment_pct", "poverty_pct", "rent_share_of_income_pct")
    for (key in keys) {
      set_and_wait(map_metric=key)
      expect(has_chart("state_map"), paste("Map not rendered for",key))
      expect(visible_error_free(), paste("Visible error for map metric",key))
    }
  })
  check("Overview: fast input changes settle on last IRS/ACS/metric", {
    page("go_overview", "overview")
    app$set_inputs(irs_period="1920", wait_=FALSE)
    app$set_inputs(acs_year="2019", wait_=FALSE)
    app$set_inputs(map_metric="net_exemptions", wait_=FALSE)
    app$set_inputs(irs_period="2223", acs_year="2024",
                   map_metric="median_home_value", wait_=FALSE)
    app$wait_for_idle()
    expect(identical(as.character(app$get_value(input="irs_period")), "2223"), "Final IRS input stale")
    expect(identical(as.character(app$get_value(input="acs_year")), "2024"), "Final ACS input stale")
    expect(identical(as.character(app$get_value(input="map_metric")), "median_home_value"), "Final map input stale")
    expect(has_chart("state_map") && visible_error_free(), "Map failed after quick updates")
  })
  check("Explore: all 8 x 5 metric combinations render", {
    page("go_explore", "explore")
    xs <- c("median_household_income","median_home_value","home_income_ratio",
            "median_rent","rent_share_of_income_pct","unemployment_pct",
            "poverty_pct","avg_commute_minutes")
    ys <- c("net_per_1000","inflow_per_1000","outflow_per_1000",
            "net_exemptions","population_growth_pct")
    for (y in ys) for (x in xs) {
      set_and_wait(x_metric=x,y_metric=y)
      expect(has_chart("scatter_plot"), paste("Scatter empty at",x,y))
      expect(visible_error_free(), paste("Visible error in scatter",x,y))
    }
  })
  check("Explore: correlation table and statistics appear", {
    page("go_explore", "explore")
    expect(has_dom("#correlation_table table"), "Correlation DT table not visible")
    expect(nzchar(paste(app$get_text("#scatter_statistics"),collapse=" ")),
           "Correlation statistics are empty")
  })
  check("Explore: scatter CSV reflects chosen columns", {
    page("go_explore", "explore")
    set_and_wait(x_metric="median_household_income",y_metric="net_per_1000",
                 irs_period="2223",acs_year="2024")
    dest <- tempfile(fileext = ".csv")
    downloaded <- app$get_download("download_scatter", filename = dest)
    expect(file.exists(downloaded), "scatter CSV did not download")
    dat <- read.csv(downloaded, check.names=FALSE)
    expect(nrow(dat) == 50L, "Scatter CSV did not contain 50 states")
    expect(all(c("median_household_income","net_per_1000") %in% names(dat)),
           "Scatter CSV columns do not match current factors")
  })
  check("Migration routes: incoming/outgoing data table and plot", {
    page("go_routes", "routes")
    for (period in c("1920","2021","2122","2223")) for (direction in c("in","out")) {
      set_and_wait(route_state="SC", route_direction=direction, irs_period=period)
      expect(has_dom("#route_table table"), paste("Routes table unavailable",period,direction))
      expect(visible_error_free(), paste("Routes output error",period,direction))
    }
  })
  check("Migration routes: switching state repeatedly remains operational", {
    page("go_routes", "routes")
    for (s in c("VA","CA","FL","AK","VT","WY","SC")) {
      set_and_wait(route_state=s)
      expect(identical(as.character(app$get_value(input="route_state")),s),
             paste("Route state selector did not accept",s))
      expect(visible_error_free(), paste("Visible routes error for",s))
    }
  })
  check("Compare states: distinct states render", {
    page("go_compare", "compare")
    set_and_wait(state_a="FL", state_b="CA")
    expect(has_dom("#state_comparison table"), "Comparison table missing")
    expect(visible_error_free(), "Visible error with Florida/California")
  })
  check("Compare states: same state twice (edge case)", {
    page("go_compare", "compare")
    set_and_wait(state_a="FL", state_b="FL")
    expect(has_dom("#state_comparison table"), "Same-state comparison failed to render")
    expect(visible_error_free(), "Same-state comparison showed a Shiny error")
    set_and_wait(state_b="CA")
    expect(visible_error_free(), "Comparison did not recover after changing state")
  })
  check("Trends: 2-point, 4-point, 6-point measures render", {
    page("go_trends", "trends")
    for (key in c("pop_endpoints","net_exemptions","pop_index","acs_population",
                  "median_household_income","avg_commute_minutes")) {
      set_and_wait(trend_metric=key,trend_state_a="FL",trend_state_b="CA")
      expect(has_chart("trend_plot"), paste("Trend Plotly output empty for",key))
      expect(visible_error_free(), paste("Trend error for",key))
    }
  })
  check("Trends: same state twice has no visible error", {
    page("go_trends", "trends")
    set_and_wait(trend_state_a="FL", trend_state_b="FL",trend_metric="net_exemptions")
    expect(has_chart("trend_plot") && visible_error_free(),
           "Trend failed with identical selected states")
  })
  check("Trends ignores global period controls by design", {
    page("go_trends", "trends")
    set_and_wait(trend_metric="net_exemptions", irs_period="1920", acs_year="2019")
    expect(has_chart("trend_plot") && visible_error_free(), "Trends failed after global period changes")
  })
  check("Master CSV reflects current IRS and ACS selection", {
    page("go_overview", "overview")
    set_and_wait(irs_period="2122",acs_year="2020")
    page("go_methods", "methods")
    dest <- tempfile(fileext=".csv")
    downloaded <- app$get_download("download_master", filename=dest)
    expect(file.exists(downloaded), "Master download missing")
    dat <- read.csv(downloaded, stringsAsFactors=FALSE)
    expect(nrow(dat)==50L, "Master export not 50 states")
    expect(all(as.character(dat$irs_period)=="2122"), "Exported IRS period stale")
    expect(all(as.character(dat$acs_year)=="2020"), "Exported ACS reference year stale")
  })
  check("All 15 original CSV downloads produce nonempty files", {
    page("go_methods", "methods")
    for (i in 1:15) {
      dest <- tempfile(fileext=".csv")
      downloaded <- app$get_download(paste0("source_csv_",i), filename=dest)
      expect(file.exists(downloaded) && file.size(downloaded)>0,
             paste("Source CSV",i,"failed to download"))
    }
  })
  check("About us: all three portrait DOM elements exist", {
    page("go_about", "about")
    for (id in c("photo_chacon","photo_kim","photo_salazar")) {
      expect(has_dom(paste0("#",id)), paste("Portrait output missing:",id))
    }
    expect(visible_error_free(), "Visible portrait error")
  })
  check("Small screen: no visible Shiny errors after resizing", {
    page("go_overview", "overview")
    app$set_window_size(width=375, height=850, wait=FALSE)
    app$wait_for_idle()
    expect(visible_error_free(), "Visible error at 375px width")
    app$set_window_size(width=1280, height=900, wait=FALSE)
    app$wait_for_idle()
  })
  check("All pages operational after resize and earlier changes", {
    for (p in c("go_overview","go_explore","go_routes","go_compare","go_trends",
                "go_about","go_methods","go_overview")) {
      key <- sub("^go_", "", p)
      page(p, key)
      expect(visible_error_free(), paste("Error after final navigation to",key))
    }
  })
  
  cat("\nSummary:",sum(results$status=="PASS"),"PASS;",
      sum(results$status=="FAIL"),"FAIL.\n")
  cat("Saved:",normalizePath(result_file),"\n")
  message("NOTE: This script does not physically hit-test Plotly map/scatter points or hover states.")
  message("Perform the manual click tests in the accompanying audit checklist.")
  invisible(results)
}

browser_test_main()
