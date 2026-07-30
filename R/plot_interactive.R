#' Interactive NSD Plot
#'
#' @description
#' Creates an interactive plotly visualization of NSD time series.
#' Features include zoom, pan, hover info, and Y-axis range buttons.
#'
#' @param data An mvmt object (after nsd())
#' @param id Character. Animal ID to plot. Required.
#' @param color_by Column to color by. Default: "segment" if available,
#'   "strategy" for profile, or NSD gradient.
#' @param colors Named vector of colors. If NULL, uses automatic palette.
#' @param show_buttons Show Y-axis range selector buttons? (default: TRUE)
#' @param show_breakpoints Show breakpoint lines? (default: TRUE, if available)
#' @param trim_outliers Trim Y-axis to 99th percentile? (default: TRUE)
#' @param title Plot title. If NULL, uses ID.
#'
#' @return A plotly object
#'
#' @details
#' The interactive plot includes:
#' \itemize{
#'   \item Zoom and pan functionality
#'   \item Hover tooltips with date, day, and NSD
#'   \item X-axis range slider
#'   \item Y-axis range preset buttons (0-50, 0-100, etc.)
#'   \item Breakpoint vertical lines (if data is segmented)
#' }
#'
#' @examples
#' \dontrun{
#' wolf |> centroids() |> nsd() |> plot_interactive(id = "36930")
#' }
#'
#' @export
plot_interactive <- function(data,
                             id,
                             color_by = NULL,
                             colors = NULL,
                             show_buttons = TRUE,
                             show_breakpoints = TRUE,
                             trim_outliers = TRUE,
                             title = NULL) {

  # ---------------------------------------------------------------------------
  # VALIDATION
  # ---------------------------------------------------------------------------

  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("Package 'plotly' required. Install with: install.packages('plotly')",
         call. = FALSE)
  }

  # Check stage
  stage <- attr(data, "stage")
  if (!stage %in% c("nsd", "segmented", "classified")) {
    stop("Run nsd() first. Current stage: ", stage, call. = FALSE)
  }

  # Check id
  if (missing(id) || is.null(id)) {
    stop("Specify 'id' - the animal to plot.", call. = FALSE)
  }

  if (!id %in% names(data) || id == ".summary") {
    stop("ID '", id, "' not found.", call. = FALSE)
  }

  # ---------------------------------------------------------------------------
  # EXTRACT DATA
  # ---------------------------------------------------------------------------

  plot_data <- data[[id]]

  if (!"nsd" %in% names(plot_data)) {
    stop("NSD column not found. Run nsd() first.", call. = FALSE)
  }

  # Title
  if (is.null(title)) {
    title <- paste("Interactive NSD -", id)
  }

  # ---------------------------------------------------------------------------
  # DETERMINE COLORING
  # ---------------------------------------------------------------------------

  has_segment <- "segment" %in% names(plot_data)
  has_strategy <- "strategy" %in% names(plot_data)

  if (is.null(color_by)) {
    if (has_segment) {
      color_var <- "segment"
    } else if (has_strategy) {
      color_var <- "strategy"
    } else {
      color_var <- NULL  # Use NSD gradient
    }
  } else {
    color_var <- color_by
  }

  # Default colors - auto-assign from palette based on unique values
  palette <- c(
    "#3498DB", "#2ECC71", "#F39C12", "#9B59B6",
    "#E74C3C", "#1ABC9C", "#34495E", "#E67E22",
    "#95A5A6", "#D35400"
  )

  if (is.null(colors)) {
    if (!is.null(color_var) && color_var %in% names(plot_data)) {
      unique_vals <- as.character(unique(plot_data[[color_var]]))
      colors <- setNames(palette[seq_along(unique_vals)], unique_vals)
    } else {
      colors <- palette
    }
  }

  # ---------------------------------------------------------------------------
  # PREPARE PLOT DATA
  # ---------------------------------------------------------------------------

  # Format date for hover
  if ("timestamp" %in% names(plot_data)) {
    plot_data$date_text <- format(plot_data$timestamp, "%Y-%m-%d")
  } else {
    plot_data$date_text <- paste("Day", round(plot_data$t_days))
  }

  if (!is.null(color_var) && color_var %in% names(plot_data)) {
    # Color by segment or behavior
    p <- plotly::plot_ly(
      plot_data,
      x = ~t_days,
      y = ~nsd,
      color = ~get(color_var),
      colors = colors,
      type = "scatter",
      mode = "markers",
      marker = list(
        size = 8,
        opacity = 0.8,
        line = list(width = 1, color = "white")
      ),
      text = ~date_text,
      customdata = ~get(color_var),
      hovertemplate = paste(
        "<b>Day:</b> %{x:.1f}<br>",
        "<b>Date:</b> %{text}<br>",
        "<b>NSD:</b> %{y:.2f} km\u00b2<br>",
        "<b>", tools::toTitleCase(color_var), ":</b> %{customdata}<br>",
        "<extra></extra>"
      )
    )
  } else {
    # Color by NSD gradient
    p <- plotly::plot_ly(
      plot_data,
      x = ~t_days,
      y = ~nsd,
      type = "scatter",
      mode = "markers",
      marker = list(
        size = 8,
        opacity = 0.8,
        color = ~nsd,
        colorscale = "Viridis",
        showscale = TRUE,
        colorbar = list(title = "NSD (km\u00b2)")
      ),
      text = ~date_text,
      hovertemplate = paste(
        "<b>Day:</b> %{x:.1f}<br>",
        "<b>Date:</b> %{text}<br>",
        "<b>NSD:</b> %{y:.2f} km\u00b2<br>",
        "<extra></extra>"
      )
    )
  }

  # ---------------------------------------------------------------------------
  # BREAKPOINTS
  # ---------------------------------------------------------------------------

  if (show_breakpoints) {
    bp_attr <- attr(data, "breakpoints")
    if (!is.null(bp_attr) && id %in% names(bp_attr)) {
      breakpoints <- bp_attr[[id]]

      if (length(breakpoints) > 0) {
        y_max <- max(plot_data$nsd, na.rm = TRUE)

        for (i in seq_along(breakpoints)) {
          bp <- breakpoints[i]
          p <- p |> plotly::add_trace(
            type = "scatter",
            mode = "lines",
            x = c(bp, bp),
            y = c(0, y_max * 1.05),
            line = list(color = "#E74C3C", dash = "dash", width = 2.5),
            showlegend = FALSE,
            hoverinfo = "text",
            text = paste("BP", i, ":", round(bp, 1), "days"),
            inherit = FALSE
          )
        }
      }
    }
  }

  # ---------------------------------------------------------------------------
  # COLORS
  # ---------------------------------------------------------------------------

  # Calculate Y-axis range
  if (trim_outliers) {
    y_max <- as.numeric(quantile(plot_data$nsd, 0.99, na.rm = TRUE)) * 1.1
  } else {
    y_max <- max(plot_data$nsd, na.rm = TRUE) * 1.05
  }

  # Generate automatic buttons based on data range
  nsd_99 <- as.numeric(quantile(plot_data$nsd, 0.99, na.rm = TRUE))
  nice_values <- c(10, 20, 50, 100, 200, 500, 1000, 2000, 5000,
                   10000, 20000, 50000, 100000)

  # Select values up to ~2x the 99th percentile (ignore extreme outliers)
  relevant_values <- nice_values[nice_values <= nsd_99 * 2]

  # If too few, add at least some basic ones
  if (length(relevant_values) < 3) {
    relevant_values <- nice_values[1:5]
  }

  # Pick ~7 evenly spaced values
  if (length(relevant_values) > 7) {
    idx <- round(seq(1, length(relevant_values), length.out = 7))
    relevant_values <- relevant_values[idx]
  }

  # Create button list
  buttons <- lapply(relevant_values, function(v) {
    list(
      label = paste0("0-", format(v, big.mark = "", scientific = FALSE)),
      method = "relayout",
      args = list(list(yaxis = list(range = c(0, v))))
    )
  })
  # Add Auto button
  buttons <- c(buttons, list(
    list(
      label = "Auto",
      method = "relayout",
      args = list(list(yaxis = list(autorange = TRUE)))
    )
  ))

  title_arg <- if (nzchar(title)) {
    list(text = paste0("<b>", title, "</b>"), x = 0.95, xanchor = "right")
  } else {
    list(text = "", pad = list(t = 0))
  }

  if (show_buttons) {
    p <- p |> plotly::layout(
      title = title_arg,
      xaxis = list(
        title = "Time (days)",
        rangeslider = list(visible = TRUE)
      ),
      yaxis = list(
        title = "NSD (km\u00b2)",
        type = "linear",
        fixedrange = FALSE,
        range = c(0, y_max)
      ),
      dragmode = "zoom",
      hovermode = "closest",
      updatemenus = list(
        list(
          type = "buttons",
          direction = "right",
          x = 0,
          y = 1.15,
          xanchor = "left",
          yanchor = "top",
          buttons = buttons
        )
      )
    )
  } else {
    p <- p |> plotly::layout(
      title = title_arg,
      xaxis = list(
        title = "Time (days)",
        rangeslider = list(visible = TRUE)
      ),
      yaxis = list(
        title = "NSD (km\u00b2)",
        type = "linear",
        fixedrange = FALSE,
        range = c(0, y_max)
      ),
      dragmode = "zoom",
      hovermode = "closest"
    )
  }

  # Configure toolbar
  p <- p |> plotly::config(
    displayModeBar = TRUE,
    modeBarButtonsToRemove = c("lasso2d", "select2d"),
    displaylogo = FALSE
  )

  p
}
