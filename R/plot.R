#' Plot mvmt object
#'
#' @description
#' Unified plotting function for mvmt objects. Automatically selects
#' plot type based on stage, or use `type` argument to specify.
#'
#' @param x An mvmt object
#' @param id Character. Plot only this animal/segment ID. If NULL, plots all.
#' @param type Plot type:
#'   \itemize{
#'     \item "auto" - automatic based on stage (default)
#'     \item "trajectory" - spatial trajectory (x, y)
#'     \item "nsd" - NSD time series
#'     \item "both" - trajectory and NSD side by side
#'   }
#' @param color_by Column to color by (unquoted). Default: behavior for training, id for test.
#' @param colors Named vector of colors. If NULL, uses default palette.
#' @param log_scale Logical. Use log scale for NSD? (default: FALSE)
#' @param ... Additional arguments
#'
#' @return A ggplot object (or patchwork for type = "both")
#'
#' @examples
#' plot(wolf)
#' plot(wolf, id = "CZE01")
#' plot(wolf_nsd, type = "nsd")
#' plot(wolf_nsd, id = "AUT01", type = "both")
#'
#' @export
#' @method plot mvmt
plot.mvmt <- function(x,
                      id = NULL,
                      type = "auto",
                      color_by = NULL,
                      colors = NULL,
                      log_scale = FALSE,
                      ...) {

  # Check ggplot2
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' required. Install with: install.packages('ggplot2')")
  }

  # Validate type
  type <- match.arg(type, c("auto", "trajectory", "nsd", "both"))

  # Auto-detect type based on stage
  if (type == "auto") {
    stage <- attr(x, "stage")
    if (stage %in% c("nsd", "segmented", "classified")) {
      type <- "nsd"
    } else {
      type <- "trajectory"
    }
  }

  # Check NSD availability for nsd/both
  if (type %in% c("nsd", "both")) {
    stage <- attr(x, "stage")
    if (!stage %in% c("nsd", "segmented", "classified")) {
      stop("NSD not calculated. Run nsd() first or use type = 'trajectory'.", call. = FALSE)
    }
  }

  # Get data and filter by id
  plot_data <- mvmt_data(x)
  plot_data <- filter_by_id(plot_data, id, x)

  # Determine color variable
  color_var <- get_color_var(x, color_by, plot_data)

  # Get colors - pass color_var to determine appropriate palette
  colors <- get_colors(colors, color_var, plot_data)

  # Generate plot(s)
  if (type == "trajectory") {
    p <- plot_trajectory(plot_data, id, color_var, colors, x, show_legend = TRUE, standalone = TRUE)
  } else if (type == "nsd") {
    p <- plot_nsd_internal(plot_data, id, color_var, colors, log_scale, show_legend = TRUE, standalone = TRUE)
  } else {
    # type == "both"
    if (!requireNamespace("patchwork", quietly = TRUE)) {
      stop("Package 'patchwork' required for type='both'. Install with: install.packages('patchwork')")
    }

    if (!is.null(id)) {
      # Single animal - one combined plot
      p_traj <- plot_trajectory(plot_data, id, color_var, colors, x, show_legend = FALSE, standalone = FALSE)
      p_nsd <- plot_nsd_internal(plot_data, id, color_var, colors, log_scale, show_legend = TRUE, standalone = FALSE)

      p <- patchwork::wrap_plots(p_traj, p_nsd, ncol = 2) +
        patchwork::plot_layout(guides = "collect") +
        patchwork::plot_annotation(
          title = id,
          theme = ggplot2::theme(
            plot.title = ggplot2::element_text(face = "bold", size = 18, hjust = 0),
            legend.position = "bottom"
          )
        ) &
        ggplot2::theme(legend.position = "bottom")
    } else {
      # All animals - faceted
      if (isTRUE(attr(x, "training"))) {
        all_ids <- unique(plot_data$id)
      } else {
        all_ids <- unique(plot_data$id)
      }

      # Create list of combined plots for each animal
      plot_list <- lapply(all_ids, function(aid) {
        animal_data <- plot_data[plot_data$id == aid, ]

        p_traj <- plot_trajectory(animal_data, aid, color_var, colors, x, show_legend = FALSE, standalone = FALSE)
        p_nsd <- plot_nsd_internal(animal_data, aid, color_var, colors, log_scale, show_legend = FALSE, standalone = FALSE)

        patchwork::wrap_plots(p_traj, p_nsd, ncol = 2) +
          patchwork::plot_annotation(
            title = aid,
            theme = ggplot2::theme(
              plot.title = ggplot2::element_text(face = "bold", size = 18, hjust = 0)
            )
          )
      })

      # Combine all animal plots vertically
      p <- patchwork::wrap_plots(plot_list, ncol = 1) +
        patchwork::plot_layout(guides = "collect") &
        ggplot2::theme(legend.position = "bottom")
    }
  }

  p
}


# ═══════════════════════════════════════════════════════════════════════════════
# INTERNAL HELPER FUNCTIONS
# ═══════════════════════════════════════════════════════════════════════════════

#' Filter data by ID
#' @noRd
filter_by_id <- function(plot_data, id, x) {
  if (is.null(id)) return(plot_data)

  if (isTRUE(attr(x, "training")) && "segment_id" %in% names(plot_data)) {
    if (id %in% plot_data$segment_id) {
      return(plot_data[plot_data$segment_id == id, ])
    } else if (id %in% plot_data$id) {
      return(plot_data[plot_data$id == id, ])
    }
  } else {
    if (id %in% plot_data$id) {
      return(plot_data[plot_data$id == id, ])
    }
  }
  stop("ID '", id, "' not found.", call. = FALSE)
}


#' Get color variable
#' @noRd
get_color_var <- function(x, color_by, plot_data = NULL) {
  if (!is.null(color_by)) {
    return(rlang::as_name(rlang::enquo(color_by)))
  }

  if (isTRUE(attr(x, "training"))) {
    return("behavior")
  }

  # For test data - use segment if available, otherwise id
  if (!is.null(plot_data) && "segment" %in% names(plot_data)) {
    return("segment")
  }

  return("id")
}


#' Get default colors
#' @noRd
get_colors <- function(colors, color_var = NULL, plot_data = NULL) {
  # User provided colors
  if (!is.null(colors)) {
    return(colors)
  }

  # Default behavior colors
  behavior_colors <- c(
    "residential" = "#2ECC71",
    "dispersal" = "#3498DB",
    "floating" = "#F39C12",
    "migration" = "#9B59B6"
  )

  # If coloring by behavior, use behavior colors
  if (!is.null(color_var) && color_var == "behavior") {
    return(behavior_colors)
  }

  # For segments or id, generate dynamic colors
  if (!is.null(color_var) && !is.null(plot_data) && color_var %in% names(plot_data)) {
    unique_vals <- unique(plot_data[[color_var]])
    n_vals <- length(unique_vals)

    # Use a nice palette
    if (n_vals <= 8) {
      pal <- c("#3498DB", "#2ECC71", "#F39C12", "#9B59B6",
               "#E74C3C", "#1ABC9C", "#34495E", "#E67E22")
    } else {
      pal <- grDevices::hcl.colors(n_vals, palette = "Set2")
    }

    colors <- setNames(pal[1:n_vals], unique_vals)
    return(colors)
  }

  # Fallback
  behavior_colors
}


#' Get common theme
#' @noRd
get_theme <- function(show_legend = TRUE) {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      legend.position = if (show_legend) "bottom" else "none",
      legend.title = ggplot2::element_text(face = "bold", size = 12),
      legend.text = ggplot2::element_text(size = 11),
      legend.key.size = ggplot2::unit(0.8, "cm"),
      plot.title = ggplot2::element_text(
        face = "bold", size = 15, hjust = 0.5,
        margin = ggplot2::margin(b = 10)
      ),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid.major = ggplot2::element_line(color = "gray90", linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(fill = NA, color = "gray40", linewidth = 0.7),
      axis.title = ggplot2::element_text(size = 12, face = "bold"),
      axis.text = ggplot2::element_text(size = 10, color = "gray20")
    )
}


#' Plot trajectory
#' @noRd
plot_trajectory <- function(plot_data, id, color_var, colors, x, show_legend = TRUE, standalone = FALSE) {

  # Title - include ID only for standalone plots
  plot_title <- if (standalone && !is.null(id)) {
    paste("Movement Trajectory -", id)
  } else {
    "Movement Trajectory"
  }

  # Hide legend if only one category
  n_categories <- length(unique(plot_data[[color_var]]))
  if (n_categories <= 1) {
    show_legend <- FALSE
  }

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_path(
      color = "gray80",
      linewidth = 0.8,
      alpha = 0.6
    ) +
    ggplot2::geom_point(
      ggplot2::aes(fill = .data[[color_var]]),
      size = 3.5,
      alpha = 0.9,
      shape = 21,
      color = "white",
      stroke = 0.8
    )

  # Add scale - with labels only for behavior
  if (color_var == "behavior") {
    p <- p + ggplot2::scale_fill_manual(
      values = colors,
      name = "Strategy",
      labels = c(
        "residential" = "Residency",
        "dispersal" = "Dispersal",
        "floating" = "Floating",
        "migration" = "Migration"
      )
    )
  } else {
    p <- p + ggplot2::scale_fill_manual(
      values = colors,
      name = tools::toTitleCase(color_var)
    )
  }

  p <- p +
    ggplot2::labs(
      title = plot_title,
      x = "Easting (m)",
      y = "Northing (m)"
    ) +
    ggplot2::coord_equal() +
    get_theme(show_legend) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1)
    )

  p
}


#' Plot NSD time series
#' @noRd
plot_nsd_internal <- function(plot_data, id, color_var, colors, log_scale, show_legend = TRUE, standalone = FALSE) {

  # Check NSD exists
  if (!"nsd" %in% names(plot_data)) {
    stop("NSD column not found. Run nsd() first.", call. = FALSE)
  }

  # Title - include ID only for standalone plots
  plot_title <- if (standalone && !is.null(id)) {
    paste("Net Squared Displacement -", id)
  } else {
    "Net Squared Displacement"
  }

  # Hide legend if only one category
  n_categories <- length(unique(plot_data[[color_var]]))
  if (n_categories <= 1) {
    show_legend <- FALSE
  }

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = t_days, y = nsd)) +
    ggplot2::geom_point(
      ggplot2::aes(fill = .data[[color_var]]),
      size = 3.5,
      alpha = 0.9,
      shape = 21,
      color = "white",
      stroke = 0.8
    )

  # Add scale - with labels only for behavior
  if (color_var == "behavior") {
    p <- p + ggplot2::scale_fill_manual(
      values = colors,
      name = "Strategy",
      labels = c(
        "residential" = "Residency",
        "dispersal" = "Dispersal",
        "floating" = "Floating",
        "migration" = "Migration"
      )
    )
  } else {
    p <- p + ggplot2::scale_fill_manual(
      values = colors,
      name = tools::toTitleCase(color_var)
    )
  }

  p <- p +
    ggplot2::labs(
      title = plot_title,
      x = "Time (days)",
      y = expression(bold("NSD (km"^2*")"))
    ) +
    get_theme(show_legend)

  # Log scale
  if (log_scale) {
    p <- p + ggplot2::scale_y_log10()
  }

  p
}
