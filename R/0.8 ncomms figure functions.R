library(ggplot2)

# restyle panel text, grid and margins to journal sizes (5-7 pt)
# base : body text size (pt), title : axis title size (pt)
# usage: p + theme_ncomms()   (add after the panel's own theme() calls)
theme_ncomms <- function(base = 6, title = 7) {
  txt <- element_text(size = base, face = "plain", colour = "black")
  ttl <- element_text(size = title, face = "plain", colour = "black")
  theme(
    # font family left to the device: Arial via cairo_pdf in
    # save_ncomms_figure(), so screen previews give no font warnings
    text               = element_text(size = base),
    plot.title         = element_text(size = title, face = "plain",
                                      hjust = 0.5),
    axis.title.x       = ttl,
    axis.title.y       = ttl,
    axis.text.x        = txt,
    axis.text.y        = txt,
    legend.title       = txt,
    legend.text        = txt,
    strip.text.x       = txt,
    strip.text.y       = txt,
    strip.text.y.left  = txt,
    strip.text.y.right = txt,
    plot.tag           = element_text(size = title, face = "bold"),
    legend.key.size    = unit(3, "mm"),
    legend.margin      = margin(0, 0, 0, 0),
    panel.grid.minor   = element_blank(),
    panel.grid.major   = element_line(linewidth = 0.15, colour = "grey90"),
    plot.margin        = margin(1, 1, 1, 1, "mm")
  )
}

# add latitude/longitude labels and crop map to mainland Africa
# xlim : longitude limits (degrees), ylim : latitude limits (degrees)
# usage: map + theme_ncomms() + map_axes_ncomms()
map_axes_ncomms <- function(xlim = c(-18, 52), ylim = c(-35, 38)) {
  list(
    coord_sf(xlim = xlim, ylim = ylim, expand = FALSE),
    scale_x_continuous(breaks = seq(-15, 45, 15)),
    scale_y_continuous(breaks = seq(-30, 30, 15)),
    theme(
      axis.text.x       = element_text(size = 5),
      axis.text.y       = element_text(size = 5),
      axis.ticks        = element_line(linewidth = 0.15, colour = "grey40"),
      axis.ticks.length = unit(0.5, "mm"),
      panel.grid.major  = element_line(linewidth = 0.1, colour = "grey85"),
      panel.border      = element_rect(fill = NA, linewidth = 0.2,
                                       colour = "grey40")
    )
  )
}

# save a finished panel object as .rds for figure assembly
# p : ggplot or patchwork object, name : panel file name stem
# usage: save_ncomms_panel(plot, "fig2c_total_tests")
save_ncomms_panel <- function(p, name) {
  out <- here::here("outputs/ncomms/panels",
                    paste0(name, ".rds"))
  saveRDS(p, out)
  invisible(out)
}

# read a saved panel object back for figure assembly
# name : panel file name stem
# usage: read_ncomms_panel("fig2c_total_tests")
read_ncomms_panel <- function(name) {
  readRDS(here::here("outputs/ncomms/panels",
                     paste0(name, ".rds")))
}

# write one assembled figure as editable vector PDF at print size
# p : assembled patchwork figure, name : output file name stem,
# height : figure height (mm), width : figure width (mm)
# usage: save_ncomms_figure(fig2, "Figure 2", height = 155)
save_ncomms_figure <- function(p, name, height, width = 180) {
  stopifnot(width <= 180, height <= 225)
  out <- here::here("outputs/ncomms/figures",
                    paste0(name, ".pdf"))
  ggsave(filename = out, plot = p, device = grDevices::cairo_pdf,
         width = width, height = height, units = "mm", bg = "white",
         family = "Arial")
  invisible(out)
}

# extract the legend (guide-box) grob from a ggplot for shared legends
# p : ggplot with visible legend
# usage: wrap_elements(full = get_legend_grob(p_leg))
get_legend_grob <- function(p) {
  g    <- ggplotGrob(p)
  nm   <- vapply(g$grobs, function(z) z$name, character(1))
  idx  <- grep("guide-box", nm)
  keep <- idx[!vapply(g$grobs[idx], inherits, logical(1), "zeroGrob")]
  if (length(keep) == 0) keep <- idx            # fallback for older ggplot2
  g$grobs[[keep[1]]]
}

# ---- original-look styling, applied at assembly (3.7) -----------------------

# restore original look (bold titles, grey ticks, grids) within 5-8 pt
# base : tick label size (pt), title : title size (pt), minor : minor grid
# usage: p + theme_orig()   or   patchwork & theme_orig()
theme_orig <- function(base = 6, title = 7, minor = TRUE) {
  grid_minor <- if (minor) {
    element_line(colour = "grey94", linewidth = 0.12)
  } else {
    element_blank()
  }
  theme(
    plot.title       = element_text(size = title, face = "bold", hjust = 0.5,
                                    lineheight = 0.95,
                                    margin = margin(0, 0, 1.5, 0, "mm")),
    axis.title.x     = element_text(size = title),
    axis.title.y     = element_text(size = title),
    axis.text.x      = element_text(size = base, colour = "grey30"),
    axis.text.y      = element_text(size = base, colour = "grey30"),
    legend.title     = element_text(size = title),
    legend.text      = element_text(size = base),
    legend.key.size  = unit(3.5, "mm"),
    panel.grid.major = element_line(colour = "grey88", linewidth = 0.2),
    panel.grid.minor = grid_minor,
    plot.tag         = element_text(size = 8, face = "bold"),
    plot.margin      = margin(1.5, 1.5, 1.5, 1.5, "mm")
  )
}

# give a saved panel its title, panel letter and original look
# p : saved panel, title : panel title, tag : panel letter,
# map : smaller lat/long text, minor : minor grid lines
# usage: style_panel(rp("fig2c_total_tests"), "Total tests", "c")
style_panel <- function(p, title = NULL, tag = NULL, map = FALSE,
                        minor = TRUE) {
  out <- p + labs(title = title, tag = tag) + theme_orig(minor = minor)
  if (map) {
    out <- out + theme(axis.text.x = element_text(size = 5),
                       axis.text.y = element_text(size = 5))
  }
  out
}

# take a panel's legend as its own horizontal patchwork element
# p : panel with legend, key : key height (mm), key_w : key width (mm)
# usage: legend_patch(f2a, key = 4)   (colourbar length = 5 x key_w)
legend_patch <- function(p, key = 3.5, key_w = key) {
  g <- get_legend_grob(
    p + theme_orig() +
      theme(legend.position   = "bottom",
            legend.box        = "horizontal",
            legend.key.height = unit(key, "mm"),
            legend.key.width  = unit(key_w, "mm"))
  )
  patchwork::wrap_elements(full = g)
}

# wrap a multi-plot block as one titled, lettered figure panel
# x : patchwork block, title : block title, tag : panel letter
# usage: wrap_titled(e_block, "Excess years ...", "e")
wrap_titled <- function(x, title = NULL, tag = NULL) {
  patchwork::wrap_elements(plot = x) +
    labs(title = title, tag = tag) +
    theme_void() +
    theme(plot.title = element_text(size = 7, face = "bold", hjust = 0.5,
                                    lineheight = 0.95,
                                    margin = margin(0, 0, 1.5, 0, "mm")),
          plot.tag   = element_text(size = 8, face = "bold"))
}

# write one supplementary figure as a PNG at print size
# p : assembled figure, name : file name stem, height : height (mm),
# width : width (mm), dpi : resolution (dots per inch)
# usage: save_supp_figure(s3, "Supplementary Figure S3", height = 150)
save_supp_figure <- function(p, name, height, width = 180, dpi = 600) {
  stopifnot(width <= 180, height <= 225)
  out <- here::here("outputs/ncomms/supplement",
                    paste0(name, ".png"))
  ggsave(filename = out, plot = p, device = grDevices::png, type = "cairo",
         width = width, height = height, units = "mm", dpi = dpi,
         bg = "white", family = "Arial")
  invisible(out)
}

# ---- source data: plotted data per panel, for 3.9 --------------------------

# save the minimal data drawn in a panel for source data
# d : data frame as plotted, name : panel file name stem
# usage: save_ncomms_data(fig2c_dat, "fig2c_total_tests")
save_ncomms_data <- function(d, name) {
  out <- here::here("outputs/ncomms/source_data",
                    paste0(name, ".rds"))
  saveRDS(as.data.frame(d), out)
  invisible(out)
}

# read one panel's saved plotted data back for the source data workbook
# name : panel file name stem
# usage: read_ncomms_data("fig2c_total_tests")
read_ncomms_data <- function(name) {
  readRDS(here::here("outputs/ncomms/source_data",
                     paste0(name, ".rds")))
}
