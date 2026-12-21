# ============================================================
# Abstract Sagittal Brain Schematic
# Highlighted Destrieux Atlas Regions
# ============================================================
#
# PURPOSE:
#   Create a clean, conceptual figure highlighting ROIs implicated in 
#   Chapters 1-3 of my dissertation.
#
# IMPORTANT:
#   This is an ABSTRACT SCHEMATIC, not an atlas rendering.
#   The region locations are approximate and are intended to
#   communicate the relative organization of the regions.
#
# REGIONS:
#   Hippocampus
#   Parahippocampal gyrus
#   Retrosplenial cortex
#   Fusiform gyrus
#   Lingual gyrus
#
# ============================================================


# ------------------------------------------------------------
# 1. PACKAGES
# ------------------------------------------------------------

library(tidyverse)
library(ggplot2)


# ------------------------------------------------------------
# 2. CREATE ABSTRACT BRAIN OUTLINE
# ------------------------------------------------------------

brain_outline <- tibble(
  
  x = c(
    0.5, 1.0, 1.8, 2.8, 4.0,
    5.3, 6.6, 7.7, 8.5, 9.0,
    9.4, 9.6, 9.3, 8.8, 8.0,
    7.0, 5.8, 4.6, 3.4, 2.4,
    1.5, 0.8, 0.5
  ),
  
  y = c(
    4.0, 5.2, 6.3, 7.2, 7.8,
    8.0, 7.7, 7.0, 6.0, 4.9,
    3.8, 2.8, 1.8, 1.0, 0.4,
    0.2, 0.1, 0.2, 0.6, 1.4,
    2.2, 3.0, 4.0
  )
)


# ------------------------------------------------------------
# 3. CREATE BRAIN BASE
# ------------------------------------------------------------

brain_base <- brain_outline %>%
  mutate(
    region = "Brain"
  )


# ------------------------------------------------------------
# 4. CREATE SCHEMATIC REGIONS
# ------------------------------------------------------------
#
# These are intentionally simplified shapes.
#
# The locations are approximate:
#
#   Anterior = left
#   Posterior = right
#   Superior = up
#   Inferior = down
#
# ------------------------------------------------------------


# ------------------------------------------------------------
# Hippocampus
# ------------------------------------------------------------

hippocampus <- tibble(
  
  x = c(
    5.2, 5.7, 6.3, 6.7,
    6.5, 6.0, 5.4, 5.0,
    4.9
  ),
  
  y = c(
    1.75, 1.95, 1.9, 1.65,
    1.4, 1.25, 1.3, 1.5,
    1.65
  ),
  
  region = "Hippocampus"
)


# ------------------------------------------------------------
# Parahippocampal gyrus
# ------------------------------------------------------------

phg <- tibble(
  
  x = c(
    4.2, 4.8, 5.4, 6.1,
    6.5, 6.2, 5.5, 4.8,
    4.1
  ),
  
  y = c(
    2.25, 2.35, 2.3, 2.15,
    1.95, 1.75, 1.8, 1.9,
    2.05
  ),
  
  region = "Parahippocampal gyrus"
)


# ------------------------------------------------------------
# Retrosplenial cortex
# ------------------------------------------------------------

rsc <- tibble(
  
  x = c(
    6.9, 7.5, 7.8, 7.6,
    7.2, 6.8
  ),
  
  y = c(
    4.5, 4.75, 4.45, 4.05,
    3.9, 4.1
  ),
  
  region = "Retrosplenial cortex"
)


# ------------------------------------------------------------
# Fusiform gyrus
# ------------------------------------------------------------

fusiform <- tibble(
  
  x = c(
    2.8, 3.5, 4.3, 5.0,
    5.3, 4.7, 3.8, 3.0
  ),
  
  y = c(
    1.0, 1.15, 1.1, 0.95,
    0.72, 0.55, 0.6, 0.75
  ),
  
  region = "Fusiform gyrus"
)


# ------------------------------------------------------------
# Lingual gyrus
# ------------------------------------------------------------

lingual <- tibble(
  
  x = c(
    2.0, 2.7, 3.4, 4.0,
    4.2, 3.7, 3.0, 2.3
  ),
  
  y = c(
    1.65, 1.75, 1.7, 1.55,
    1.35, 1.2, 1.25, 1.4
  ),
  
  region = "Lingual gyrus"
)


# ------------------------------------------------------------
# 5. COMBINE REGION POLYGONS
# ------------------------------------------------------------

regions <- bind_rows(
  hippocampus,
  phg,
  rsc,
  fusiform,
  lingual
)


# ------------------------------------------------------------
# 6. CREATE LABEL POSITIONS
# ------------------------------------------------------------

labels <- tibble(
  
  region = c(
    "Hippocampus",
    "Parahippocampal gyrus",
    "Retrosplenial cortex",
    "Fusiform gyrus",
    "Lingual gyrus"
  ),
  
  x = c(
    5.8,
    5.3,
    7.7,
    3.9,
    3.1
  ),
  
  y = c(
    1.45,
    2.45,
    4.75,
    0.35,
    1.0
  )
)


# ------------------------------------------------------------
# 7. CREATE THE FIGURE
# ------------------------------------------------------------

brain_figure <- ggplot() +
  
  
  # ----------------------------------------------------------
# Brain silhouette
# ----------------------------------------------------------

geom_polygon(
  data = brain_base,
  aes(
    x = x,
    y = y
  ),
  fill = "grey94",
  color = "grey55",
  linewidth = 0.8
) +
  
  
  # ----------------------------------------------------------
# Subtle central boundary / medial surface indication
# ----------------------------------------------------------

geom_curve(
  aes(
    x = 5.8,
    y = 7.7,
    xend = 5.3,
    yend = 0.6
  ),
  curvature = 0.08,
  color = "grey75",
  linewidth = 0.5
) +
  
  
  # ----------------------------------------------------------
# Highlighted regions
# ----------------------------------------------------------

geom_polygon(
  data = regions,
  aes(
    x = x,
    y = y,
    group = region,
    fill = region
  ),
  color = "white",
  linewidth = 0.8,
  alpha = 0.9
) +
  
  
  # ----------------------------------------------------------
# Region labels
# ----------------------------------------------------------

geom_label_repel(
  data = labels,
  aes(
    x = x,
    y = y,
    label = region
  ),
  size = 3.6,
  fontface = "bold",
  color = "grey20",
  fill = "white",
  label.size = 0.25,
  box.padding = 0.6,
  point.padding = 0.3,
  segment.color = "grey50",
  min.segment.length = 0,
  seed = 123
) +
  
  
  # ----------------------------------------------------------
# Color palette
# ----------------------------------------------------------

scale_fill_manual(
  values = c(
    "Hippocampus" = "#A6C2CE",
    "Parahippocampal gyrus" = "#C7A7B4",
    "Retrosplenial cortex" = "#B7B88A",
    "Fusiform gyrus" = "#D3A56F",
    "Lingual gyrus" = "#9FA8C4"
  ),
  guide = "none"
) +
  
  
  # ----------------------------------------------------------
# Title
# ----------------------------------------------------------

labs(
  title = "Regions Associated with Spatial Cognition"
) +
  
  
  # ----------------------------------------------------------
# Coordinate system
# ----------------------------------------------------------

coord_fixed(
  xlim = c(0, 10),
  ylim = c(0, 8.5),
  expand = FALSE
) +
  
  
  # ----------------------------------------------------------
# Clean theme
# ----------------------------------------------------------

theme_void() +
  
  
  theme(
    plot.title = element_text(
      size = 20,
      face = "bold",
      hjust = 0.5,
      color = "grey20"
    ),
    plot.margin = margin(
      15,
      25,
      15,
      25
    )
  )


# ------------------------------------------------------------
# 8. DISPLAY FIGURE
# ------------------------------------------------------------

brain_figure


# ------------------------------------------------------------
# 9. SAVE FIGURE
# ------------------------------------------------------------

ggsave(
  "abstract_brain_regions.png",
  brain_figure,
  width = 10,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  "abstract_brain_regions.pdf",
  brain_figure,
  width = 10,
  height = 7,
  device = cairo_pdf
)