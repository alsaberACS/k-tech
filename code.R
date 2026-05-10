#------------Packages----------------------
library(tidyverse)      # data manipulation & ggplot2  
library(flextable)      # formatted tables  
library(ggpubr)         # publication-ready plots  
library(cowplot)        # plot arrangements  
library(car)            # VIF, diagnostics  
library(Hmisc)          # statistical functions  
library(MASS)           # ordinal regression (polr)  
library(rms)            # regression modeling strategies  
library(robustbase)     # robust regression  
library(sjPlot)         # regression tables  
library(vcd)            # categorical data  
library(performance)    # MODEL DIAGNOSTICS (key package!)  
library(see)            # visualization support for performance  
library(ggfortify)      # autoplot for lm objects  
library(effectsize)     # Cohen's f², etc.  
library(report)         # automated reporting  
library(caret)          # confusion matrices  
library(checkdown)      # interactive exercises  

# set global options  
options(stringsAsFactors = FALSE)  
options("scipen" = 100, "digits" = 12)  


library(flextable)

cross <- table(Genre = slrdata2$Genre, Region = slrdata2$Region)
cross_df <- as.data.frame.matrix(cross)
cross_df <- cbind(Genre = rownames(cross_df), cross_df)
rownames(cross_df) <- NULL

flextable(cross_df) |>
  add_header_row(values = c("", "Region"), colwidths = c(1, ncol(cross_df) - 1)) |>
  theme_vanilla() |>
  bold(part = "header") |>
  align(align = "center", part = "all") |>
  align(j = 1, align = "left", part = "all") |>
  set_caption("Cross Table: Genre × Region") |>
  autofit()


slrdata1 <- base::readRDS("bld.rda")
slrdata2 <- base::readRDS("sld.rda")

View(slrdata2)


library(tidyverse)

# Compute median + 95% CI via bootstrapping
set.seed(7341)
summary_df <- slrdata2 |>
  group_by(Genre, Region) |>
  summarise(
    median_prep = median(Prepositions),
    lower = quantile(Prepositions, 0.25),
    upper = quantile(Prepositions, 0.75),
    n = n(),
    .groups = "drop"
  )

ggplot(summary_df, aes(x = median_prep, y = reorder(Genre, median_prep), color = Region)) +
  # shaded IQR ribbon
  geom_linerange(aes(xmin = lower, xmax = upper),
                 position = position_dodge(width = 0.6),
                 linewidth = 3.5, alpha = 0.25) +
  # point estimates
  geom_point(position = position_dodge(width = 0.6),
             size = 4, shape = 21,
             aes(fill = Region), color = "white", stroke = 0.8) +
  # value labels
  geom_text(aes(label = round(median_prep, 1)),
            position = position_dodge(width = 0.6),
            hjust = -0.45, size = 2.9,
            fontface = "plain", family = "serif") +
  scale_color_manual(values = c("North" = "#2166AC", "South" = "#B2182B")) +
  scale_fill_manual(values  = c("North" = "#2166AC", "South" = "#B2182B")) +
  scale_x_continuous(
    limits = c(60, 215),
    breaks = seq(75, 200, by = 25),
    expand = expansion(mult = c(0.01, 0.08))
  ) +
  labs(
    title    = "Median Preposition Rate by Genre and Region",
    subtitle = "Points indicate medians; shaded ranges span the interquartile range (IQR)",
    x        = "Prepositions per 1,000 Words",
    y        = NULL,
    color    = "Region",
    fill     = "Region",
    caption  = "Source: slrdata2 (N = 537 texts)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title       = element_text(face = "bold", size = 14, hjust = 0, margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 10, color = "gray40", hjust = 0, margin = margin(b = 10)),
    plot.caption     = element_text(size = 8.5, color = "gray50", hjust = 0, margin = margin(t = 8)),
    axis.text.y      = element_text(size = 10),
    axis.text.x      = element_text(size = 10),
    axis.title.x     = element_text(size = 11, margin = margin(t = 8)),
    axis.line        = element_line(color = "gray30", linewidth = 0.4),
    axis.ticks       = element_line(color = "gray30", linewidth = 0.4),
    panel.grid.major.x = element_line(color = "gray88", linewidth = 0.4, linetype = "dashed"),
    legend.position  = c(0.88, 0.08),
    legend.title     = element_text(face = "bold", size = 10),
    legend.text      = element_text(size = 10),
    legend.background = element_rect(fill = "white", color = "gray80", linewidth = 0.4),
    legend.key.size  = unit(0.5, "cm"),
    plot.margin      = margin(15, 20, 10, 10),
    plot.background  = element_rect(fill = "white", color = NA)
  )
