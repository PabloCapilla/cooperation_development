##
## file to generate Figure 1

## libraries
library(ggplot2)
library(cowplot)

## read individual panels
fig1b <- readRDS(file = './plots/Fig_1b.RDS')
fig1a <- readRDS(file = './plots/Fig_1a.RDS')


panel_figure1 <- ggdraw() +
  draw_plot(fig1a, x = 0.00, y = 0.00, width = 0.50, height = 1.00) +
  draw_plot(fig1b, x = 0.50, y = 0.00, width = 0.50, height = 1.00) +
  draw_plot_label(
    label = c("a", "b"),
    size = 25,
    x = c(0.40, 0.90),
    y = c(1.00, 1.00)
  )

ggsave(
  filename = './plots/Figure_1.png',
  plot = panel_figure1,
  device = 'png',
  width = 160,
  height = 100,
  units = 'mm'
)
