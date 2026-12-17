# ntw viz utils

## scale values and plotting functions for
## consistent-looking plots


# scale values ------------------------------------------------------------

p_scales <- list(
  # axes & trt labels
  xlab_minT = "Minimum larval temperature (°C)",
  xlab_trt = "Temperature treatment (°C)", 
  
  labs_trt = c("260" = "26-26", "419" = "40-19", "426" = "40-26", "433" = "40-33"),
  labs_minT = c("260" = "26", "419" = "19", "426" = "26", "433" = "33"),
  
  # dev plot labels & values
  labs_pop = c("lab" = "Lab", "field" = "Field"),
  labs_trttype = c("ctrl" = "26°C (Control)", "expt" = "40°C (Nighttime\nwarming)"),
  
  cols_trttype = c("ctrl" = "steelblue1", "expt" = "#FEB24C"),
  shp_pop = c(`lab` = 16, `field` = 17),
  lty_pop = c(`lab` = "solid", `field` = "dashed"),
  
  facs_sex = c(`f` = "Female", `m` = "Male"),
  facs_pop = c(`lab` = "Lab", `field` = "Field"),
  
  # reproduction plot labels & values
  labs_trtmate = c("both" = "Both", "f" = "Female", "m" = "Male", "neither" = "Neither\n(Control)"),
  
  cols_trtsex = c("both" = "slateblue2", "f" = "maroon2", "m" = "deepskyblue", 
                  "neither" = "slateblue4"),
  shp_trtsex = c("both" = 16, "f" = 17, "m" = 15, "neither" = 1),
  lty_trtsex = c("both" = "solid", "f" = "dashed", "m" = "dotdash", "neither" = "blank")
)


# plot/legend functions ----------------------------------------------------------

# development plots (pop vs trt.type by minT)
Plot_Dev <- function(df){
  df %>%
    ggplot(data = df %>% arrange(desc(trt)), # plot ctrl over NTW if overplotted
           mapping = aes(x = trt.minT,
                         shape = pop,
                         lty = pop,
                         col = trt.type,
                         group = interaction(pop, trt.type)
           )) +
    labs(lty = "Population", shape = "Population",
         col = "Maximum larval\ntemperature",
         x = p_scales$xlab_minT
    ) +
    scale_color_manual(values = p_scales$cols_trttype,  
                       labels = p_scales$labs_trttype) +
    scale_shape_manual(values = p_scales$shp_pop,
                       labels = p_scales$labs_pop) +
    scale_linetype_manual(values = p_scales$lty_pop,
                          labels = p_scales$labs_pop) +
    scale_x_discrete(labels = p_scales$labs_minT) +
    guides(color = guide_legend(override.aes = list(alpha = 1, size = 2),
                                order = 1),
           shape = guide_legend(override.aes = list(alpha = 1, size = 2,
                                                    linetype = c("solid", "255F")),
                                order = 2),
           lty = guide_legend(order = 2),
           size = guide_legend(override.aes = list(alpha = 0.65,
                                                   linetype = 0),
                               order = 3)
    ) +
    theme_bw() 
}

Plot_Fit <- function(df){
  df %>%
    ggplot(aes(x = trt.minT, col = mate.trt)) +
    scale_color_manual(values = p_scales$cols_trtsex, 
                       labels = p_scales$labs_trtmate) +
    scale_x_discrete(labels = p_scales$labs_trt) +
    labs(col = "Heat-treated parent",
         x = p_scales$xlab_minT) +
    facet_wrap(~year) +
    theme_bw() +
    theme(legend.position = "top",
          legend.box = "vertical",
          legend.margin = margin()) +
    guides(color = guide_legend(order = 1),
           size = guide_legend(order = 2))
}