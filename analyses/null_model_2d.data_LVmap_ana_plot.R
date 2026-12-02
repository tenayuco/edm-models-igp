
#======================CODE TO ANALYZE THE LV LIST, AND DO THE [PLOTS]=====
#====================================================
page_width <- 8.5

num_enemigos <- 6
kernel_chosen <- "state" #for theplots
seeds_used <- 30 

#choose model to extract only the CV values


#######3
model_used <- "LV_model"

used_subfolder <- "LV_MAP/real.data/not_normalized/"
out_subfolder <- paste0("./outputs/", used_subfolder)
fig_subfolder <- paste0("./figures/", used_subfolder)

#============================================================================
##check this and tun

RMSE_DF_LV <- extract_null_treatment(out_subfolder = out_subfolder, max_seed = seeds_used
  ) ##generates the file  (that you can download late just to run the full parameters, but chose how many simulaciones!)
  print(head(RMSE_DF_LV))

  write.csv(RMSE_DF_LV,file = paste0(out_subfolder, "RMSE_", model_used, "_numseed_",seeds_used,".csv"
    )
  )




#######3
model_used <- "null_model"

used_subfolder <- "LV_MAP/real.data/not_normalized_nullmodel/"
out_subfolder <- paste0("./outputs/", used_subfolder)
fig_subfolder <- paste0("./figures/", used_subfolder)

#============================================================================
##check this and tun

RMSE_DF_NULL <- extract_null_treatment(out_subfolder = out_subfolder, max_seed = seeds_used
  ) ##generates the file  (that you can download late just to run the full parameters, but chose how many simulaciones!)
  print(head(RMSE_DF_NULL))

  write.csv(RMSE_DF_NULL,file = paste0(out_subfolder, "RMSE_", model_used, "_numseed_",seeds_used,".csv"
    )
  )



##########NOW THE PLOTSS

RMSE_SUM_LV <-  RMSE_DF_LV |> 
  dplyr::ungroup() |> 
  dplyr::group_by(enem, theta_v)|> 
  dplyr::summarise(rmse_mean = mean(RMSE),
 rmse_sd = sd(RMSE))|> 
  dplyr::mutate(model = "lv_model")

RMSE_SUM_NULL <-  RMSE_DF_NULL |> 
  dplyr::ungroup() |> 
  dplyr::group_by(enem, theta_v)|> 
  dplyr::summarise(rmse_mean = mean(RMSE),
 rmse_sd = sd(RMSE))|> 
  dplyr::mutate(model = "intra_null_model")

RMSE_SUM <- rbind(RMSE_SUM_LV, RMSE_SUM_NULL)

##ggplot line


DATA_PRED <- readr::read_csv("data/data_pred.csv")
DATA_PRED_MAX <- DATA_PRED |>
  dplyr::select(!(R))|>
  dplyr::group_by(enem) |> 
  dplyr::summarise(maxVar = max(X, Y))

RMSE_SUM <- dplyr::left_join(RMSE_SUM, DATA_PRED_MAX, by= "enem")

RMSE_SUM <- RMSE_SUM |> 
  dplyr::mutate(rmse_mean_norm = rmse_mean/maxVar, 
  rmse_sd_norm = rmse_sd/maxVar)


utils::write.csv(RMSE_SUM , paste0(out_subfolder, "FULL_RMSE_SUM", seeds_used, ".csv"), row.names = FALSE)



#PLOTTIN SECTIOP

RMSE_SUM <- RMSE_SUM |> dplyr::filter(theta_v < 1)|>
  dplyr::mutate(rmse_sd_norm = ifelse(model=="lv_model", 0, rmse_sd_norm),
rmse_sd = ifelse(model=="lv_model", 0, rmse_sd))





# 1. One minimum per enem x model
RMSE_mins <- RMSE_SUM |>
  dplyr::group_by(enem, model) |>
  dplyr::slice_min(rmse_mean_norm, n = 1, with_ties = FALSE) |>
  dplyr::ungroup()


#PLOT

PLOT_RMSE_THETA_FULL <- ggplot(RMSE_SUM, aes(x = theta_v, y = rmse_mean_norm)) +
  geom_ribbon(aes(ymin = rmse_mean_norm - 1.96 * rmse_sd_norm,
                  ymax = rmse_mean_norm + 1.96 * rmse_sd_norm,
                  fill = model),
              alpha = 0.2, color = "black", linewidth=0.2) +
  geom_line(aes(color = model), alpha = 1) +

  # marker for the minimum itself
  geom_point(data = RMSE_mins,
             aes(color = model),
             shape = 18, size = 2,
             show.legend = FALSE) +

  scale_fill_manual(values = c(lv_model = "darkred",
                               intra_null_model = "darkgrey")) +
  scale_color_manual(values = c(lv_model = "darkred",
                                intra_null_model = "darkgrey")) +

  facet_wrap(~enem, scales = "free_y") +
    theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) +
    labs(
    x        = expression(theta),      # subscript v
    y        = "Normalized RMSE (mean)",
    fill = "Model used",
    color= "Model used"
  )


ggsave(
   PLOT_RMSE_THETA_FULL,
    filename = paste0(fig_subfolder, "sup_RMSE_theta_null",  ".png"),
    height = page_width*0.5,
    width = page_width*0.95,
    create.dir = T
  )

##save as a full and summarized 





