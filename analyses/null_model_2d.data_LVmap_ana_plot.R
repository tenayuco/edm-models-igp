
#======================CODE TO ANALYZE THE LV LIST, AND DO THE [PLOTS]=====
#====================================================
page_width <- 8.5
num_enemigos <- 6
kernel_chosen <- "state" #for theplots
seeds_used <- 30 


###check before running this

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

if(file.exists(paste0(out_subfolder, "RMSE_", model_used, "_numseed_",seeds_used,".csv"))){
  print("this file x exist already, check before overwriting")
}else{

  write.csv(RMSE_DF_LV,file = paste0(out_subfolder, "RMSE_", model_used, "_numseed_",seeds_used,".csv"
    )
  )
}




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

if(file.exists(paste0(out_subfolder, "RMSE_", model_used, "_numseed_",seeds_used,".csv"))){
  print("this file y exist already, check before overwriting")
}else{

  write.csv(RMSE_DF_LV,file = paste0(out_subfolder, "RMSE_", model_used, "_numseed_",seeds_used,".csv"
    )
  )
}


####Now we have the dataframes

###or import directly the files 
RMSE_DF_LV <-  RMSE_DF_LV |> 
  dplyr::mutate(model = "lv_model")

RMSE_DF_NULL <-  RMSE_DF_NULL|> 
  dplyr::mutate(model = "intra_null_model")
##########NOW THE PLOTSS

#now we merge all the seeds, but we group by enem, theta and model

RMSE_SUM_LV <-  RMSE_DF_LV |> 
  dplyr::ungroup() |> 
  dplyr::group_by(enem, theta_v, model)|> 
  dplyr::summarise(rmse_mean = mean(RMSE),
 rmse_sd = sd(RMSE))

RMSE_SUM_NULL <-  RMSE_DF_NULL |> 
  dplyr::ungroup() |> 
  dplyr::group_by(enem, theta_v, model)|> 
  dplyr::summarise(rmse_mean = mean(RMSE),
 rmse_sd = sd(RMSE))

RMSE_SUM <- rbind(RMSE_SUM_LV, RMSE_SUM_NULL)

##ggplot line

##now we take the data pred and chck for the mand and max value of NE p
DATA_PRED <- readr::read_csv("data/data_pred.csv")
DATA_PRED_MAX_MEAN <- DATA_PRED |>
  dplyr::select(-R) |>
  dplyr::group_by(enem) |>
  dplyr::summarise(
    maxVar  = max(c(X, Y),   na.rm = TRUE),
    meanVar = mean(c(X, Y),  na.rm = TRUE),
    .groups = "drop"
  )

#now we add this value 
RMSE_SUM <- dplyr::left_join(RMSE_SUM, DATA_PRED_MAX, by= "enem")

#and we add a rmese mean normalized by it
RMSE_SUM <- RMSE_SUM |> 
  dplyr::mutate(rmse_mean_norm = rmse_mean/maxVar, 
  rmse_sd_norm = rmse_sd/maxVar)

#Now I want to know what is this RMSE per model, and waht is the theta associe
#assuming we merge aall the dataseries (and then in the analisis we will use this satandar theta)

# 1. One minimum per enem x model
RMSE_mins <- RMSE_SUM |>
  dplyr::group_by(enem, model) |>
  dplyr::slice_min(rmse_mean_norm, n = 1, with_ties = FALSE) |>
  dplyr::ungroup()

RMSE_mins <- RMSE_mins |> dplyr::mutate_if(is.numeric, signif, digits = 3)

utils::write.csv(RMSE_mins , paste0(out_subfolder, "RMSE_general_rmsemin_theta", seeds_used, ".csv"), row.names = FALSE)

#PLOT



RMSE_SUM <- RMSE_SUM |> dplyr::filter(theta_v < 1)|>
  dplyr::mutate(rmse_sd_norm = ifelse(model=="lv_model", 0, rmse_sd_norm),
rmse_sd = ifelse(model=="lv_model", 0, rmse_sd))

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



#######ANOTHER PLOT. NOw we do the comparison per seed 



RMSE_MIN_LV_SEED <-  RMSE_DF_LV |> 
  dplyr::ungroup() |> 
  dplyr::group_by(enem, numSeed)|> 
  dplyr::slice_min(RMSE, n = 1, with_ties = FALSE)

RMSE_MIN_NULL_SEED <-  RMSE_DF_NULL |> 
  dplyr::ungroup() |> 
  dplyr::group_by(enem, numSeed)|> 
  dplyr::slice_min(RMSE, n = 1, with_ties = FALSE)

#suggest by deepseek
RMSE_DIF_SEED <- dplyr::inner_join(
  RMSE_MIN_LV_SEED   |> dplyr::select(enem, numSeed, rmse_lv   = RMSE),
  RMSE_MIN_NULL_SEED |> dplyr::select(enem, numSeed, rmse_null = RMSE),
  by = c("enem", "numSeed")
) |>
  dplyr::mutate(rmse_dif = rmse_null - rmse_lv)


RMSE_DIF_SEED <- dplyr::left_join(RMSE_DIF_SEED, DATA_PRED_MAX, by= "enem")

RMSE_DIF_SEED <- RMSE_DIF_SEED |> 
  dplyr::mutate(rmse_dif_norm = rmse_dif/maxVar)


mean_df <- RMSE_DIF_SEED |>
  dplyr::ungroup() |> 
  dplyr::group_by(enem) |>
  dplyr::summarise(mean_dif = mean(rmse_dif_norm, na.rm = TRUE), .groups = "drop")

RMSE_PLOT_SEED <- RMSE_DIF_SEED |>
  dplyr::group_by(enem) |>
  dplyr:: mutate(
    numSeed  = factor(numSeed),
    fill_col = ifelse(rmse_dif_norm > 0, "LV_better", "NULL_better"),
    numSeed  = forcats::fct_reorder(numSeed, rmse_dif_norm, .desc = TRUE)
  ) |>
  dplyr::ungroup()|>

ggplot(aes(x=numSeed, y= rmse_dif_norm, fill = fill_col)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, colour = "black", linewidth = 0.6) +
  geom_hline(data = mean_df, aes(yintercept = mean_dif),
             colour = "blue", linetype = "dashed", linewidth = 0.8,
             inherit.aes = FALSE) +
  scale_fill_manual(
    values = c("LV_better" = "darkred", "NULL_better" = "grey60"), name = NULL
  ) +
  facet_wrap(~ enem, scales = "free_x") +
  labs(x = "Seed", y = "RMSE difference (NULL - LV)",
       title = "RMSE difference per seed (dashed = mean per scenario)") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")



######CODE TO HAVE THE TABLE RMSE (but is it somewherre else)

RMSE_MIN_SEED <- rbind(RMSE_MIN_LV_SEED, RMSE_MIN_NULL_SEED)

RMSE_MIN_SEED <- RMSE_MIN_SEED |> 
  dplyr::group_by(enem, model) |> 
  dplyr::summarise(rmse_mean = mean(RMSE),
  rmse_sd = sd(RMSE), theta_mean = mean(theta_v),
  theta_sd = sd(theta_v))|> 
  dplyr::ungroup()

RMSE_MIN_SEED <- RMSE_MIN_SEED |> 
  dplyr::left_join(DATA_PRED_MAX,RMSE_MIN_SEED, by= "enem")|> 
  dplyr::mutate(rmse_mean_norm = rmse_mean/maxVar, 
  rmse_sd_norm = rmse_sd/maxVar)


RMSE_MIN_SEED <- RMSE_MIN_SEED |> dplyr::mutate_if(is.numeric, signif, digits = 3)

utils::write.csv(RMSE_MIN_SEED , paste0(out_subfolder, "FULL_RMSE_MIN", seeds_used, ".csv"), row.names = FALSE)

