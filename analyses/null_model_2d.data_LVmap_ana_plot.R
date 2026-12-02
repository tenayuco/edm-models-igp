
#======================CODE TO ANALYZE THE LV LIST, AND DO THE [PLOTS]=====
#====================================================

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
  dplyr::mutate(model = "only_intra")

RMSE_SUM <- rbind(RMSE_SUM_LV, RMSE_SUM_NULL)

##ggplot line

RMSE_THETA_FULL <- RMSE_SUM |> 
  dplyr::filter(theta_v<1)|> 
  ggplot(aes(x= theta_v, y= rmse_mean)) +
  geom_line(aes(color=model), alpha=1)+
  geom_ribbon(aes(ymin = rmse_mean - 1 * rmse_sd, 
                  ymax = rmse_mean + 1 * rmse_sd, 
                  fill = as.factor(model)), 
              alpha = 0.2, color = NA) +
  facet_wrap(~enem, scales = "free_y")



library(dplyr)
library(ggplot2)

RMSE_SUM <- RMSE_SUM |> dplyr::filter(theta_v < 1)

# 1. One minimum per enem x model
RMSE_mins <- RMSE_SUM |>
  dplyr::group_by(enem, model) |>
  dplyr::slice_min(rmse_mean, n = 1, with_ties = FALSE) |>
  dplyr::ungroup()

RMSE_THETA_FULL <- ggplot(RMSE_SUM , aes(x = theta_v, y = rmse_mean)) +
  geom_line(aes(color = model), alpha = 1) +
  geom_ribbon(aes(ymin = rmse_mean - rmse_sd,
                  ymax = rmse_mean + rmse_sd,
                  fill  = model),
              alpha = 0.2, color = NA) +

  # 2. Ribbon highlight at the minimum (thin vertical band)
  geom_errorbar(data =RMSE_mins ,
                aes(ymin = rmse_mean - rmse_sd,
                    ymax = rmse_mean + rmse_sd,
                    color = model),
                width = 0, linewidth = 1.2, alpha = 0.9) +

  # 3. Marker for the minimum itself
  geom_point(data = RMSE_mins,
             aes(color = model),
             shape = 18, size = 3.5, stroke = 1.2) +

  facet_wrap(~enem, scales = "free_y")




##save as a full and summarized 



utils::write.csv(FULL_SUM, paste0(out_subfolder, "FULL_SUM_VARIANCE_numseed_", seeds_used, ".csv"), row.names = FALSE)


