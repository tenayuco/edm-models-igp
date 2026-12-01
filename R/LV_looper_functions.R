
#this loops over num rep and rpresent within each enemy, and multiple seeds
###############################################################################################################
# Function that loops over replicates, rpresent values, and seeds to run and save LV simulations
#' @param data_used A data frame with the data to be used by lv_map_general
#' @param v_num_rep Vector of num_rep values to loop over
#' @param v_rpresent Vector of rpresent (TRUE/FALSE) values to loop over
#' @param v_num_seed Vector of seeds to loop over
#' @param enemigo Character string identifying the enemy (used in folder/file names)
#' @return Nothing; saves one .rds file per (num_rep, rpresent, num_seed) combination
#' @details Creates a subfolder per num_rep/rpresent and saves a list_treatment per seed
#' @details Errors inside lv_map_general are caught with tryCatch so the loop continues
#' @examples lv_looper_lists_general(data_used = my_data, v_num_rep = c(1,2), v_rpresent = c(TRUE,FALSE), v_num_seed = 1:5, enemigo = "ma+ol")
#######################################################################################################

lv_looper_lists_general <- function(data_used, v_num_rep, v_rpresent, v_num_seed, enemigo){ 
  for (num_rep in v_num_rep) {
    for (rpresent in v_rpresent) {
  
     num_rep <- num_rep
      rpresent <- rpresent

      out_lv <- paste0("enem_", enemigo, "/", "numrep_", num_rep, "/", "R_", rpresent, "/") ## subfolder per num_rep and rpresent
      fig_lv <- out_lv
  
  
    if (file.exists(paste0(out_subfolder, out_lv))) {
      print("files exists already. Verifiy before or erase before running any simulation")
    } else {
      dir.create(paste0(out_subfolder, out_lv), recursive = TRUE)
      
      # loop over seeds (the reshuffling)      
      for (num_seed in v_num_seed) {
          num_seed <- num_seed
        
        #tryCatch keeps the loop running even if one simulation fails
        tryCatch(
          {

            

            list_treatment <- lv_map_general(df_used= data_used, rpresent, num_seed, num_rep, kernel_chosen)
            list_treatment$treatment["enem"] <- enemigo
            list_treatment$treatment["num_rep"] <- num_rep
            list_treatment$treatment["rpresent"] <- rpresent
            list_treatment$treatment["num_seed"] <- num_seed

            saveRDS(list_treatment,
              paste0(
                out_subfolder,
                out_lv,
                "listTreatment_",
                "enem_",
                enemigo,
                "_seed_",
                num_seed,
                ".rds"
              )
            )
          },
          error = function(e) {
            cat("ERROR :", conditionMessage(e), "/n")
          }
        )

      }
    }
  }
}
}

#############################################################################################################
# Function that runs the full LV pipeline: reshuffling, cross-validation, parameter estimation, and coexistence metrics
#' @param df_used A data frame with the data to be used
#' @param rpresent Logical; whether to keep the R (herbivore) column
#' @param num_seed Seed used for the replicate reshuffling
#' @param num_rep Number of replicates (groups) to build
#' @param kernel_chosen Kernel to use, either "state" or "time" (time is not supported)
#' @return A list containing N_list_sim, cv_list_sim, parameter estimates, and coexistence metrics
#' @details Reshuffles replicates, builds N_list_sim matrices, runs cross-validation and LV_map
#' @details Coexistence metrics are only computed when S == 2; for S > 2 they are set to NA
#' @examples lv_map_general(df_used = my_data, rpresent = TRUE, num_seed = 1, num_rep = 2, kernel_chosen = "state")
#####################################################################################################


lv_map_general <- function(df_used, rpresent, num_seed, num_rep, kernel_chosen){

#=================================================================================
  ##1. data arrangement 
 #==================================================================================== 
list_treatment<- list()

### here is the data
DATA_USED <- df_used
DATA_USED$enem <- NULL

#reshuffling of replicates: change the block order
### here I change the values of the replicate to change the order

set.seed(num_seed)
REAS_DF <-  data.frame("block" = seq(1:10), "replicate" = sample(seq(1:10)))
DATA_USED <-  dplyr::full_join(DATA_USED, REAS_DF, by= "block")
DATA_USED$block <-  NULL
##now here a renaming
names(DATA_USED) <- c("R", "X", "Y", "time", "replicate")
###here i removed the H
if (rpresent == FALSE){DATA_USED$R <- NULL}

  #here i order by replicates
DATA_USED <-  DATA_USED |> 
dplyr::arrange(replicate, .by_group = FALSE)
  
## here I use the replicate to know the initial R_0 index and RF_index  # 
#====side job===========
long_series <- DATA_USED |> 
  dplyr::ungroup() |> 
  dplyr::mutate(count =1) |>
  dplyr::group_by(replicate) |> 
  dplyr::summarise(long = sum(count))|> 
  dplyr::select(long)

long_series_vec <- as.vector(long_series$long)
R_F_index <-  cumsum(long_series_vec)[-10]  #9   
R_0_index <- rep(1, 10)
R_0_index[-1] <- R_0_index[-1] + R_F_index ## this gives the end of each, so by summing it we have the intial of nthe next
  #==================================
  
# from now on the new replicate will not make sense  
## here it is just to gather in blocks, but keeping the new given orde

size_block <- length(unique(DATA_USED$replicate))/num_rep
DATA_USED$replicate <- floor((DATA_USED$replicate-0.1)/size_block) +1   #fake block to make larger data inly work wiht zie block divisor of 10

#==================================================================================================  
  #PREDATA FOR LV
#---transforms to a matrix
N_list_sim <- vector(mode = "list", length = num_rep)

#here it takes 
for (i in unique(DATA_USED$replicate)){
  df_temp <- DATA_USED |> 
    dplyr::filter(replicate == i)

  df_temp$time <- NULL
  df_temp$replicate <- NULL

  N_list_sim[[i]] <- as.matrix(df_temp)
}


list_treatment$N_list_sim <- N_list_sim

S <-  dim(N_list_sim[[1]])[2]


#=================================================================================
  ##2. Cross validation
#==================================================================================== 

chosen_theta_v = seq(0, 3, 0.01)
#chosen_theta_v = seq(0, 0)
  
cv_list_sim <- vector(mode = "list", length = num_rep)

tictoc::tic()
for (i in 1:num_rep) {

if(forcing_theta == TRUE){
    cv_list_sim[[i]]$theta_o <-  0
    cv_list_sim[[i]]$RMSE_o <- 0  #here the forced theta
    print("I fixed the the theta to 0! ")}

  else{
  print("Im doing the cross validation stuff")

  if(kernel_chosen == "state") {
out_cv <- LV_map_state_space_cross_validation(N_list_sim[[i]], theta_v = chosen_theta_v) 
  }

if(kernel_chosen == "time") {
  ##this does not WORK FOR OUR MOD
  print("dont use time kernel")
  #out_cv <- LV_map_time_cross_validation_mod(N_list_sim[[i]], theta_v = chosen_theta_v)
  }
  cv_list_sim[[i]] <- out_cv
}
  
}  
print("crossvalidationtime")
tictoc::toc()
  
  
  
  
list_treatment$cv_list_sim <- cv_list_sim


#plot predicted agains observed
  
  
  
# ========================
# Estimation of parameters
# ========================
r_hat_list <- vector(mode = "list", length = num_rep)
alpha_hat_list <- vector(mode = "list", length = num_rep)
r_se_list <- vector(mode = "list", length = num_rep)
alpha_se_list <- vector(mode = "list", length = num_rep)
out_list <- vector(mode = "list", length = num_rep)
tic()
  
  
  
for (i in 1:num_rep) {

  out_list[[i]] <- LV_map(N_list_sim[[i]], cv_list_sim[[i]]$theta_o, 
    kernel = kernel_chosen)
  r_hat_list[[i]] <- out_list[[i]]$r_hat
  r_se_list[[i]] <- out_list[[i]]$r_se
  alpha_hat_list[[i]] <- out_list[[i]]$alpha_hat
  alpha_se_list[[i]] <- out_list[[i]]$alpha_se
}
print("LVMAP_time")

toc()


list_treatment$out_list <- out_list
list_treatment$r_hat_list <- r_hat_list
list_treatment$alpha_hat_list <- alpha_hat_list
list_treatment$r_se_list <- r_se_list
list_treatment$alpha_se_list <- alpha_se_list

  
  

# =========================
# Calculating omega and eta
# =========================
log_Omega_mean_list <- array(NA, dim = num_rep)
eta1_mean_list <- array(NA, dim = num_rep)
eta2_mean_list <- array(NA, dim = num_rep)
log_Omega_cimean_list <- array(NA, dim = c(num_rep, 2))  ##two coindifende interval 
eta1_cimean_list <- array(NA, dim = c(num_rep, 2))
eta2_cimean_list <- array(NA, dim = c(num_rep, 2))


tic()
#this is a bypass cos coexistence with 3 species is giving errors

if (S >2){
log_Omega_mean_list[i] <- NA
  eta1_mean_list[i] <- NA
  eta2_mean_list[i] <- NA
  log_Omega_cimean_list[i, ] <- NA
  eta1_cimean_list[i, ] <- NA
  eta2_cimean_list[i, ] <-NA
}
if (S==2){
for (i in 1:num_rep) {

  if (S==2){o_coexistence <- coexistence_metrics_f2(out_list[[i]])}
  
  log_Omega_mean_list[i] <- mean(o_coexistence$log_Omega_hat)
  eta1_mean_list[i] <- mean(o_coexistence$eta_hat[, 1])
  eta2_mean_list[i] <- mean(o_coexistence$eta_hat[, 2])
  log_Omega_cimean_list[i, ] <- colMeans(o_coexistence$log_Omega_ci)
  eta1_cimean_list[i, ] <- colMeans(o_coexistence$eta_ci[, 1, ])
  eta2_cimean_list[i, ] <- colMeans(o_coexistence$eta_ci[, 2, ])
}
}
print("LVMAP_time")

toc()


  
list_treatment$log_Omega_mean_list <- log_Omega_mean_list
list_treatment$eta1_mean_list<- eta1_mean_list
list_treatment$eta2_mean_list <- eta2_mean_list
list_treatment$log_Omega_cimean_list <-  log_Omega_cimean_list
list_treatment$eta1_cimean_list <- eta1_cimean_list
list_treatment$eta2_cimean_list <- eta2_cimean_list

  
  


return(list_treatment)
  
}



lv_looper_null_model_general <- function(data_used, v_num_rep, v_rpresent, v_num_seed, enemigo){ 
  for (num_rep in v_num_rep) {
    for (rpresent in v_rpresent) {
  
     num_rep <- num_rep
      rpresent <- rpresent

      out_lv <- paste0("enem_", enemigo, "/", "numrep_", num_rep, "/", "R_", rpresent, "/") ## subfolder per num_rep and rpresent
      fig_lv <- out_lv
  
  
    if (file.exists(paste0(out_subfolder, out_lv))) {
      print("files exists already. Verifiy before or erase before running any simulation")
    } else {
      dir.create(paste0(out_subfolder, out_lv), recursive = TRUE)
      
      # loop over seeds (the reshuffling)      
      for (num_seed in v_num_seed) {
          num_seed <- num_seed
        
        #tryCatch keeps the loop running even if one simulation fails
        tryCatch(
          {

            

            list_treatment <- lv_map_general_null_model(df_used= data_used, rpresent, num_seed, num_rep, kernel_chosen)
            list_treatment$treatment["enem"] <- enemigo
            list_treatment$treatment["num_rep"] <- num_rep
            list_treatment$treatment["rpresent"] <- rpresent
            list_treatment$treatment["num_seed"] <- num_seed

            saveRDS(list_treatment,
              paste0(
                out_subfolder,
                out_lv,
                "listTreatment_",
                "enem_",
                enemigo,
                "_seed_",
                num_seed,
                ".rds"
              )
            )
          },
          error = function(e) {
            cat("ERROR :", conditionMessage(e), "/n")
          }
        )

      }
    }
  }
}
}



lv_map_general_null_model <- function(df_used, rpresent, num_seed, num_rep, kernel_chosen){

#=================================================================================
  ##1. data arrangement 
 #==================================================================================== 
list_treatment<- list()

### here is the data
DATA_USED <- df_used
DATA_USED$enem <- NULL

#reshuffling of replicates: change the block order
### here I change the values of the replicate to change the order

set.seed(num_seed)
REAS_DF <-  data.frame("block" = seq(1:10), "replicate" = sample(seq(1:10)))
DATA_USED <-  dplyr::full_join(DATA_USED, REAS_DF, by= "block")
DATA_USED$block <-  NULL
##now here a renaming
names(DATA_USED) <- c("R", "X", "Y", "time", "replicate")
###here i removed the H
if (rpresent == FALSE){DATA_USED$R <- NULL}

  #here i order by replicates
DATA_USED <-  DATA_USED |> 
dplyr::arrange(replicate, .by_group = FALSE)
  
## here I use the replicate to know the initial R_0 index and RF_index  # 
#====side job===========
long_series <- DATA_USED |> 
  dplyr::ungroup() |> 
  dplyr::mutate(count =1) |>
  dplyr::group_by(replicate) |> 
  dplyr::summarise(long = sum(count))|> 
  dplyr::select(long)

long_series_vec <- as.vector(long_series$long)
R_F_index <-  cumsum(long_series_vec)[-10]  #9   
R_0_index <- rep(1, 10)
R_0_index[-1] <- R_0_index[-1] + R_F_index ## this gives the end of each, so by summing it we have the intial of nthe next
  #==================================
  
# from now on the new replicate will not make sense  
## here it is just to gather in blocks, but keeping the new given orde

size_block <- length(unique(DATA_USED$replicate))/num_rep
DATA_USED$replicate <- floor((DATA_USED$replicate-0.1)/size_block) +1   #fake block to make larger data inly work wiht zie block divisor of 10

#==================================================================================================  
  #PREDATA FOR LV
#---transforms to a matrix
N_list_sim <- vector(mode = "list", length = num_rep)

#here it takes 
for (i in unique(DATA_USED$replicate)){
  df_temp <- DATA_USED |> 
    dplyr::filter(replicate == i)

  df_temp$time <- NULL
  df_temp$replicate <- NULL

  N_list_sim[[i]] <- as.matrix(df_temp)
}


list_treatment$N_list_sim <- N_list_sim

S <-  dim(N_list_sim[[1]])[2]


#=================================================================================
  ##2. Cross validation
#==================================================================================== 

chosen_theta_v = seq(0, 3, 0.01)
#chosen_theta_v = seq(0, 0)
  
cv_list_sim <- vector(mode = "list", length = num_rep)

tictoc::tic()
for (i in 1:num_rep) {

if(forcing_theta == TRUE){
    cv_list_sim[[i]]$theta_o <-  0
    cv_list_sim[[i]]$RMSE_o <- 0  #here the forced theta
    print("I fixed the the theta to 0! ")}

  else{
  print("Im doing the cross validation stuff")

  if(kernel_chosen == "state") {

    #HERE THE DIFFERENCE FOR THIS FUNCTION 
out_cv <- LV_map_intra_only_cross_validation(N_list_sim[[i]], theta_v = chosen_theta_v) 
  }

if(kernel_chosen == "time") {
  ##this does not WORK FOR OUR MOD
  print("dont use time kernel")
  #out_cv <- LV_map_time_cross_validation_mod(N_list_sim[[i]], theta_v = chosen_theta_v)
  }
  cv_list_sim[[i]] <- out_cv
}
  
}  
print("crossvalidationtime")
tictoc::toc()
  
  
  
  
list_treatment$cv_list_sim <- cv_list_sim

return(list_treatment)
  
}



