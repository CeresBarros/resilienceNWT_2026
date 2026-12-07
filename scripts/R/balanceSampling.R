# #https://dickbrus.github.io/SpatialSamplingwithR/BalancedSpreaded.html
 
# regions <- unique(pix_xy$ECO4_NAM_1)
# pix_sd <- pix_xy %>% filter(ECO4_NUM_1 == 1)
# n <- 1000
# pi <- sampling::inclusionprobabilities(pix_sd$ECO4_NUM_1, n)
# X <- cbind(pix_sd$lat, pix_sd$long)
# set.seed(314)
# units <- BalancedSampling::lpm1(pi, X)
# sample <- pix_sd[units, ]

sample_pix_by_region <- function(pix_xy, n_sample){
 #Filter out rows with NA values in the ECO3_NAM_1 column
  pix_xy <- pix_xy[!is.na(pix_xy$ECO3_NAM_1),] 
  regions <- unique(pix_xy$ECO3_NAM_1)
   

  sampled_pixels <- lapply(regions, function(region){
      pix_sd <- pix_xy %>% filter(ECO3_NAM_1 == region)
      
      if (nrow(pix_sd) >= n_sample){
        pi <- sampling::inclusionprobabilities(pix_sd$ECO3_NUM_1, as.numeric(n_sample))
        X <- cbind(pix_sd$latitude, pix_sd$longitude)
        set.seed(314)
        units <- BalancedSampling::lpm1(pi, X)
        pix_sample<- pix_sd[units,]
        qs::qsave(pix_sample, glue('./tables/sampling/{region}_pix_sampling.qs'))
      } else {
        message(glue('Region {region} has fewer than {sample} pixels'))
        return(NA)
      }
    })
  return(sampled_pixels)
}


# Use the function --------------------------------------------------------
#sampled_pixels <- sample_pix_by_region(pix_xy = pix_xy, sample = 1000)

################################################################################ 
#########function to sample 10% of the pixels within each ecoregion#############
################################################################################

sample_percent_by_region <- function(pix_xy, percent_to_sample = 0.1){
  #Filter out rows with NA values in the ECO4_NAM_1 column
  
  pix_xy <- pix_xy[!is.na(pix_xy$ECO3_NAM_1),] 
  regions<- unique(pix_xy$ECO3_NAM_1)
  
  total_pix <- nrow(pix_xy)
  sampled_pix <- lapply(regions, function(region) {
    
    pix_sd <- pix_xy %>% filter(ECO3_NAM_1 == region)
    total_pix <- nrow(pix_sd)
    n_samples_per_region <- max(1, round(total_pix * percent_to_sample))
    
    if (total_pix >= n_samples_per_region) {
      pi <- sampling::inclusionprobabilities(rep(1, total_pix), n_samples_per_region)
      X  <- as.matrix(pix_sd[, c("latitude", "longitude")])
      
      set.seed(314)
      units <- BalancedSampling::lpm1(pi, X)
      
      safe_region <- gsub("[^A-Za-z0-9]", "_", region)
      
      sampled_data <- pix_sd[units, ]
     
      out_dir <- "./tables/sampling"
      dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
      qs::qsave(sampled_data, glue("{out_dir}/{safe_region}_10percent_sampling.qs"))
      return(sampled_data)
    } else {
      message(glue("Region {region} has fewer than {n_samples_per_region} pixels"))
      return(NULL)
    }
  })
  
  sampled_pix <- sampled_pix[!sapply(sampled_pix, is.null)]
  sampled_pix <- dplyr::bind_rows(sampled_pix)
  sampled_pix
}