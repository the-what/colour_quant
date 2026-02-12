library(tidyverse)
library(png)
library(grid)
library(gridExtra)

#----
# First Layer Functions
#----

# Take PNG, reduce to long df w cols r,g,b. ditch alpha
longify_image <- function(image) {
  
  data.frame(
    r = matrix(image[,,1], ncol = 1),
    g = matrix(image[,,2], ncol = 1),
    b = matrix(image[,,3], ncol = 1)
  )
}

# Using k-means, cluster df into n groups, determine mean colour of each
cluster_mean_colours <- function(img_df, num_groups) {
 
  # Train
  k <- kmeans(img_df, num_groups)
  
  # Index cluster number to r,g,b centers
  colour_means <- 
    k$centers %>% 
    as.data.frame() %>% 
    rename(
      r_mean = r,
      g_mean = g,
      b_mean = b
    ) %>% 
    mutate(cluster = 1:num_groups)
  
  # Replace each pixel with appropriate center 
  img_df %>% 
    mutate(cluster = k$cluster) %>%
    left_join(colour_means, by = "cluster")
}

# Take long df, reform into original dimensions, alpha = 1
reform_image <- function(partitioned_img_df, dimensions) {

  R <- matrix(partitioned_img_df$r_mean, nrow = dimensions[1])
  G <- matrix(partitioned_img_df$g_mean, nrow = dimensions[1])
  B <- matrix(partitioned_img_df$b_mean, nrow = dimensions[1])

  new_image <- array(dim = dimensions)
  new_image[,,1] <-  R
  new_image[,,2] <-  G
  new_image[,,3] <-  B
  new_image[,,4] <- 1
  
  new_image
}

# Take clustered df, isolate single cluster
seperate_single_cluster <- function(partitioned_img_df, group) {
  partitioned_img_df %>%
    mutate(cluster_bool = if_else(cluster == group, 1, 0)) %>%
    mutate(r_mean = cluster_bool,
           g_mean = cluster_bool,
           b_mean = cluster_bool)
}

# Save png to output folder
save_image <- function(image, image_name) {
  
  file_name <- paste0("./output/", image_name, ".png")
  
  if (!dir.exists("./output")) {
    dir.create("./output")
  }
  
  writePNG(image, file_name)
  
  
}

#----
# Second Layer Functions
#----

# Isolate each cluster, save as separate black and white PNGs
save_clusters_seperately <- function(partitioned_img_df, dimensions, num_groups, original_name) {
  for (group in 1:num_groups){
    image_name <- paste0(original_name, "_cluster_", group)
    
    partitioned_img_df %>% 
      seperate_single_cluster(group) %>% 
      reform_image(dimensions) %>% 
      save_image(image_name)
  }
  
  partitioned_img_df
}

# Reform and save quantized image with colour means retained
save_quantized_image <- function(partitioned_img_df, dimensions, num_groups, original_name) {
  image_name <- paste0(original_name, "_quantized_", num_groups)
  
  partitioned_img_df %>% 
    reform_image(dimensions) %>% 
    save_image(image_name)
  
  partitioned_img_df
}


