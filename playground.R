
source("colour_quant.r")
original_name <- "iceberg"
num_groups <- 5

image <- readPNG(paste0(original_name, ".png"))
dimensions <- dim(image)

# perform k-means clustering on loaded image
clustered <- image %>% 
  longify_image %>% 
  cluster_mean_colours(num_groups)

# render plot of quantized image
clustered %>% 
  reform_image(dimensions) %>% 
  grid.raster()

# save clusters for cutting, quant img for ref
clustered %>% 
  save_clusters_seperately(dimensions, num_groups, original_name) %>% 
  save_quantized_image(dimensions, num_groups, original_name)

