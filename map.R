library(ggplot2)
library(sf)
library(tigris)
library(dplyr)

# 1. Carregar seus dados
albany_data <- read.csv("listings.csv", header=TRUE, dec=".")

# 2. Obter APENAS o contorno da cidade de Albany
options(tigris_use_cache = TRUE)
city_map <- places(state = "NY", cb = TRUE, class = "sf") %>% 
  filter(NAME == "Albany")

# 3. Converter seus pontos (Garantindo que estão no mesmo sistema do mapa)
meus_pontos_sf <- st_as_sf(albany_data, 
                           coords = c("longitude", "latitude"), 
                           crs = st_crs(city_map))

# 4. Criar o Mapa Final (Sem divisões internas)
ggplot() +
  # Camada 1: Apenas o contorno preenchido da cidade
  geom_sf(data = city_map, fill = "#f0f0f0", color = "black", size = 0.8) +
  
  # Camada 2: Seus pontos
  geom_sf(data = meus_pontos_sf, aes(color = neighbourhood), size = 3, alpha = 0.8) +
  
  # Focar o zoom apenas na cidade
  coord_sf(xlim = st_bbox(city_map)[c(1,3)], 
           ylim = st_bbox(city_map)[c(2,4)], 
           expand = FALSE) +
  
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    legend.position = "right"
  ) +
  labs(
    title = "Distribuição de Listagens: Albany",
    color = "Bairro"
  )
