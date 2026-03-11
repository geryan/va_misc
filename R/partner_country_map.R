library(terra)
library(geodata)
library(tidyterra)
library(sdmtools)
library(ggplot2)
library(ggpattern)

african_countries <- global_regions |>
  filter(continent == "Africa") |>
  pull(iso3)

af_vect <- gadm(
  country = african_countries,
  level = 0,
  path = "data/vector",
  resolution = 2
)

partner_countries <- c(
  "BFA",
  "CIV",
  "COD",
  "NGA",
  "SEN",
  "UGA"
)

modd_countries <- c(
  "COD",
  "NGA",
  "TZA"
)

phd_focal_countries <- c(
  "COD",
  "UGA",
  "AGO"#,
  #"NAM"
)


ggplot() +
  geom_spatvector(
    data = af_vect,
    fill = "grey90"
  ) +
  geom_spatvector(
    data = af_vect |>
      filter(GID_0 %in% partner_countries),
    fill = "darkorchid"
  ) +
  geom_spatvector(
    data = af_vect |>
      filter(GID_0 %in% modd_countries),
    #fill = "grey20",
    fill = "springgreen",
    alpha = 0.5
  ) +
  geom_spatvector(
    data = af_vect |>
      filter(GID_0 == "KEN"),
    fill = "gold",
    alpha = 0.5
  ) +
  theme_void()

library(sf)
afsf <- st_as_sf(af_vect)

ggplot() +
  geom_sf(
    data = afsf
  ) +
  geom_sf(
    data = afsf |>
      filter(GID_0 %in% partner_countries),
    fill = "darkorchid"
  ) +
  # geom_sf(
  #   data = afsf |>
  #     filter(GID_0 %in% modd_countries),
  #   #fill = "grey20",
  #   fill = "springgreen",
  #   alpha = 0.5
  # ) +
  #
  geom_sf_pattern(
    data = afsf |>
      filter(GID_0 %in% phd_focal_countries),
    pattern = "stripe",
    pattern_color = "NA",
    #pattern_fill = "orange",
    pattern_fill = "#FF8200",
    pattern_angle = 45,
    pattern_density = 0.3,
    #pattern_spacing = 0.025,
    #pattern_key_scale_factor = 0.5
  ) +
  geom_sf_pattern(
    data = afsf |>
      filter(GID_0 %in% modd_countries),
    pattern = "circle",
    pattern_color = NA,
    pattern_fill =  "cyan",
    pattern_angle = 45,
    pattern_density = 0.5,
    pattern_spacing = 0.025,
    pattern_key_scale_factor = 1
  ) +
  geom_sf(
    data = afsf |>
      filter(GID_0 == "KEN"),
    fill = "#FFEF00"
  ) +
  theme_void()

ggsave("outputs/figures/idem_africa_collabs.png")


library(malariaAtlas)
library(idpalette)

pf <- getRaster("Malaria__202508_Global_Pf_Incidence_Rate")
pf <- pf[[1]]
ur <- getRaster("Interventions__202508_Africa_Insecticide_Treated_Net_Use_Rate")

am <- ur

am[!is.na(am)] <- 1

pfa <- crop(pf, am) |>
  mask(am)

ggplot() +
  geom_spatraster(
    data = am#,
    #fill = "grey90"
  ) +
  geom_spatraster(
    data = pfa,
    #aes(fill = names(pfa)),
    aes(na.value = "transparent")
  ) +
  scale_id_continuous(
    cols = c("transparent", "cadetblue"),
    aesthetics = "fill",
    na.value = "transparent"
  ) +
  theme_void()

