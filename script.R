# Carrega pacote
library(tidyverse)
library(geobr)

# Baixar geometria das UFs
brasil <- read_state(year = 2020, showProgress = FALSE) %>% 
  mutate(name_state = case_when(
    name_state == "Amazônas" ~ "Amazonas",
    name_state == "Rio Grande Do Norte" ~ "Rio Grande do Norte",
    name_state == "Mato Grosso Do Sul" ~ "Mato Grosso do Sul",
    name_state == "Rio De Janeiro" ~ "Rio de Janeiro",
    name_state == "Rio Grande Do Sul" ~ "Rio Grande do Sul",
    TRUE ~ name_state
  )) %>% 
  select(name_state) |>
  sf::st_cast("POLYGON") |>
  mutate(area = sf::st_area(geom)) |>
  group_by(name_state) |>
  slice_max(area, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(-area)

# Fonte plot
sysfonts::font_add_google("Roboto", "Roboto", bold.wt = 900, regular.wt = 300)
sysfonts::font_add_google("Roboto", "Roboto Bold", regular.wt = 900)
sysfonts::font_add_google("Roboto", "Roboto Bold Medio", regular.wt = 400)
showtext::showtext_auto()


# Define questões estéticas
tema <- theme_minimal(base_size = 11) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", family = "Roboto", size = 22, hjust = 0.5),
    plot.subtitle = element_text(family = "Roboto", size = 17, hjust = 0.5, 
                                 lineheight = 0.75),
    legend.position = "top",
    strip.text = element_text(face = "bold", family = "Roboto", size = 14,
                              vjust = 0, lineheight = 0.75),
    axis.text.y = element_text(family = "Roboto", size = 13, color = "black"),
    axis.title.y = element_text(family = "Roboto", size = 14, color = "black"),
    axis.text.x = element_text(family = "Roboto", size = 13, color = "black",
                               angle = 90, hjust = 1, vjust = 0.5),
    axis.title.x = element_blank(),
    plot.caption = element_text(family = "Roboto", size = 13),
    legend.text = element_text(family = "Roboto", size = 14),
    panel.grid.minor = element_blank()
  )


# Plot 1 - Dimensões IDHM
dados_idhm_brasil <- data.frame(
  ano = 2012:2024,
  idhm = c(0.744, 0.752, 0.760, 0.762, 0.767, 0.770, 0.777, 0.782, 0.776, 0.757, 0.780, 0.798, 0.805),
  idhm_longevidade = c(0.829, 0.833, 0.837, 0.839, 0.843, 0.845, 0.850, 0.854, 0.830, 0.796, 0.841, 0.857, 0.860),
  idhm_educacao = c(0.679, 0.692, 0.708, 0.717, 0.730, 0.735, 0.744, 0.755, 0.764, 0.752, 0.788, 0.789, 0.798),
  idhm_renda = c(0.732, 0.737, 0.741, 0.736, 0.734, 0.735, 0.741, 0.743, 0.736, 0.724, 0.745, 0.752, 0.760)
) %>% 
  pivot_longer(cols = contains("idhm")) %>% 
  mutate(label = if_else(nchar(value) == 4, as.character(paste0(value, "0")), as.character(value)))

ggplot(dados_idhm_brasil) +
  aes(x = ano, y = value, group = name, color = name) +
  geom_point(size = 2.5, show.legend = FALSE) +
  geom_line(linewidth = 1.2) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm_longevidade") %>% 
              filter(ano != 2021),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm_longevidade") %>% 
              filter(ano == 2021),
            aes(label = label), vjust = -2,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm") %>% 
              filter(ano != 2022),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm") %>% 
              filter(ano == 2022),
            aes(label = label), vjust = 2,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm_renda") %>% 
              filter(ano %in% c(2012:2017, 2020:2024)),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm_renda") %>% 
              filter(ano %in% c(2018, 2019)),
            aes(label = label), vjust = 2,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm_educacao") %>% 
              filter(ano %in% c(2012:2015, 2018:2019, 2022)),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_brasil %>% 
              filter(name == "idhm_educacao") %>% 
              filter(ano %in% c(2016, 2017, 2020, 2021, 2023, 2024)),
            aes(label = label), vjust = 2,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  scale_y_continuous(
    limits = c(min(dados_idhm_brasil$value) - 0.02, 
               max(dados_idhm_brasil$value) + 0.02)
  ) +
  scale_x_continuous(
    breaks = seq(min(dados_idhm_brasil$ano),
                 max(dados_idhm_brasil$ano), 1)
  ) +
  scale_color_manual(
    breaks = c(
      "idhm", "idhm_longevidade", "idhm_educacao", "idhm_renda"
    ),
    values = c(
      "idhm" = "darkblue",
      "idhm_educacao" = "firebrick3",
      "idhm_longevidade" = "forestgreen",
      "idhm_renda" = "yellow4"
    ),
    labels = c(
      "idhm" = "IDHM",
      "idhm_educacao" = "IDHM - Educação",
      "idhm_longevidade" = "IDHM - Longevidade",
      "idhm_renda" = "IDHM - Renda"
    )
  ) +
  labs(
    title    = "Evolução dimensões do IDHM",
    subtitle = "Longevidade, Educação e Renda",
    x        = NULL,
    y        = "IDHM\n",
    caption  = "\nFonte: Radar IDHM\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  theme(
    legend.title = element_blank()
  )

# Plot 1 - Dimensões IDHM
dados_idhm_brasil <- data.frame(
  ano = 2012:2024,
  idhm = c(0.744, 0.752, 0.760, 0.762, 0.767, 0.770, 0.777, 0.782, 0.776, 0.757, 0.780, 0.798, 0.805)
  # idhm_longevidade = c(0.829, 0.833, 0.837, 0.839, 0.843, 0.845, 0.850, 0.854, 0.830, 0.796, 0.841, 0.857, 0.860),
  # idhm_educacao = c(0.679, 0.692, 0.708, 0.717, 0.730, 0.735, 0.744, 0.755, 0.764, 0.752, 0.788, 0.789, 0.798),
  # idhm_renda = c(0.732, 0.737, 0.741, 0.736, 0.734, 0.735, 0.741, 0.743, 0.736, 0.724, 0.745, 0.752, 0.760)
) %>% 
  mutate(label = if_else(nchar(idhm) == 4, as.character(paste0(idhm, "0")), as.character(idhm)))

ggplot(dados_idhm_brasil) +
  aes(x = ano, y = idhm) +
  geom_rect(aes(xmin = 2012, xmax = 2024, ymin = -Inf, ymax = 0.550),
            alpha = 0.01,
            fill = "red") +
  annotate(geom = "text", label = "Baixo", x = 2012.1, y = 0.53, color = "red",
           family = "Roboto", alpha = 0.8, size = 5, hjust = 0) +
  geom_rect(aes(xmin = 2012, xmax = 2024, ymin = 0.550, ymax = 0.699),
            alpha = 0.01,
            fill = "orange") +
  annotate(geom = "text", label = "Médio", x = 2012.1, y = 0.675, color = "orange",
           family = "Roboto", alpha = 0.8, size = 5, hjust = 0) +
  geom_rect(aes(xmin = 2012, xmax = 2024, ymin = 0.699, ymax = 0.799),
            alpha = 0.01,
            fill = "blue") +
  annotate(geom = "text", label = "Alto", x = 2012.1, y = 0.775, color = "blue",
           family = "Roboto", alpha = 0.8, size = 5, hjust = 0) +
  geom_rect(aes(xmin = 2012, xmax = 2024, ymin = 0.799, ymax = Inf),
            alpha = 0.01,
            fill = "green3") +
  annotate(geom = "text", label = "Muito Alto", x = 2012.1, y = 0.855, color = "green3",
           family = "Roboto", alpha = 0.8, size = 5, hjust = 0) +
  geom_line(aes(group = 1), linewidth = 1.2, color = "darkblue") +
  geom_point(data = dados_idhm_brasil %>% 
               filter(ano != max(ano)),
             size = 2.5, show.legend = FALSE, color = "darkblue") +
  geom_point(data = dados_idhm_brasil %>% 
               filter(ano == max(ano)),
             size = 2.5, show.legend = FALSE, color = "forestgreen") +
  geom_text(data = dados_idhm_brasil %>% 
              filter(ano == max(ano)), 
            aes(label = label),
            vjust = -0.3, hjust = -0.2, family = "Roboto Bold", size = 7,
            color = "forestgreen") +
  scale_y_continuous(
    limits = c(0, max(dados_idhm_brasil$idhm) + 0.05),
    breaks = seq(0, 1, 0.1)
  ) +
  scale_x_continuous(
    limits = c(2011.9, 2025.3),
    breaks = seq(min(dados_idhm_brasil$ano),
                 max(dados_idhm_brasil$ano), 1),
    expand = c(0,0)
  ) +
  labs(
    title    = 'Brasil registra IDHM "Muito Alto" pela primeira vez',
    subtitle = "Evolução do IDHM nacional",
    x        = NULL,
    y        = "IDHM\n",
    caption  = "\nFonte: Radar IDHM\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema 

# Plot 3 - Grupos IDHM Renda
dados_idhm_renda_grupos <- data.frame(
  ano = 2019:2024,
  # idhm_renda = c(0.743, 0.736, 0.724, 0.745, 0.752, 0.760),
  idhm_renda_homem = c(0.804, 0.793, 0.779, 0.805, 0.812, 0.822),
  idhm_renda_mulher = c(0.662, 0.657, 0.649, 0.667, 0.674, 0.679),
  idhm_renda_branco = c(0.796, 0.786, 0.776, 0.794, 0.802, 0.806),
  idhm_renda_negro = c(0.685, 0.682, 0.667, 0.693, 0.700, 0.712)
) %>% 
  pivot_longer(cols = contains("idhm")) %>% 
  mutate(label = if_else(nchar(value) == 4, as.character(paste0(value, "0")), as.character(value))) %>% 
  mutate(label = if_else(nchar(value) == 3, as.character(paste0(value, "00")), as.character(value)))

ggplot(dados_idhm_renda_grupos) +
  aes(x = ano, y = value, group = name, color = name) +
  geom_point(size = 2.5, show.legend = FALSE) +
  geom_line(linewidth = 1.2) +
  # geom_text(data = dados_idhm_renda_grupos %>% 
  #             filter(name == "idhm_renda"),
  #           aes(label = label), vjust = -0.8,
  #           family = "Roboto Bold Medio",
  #           show.legend = FALSE) +
  geom_text(data = dados_idhm_renda_grupos %>% 
              filter(name == "idhm_renda_homem"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_renda_grupos %>% 
              filter(name == "idhm_renda_mulher"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_renda_grupos %>% 
              filter(name == "idhm_renda_branco"),
            aes(label = label), vjust = 2,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_renda_grupos %>% 
              filter(name == "idhm_renda_negro"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  scale_y_continuous(
    limits = c(min(dados_idhm_renda_grupos$value) - 0.02, 
               max(dados_idhm_renda_grupos$value) + 0.02)
  ) +
  scale_x_continuous(
    breaks = seq(min(dados_idhm_renda_grupos$ano),
                 max(dados_idhm_renda_grupos$ano), 1)
  ) +
  scale_color_manual(
    breaks = c(
      # "idhm_renda",
      "idhm_renda_homem",
      "idhm_renda_branco",
      "idhm_renda_negro",
      "idhm_renda_mulher"
    ),
    values = c(
      # "idhm_renda" = "yellow4",
      "idhm_renda_homem" = "forestgreen",
      "idhm_renda_mulher" = "purple",
      "idhm_renda_branco" = "firebrick3",
      "idhm_renda_negro" = "yellow4"
    ),
    labels = c(
      # "idhm_renda" = "IDHM Renda",
      "idhm_renda_homem" = "IDHM Renda - Homens",
      "idhm_renda_mulher" = "IDHM Renda - Mulheres",
      "idhm_renda_branco" = "IDHM Renda - Brancos",
      "idhm_renda_negro" = "IDHM Renda - Negros"
    )
  ) +
  labs(
    title    = "Distância entre grupos do IDHM - Renda",
    subtitle = "Recorte por Raça/Cor e por Sexo",
    x        = NULL,
    y        = "IDHM - Renda\n",
    caption  = "\nFonte: Radar IDHM\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  theme(
    legend.title = element_blank()
  )

# Plot 4 - IDHM por UF's
dados_idhm_uf <- data.frame(
  uf = rep(c("Distrito Federal", "São Paulo", "Santa Catarina", "Paraná",
             "Rio de Janeiro", "Rio Grande do Sul", "Goiás", "Mato Grosso",
             "Minas Gerais", "Espírito Santo", "Tocantins", "Mato Grosso do Sul",
             "Rondônia", "Roraima", "Rio Grande do Norte", "Ceará", "Amazonas",
             "Pernambuco", "Piauí", "Sergipe", "Paraíba", "Amapá", "Bahia",
             "Pará", "Acre", "Alagoas", "Maranhão"), times = 13),
  ano = rep(2012:2024, each = 27),
  idhm = c(
    # 2012
    0.824, 0.803, 0.782, 0.763, 0.755, 0.753, 0.744, 0.743, 0.743, 0.747,
    0.721, 0.732, 0.708, 0.761, 0.695, 0.709, 0.706, 0.692, 0.680, 0.691,
    0.679, 0.709, 0.684, 0.677, 0.705, 0.657, 0.669,
    # 2013
    0.834, 0.809, 0.791, 0.773, 0.761, 0.762, 0.753, 0.757, 0.751, 0.755,
    0.730, 0.741, 0.702, 0.757, 0.708, 0.712, 0.717, 0.708, 0.700, 0.689,
    0.675, 0.735, 0.686, 0.684, 0.709, 0.653, 0.682,
    # 2014
    0.834, 0.815, 0.796, 0.779, 0.767, 0.767, 0.759, 0.761, 0.764, 0.763,
    0.749, 0.743, 0.709, 0.762, 0.721, 0.717, 0.720, 0.720, 0.705, 0.702,
    0.697, 0.726, 0.700, 0.696, 0.719, 0.670, 0.683,
    # 2015
    0.833, 0.813, 0.798, 0.776, 0.774, 0.775, 0.758, 0.767, 0.767, 0.766,
    0.739, 0.737, 0.720, 0.767, 0.731, 0.723, 0.724, 0.722, 0.711, 0.703,
    0.710, 0.728, 0.708, 0.701, 0.719, 0.669, 0.690,
    # 2016
    0.842, 0.824, 0.801, 0.786, 0.776, 0.776, 0.765, 0.766, 0.770, 0.766,
    0.739, 0.755, 0.724, 0.761, 0.729, 0.727, 0.723, 0.720, 0.707, 0.702,
    0.712, 0.732, 0.708, 0.697, 0.723, 0.680, 0.698,
    # 2017
    0.842, 0.820, 0.804, 0.787, 0.778, 0.781, 0.770, 0.769, 0.777, 0.776,
    0.749, 0.758, 0.740, 0.758, 0.723, 0.737, 0.743, 0.720, 0.715, 0.705,
    0.725, 0.731, 0.715, 0.705, 0.723, 0.682, 0.704,
    # 2018
    0.845, 0.826, 0.807, 0.797, 0.792, 0.784, 0.776, 0.780, 0.778, 0.776,
    0.760, 0.767, 0.751, 0.767, 0.734, 0.746, 0.732, 0.734, 0.719, 0.716,
    0.719, 0.737, 0.714, 0.719, 0.731, 0.694, 0.706,
    # 2019
    0.860, 0.833, 0.814, 0.799, 0.795, 0.788, 0.780, 0.782, 0.787, 0.780,
    0.762, 0.774, 0.752, 0.757, 0.738, 0.754, 0.739, 0.740, 0.727, 0.713,
    0.721, 0.732, 0.723, 0.717, 0.738, 0.693, 0.715,
    # 2020
    0.837, 0.822, 0.805, 0.793, 0.791, 0.781, 0.777, 0.767, 0.782, 0.773,
    0.760, 0.771, 0.752, 0.735, 0.742, 0.753, 0.725, 0.730, 0.722, 0.722,
    0.716, 0.707, 0.726, 0.722, 0.736, 0.694, 0.715,
    # 2021
    0.823, 0.801, 0.789, 0.767, 0.763, 0.772, 0.755, 0.745, 0.753, 0.754,
    0.731, 0.748, 0.708, 0.694, 0.723, 0.740, 0.700, 0.716, 0.716, 0.712,
    0.703, 0.681, 0.698, 0.706, 0.702, 0.691, 0.701,
    # 2022
    0.867, 0.828, 0.811, 0.800, 0.804, 0.796, 0.797, 0.794, 0.793, 0.782,
    0.777, 0.781, 0.762, 0.763, 0.744, 0.759, 0.757, 0.745, 0.743, 0.738,
    0.737, 0.743, 0.734, 0.734, 0.732, 0.722, 0.730,
    # 2023
    0.870, 0.836, 0.821, 0.812, 0.813, 0.806, 0.809, 0.795, 0.803, 0.803,
    0.789, 0.790, 0.768, 0.768, 0.763, 0.773, 0.764, 0.754, 0.761, 0.748,
    0.757, 0.752, 0.740, 0.753, 0.740, 0.739, 0.740,
    # 2024
    0.866, 0.838, 0.833, 0.822, 0.819, 0.818, 0.815, 0.812, 0.809, 0.804,
    0.797, 0.797, 0.786, 0.780, 0.778, 0.773, 0.767, 0.767, 0.764, 0.761,
    0.760, 0.759, 0.759, 0.758, 0.754, 0.746, 0.745
  )
)

ordem_ufs <- dados_idhm_uf |>
  filter(ano == max(ano)) %>% 
  arrange(desc(idhm)) %>% 
  pull(uf)

dados_facet <- dados_idhm_uf |>
  mutate(uf = factor(uf, levels = ordem_ufs))

dados_facet |>
  ggplot(aes(ano, idhm)) +
  geom_hline(yintercept = 0.8, linetype = "22", color = "black", alpha = 0.5) +
  geom_line(color = "darkblue", linewidth = 1) +
  geom_point(color = "darkblue", size = 0.7) +
  facet_wrap(~factor(uf,
                     levels = ordem_ufs,
                     labels = str_wrap(ordem_ufs, width = 10)), ncol = 9) +
  scale_x_continuous(breaks = seq(2012, 2024, 3)) +
  # scale_y_continuous(limits = c(0, max(dados_facet$idhm + 0.02)),
  #                    breaks = seq(0, 1, 0.15)) +
  labs(
    title    = "Evolução do IDHM por UF",
    subtitle = 'Ordenados pelo IDHM em 2024 - Linha horizontal mostra o piso para "Muito Alto"',
    x        = NULL,
    y        = "IDHM\n",
    caption  = "\nFonte: Radar IDHM\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  theme(
    axis.text.x  = element_text(size = 11)
  ) 

# Plot 5 - IDHM Educação por grupos
dados_idhm_educacao_grupos <- data.frame(
  ano = 2019:2024,
  # idhm_educacao = c(0.755, 0.764, 0.752, 0.780, 0.789, 0.798),
  idhm_educacao_homem = c(0.730, 0.739, 0.731, 0.759, 0.773, 0.779),
  idhm_educacao_mulher = c(0.780, 0.788, 0.774, 0.802, 0.806, 0.817),
  idhm_educacao_branco = c(0.808, 0.811, 0.800, 0.825, 0.833, 0.838),
  idhm_educacao_negro = c(0.719, 0.731, 0.718, 0.749, 0.760, 0.770)
) %>% 
  pivot_longer(cols = contains("idhm")) %>% 
  mutate(label = if_else(nchar(value) == 4, as.character(paste0(value, "0")), as.character(value))) %>% 
  mutate(label = if_else(nchar(value) == 3, as.character(paste0(value, "00")), as.character(value)))

ggplot(dados_idhm_educacao_grupos) +
  aes(x = ano, y = value, group = name, color = name) +
  geom_point(size = 2.5, show.legend = FALSE) +
  geom_line(linewidth = 1.2) +
  # geom_text(data = dados_idhm_renda_grupos %>% 
  #             filter(name == "idhm_renda"),
  #           aes(label = label), vjust = -0.8,
  #           family = "Roboto Bold Medio",
  #           show.legend = FALSE) +
  geom_text(data = dados_idhm_educacao_grupos %>% 
              filter(name == "idhm_educacao_homem"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_educacao_grupos %>% 
              filter(name == "idhm_educacao_mulher"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_educacao_grupos %>% 
              filter(name == "idhm_educacao_branco"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  geom_text(data = dados_idhm_educacao_grupos %>% 
              filter(name == "idhm_educacao_negro"),
            aes(label = label), vjust = -0.8,
            family = "Roboto Bold Medio",
            show.legend = FALSE) +
  scale_y_continuous(
    limits = c(min(dados_idhm_educacao_grupos$value) - 0.02, 
               max(dados_idhm_educacao_grupos$value) + 0.02)
  ) +
  scale_x_continuous(
    breaks = seq(min(dados_idhm_educacao_grupos$ano),
                 max(dados_idhm_educacao_grupos$ano), 1)
  ) +
  scale_color_manual(
    breaks = c(
      # "idhm_educacao",
      "idhm_educacao_branco",
      "idhm_educacao_mulher",
      "idhm_educacao_homem",
      "idhm_educacao_negro"
    ),
    values = c(
      # "idhm_educacao" = "yellow4",
      "idhm_educacao_homem" = "forestgreen",
      "idhm_educacao_mulher" = "purple",
      "idhm_educacao_branco" = "firebrick3",
      "idhm_educacao_negro" = "yellow4"
    ),
    labels = c(
      # "idhm_educacao" = "IDHM educacao",
      "idhm_educacao_homem" = "IDHM Educação - Homens",
      "idhm_educacao_mulher" = "IDHM Educação - Mulheres",
      "idhm_educacao_branco" = "IDHM Educação - Brancos",
      "idhm_educacao_negro" = "IDHM Educação - Negros"
    )
  ) +
  labs(
    title    = "Distância entre grupos do IDHM - Educação",
    subtitle = "Recorte por Raça/Cor e por Sexo",
    x        = NULL,
    y        = "IDHM - Educação\n",
    caption  = "\nFonte: Radar IDHM\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  theme(
    legend.title = element_blank()
  )

# Plot 6 - Mapas IDHM
# Lista de UFs
ufs_lista <- c("Distrito Federal", "São Paulo", "Santa Catarina", "Paraná",
               "Rio de Janeiro", "Rio Grande do Sul", "Goiás", "Mato Grosso",
               "Minas Gerais", "Espírito Santo", "Mato Grosso do Sul",
               "Tocantins", "Rondônia", "Roraima", "Rio Grande do Norte",
               "Ceará", "Pernambuco", "Amazonas", "Piauí", "Sergipe",
               "Paraíba", "Bahia", "Amapá", "Pará", "Acre", "Alagoas",
               "Maranhão")

# Transcrição das faixas em cada mapa
dados_mapas <- data.frame(
  uf = ufs_lista,
  
  # MAPA 1 - IDHM geral
  # Muito Alto: todo o Sul, Sudeste, Centro-Oeste e Bahia
  # Alto: Norte e Nordeste (exceto BA)
  idhm = c(
    "Muito Alto",  # DF
    "Muito Alto",  # SP
    "Muito Alto",  # SC
    "Muito Alto",  # PR
    "Muito Alto",  # RJ
    "Muito Alto",  # RS
    "Muito Alto",  # GO
    "Muito Alto",  # MT
    "Muito Alto",  # MG
    "Muito Alto",  # ES
    "Muito Alto",  # MS
    "Alto",        # TO
    "Alto",        # RO
    "Alto",        # RR
    "Alto",        # RN
    "Alto",        # CE
    "Alto",        # PE
    "Alto",        # AM
    "Alto",        # PI
    "Alto",        # SE
    "Alto",        # PB
    "Muito Alto",  # BA
    "Alto",        # AP
    "Alto",        # PA
    "Alto",        # AC
    "Alto",        # AL
    "Alto"         # MA
  ),
  
  # MAPA 2 - IDHM Longevidade: todas as UFs em Muito Alto
  idhm_longevidade = rep("Muito Alto", 27),
  
  # MAPA 3 - IDHM Educação
  # Muito Alto: DF, SP, SC, PR, RJ, RS, GO, MT, MG, ES, MS, BA, SE, AL, RR
  # Alto: o restante
  idhm_educacao = c(
    "Muito Alto",  # DF
    "Muito Alto",  # SP
    "Muito Alto",  # SC
    "Muito Alto",  # PR
    "Muito Alto",  # RJ
    "Muito Alto",  # RS
    "Muito Alto",  # GO
    "Muito Alto",  # MT
    "Muito Alto",  # MG
    "Muito Alto",  # ES
    "Muito Alto",  # MS
    "Alto",        # TO
    "Alto",        # RO
    "Muito Alto",  # RR
    "Alto",        # RN
    "Alto",        # CE
    "Alto",        # PE
    "Alto",        # AM
    "Alto",        # PI
    "Muito Alto",  # SE
    "Alto",        # PB
    "Muito Alto",  # BA
    "Alto",        # AP
    "Alto",        # PA
    "Alto",        # AC
    "Muito Alto",  # AL
    "Alto"         # MA
  ),
  
  # MAPA 4 - IDHM Renda
  # Muito Alto: só DF
  # Alto: Sul, Sudeste, Centro-Oeste, RR, AP, PA, RN
  # Médio: AM, AC, RO, TO, MA, PI, CE, PB, PE, AL, SE, BA
  idhm_renda = c(
    "Muito Alto",  # DF
    "Alto",        # SP
    "Alto",        # SC
    "Alto",        # PR
    "Alto",        # RJ
    "Alto",        # RS
    "Alto",        # GO
    "Alto",        # MT
    "Alto",        # MG
    "Alto",        # ES
    "Alto",        # MS
    "Médio",       # TO
    "Médio",       # RO
    "Alto",        # RR
    "Alto",        # RN
    "Médio",       # CE
    "Médio",       # PE
    "Médio",       # AM
    "Médio",       # PI
    "Médio",       # SE
    "Médio",       # PB
    "Médio",       # BA
    "Alto",        # AP
    "Alto",        # PA
    "Médio",       # AC
    "Médio",       # AL
    "Médio"        # MA
  )
)

# Pivotar para formato long
dados_long <- dados_mapas |>
  pivot_longer(
    cols = -uf,
    names_to = "indicador",
    values_to = "faixa"
  )

# Rótulos bonitos para os facets
dados_long$indicador <- factor(
  dados_long$indicador,
  levels = c("idhm", "idhm_longevidade", "idhm_educacao", "idhm_renda"),
  labels = c("IDHM", "IDHM Longevidade", "IDHM Educação", "IDHM Renda")
)

# Ordem das faixas
dados_long$faixa <- factor(
  dados_long$faixa,
  levels = c("Médio", "Alto", "Muito Alto")
)

# Juntar geometria com os dados (replica para os 4 indicadores)
mapa_facet <- brasil |>
  left_join(dados_long, by = c("name_state" = "uf"),
            relationship = "many-to-many")

# Cores do relatório
cores_idhm <- c(
  "Médio"       = "orange",
  "Alto"        = "darkblue",
  "Muito Alto"  = "forestgreen"
)

# Plot final
ggplot(mapa_facet) +
  geom_sf(aes(fill = faixa), color = "white", linewidth = 0.1) +
  facet_wrap(~ indicador, nrow = 2) +
  scale_fill_manual(
    values = cores_idhm,
    drop = FALSE,
    name = "Faixas de IDHM"
  ) +
  labs(
    title    = "IDHM e suas dimensões por UF em 2024",
    caption  = "\nFonte: Radar IDHM\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  theme(
    legend.position = "top",
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    panel.grid = element_blank(),
    legend.text = element_text(family = "Roboto", size = 15, color = "black"),
    legend.title = element_text(family = "Roboto Bold", size = 15, color = "black", lineheight = 0.75),
    plot.caption.position = "panel",
    plot.caption = element_text(hjust = 0.5)
  )

