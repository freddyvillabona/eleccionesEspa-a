library(tidyverse)
library(scales)
   
# 1. Datos
datos <- tribble(
  ~pais,               ~adultos, ~Sumar, ~PSOE, ~Nac_reg, ~Otros, ~PP, ~Vox,
  "Marruecos*",          281904,      3,    69,        4,      5,  16,    3,
  "Colombia",            296689,      5,    44,        3,      4,  22,   22,
  "Ecuador*",            330975,      5,    41,        1,      8,  23,   22,
  "Resto de países",    1373302,      7,    39,        5,      5,  26,   18,
  "Nacidos fuera",      2866432,      6,    38,        4,      5,  27,   20,
  "Cuba",                150637,      4,    37,        1,      6,  24,   28,
  "Argentina",           186263,     12,    32,        6,      3,  22,   25,
  "Nacidos en España", 32490651,      8,    29,        8,      5,  32,   18,
  "Venezuela",           246662,      4,    14,        2,      3,  47,   30
)

partidos <- c("Sumar/Frentes", "PSOE", "Nac./reg.", "Otros", "PP", "Vox")

colores <- c(
  "Sumar/Frentes" = "#FF8559",
  "PSOE"          = "#E30613",
  "Nac./reg."     = "#F5A623",
  "Otros"         = "#B8B8B8",
  "PP"            = "#0A5AA8",
  "Vox"           = "#55B833"
)

orden_paises <- datos |> arrange(desc(PSOE)) |> pull(pais)

# 2. Formato largo
largo <- datos |>
  rename(`Sumar/Frentes` = Sumar, `Nac./reg.` = Nac_reg) |>
  pivot_longer(all_of(partidos), names_to = "partido", values_to = "pct") |>
  mutate(
    partido = factor(partido, levels = partidos),
    pais = factor(pais, levels = rev(orden_paises)),
    etiqueta = paste0(pct, "%"),
    col_txt = ifelse(partido %in% c("Sumar/Frentes", "Nac./reg.", "Otros"), "black", "white")
  )

# Etiquetas del eje Y
etiquetas_y <- datos |>
  mutate(txt = paste0(pais, "\n(", format(adultos, big.mark = ".", decimal.mark = ","), ")")) |>
  select(pais, txt) |>
  deframe()

# 3. Gráfico
ggplot(largo, aes(x = pais, y = pct, fill = partido)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.72) +
  geom_text(
    aes(label = etiqueta, color = col_txt, group = partido),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    size = 2.6,
    fontface = "bold"
  ) +
  coord_flip() +
  scale_x_discrete(labels = etiquetas_y) +
  scale_y_continuous(labels = percent_format(scale = 1), expand = c(0, 0)) +
  scale_fill_manual(values = colores) +
  scale_color_identity() +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title = "Intención de voto según país de nacimiento",
    subtitle = "Porcentaje de voto estimado por partido político (población adulta en paréntesis)",
    caption = "Fuente: Encuesta electoral | FV",
    x = NULL,
    y = NULL,
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "grey30",face = "bold", margin = margin(b = 10)),
    plot.caption = element_text(color = "grey50", size = 12, hjust = 0),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(lineheight = 1.1),
        axis.text.y = element_text(size = 12, lineheight = 1.15, color = "black"), # <-- Texto eje Y (países)
    axis.text.x = element_text(size = 12, color = "black")  
  )
