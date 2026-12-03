# Execute na raiz do repositório: Rscript plot_inversao_regional.R
# Pacotes: install.packages(c("ggplot2", "svglite"))
# Fonte: INCA, Estimativa 2026, tabelas das unidades da Federação.
# https://www.gov.br/inca/pt-br/assuntos/cancer/numeros/estimativa/estado-capital

library(ggplot2)

dados <- read.csv("incidencia_cancer_2026.csv", fileEncoding = "UTF-8")
taxas <- subset(
  dados,
  ano == 2026 & sexo == "Mulheres" & tipo %in% c("Colo do útero", "Cólon e reto")
)
ufs <- c("AC", "AL", "AM", "AP", "BA", "CE", "DF", "ES", "GO", "MA", "MG", "MS", "MT",
         "PA", "PB", "PE", "PI", "PR", "RJ", "RN", "RO", "RR", "RS", "SC", "SE", "SP", "TO")
stopifnot(
  nrow(taxas) == 2 * length(ufs),
  !anyDuplicated(taxas[c("uf", "tipo")]),
  all(is.finite(taxas$taxa_ajustada)),
  all(taxas$taxa_ajustada >= 0)
)

colo <- subset(taxas, tipo == "Colo do útero", select = c(uf, regiao, taxa_ajustada))
colon <- subset(taxas, tipo == "Cólon e reto", select = c(uf, regiao, taxa_ajustada))
names(colo)[3] <- "colo"
names(colon)[3] <- "colon"
estados <- merge(colo, colon, by = c("uf", "regiao"))
stopifnot(nrow(estados) == length(ufs), setequal(estados$uf, ufs))

grupos <- c(
  "Norte" = "Norte e Nordeste", "Nordeste" = "Norte e Nordeste",
  "Centro-Oeste" = "Centro-Oeste",
  "Sul" = "Sul e Sudeste", "Sudeste" = "Sul e Sudeste"
)
estados$grupo <- factor(unname(grupos[estados$regiao]), levels = unique(unname(grupos)))
stopifnot(!anyNA(estados$grupo))

norte <- subset(estados, grupo == "Norte e Nordeste")
sul <- subset(estados, grupo == "Sul e Sudeste")
centro <- subset(estados, grupo == "Centro-Oeste")
subtitulo <- sprintf(
  paste0(
    "Colo do útero supera cólon e reto em %d de %d UFs do Norte e Nordeste.\n",
    "Cólon e reto supera colo do útero em %d de %d UFs do Sul e Sudeste."
  ),
  sum(norte$colo > norte$colon), nrow(norte),
  sum(sul$colon > sul$colo), nrow(sul)
)

fundo <- "#FBF9F4"
tinta <- "#152D36"
secundario <- "#425C63"
cores <- c("Norte e Nordeste" = "#A14C2E", "Centro-Oeste" = "#525E57",
           "Sul e Sudeste" = "#07687A")
rotulos_grupos <- c(
  "Norte e Nordeste",
  sprintf("Centro-Oeste (%d acima, %d abaixo)", sum(centro$colo > centro$colon),
          sum(centro$colo < centro$colon)),
  "Sul e Sudeste"
)
limite <- 5 * ceiling(max(estados$colo, estados$colon) / 5)
rotulos_ufs <- subset(estados, uf %in% c("AP", "AM", "DF", "RS"))

figura <- ggplot(estados, aes(colon, colo)) +
  annotate("polygon", x = c(0, 0, limite), y = c(0, limite, limite), fill = "#F8ECE3") +
  annotate("polygon", x = c(0, limite, limite), y = c(0, 0, limite), fill = "#E6F0F2") +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.48, colour = "#738588") +
  annotate(
    "text", x = 0.76 * limite, y = 0.81 * limite, label = "Taxas iguais",
    angle = 45, size = 3.2, colour = secundario
  ) +
  geom_point(aes(fill = grupo, shape = grupo), size = 3.55, colour = fundo, stroke = 0.32) +
  geom_text(
    data = rotulos_ufs, aes(label = uf, colour = grupo),
    nudge_x = 0.85, hjust = 0, size = 3.5, fontface = "bold", show.legend = FALSE
  ) +
  annotate(
    "text", x = 0.39 * limite, y = 0.87 * limite, hjust = 0,
    label = "Taxa maior para\ncolo do útero", lineheight = 1.04,
    size = 4, colour = "#843B24"
  ) +
  annotate(
    "text", x = 0.92 * limite, y = 0.19 * limite, hjust = 1,
    label = "Taxa maior para\ncólon e reto", lineheight = 1.04,
    size = 4, colour = "#075969"
  ) +
  scale_colour_manual(values = cores, guide = "none") +
  scale_fill_manual(values = cores, labels = rotulos_grupos) +
  scale_shape_manual(values = c(21, 23, 21), labels = rotulos_grupos) +
  scale_x_continuous(breaks = seq(0, limite, by = 5)) +
  scale_y_continuous(breaks = seq(0, limite, by = 5)) +
  coord_equal(xlim = c(0, limite), ylim = c(0, limite), expand = FALSE) +
  labs(
    title = "Dois cânceres, uma inversão regional",
    subtitle = subtitulo,
    x = "Cólon e reto",
    y = "Colo do útero",
    fill = NULL,
    shape = NULL,
    caption = paste0(
      "Cada ponto representa uma UF. Incidência estimada por 100 mil mulheres, ajustada por idade.\n",
      "Fonte: INCA, Estimativa 2026."
    )
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    text = element_text(colour = tinta),
    plot.background = element_rect(fill = fundo, colour = NA),
    plot.margin = margin(18, 19, 13, 19),
    plot.title = element_text(size = 22, face = "bold", margin = margin(b = 8)),
    plot.title.position = "plot",
    plot.subtitle = element_text(colour = secundario, lineheight = 1.18, margin = margin(b = 13)),
    plot.caption = element_text(
      colour = secundario, size = 9.3, hjust = 0, lineheight = 1.16, margin = margin(t = 7)
    ),
    plot.caption.position = "plot",
    panel.grid = element_blank(),
    panel.border = element_rect(colour = "#BBC7C3", fill = NA, linewidth = 0.4),
    axis.title = element_text(face = "bold"),
    axis.title.x = element_text(margin = margin(t = 6)),
    axis.title.y = element_text(margin = margin(r = 6)),
    axis.text = element_text(colour = secundario),
    legend.position = "bottom",
    legend.text = element_text(size = 10.5),
    legend.box.spacing = grid::unit(4, "pt"),
    legend.spacing.x = grid::unit(5, "pt")
  )

ggsave(
  "inversao_regional_cancer.svg", figura,
  device = svglite::svglite, width = 7.7, height = 7.55, bg = fundo
)
