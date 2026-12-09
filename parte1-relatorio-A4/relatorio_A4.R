# AV1 | Representatividade de gênero em videogames | rode tudo com Source

# ---- pacotes e configurações ----
library(ggplot2); library(dplyr); library(tidyr); library(readr); library(forcats)
library(stringr); library(scales); library(magick); library(ggalluvial)
library(ggrepel); library(patchwork); library(showtext)

pasta_pecas <- "pecas"
fonte <- tryCatch({ font_add_google("Inter", "inter"); "inter" },
                  error = function(e) "sans", warning = function(w) "sans")
showtext_auto(); showtext_opts(dpi = 300)
theme_set(theme_minimal(base_size = 9, base_family = fonte))
update_geom_defaults("text", list(family = fonte))

cores_regiao <- c("América do Norte" = "#A28D39", "Europa" = "#64AE6B", "Japão" = "#16C1BF")
cores_genero <- c("Mulher" = "#CE7F95", "Homem" = "#8095CC", "Não-binário" = "#9A9A9A",
                  "Customizável" = "#9A9A9A", "Outros" = "#9A9A9A")
azul <- "#23263B"; cinza <- "#6B6B6B"; claro <- "#D9D9D9"

# ---- dados ----
jogos <- read_csv("dados/bruto/games.grivg.csv", show_col_types = FALSE)
names(jogos) <- str_trim(names(jogos))
jogos <- jogos |>
  select(-starts_with("...")) |>
  mutate(ano = 2000 + as.integer(str_sub(Release, -2)),
         lancamento = ano + (match(str_sub(Release, 1, 3), month.abb) - 1) / 12,
         pct_nao_masc = parse_number(Percentage_non_male),
         pct_mulheres_equipe = parse_number(Team_percentage),
         regiao = case_when(Country %in% c("USA", "CAN") ~ "América do Norte",
                            Country == "JPN" ~ "Japão",
                            Country %in% c("GBR", "FRA", "AUT", "SWE", "POL", "DNK", "BEL", "FIN", "NOR") ~ "Europa",
                            TRUE ~ "Outros"),
         genero_jogo = case_when(Genre %in% c("Action", "Action-adventure") ~ "Ação/aventura",
                                 Genre == "RPG" ~ "RPG", TRUE ~ "Outros"))

personagens <- read_csv("dados/bruto/characters.grivg.csv", show_col_types = FALSE) |>
  left_join(select(jogos, Game_Id, regiao, genero_jogo), by = c("Game" = "Game_Id")) |>
  mutate(genero = factor(case_when(Gender == "Female" ~ "Mulher", Gender == "Male" ~ "Homem",
                                   Gender == "Non-binary" ~ "Não-binário", Gender == "Custom" ~ "Customizável"),
                         levels = c("Mulher", "Homem", "Não-binário", "Customizável")),
         papel = factor(case_when(Relevance == "PA" ~ "Protagonista", Relevance == "DA" ~ "Deuteragonista",
                                  Relevance == "MC" ~ "Principal", Relevance == "MA" ~ "Vilão",
                                  Relevance == "SK" ~ "Sidekick", Relevance == "SC" ~ "Secundário"),
                        levels = c("Protagonista", "Deuteragonista", "Principal", "Vilão", "Sidekick", "Secundário")),
         faixa = factor(case_when(Age_range == "Infant" ~ "Bebê", Age_range == "Child" ~ "Criança",
                                  Age_range == "Teenager" ~ "Adolescente", Age_range == "Young adult" ~ "Jovem adulto",
                                  Age_range == "Adult" ~ "Adulto", Age_range == "Middle-aged" ~ "Meia-idade",
                                  Age_range == "Elderly" ~ "Idoso", Age_range == "Unknown" ~ "Desconhecida"),
                        levels = c("Bebê", "Criança", "Adolescente", "Jovem adulto", "Adulto",
                                   "Meia-idade", "Idoso", "Desconhecida")),
         alguma_sex = Sexualization > 0)

# ---- dados processados (exportados para conferência) ----
dir.create("dados/processado", showWarnings = FALSE, recursive = TRUE)
write_csv(jogos, "dados/processado/jogos.csv")
write_csv(personagens, "dados/processado/personagens.csv")

# ---- gráfico 1: faces de Chernoff ----
## níveis de cada grupo
base_j <- filter(jogos, regiao != "Outros", genero_jogo != "Outros")
base_p <- filter(personagens, regiao != "Outros", genero_jogo != "Outros")

cortes_joia <- c(10, 20, 30, 40)
cortes_cabelo <- c(30, 35, 40, 45)
cortes_sorriso <- c(20, 40, 60, 80)
cortes_brinco <- c(5, 10, 15)
nivel <- function(x, cortes) as.integer(findInterval(x, cortes) + 1)

grupos <- base_j |>
  group_by(regiao, genero_jogo) |>
  summarise(n_jogos = n(), equipe = mean(pct_mulheres_equipe), nao_masc = mean(pct_nao_masc),
            prot = sum(Protagonist_Non_Male) / sum(Protagonist) * 100, .groups = "drop") |>
  left_join(base_p |> group_by(regiao, genero_jogo) |>
              summarise(sex = mean(alguma_sex) * 100, .groups = "drop"),
            by = c("regiao", "genero_jogo")) |>
  mutate(joia = nivel(equipe, cortes_joia), cabelo = nivel(nao_masc, cortes_cabelo),
         sorriso = nivel(prot, cortes_sorriso),
         brinco = if_else(sex == 0, 0L, nivel(sex, cortes_brinco)),
         cor = unname(cores_regiao[regiao]))
print(as.data.frame(grupos), digits = 3)

## peças: lê, acha a área útil e deixa quadrado (funciona com qualquer tamanho de tela)
ler <- function(nome) image_scale(image_read(file.path(pasta_pecas, paste0(nome, ".png"))), "x1366")
empilha <- function(lista) Reduce(function(a, b) image_composite(a, b, operator = "over"), lista)
caixa <- function(img) {
  d <- image_data(img, "rgba")
  a <- matrix(as.integer(d[4, , ]), nrow = dim(d)[2]) > 0
  x <- which(rowSums(a) > 0); y <- which(colSums(a) > 0)
  c(x0 = min(x), y0 = min(y), x1 = max(x), y1 = max(y))
}
recorta <- function(img) {
  b <- caixa(img)
  image_crop(img, sprintf("%dx%d+%d+%d", b[["x1"]] - b[["x0"]] + 1, b[["y1"]] - b[["y0"]] + 1,
                          b[["x0"]] - 1, b[["y0"]] - 1))
}

nomes <- c("rosto_base", "cor_coroa", paste0("cabelo_", 1:5), paste0("joia_", 1:5),
           paste0("sorriso_", 1:5), paste0("brinco_", 1:4))
b <- caixa(empilha(lapply(nomes, ler)))
larg <- b[["x1"]] - b[["x0"]] + 1; alt <- b[["y1"]] - b[["y0"]] + 1
m <- ceiling(max(larg, alt) * 0.03)
lw <- larg + 2 * m; lh <- alt + 2 * m; prop <- lw / lh
ajusta <- function(img)
  img |> image_crop(sprintf("%dx%d+%d+%d", larg, alt, b[["x0"]] - 1, b[["y0"]] - 1)) |>
    image_extent(sprintf("%dx%d", lw, lh), gravity = "center", color = "none")

monta_rosto <- function(cabelo, joia, sorriso, brinco, cor)
  empilha(list(image_colorize(ler("cor_coroa"), 100, cor), ler(paste0("cabelo_", cabelo)),
               ler("rosto_base"), ler(paste0("sorriso_", sorriso)), ler(paste0("brinco_", brinco)),
               ler(paste0("joia_", joia))))

## desenho das 6 faces
x_col <- c("Ação/aventura" = 3.6, "RPG" = 6.5)
y_lin <- c("América do Norte" = 8.35, "Europa" = 5.15, "Japão" = 1.95)
th <- 2.6; tw <- th * prop
grupos <- mutate(grupos, x = x_col[genero_jogo], y = y_lin[regiao])
rostos <- lapply(seq_len(nrow(grupos)), function(i)
  with(grupos[i, ], monta_rosto(cabelo, joia, sorriso, brinco, cor)) |> ajusta() |> image_scale("x500"))

g1 <- ggplot() +
  lapply(seq_len(nrow(grupos)), function(i)
    annotation_raster(as.raster(rostos[[i]]), grupos$x[i] - tw / 2, grupos$x[i] + tw / 2,
                      grupos$y[i] - th / 2, grupos$y[i] + th / 2, interpolate = TRUE)) +
  annotate("text", x_col, 9.95, label = names(x_col), fontface = "bold", size = 2.9, colour = azul) +
  annotate("text", 0.05, y_lin, label = c("América\ndo Norte", "Europa", "Japão"),
           hjust = 0, fontface = "bold", size = 2.9, colour = azul) +
  geom_text(data = grupos, aes(x, y - th / 2 - 0.02, label = paste0(n_jogos, " jogos")),
            size = 2.4, colour = cinza, vjust = 1) +
  scale_x_continuous(limits = c(0, 8.6), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 10.25), expand = c(0, 0)) +
  theme_void()

## referência das faces (como ler)
rot <- function(c, k = "%") c(paste0("< ", c[1], k), paste0(c[-length(c)], "–", c[-1], k),
                              paste0("≥ ", c[length(c)], k))
W <- image_info(ler("rosto_base"))$width; H <- image_info(ler("rosto_base"))$height
cinza_coroa <- image_colorize(ler("cor_coroa"), 100, "#BFBFBF")
mini <- list(
  joia = lapply(1:5, function(i) recorta(empilha(list(cinza_coroa, ler(paste0("joia_", i)))))),
  sorriso = lapply(1:5, function(i) recorta(ler(paste0("sorriso_", i)))),
  cabelo = lapply(1:5, function(i) recorta(ler(paste0("cabelo_", i)))),
  brinco = c(list(NULL), lapply(1:4, function(i)
    recorta(image_crop(ler(paste0("brinco_", i)), sprintf("%dx%d+0+0", W %/% 2, H))))))
rotulos <- list(joia = rot(cortes_joia), sorriso = rot(cortes_sorriso), cabelo = rot(cortes_cabelo),
                brinco = c("sem", paste0("< ", cortes_brinco[1], "%"),
                           paste0(cortes_brinco[1], "–", cortes_brinco[2], "%"),
                           paste0(cortes_brinco[2], "–", cortes_brinco[3], "%"),
                           paste0("≥ ", cortes_brinco[3], "%")))

x_th <- 6.8 + 1.0 * (0:4)
fileira <- function(imgs, y, alt_max, rotulo) {
  tam_px <- sapply(imgs, function(m) if (is.null(m)) c(1, 1) else unlist(image_info(m)[c("width", "height")]))
  s <- min(0.88 / max(tam_px[1, ]), alt_max / max(tam_px[2, ]))
  camadas <- list()
  for (k in 1:5) {
    if (!is.null(imgs[[k]])) {
      w <- tam_px[1, k] * s; h <- tam_px[2, k] * s
      camadas <- c(camadas, list(annotation_raster(as.raster(imgs[[k]]), x_th[k] - w / 2, x_th[k] + w / 2,
                                                   y - h / 2, y + h / 2, interpolate = TRUE)))
    }
    camadas <- c(camadas, list(annotate("text", x_th[k], y - alt_max / 2 - 0.15, label = rotulo[k],
                                        size = 2.1, colour = cinza, vjust = 1)))
  }
  camadas
}

the <- 3.5; twe <- the * prop; cx <- 2.05; cy <- 7.2
ex <- monta_rosto(3, 3, 3, 3, cores_regiao[["América do Norte"]]) |> ajusta() |> image_scale("x600")
ponto <- function(nome, fx, fy) {
  bb <- caixa(ler(nome))
  px <- bb[["x0"]] + fx * (bb[["x1"]] - bb[["x0"]]) - b[["x0"]] + m
  py <- bb[["y0"]] + fy * (bb[["y1"]] - bb[["y0"]]) - b[["y0"]] + m
  c(cx - twe / 2 + px / lw * twe, cy + the / 2 - py / lh * the)
}
alvo <- rbind(ponto("cor_coroa", .5, .4), ponto("sorriso_3", .5, .6),
              ponto("cabelo_3", .03, .25), ponto("brinco_3", .97, .5))
pos_n <- alvo + rbind(c(0.6, 0.45), c(0.7, -0.65), c(-0.4, 0.5), c(0.45, -0.3))
call <- data.frame(n = 1:4, ax = alvo[, 1], ay = alvo[, 2], bx = pos_n[, 1], by = pos_n[, 2])
linhas_y <- c(8.4, 6.75, 4.6, 2.15)
nomes_traco <- c("Joias", "Sorriso", "Cabelo", "Brincos")
var_traco <- c("% mulheres\nna equipe", "% protagonistas\nnão masculinos",
               "% personagens\nnão masculinas", "% com alguma\nsexualização")

g_ref <- ggplot() +
  annotation_raster(as.raster(ex), cx - twe / 2, cx + twe / 2, cy - the / 2, cy + the / 2, interpolate = TRUE) +
  geom_segment(data = call, aes(ax, ay, xend = bx, yend = by), colour = cinza, linewidth = 0.25) +
  geom_point(data = call, aes(bx, by), shape = 21, size = 4.4, fill = "white", colour = azul, stroke = 0.5) +
  geom_text(data = call, aes(bx, by, label = n), size = 2.6, fontface = "bold", colour = azul) +
  annotate("text", 0.05, 9.85, label = "Face-exemplo", hjust = 0, fontface = "bold", size = 2.7, colour = azul) +
  annotate("text", 4.3, 9.85, label = "Variável e escala", hjust = 0, fontface = "bold", size = 2.7, colour = azul) +
  annotate("text", 0.05, 4.45, label = "Cor da coroa = região", hjust = 0, fontface = "bold", size = 2.5, colour = azul) +
  annotate("point", 0.15, c(4.0, 3.65, 3.3), shape = 15, size = 2.4, colour = cores_regiao) +
  annotate("text", 0.34, c(4.0, 3.65, 3.3), label = c("América do Norte", "Europa", "Japão"),
           hjust = 0, size = 2.3, colour = cinza) +
  #annotate("text", 0.05, 2.65, hjust = 0, vjust = 1, size = 2.0, lineheight = 0.95, colour = cinza,
           #label = "A cor identifica a região\ne não representa\num percentual.") +
  annotate("point", 4.35, linhas_y, shape = 21, size = 4.4, fill = "white", colour = azul, stroke = 0.5) +
  annotate("text", 4.35, linhas_y, label = 1:4, size = 2.6, fontface = "bold", colour = azul) +
  annotate("text", 4.62, linhas_y + 0.22, label = nomes_traco, hjust = 0, fontface = "bold", size = 2.8, colour = azul) +
  annotate("text", 4.62, linhas_y - 0.12, label = var_traco, hjust = 0, vjust = 1, size = 1.95, lineheight = 0.92, colour = cinza) +
  annotate("segment", x = 4.2, xend = 11.35, y = c(7.3, 5.75, 2.95), yend = c(7.3, 5.75, 2.95), colour = claro, linewidth = 0.2) +
  annotate("text", 4.2, 0.45, hjust = 0, size = 1.95, lineheight = 0.95, colour = cinza,
           label = "Os níveis aumentam da esquerda para a direita.\nBrincos: sem = 0% de personagens com sexualização.") +
  fileira(mini$joia, linhas_y[1], 0.85, rotulos$joia) +
  fileira(mini$sorriso, linhas_y[2], 0.55, rotulos$sorriso) +
  fileira(mini$cabelo, linhas_y[3], 1.6, rotulos$cabelo) +
  fileira(mini$brinco, linhas_y[4], 0.7, rotulos$brinco) +
  scale_x_continuous(limits = c(0, 11.4), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 10.25), expand = c(0, 0)) +
  theme_void()

# ---- gráfico 2: perfil dos personagens ----
fluxo <- personagens |>
  filter(faixa != "Desconhecida") |>
  mutate(g = fct_collapse(genero, "Outros" = c("Não-binário", "Customizável")),
         p = fct_collapse(papel, "Protagonista" = "Protagonista", "Principal" = c("Principal", "Deuteragonista"),
                          "Vilão" = "Vilão", "Secundário" = c("Secundário", "Sidekick")),
         f = fct_collapse(faixa, "Criança/adol." = c("Bebê", "Criança", "Adolescente"),
                          "Jovem adulto" = "Jovem adulto", "Adulto" = "Adulto", "Meia-idade/idoso" = c("Meia-idade", "Idoso"))) |>
  count(g, p, f)

giro <- 0   # use 90 para escrever os rótulos na vertical
g2 <- ggplot(fluxo, aes(y = n, axis1 = g, axis2 = p, axis3 = f)) +
  geom_alluvium(aes(fill = g), width = 1 / 3.2, alpha = 0.85, colour = NA) +
  geom_stratum(width = 1 / 3.2, fill = "white", colour = cinza, linewidth = 0.25) +
  geom_text(stat = "stratum", aes(label = str_wrap(after_stat(stratum), 10)), angle = giro,
            size = 2.4, lineheight = 0.85, colour = azul) +
  scale_x_discrete(limits = c("Gênero", "Papel", "Faixa etária"), position = "top", expand = c(0.07, 0.07)) +
  scale_fill_manual(values = cores_genero) +
  scale_y_continuous(expand = c(0.02, 0)) +
  theme_void(base_family = fonte) +
  theme(axis.text.x = element_text(face = "bold", colour = cinza, size = 7.5, margin = margin(b = 3)),
        legend.position = "none")

# ---- gráfico 3: tempo ----
d3 <- filter(jogos, regiao != "Outros") |> mutate(regiao = factor(regiao, levels = names(cores_regiao)))
rho <- cor.test(d3$lancamento, d3$pct_nao_masc, method = "spearman", exact = FALSE)$estimate
dest <- bind_rows(slice_max(d3, pct_nao_masc, n = 1, with_ties = FALSE),
                  slice_min(d3, pct_nao_masc, n = 1, with_ties = FALSE))

tema_grafico <- theme(legend.position = "top", legend.margin = margin(0, 0, 0, 0),
                      panel.grid.minor = element_blank(),
                      panel.grid.major = element_line(colour = "#EDEDED", linewidth = 0.3),
                      axis.title = element_text(size = 7, colour = cinza),
                      axis.text = element_text(size = 7), plot.margin = margin(0, 4, 0, 0))

g3 <- ggplot(d3, aes(lancamento, pct_nao_masc)) +
  geom_hline(yintercept = mean(d3$pct_nao_masc), linetype = "dashed", colour = cinza, linewidth = 0.3) +
  geom_point(aes(fill = regiao, shape = regiao), colour = "black", size = 2.2, stroke = 0.4) +
  geom_text_repel(data = dest, aes(label = Title), size = 2.2, family = fonte, colour = azul,
                  segment.colour = cinza, segment.size = 0.2, box.padding = 0.4, seed = 1) +
  scale_fill_manual(values = cores_regiao, name = NULL) +
  scale_shape_manual(values = c(21, 22, 24), name = NULL) +
  scale_x_continuous(breaks = seq(2012, 2022, 2), limits = c(2012, 2023)) +
  scale_y_continuous(limits = c(0, 100), labels = label_percent(scale = 1)) +
  labs(x = "Lançamento", y = "% de personagens não masculinas") +
  tema_grafico

# ---- gráfico 4: sexualização por gênero ----
d4 <- personagens |> group_by(genero) |>
  summarise(n = n(), com = sum(alguma_sex), pct = com / n * 100, .groups = "drop")

g4 <- ggplot(d4, aes(pct, fct_reorder(genero, pct), fill = genero)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%% (%d de %d)", pct, com, n)), hjust = -0.05, size = 2.5, colour = azul) +
  scale_fill_manual(values = cores_genero, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.45)), labels = label_percent(scale = 1)) +
  labs(x = NULL, y = NULL) +
  tema_grafico + theme(panel.grid.major.y = element_blank())

# ---- página A4 vertical ----
cab <- function(titulo, sub = "")
  ggplot() +
    annotate("text", 0, 0.98, label = titulo, hjust = 0, vjust = 1, fontface = "bold", size = 3.7, colour = azul) +
    annotate("text", 0, 0.5, label = sub, hjust = 0, vjust = 1, size = 2.5, colour = cinza) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    coord_cartesian(clip = "off") + theme_void()
bloco <- function(g, titulo, sub, altura)
  wrap_elements(full = patchworkGrob((cab(titulo, sub) / wrap_elements(full = g)) +
                                       plot_layout(heights = c(0.95, altura))))

bA <- bloco(g1, "A.  Faces por região e gênero do jogo", "Cada rosto resume um grupo de jogos (região × gênero do jogo)", 10.25)
bR <- bloco(g_ref, "Como ler as faces de Chernoff", "Um rosto de exemplo mostra onde olhar; as escalas mostram os percentuais.", 10.25)
bB <- bloco(g3, "B.  Presença não masculina no tempo",
            sprintf("Um ponto por jogo (n = %d); tracejado = média (ρ = %s)", nrow(d3), chartr(".", ",", sprintf("%.2f", rho))), 5.75)
bC <- bloco(g4, "C.  Sexualização: rara e concentrada em mulheres", "% de personagens com pelo menos 1 dos 4 critérios", 5.75)
bD <- bloco(g2, "D.  Perfil dos personagens: gênero, papel e idade",
            paste0(sum(fluxo$n), " personagens com idade conhecida; a largura das faixas é a quantidade"), 6.65)

titulo <- ggplot() +
  annotate("text", 10, 2.3, label = "Representatividade de gênero\nem personagens de videogames (2012–2022)",
           fontface = "bold", size = 8.2, lineheight = 0.95, colour = azul) +
  annotate("text", 10, 0.85, label = "Uma análise de diversidade, sexualização e contexto regional",
           size = 3.4, colour = cinza) +
  coord_cartesian(xlim = c(0, 20), ylim = c(0, 3.4), expand = FALSE) + theme_void()

esq <- (bA / bB) + plot_layout(heights = c(11.2, 6.7))
dir <- (bR / bC) + plot_layout(heights = c(11.2, 6.7))
meio <- (esq | dir) + plot_layout(widths = c(8.6, 11.4))
pagina <- (titulo / meio / bD) +
  plot_layout(heights = c(3.3, 17.9, 7.6)) +
  plot_annotation(caption = "Fonte: Gender Representation in Video Games (Kaggle, br33sa).",
                  theme = theme(plot.caption = element_text(size = 6, colour = cinza, hjust = 0.5),
                                plot.margin = margin(6, 14, 4, 14),
                                plot.background = element_rect(fill = "white", colour = NA)))

dir.create("saidas", showWarnings = FALSE)
png("saidas/AV1_pagina.png", width = 21, height = 29.7, units = "cm", res = 300, type = "cairo", bg = "white")
print(pagina); dev.off()
cairo_pdf("saidas/AV1_pagina.pdf", width = 21 / 2.54, height = 29.7 / 2.54)
print(pagina); dev.off()
