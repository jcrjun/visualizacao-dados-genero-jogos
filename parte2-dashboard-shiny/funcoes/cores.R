#cores com funcao: regiao (coroa e pontos) e genero do personagem
cores_regiao <- c("América do Norte" = "#A28D39",
                  "Europa"           = "#64AE6B",
                  "Japão"            = "#16C1BF",
                  "Outros"           = "#9A9A9A")

formas_regiao <- c("América do Norte" = 16, "Europa" = 15, "Japão" = 17, "Outros" = 18)

simbolos_regiao <- c("América do Norte" = "●", "Europa" = "■", "Japão" = "▲", "Outros" = "◆")

cores_genero <- c("Mulher" = "#CE7F95", "Homem" = "#8095CC", "Outros" = "#9A9A9A")

azul  <- "#23263B"
cinza <- "#6B6B6B"
claro <- "#D9D9D9"

#tema com pouca tinta: sem grade vertical, sem moldura, legenda no topo
tema_av2 <- function(base = 10.5) {
  theme_minimal(base_size = base) +
    theme(text = element_text(colour = azul),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#EDEDED", linewidth = 0.3),
          axis.title = element_text(colour = cinza),
          axis.text = element_text(colour = cinza),
          legend.position = "top",
          legend.title = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.margin = margin(4, 16, 4, 4))
}

#aviso quando os filtros deixam o grafico vazio
grafico_aviso <- function(texto = "Nenhum dado com esses filtros") {
  ggplot() +
    annotate("text", x = 0, y = 0, label = texto, colour = cinza, size = 5) +
    theme_void()
}
