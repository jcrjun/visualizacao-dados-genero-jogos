#graficos da aba de jogos: ponto com cor e forma por regiao
base_pontos <- function(j) {
  ggplot(j) +
    scale_colour_manual(values = cores_regiao, drop = FALSE) +
    scale_shape_manual(values = formas_regiao, drop = FALSE) +
    tema_av2() + theme(legend.position = "none")
}

g_tempo <- function(j, ate) {
  d <- j |> filter(lancamento < ate + 1)
  if (nrow(d) == 0) return(grafico_aviso())
  g <- base_pontos(d) + aes(lancamento, pct_nao_masc) + geom_point(aes(colour = regiao, shape = regiao), size = 3.2, alpha = 0.85)
  if (nrow(d) >= 8) g <- g + geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = azul,
                                           linewidth = 0.5, linetype = "dashed", formula = y ~ x)
  g + scale_x_continuous(limits = c(2012, 2023), breaks = seq(2012, 2022, 2)) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(x = NULL, y = "% não masculinas")
}

g_equipe <- function(j) {
  if (nrow(j) == 0) return(grafico_aviso())
  g <- base_pontos(j) + aes(pct_mulheres_equipe, pct_nao_masc) + geom_point(aes(colour = regiao, shape = regiao), size = 3.2, alpha = 0.85)
  if (nrow(j) >= 8) g <- g + geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = azul,
                                           linewidth = 0.5, linetype = "dashed", formula = y ~ x)
  g + scale_x_continuous(labels = function(x) paste0(x, "%")) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(x = "% de mulheres na equipe", y = "% não masculinas")
}

#estratos do aluvial (posicao de cada faixa no eixo y), usados no hover e no clique
estratos_aluvial <- function(p) {
  N <- nrow(p)
  eixos <- list(genero = p$genero, papel = p$papel, faixa = p$faixa)
  do.call(rbind, lapply(seq_along(eixos), function(k) {
    v <- eixos[[k]]
    n <- as.integer(table(v)); cat <- levels(v)
    n <- n[n > 0]; cat <- cat[table(v) > 0]
    topo <- N - c(0, head(cumsum(n), -1))
    data.frame(eixo = k, variavel = names(eixos)[k], cat = cat, n = n, ymax = topo, ymin = topo - n)
  }))
}

#faixa do aluvial sob o mouse (ou NULL)
estrato_em <- function(p, ponto) {
  if (is.null(ponto) || is.null(ponto$x) || nrow(p) == 0) return(NULL)
  e <- estratos_aluvial(p)
  h <- e[abs(e$eixo - ponto$x) <= 0.17 & ponto$y >= e$ymin & ponto$y <= e$ymax, ]
  if (nrow(h) == 0) NULL else h[1, ]
}

#aluvial: genero -> papel -> faixa etaria; sel destaca os fluxos de uma faixa
g_aluvial <- function(p, sel = NULL) {
  if (nrow(p) == 0) return(grafico_aviso())
  d <- p |> count(genero, papel, faixa)
  total <- sum(d$n)
  dest <- rep(TRUE, nrow(d))
  if (!is.null(sel) && sel$variavel %in% names(d)) {
    dest <- as.character(d[[sel$variavel]]) == sel$cat
    if (!any(dest)) dest <- rep(TRUE, nrow(d)) else if (all(dest)) sel <- NULL
  } else sel <- NULL
  d$dest <- factor(dest, levels = c(TRUE, FALSE))
  ggplot(d, aes(y = n, axis1 = genero, axis2 = papel, axis3 = faixa)) +
    geom_alluvium(aes(fill = genero, alpha = dest), width = 0.34, colour = NA, curve_type = "sigmoid") +
    geom_stratum(width = 0.34, fill = "white", colour = claro) +
    geom_label(stat = "stratum", size = 3, colour = azul, fill = alpha("white", 0.88), label.size = 0, lineheight = 0.9,
               label.padding = unit(0.12, "lines"),
               aes(label = ifelse(after_stat(count) / total < 0.13, as.character(after_stat(stratum)),
                                  str_wrap(after_stat(stratum), 11)))) +
    scale_fill_manual(values = cores_genero, guide = "none") +
    scale_alpha_manual(values = c("TRUE" = if (is.null(sel)) 0.6 else 0.9, "FALSE" = 0.1), guide = "none") +
    scale_x_continuous(breaks = 1:3, labels = c("Gênero", "Papel", "Faixa etária"), expand = c(0.02, 0.02)) +
    theme_void(base_size = 10.5) +
    theme(axis.text.x = element_text(colour = cinza, face = "bold", margin = margin(b = 6)),
          plot.background = element_rect(fill = "white", colour = NA))
}

#percentual de mulheres em cada papel
dados_papel <- function(p) {
  p |> group_by(papel) |> summarise(n = n(), mulheres = sum(genero == "Mulher"), pct = mean(genero == "Mulher") * 100, .groups = "drop")
}

g_papel <- function(p) {
  if (nrow(p) == 0) return(grafico_aviso())
  d <- dados_papel(p)
  ggplot(d, aes(pct, fct_rev(papel))) +
    geom_segment(aes(x = 0, xend = pct, yend = fct_rev(papel)), colour = claro, linewidth = 1) +
    geom_point(colour = cores_genero[["Mulher"]], size = 4) +
    geom_text(aes(label = paste0(num(pct), "%  (n = ", n, ")")), hjust = -0.15, size = 3.4, colour = azul) +
    scale_y_discrete(expand = expansion(add = 0.5)) +
    scale_x_continuous(limits = c(0, max(60, max(d$pct) + 25)), labels = function(x) paste0(x, "%")) +
    labs(x = "% de mulheres", y = NULL) + tema_av2() +
    theme(panel.grid.major.y = element_blank())
}

#tipos de sexualizacao: % de mulheres e homens com cada tipo
tipos_sex <- c(Sexualized_clothing = "Roupa sexualizada", Trophy = "Troféu",
               `Damsel in Distress` = "Donzela em perigo", `Sexualized Cutscenes` = "Cenas sexualizadas")

dados_barras <- function(p) {
  d <- p |> filter(genero %in% c("Mulher", "Homem"))
  if (nrow(d) == 0) return(NULL)
  l <- do.call(rbind, lapply(names(tipos_sex), function(v)
    data.frame(genero = d$genero, tipo = tipos_sex[[v]], tem = d[[v]] > 0)))
  r <- l |> group_by(tipo, genero) |> summarise(n = sum(tem), total = n(), pct = mean(tem) * 100, .groups = "drop")
  r$genero <- factor(r$genero, levels = c("Homem", "Mulher"))
  r
}

g_barras <- function(p) {
  r <- dados_barras(p)
  if (is.null(r)) return(grafico_aviso())
  tipos <- tipos_sex
  ggplot(r, aes(pct, fct_rev(factor(tipo, levels = tipos)), fill = genero)) +
    geom_col(position = position_dodge(0.7), width = 0.6) +
    geom_text(aes(label = paste0(num(pct, 1), "%")), position = position_dodge(0.7), hjust = -0.15,
              size = 3.3, colour = azul) +
    scale_fill_manual(values = cores_genero) + guides(fill = guide_legend(reverse = TRUE)) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.18)), labels = function(x) paste0(x, "%")) +
    labs(x = "% dos personagens", y = NULL) + tema_av2() +
    theme(panel.grid.major.y = element_blank(), legend.position = "none")
}

tabela_jogos <- function(j) {
  j |> transmute(Jogo = Title, Ano = ano, Região = regiao, Gênero = genero_jogo,
                 `% não masc.` = pct_nao_masc, `% mulheres equipe` = pct_mulheres_equipe) |>
    arrange(desc(Ano))
}

#dispersao simples de nota media dos criticos x % de personagens nao masculinas
g_nota <- function(j) {
  if (nrow(j) == 0) return(grafico_aviso())
  g <- base_pontos(j) + aes(Avg_Reviews, pct_nao_masc) + geom_point(aes(colour = regiao, shape = regiao), size = 3.2, alpha = 0.85)
  if (nrow(j) >= 8) g <- g + geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = azul,
                                           linewidth = 0.5, linetype = "dashed", formula = y ~ x)
  g + scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(x = "Nota média da crítica (0 a 10)", y = "% não masculinas")
}

#posicao vertical de cada jogo no grafico de regiao (deslocamento fixo, sem sorteio)
dados_regiao <- function(j) {
  if (nrow(j) == 0) return(j)
  n <- j |> count(regiao)
  md <- j |> group_by(regiao) |> summarise(md = median(pct_nao_masc), .groups = "drop") |> arrange(md)
  j |> mutate(linha = match(regiao, md$regiao),
              ypos = linha + ((row_number() %% 7) - 3) * 0.05,
              rot = paste0(regiao, " (n = ", n$n[match(regiao, n$regiao)], ")"))
}

#pontos por regiao com a mediana marcada
g_regiao <- function(d) {
  if (nrow(d) == 0) return(grafico_aviso())
  eixo <- d |> distinct(linha, rot) |> arrange(linha)
  ggplot(d, aes(pct_nao_masc, ypos)) +
    geom_point(aes(colour = regiao, shape = regiao), size = 2.8, alpha = 0.8) +
    geom_point(data = d |> group_by(linha) |> summarise(md = median(pct_nao_masc), .groups = "drop"),
               aes(md, linha), shape = "|", size = 9, colour = azul, inherit.aes = FALSE) +
    scale_colour_manual(values = cores_regiao, guide = "none") +
    scale_shape_manual(values = formas_regiao, guide = "none") +
    scale_y_continuous(breaks = eixo$linha, labels = eixo$rot, limits = c(0.5, max(eixo$linha) + 0.5)) +
    scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(x = "% de personagens não masculinas (traço = mediana)", y = NULL) + tema_av2() +
    theme(panel.grid.major.y = element_blank())
}

#faixa etaria dentro de cada genero (100% empilhado)
dados_idade <- function(p) {
  tot <- p |> count(genero) |> rename(total = n)
  d <- p |> count(genero, faixa) |> group_by(genero) |> mutate(pct = n / sum(n) * 100) |> ungroup() |>
    mutate(rot = factor(paste0(genero, " (n = ", tot$total[match(genero, tot$genero)], ")")))
  d$rot <- fct_rev(fct_reorder(d$rot, as.integer(d$genero)))
  d
}

g_idade <- function(p) {
  if (nrow(p) == 0) return(grafico_aviso())
  d <- dados_idade(p)
  tons <- c("Até 17 anos" = "#C9CEE3", "Jovem adulto" = "#8F98C4", "Adulto" = "#5560A0",
            "Meia-idade ou idoso" = "#23263B", "Desconhecida" = "#D9D9D9")
  ggplot(d, aes(pct, rot, fill = faixa)) +
    geom_col(width = 0.6, colour = "white", linewidth = 0.4, position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(pct >= 7, paste0(round(pct), "%"), ""), group = faixa,
                  colour = faixa %in% c("Adulto", "Meia-idade ou idoso")),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.3) +
    scale_colour_manual(values = c("TRUE" = "white", "FALSE" = azul), guide = "none") +
    scale_fill_manual(values = tons) +
    scale_x_continuous(expand = c(0, 0), breaks = c(0, 25, 50, 75, 100), labels = function(x) paste0(x, "%")) +
    labs(x = "% dos personagens de cada gênero", y = NULL) + tema_av2() +
    theme(panel.grid = element_blank())
}
