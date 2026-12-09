#textos que mudam com os filtros (a manchete diz a conclusao do grafico)
num <- function(x, d = 0) format(round(x, d), nsmall = d, decimal.mark = ",")
pct_txt <- function(x) paste0(num(x), "%")

correlacao <- function(x, y) {
  if (length(x) < 5) return(NULL)
  t <- suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
  list(rho = unname(t$estimate), p = t$p.value)
}

forca <- function(r) {
  a <- abs(r$rho)
  if (r$p > 0.05 || a < 0.2) "sem relação clara" else if (a < 0.4) "relação fraca" else "relação moderada ou forte"
}

frase_faces <- function(res) {
  r <- res |> filter(n_jogos > 0) |> mutate(grupo = paste0(regiao, " - ", genero_jogo))
  if (nrow(r) == 0) return("Nenhum jogo com esses filtros.")
  if (nrow(r) == 1) return(paste0("Com esses filtros só resta um grupo (", r$grupo, "): ", pct_txt(r$nao_masc), " de personagens não masculinas."))
  alto <- r |> slice_max(nao_masc, n = 1, with_ties = FALSE)
  baixo <- r |> slice_min(nao_masc, n = 1, with_ties = FALSE)
  paste0("Entre os grupos, a menor presença de personagens não masculinas está em ", baixo$grupo, " (",
         pct_txt(baixo$nao_masc), ") e a maior em ", alto$grupo, " (", pct_txt(alto$nao_masc), ").")
}

#destaques que completam a legenda das faces
destaques_faces <- function(res) {
  r <- res |> filter(n_jogos > 0) |> mutate(grupo = paste0(regiao, " - ", genero_jogo))
  if (nrow(r) < 2) return(NULL)
  top <- function(col) { x <- r[which.max(r[[col]]), ]; paste0(x$grupo, " (", pct_txt(x[[col]]), ")") }
  tags$div(class = "destaques",
    tags$div(class = "leg-titulo", "Destaques"),
    tags$p(tags$b("Mais personagens não masculinas: "), top("nao_masc")),
    tags$p(tags$b("Maior equipe feminina: "), top("equipe")),
    tags$p(tags$b("Mais protagonistas não masculinos: "), top("prot")),
    tags$p(tags$b("Mais personagens sexualizados: "), top("sex")))
}

frase_papel <- function(p) {
  if (nrow(p) == 0) return("Nenhum personagem com esses filtros.")
  m <- p |> group_by(papel) |> summarise(pct = mean(genero == "Mulher") * 100, .groups = "drop")
  g <- function(x) { v <- m$pct[m$papel == x]; if (length(v) == 0) NA else v }
  paste0("Mulheres são ", pct_txt(g("Protagonista ou principal")), " dos protagonistas e principais e ",
         pct_txt(g("Vilão principal")), " dos vilões principais.")
}

frase_tempo <- function(j) {
  r <- correlacao(j$lancamento, j$pct_nao_masc)
  if (is.null(r)) return("Poucos jogos para estimar uma tendência.")
  paste0("Entre ", nrow(j), " jogos, ", forca(r), " entre ano e % de não masculinas (Spearman ρ = ",
         num(r$rho, 2), ").")
}

frase_equipe <- function(j) {
  r <- correlacao(j$pct_mulheres_equipe, j$pct_nao_masc)
  if (is.null(r)) return("Poucos jogos para estimar uma relação.")
  paste0("Equipes com mais mulheres e personagens não masculinas: ", forca(r), " (ρ = ", num(r$rho, 2), ", ",
         nrow(j), " jogos).")
}

frase_aluvial <- function(p) {
  if (nrow(p) == 0) return("Nenhum personagem com esses filtros.")
  m <- p |> mutate(mulher = genero == "Mulher")
  prot <- m |> filter(papel == "Protagonista ou principal")
  sec <- m |> filter(papel == "Aliado ou secundário")
  paste0("Mulheres são ", pct_txt(mean(m$mulher) * 100), " dos ", nrow(p), " personagens, ",
         pct_txt(mean(prot$mulher) * 100), " entre protagonistas e principais.")
}

frase_nota <- function(j) {
  r <- correlacao(j$Avg_Reviews, j$pct_nao_masc)
  if (is.null(r)) return("Poucos jogos para estimar uma relação.")
  paste0("Nota da crítica e personagens não masculinas: ", forca(r), " (ρ = ", num(r$rho, 2), ", ", nrow(j), " jogos).")
}

frase_regiao <- function(j) {
  if (nrow(j) == 0) return("Nenhum jogo com esses filtros.")
  m <- j |> group_by(regiao) |> summarise(md = median(pct_nao_masc), .groups = "drop")
  if (nrow(m) == 1) return(paste0("Mediana de ", pct_txt(m$md), " de personagens não masculinas (", m$regiao, ")."))
  a <- slice_max(m, md, n = 1, with_ties = FALSE); b <- slice_min(m, md, n = 1, with_ties = FALSE)
  paste0("A mediana vai de ", pct_txt(b$md), " (", b$regiao, ") a ", pct_txt(a$md), " (", a$regiao, ").")
}

frase_idade <- function(p) {
  jov <- function(x) mean(x$faixa %in% c("Até 17 anos", "Jovem adulto")) * 100
  m <- p |> filter(genero == "Mulher"); h <- p |> filter(genero == "Homem")
  if (nrow(m) == 0 || nrow(h) == 0) return("Escolha mulheres e homens para comparar.")
  paste0(pct_txt(jov(m)), " das mulheres são jovens (até 17 ou jovem adulto), contra ", pct_txt(jov(h)), " dos homens.")
}

frase_barras <- function(p) {
  m <- p |> filter(genero == "Mulher"); h <- p |> filter(genero == "Homem")
  if (nrow(m) == 0 || nrow(h) == 0) return("Escolha mulheres e homens para comparar.")
  paste0('<span style="color:', cores_genero[["Mulher"]], '">', pct_txt(mean(m$alguma_sex) * 100),
         ' das mulheres</span> têm alguma sexualização, contra <span style="color:', cores_genero[["Homem"]], '">',
         pct_txt(mean(h$alguma_sex) * 100), ' dos homens</span>.')
}

indicadores <- function(j, p) {
  item <- function(valor, rotulo) tags$div(class = "ind", tags$div(class = "ind-n", valor), tags$div(class = "ind-r", rotulo))
  tags$div(class = "indicadores",
           item(nrow(j), "jogos"), item(nrow(p), "personagens"),
           item(pct_txt(mean(j$pct_nao_masc)), "não masculinas (média)"),
           item(pct_txt(mean(j$pct_mulheres_equipe)), "mulheres na equipe (média)"))
}

#caixa que aparece ao passar o mouse sobre um ponto
caixa_dica <- function(hover, ponto, texto) {
  if (is.null(hover) || nrow(ponto) == 0) return(NULL)
  tags$div(class = "dica", style = paste0("left:", hover$coords_css$x + 12, "px; top:", hover$coords_css$y + 12, "px;"),
           HTML(texto(ponto[1, ])))
}

#aba dados e metodo: dados, programas, pacotes, faces, organizacao, design e referencias
b <- function(x) paste0("<b>", x, "</b>")
cd <- function(x) paste0("<code>", x, "</code>")
tx <- function(...) tags$p(HTML(paste0(...)))
sobre_construcao <- function() {
  pacote <- function(nome, uso) tags$tr(tags$td(tags$code(nome)), tags$td(uso))
  tags$div(class = "sobre",
    tags$p(class = "apoio", "Dados"),
    tx("Banco Gender Representation in Video Games (BR33SA, [s.d.]), do Kaggle: 64 jogos bem avaliados, lançados de 2012 a 2022, e seus 637 personagens, ligados pela chave Game_Id. Ele cobre só esses jogos, não toda a indústria."),
    tags$p(class = "apoio", "Programas utilizados"),
    tx(b("R"), " (R CORE TEAM, [s.d.]): tratamento dos dados, cálculos (médias, medianas e correlação de Spearman), gráficos e textos das manchetes."),
    tx(b("Shiny"), " (CHANG et al., [s.d.]): transforma o código R em um aplicativo web, em que cada filtro da lateral vira um objeto reativo (", cd("reactive()"), ") e cada gráfico é redesenhado por ", cd("renderPlot()"), "."),
    tx(b("Procreate"), " (SAVAGE INTERACTIVE, [s.d.]): desenho, no iPad, das 22 peças da Peach usadas nas faces."),
    tx(b("Claude e Consensus"), ": uso de inteligência artificial para entender códigos, pacotes e erros e para encontrar referências."),
    tags$p(class = "apoio", "Pacotes e seus usos"),
    tags$table(class = "pacotes",
      pacote("shinydashboard", "cabeçalho, menu lateral, abas e caixas"),
      pacote("ggplot2", "todos os gráficos (WICKHAM, 2016)"),
      pacote("ggalluvial", "fluxo gênero, papel e faixa etária (BRUNSON, 2020)"),
      pacote("dplyr", "filtrar e resumir as tabelas"),
      pacote("readr", "ler os arquivos CSV"),
      pacote("forcats, stringr, scales", "ordenar categorias, quebrar rótulos e formatar números"),
      pacote("magick", "empilhar as peças da Peach e pintar a coroa (OOMS, [s.d.])"),
      pacote("DT", "tabela interativa dos jogos"),
      pacote("ragg", "desenho mais suave dos gráficos (opcional)")
    )
  )
}

sobre_faces <- function() {
  tags$div(class = "sobre",
    tx("Cada rosto é um grupo de jogos (região do estúdio x gênero do jogo) e cada traço é uma variável, como nas faces de Chernoff (CHERNOFF, 1973)."),
    tx("Escolhi a Peach porque a donzela em perigo é um dos critérios de sexualização do banco. Ela foi desenhada por mim, à mão, no Procreate, e empilhada no R com o magick; é uma releitura própria de uma personagem da Nintendo."),
    tx(b("Coroa (cor)"), " = região; ", b("joias"), " = % de mulheres na equipe; ", b("cabelo"), " = % de personagens não masculinas; ",
           b("sorriso"), " = % de protagonistas não masculinos; ", b("brincos"), " = % com alguma sexualização. Quanto maior o valor, mais elaborado o traço."),
    tx("Alguns grupos têm só 3 ou 4 jogos, então os valores são só um indício.")
  )
}

sobre_organizacao <- function() {
  tags$div(class = "sobre",
    tags$p(class = "apoio", "Organização"),
    tx(cd("global.R"), " carrega pacotes e funções; ", cd("ui.R"), " define a tela; ", cd("server.R"), " liga filtros e saídas; ",
           cd("funcoes/"), " guarda cores, dados, faces, textos e gráficos; ", cd("dados/"), " e ", cd("pecas/"), " guardam os CSVs e as peças desenhadas; ",
           cd("www/"), " guarda o estilo."),
    tags$p(class = "apoio", "Escolhas de design"),
    tx("Seguindo Tufte (TUFTE, 1983), o fundo é branco, não há grade vertical, os valores ficam escritos sob os rostos e não há legenda onde o rótulo já está no gráfico."),
    tx("A cor só aparece quando tem função. A região usa cor e forma (", "&#9679; &#9632; &#9650; &#9670;", "), com a legenda nos filtros; o gênero usa rosa e azul, e a manchete colorida faz o papel de legenda. A paleta é qualitativa, no espaço HCL (ZEILEIS; HORNIK; MURRELL, 2009), e as formas permitem ler sem cor (WILKE, 2019)."),
    tx("As manchetes e os textos acima dos gráficos mudam com os filtros e dão a conclusão de cada um; hover e clique trazem o detalhe quando se pede. As abas foram dimensionadas para caber na tela, e o rosa do cabeçalho e do menu é uma homenagem à Peach.")
  )
}

sobre_referencias <- function() {
  r <- tx
  tags$div(class = "sobre refs",
    r("BR33SA. ", b("Gender Representation in Video Games"), ". Kaggle, [s.d.]. Disponível em: https://www.kaggle.com/datasets/br33sa/gender-representation-in-video-games. Acesso em: 17 out. 2026."),
    r("BRUNSON, Jason Cory. ggalluvial: layered grammar for alluvial plots. ", b("Journal of Open Source Software"), ", v. 5, n. 49, art. 2017, 2020."),
    r("CHANG, Winston et al. ", b("shiny"), ": web application framework for R. R package. [S. l.]: CRAN, [s.d.]. Disponível em: https://CRAN.R-project.org/package=shiny. Acesso em: 29 nov. 2026."),
    r("CHERNOFF, Herman. The use of faces to represent points in k-dimensional space graphically. ", b("Journal of the American Statistical Association"), ", v. 68, n. 342, p. 361-368, 1973."),
    r("LYNCH, Teresa et al. Sexy, strong, and secondary: a content analysis of female characters in video games across 31 years. ", b("Journal of Communication"), ", v. 66, n. 4, p. 564-584, 2016. DOI: 10.1111/jcom.12237."),
    r("OOMS, Jeroen. ", b("magick"), ": advanced graphics and image-processing in R. R package. [S. l.]: CRAN, [s.d.]. Disponível em: https://CRAN.R-project.org/package=magick. Acesso em: 29 nov. 2026."),
    r("R CORE TEAM. ", b("R"), ": a language and environment for statistical computing. Vienna: R Foundation for Statistical Computing, [s.d.]. Disponível em: https://www.R-project.org/. Acesso em: 29 nov. 2026."),
    r("SAVAGE INTERACTIVE. ", b("Procreate"), ". Hobart: Savage Interactive, [s.d.]. Disponível em: https://procreate.com/. Acesso em: 29 nov. 2026."),
    r("TUFTE, Edward R. ", b("The visual display of quantitative information"), ". Cheshire: Graphics Press, 1983."),
    r("WICKHAM, Hadley. ", b("ggplot2"), ": elegant graphics for data analysis. New York: Springer-Verlag, 2016."),
    r("WILKE, Claus O. ", b("Fundamentals of data visualization"), ". Sebastopol: O'Reilly Media, 2019."),
    r("ZEILEIS, Achim; HORNIK, Kurt; MURRELL, Paul. Escaping RGBland: selecting colors for statistical graphics. ", b("Computational Statistics & Data Analysis"), ", v. 53, n. 9, p. 3259-3270, 2009.")
  )
}

#caixa de informacao ao passar o mouse sobre uma faixa do aluvial
info_aluvial <- function(p, hover) {
  h <- estrato_em(p, hover)
  if (is.null(h) || is.null(hover$coords_css)) return(NULL)
  sub <- p[p[[h$variavel]] == h$cat, ]
  linha <- if (h$variavel == "genero") paste0(pct_txt(mean(sub$papel == "Protagonista ou principal") * 100), " são protagonistas ou principais")
           else paste0(pct_txt(mean(sub$genero == "Mulher") * 100), " são mulheres")
  tags$div(class = "dica", style = paste0("left:", hover$coords_css$x + 12, "px; top:", hover$coords_css$y + 12, "px;"),
           HTML(paste0("<b>", h$cat, "</b><br>", h$n, " personagens (", pct_txt(h$n / nrow(p) * 100), " do total)<br>", linha,
                       "<br><i>clique para destacar o fluxo</i>")))
}

#caixa generica de hover (html ja pronto) na posicao do mouse
dica_html <- function(hover, html) {
  if (is.null(hover) || is.null(hover$coords_css)) return(NULL)
  tags$div(class = "dica", style = paste0("left:", hover$coords_css$x + 12, "px; top:", hover$coords_css$y + 12, "px;"), HTML(html))
}

#linha do eixo discreto sob o mouse (1 = primeiro nivel de baixo para cima)
linha_em <- function(hover, n) {
  if (is.null(hover) || is.null(hover$y)) return(NULL)
  k <- round(hover$y)
  if (k < 1 || k > n || abs(hover$y - k) > 0.45) NULL else k
}

dica_papel <- function(p, hover) {
  if (nrow(p) == 0) return(NULL)
  d <- dados_papel(p); lv <- rev(intersect(levels(p$papel), as.character(d$papel)))
  k <- linha_em(hover, length(lv)); if (is.null(k)) return(NULL)
  r <- d[as.character(d$papel) == lv[k], ]
  dica_html(hover, paste0("<b>", r$papel, "</b><br>", r$mulheres, " mulheres entre ", r$n, " personagens (", pct_txt(r$pct), ")"))
}

dica_barras <- function(p, hover) {
  r <- dados_barras(p); if (is.null(r)) return(NULL)
  lv <- rev(tipos_sex[tipos_sex %in% r$tipo])
  k <- linha_em(hover, length(lv)); if (is.null(k)) return(NULL)
  l <- function(g) { x <- r[r$tipo == lv[k] & r$genero == g, ]
    paste0(if (g == "Mulher") "mulheres" else "homens", ": ", x$n, " de ", x$total, " (", pct_txt(x$pct), ")") }
  dica_html(hover, paste0("<b>", lv[k], "</b><br>", l("Mulher"), "<br>", l("Homem")))
}

dica_idade <- function(p, hover) {
  if (nrow(p) == 0) return(NULL)
  d <- dados_idade(p); lv <- levels(droplevels(d$rot))
  k <- linha_em(hover, length(lv)); if (is.null(k) || is.null(hover$x)) return(NULL)
  sub <- d[d$rot == lv[k], ]; sub <- sub[order(as.integer(sub$faixa)), ]
  i <- which(hover$x <= cumsum(sub$pct))[1]; if (is.na(i)) return(NULL)
  dica_html(hover, paste0("<b>", sub$faixa[i], "</b><br>", sub$n[i], " personagens (", pct_txt(sub$pct[i]), " ", c(Mulher = "das mulheres", Homem = "dos homens", Outros = "dos outros")[[as.character(sub$genero[i])]], ")"))
}

#paragrafos de abertura de cada aba e leitura de cada grafico (mudam com os filtros)
negrito <- function(x) paste0("<b>", x, "</b>")
par_resumo <- function(...) tags$p(class = "resumo", HTML(paste0(...)))
leitura <- function(...) tags$p(class = "leitura", HTML(paste0(...)))
sem_dados <- function() leitura("Nenhum dado com esses filtros.")

intro_panorama <- function(j, p, anos_sel) {
  tagList(
    par_resumo("Como mulheres e outras identidades de gênero aparecem nos jogos importa: jogos alcançam um público enorme e variado, e seus personagens ",
               "mostram quem pode ser herói, vilão ou apoio. Uma análise de conteúdo de 571 jogos com personagens femininas jogáveis, lançados entre 1983 e 2014, concluiu que elas ainda aparecem mais ",
               "em papéis secundários e são mais sexualizadas do que as principais (LYNCH et al., 2016). Medir como isso acontece em jogos mais recentes é o ponto de partida deste dashboard."),
    par_resumo("Este dashboard usa ", negrito(paste(nrow(j), "jogos")), " lançados entre ", anos_sel[1], " e ", anos_sel[2], " e seus ",
               negrito(paste(nrow(p), "personagens")), " (Gender Representation in Video Games, Kaggle). Aqui, cada rosto da Peach resume um grupo de jogos ",
               "(região do estúdio x gênero do jogo) e cada traço do desenho é uma variável, como mostra a legenda. Passe o mouse sobre um rosto para ver os valores e os jogos ",
               "do grupo. As abas seguintes detalham os jogos e os personagens, e os filtros da lateral recortam tudo de uma vez.")
  )
}

resumo_jogos <- function(j) {
  if (nrow(j) == 0) return(par_resumo("Nenhum jogo com esses filtros."))
  par_resumo("Aqui cada ponto é um jogo, com cor e forma da região do estúdio (a legenda está nos filtros). Nos ",
             negrito(paste(nrow(j), "jogos")), " do recorte, a média é de ", negrito(paste0(pct_txt(mean(j$pct_nao_masc)), " de personagens não masculinas")),
             " e de ", negrito(paste0(pct_txt(mean(j$pct_mulheres_equipe)), " de mulheres na equipe")),
             ". Os gráficos cruzam a presença de personagens não masculinas com o ano, a equipe, a região e a nota da crítica.")
}

resumo_pers <- function(p) {
  if (nrow(p) == 0) return(par_resumo("Nenhum personagem com esses filtros."))
  par_resumo("Aqui cada unidade é um personagem. Dos ", negrito(paste(nrow(p), "personagens")), " do recorte, ",
             negrito(paste0(pct_txt(mean(p$genero == "Mulher") * 100), " são mulheres")), " e ", pct_txt(mean(p$alguma_sex) * 100),
             " têm alguma sexualização. Os gráficos mostram como gênero, papel e idade se combinam e quais tipos de sexualização aparecem. ",
             "Passe o mouse nos gráficos para ver os números e clique nas faixas do fluxo para destacar um caminho.")
}

leitura_tempo <- function(j, ate) {
  if (nrow(j) == 0) return(sem_dados())
  leitura("Cada ponto é um jogo e a linha tracejada é a tendência. Até ", negrito(ate), " há ", negrito(nrow(j)), " jogos, com média de ",
          pct_txt(mean(j$pct_nao_masc)), " de personagens não masculinas. Use o slider ou o play para ver o ano a ano.")
}

leitura_equipe <- function(j) {
  if (nrow(j) == 0) return(sem_dados())
  z <- j$pct_mulheres_equipe == 0
  if (!any(z) || all(z)) return(leitura("Cada ponto é um jogo. Todos os jogos do recorte estão no mesmo grupo de equipe, então não há o que comparar."))
  leitura("Cada ponto é um jogo. ", negrito(pct_txt(mean(z) * 100)), " dos jogos não têm mulheres na equipe e neles a média de personagens não masculinas é ",
          pct_txt(mean(j$pct_nao_masc[z])), "; nos demais, ", pct_txt(mean(j$pct_nao_masc[!z])), ".")
}

leitura_regiao <- function(j) {
  if (nrow(j) == 0) return(sem_dados())
  n <- j |> count(regiao) |> slice_max(n, n = 1, with_ties = FALSE)
  leitura("Cada ponto é um jogo e o traço marca a mediana da região, da menor (embaixo) para a maior (em cima). A região com mais jogos no recorte é ",
          negrito(n$regiao), " (", n$n, " de ", nrow(j), ").")
}

leitura_nota <- function(j) {
  if (nrow(j) < 4) return(sem_dados())
  m <- median(j$Avg_Reviews); alto <- j$Avg_Reviews > m
  if (!any(alto) || all(alto)) return(leitura("Cada ponto é um jogo, posicionado pela nota média da crítica."))
  leitura("Cada ponto é um jogo. A nota mediana é ", negrito(num(m, 1)), ": acima dela a média de personagens não masculinas é ",
          pct_txt(mean(j$pct_nao_masc[alto])), "; do valor da mediana para baixo, ", pct_txt(mean(j$pct_nao_masc[!alto])), ".")
}

leitura_aluvial <- function(p) {
  if (nrow(p) == 0) return(sem_dados())
  m <- p |> filter(genero == "Mulher"); h <- p |> filter(genero == "Homem")
  if (nrow(m) == 0 || nrow(h) == 0) return(leitura("A altura de cada faixa é proporcional ao número de personagens; os fluxos ligam gênero, papel e faixa etária."))
  leitura("A altura de cada faixa é proporcional ao número de personagens e os fluxos ligam gênero, papel e idade. ",
          negrito(pct_txt(mean(m$papel == "Protagonista ou principal") * 100)), " das mulheres são protagonistas ou principais, contra ",
          negrito(pct_txt(mean(h$papel == "Protagonista ou principal") * 100)), " dos homens.")
}

leitura_papel <- function(p) {
  if (nrow(p) == 0) return(sem_dados())
  d <- dados_papel(p) |> slice_max(pct, n = 1, with_ties = FALSE)
  leitura("Cada ponto é a porcentagem de mulheres em um papel. O papel mais feminino é ", negrito(tolower(as.character(d$papel))), ", com ",
          d$mulheres, " mulheres entre ", d$n, " personagens.")
}

leitura_barras <- function(p) {
  r <- dados_barras(p)
  if (is.null(r) || !all(c("Mulher", "Homem") %in% r$genero)) return(leitura("Compara a porcentagem de mulheres e de homens com cada tipo de sexualização."))
  mu <- r[r$genero == "Mulher", ] |> slice_max(pct, n = 1, with_ties = FALSE)
  leitura("Cada barra é a porcentagem de personagens do gênero com aquele tipo de sexualização. Entre as mulheres, o mais comum é ",
          negrito(tolower(mu$tipo)), " (", pct_txt(mu$pct), ").")
}

leitura_idade <- function(p) {
  if (nrow(p) == 0) return(sem_dados())
  topo <- function(g) { x <- p[p$genero == g, ]; if (nrow(x) == 0) return(NULL)
    t <- sort(table(x$faixa), decreasing = TRUE)[1]; paste0(tolower(names(t)), " (", pct_txt(t / nrow(x) * 100), ")") }
  mu <- topo("Mulher"); ho <- topo("Homem")
  if (is.null(mu) || is.null(ho)) return(leitura("Cada barra soma 100% dentro do gênero e mostra como as idades se distribuem."))
  leitura("Cada barra soma 100% dentro do gênero. A faixa mais comum entre as mulheres é ", negrito(mu), "; entre os homens, ", negrito(ho), ".")
}
