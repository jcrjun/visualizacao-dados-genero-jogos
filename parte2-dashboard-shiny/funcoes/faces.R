#faces da peach: 22 pecas desenhadas no procreate, lidas uma vez so
ler_peca <- function(nome) image_read(file.path("pecas", paste0(nome, ".png"))) |> image_resize("x1000", filter = "Lanczos")

nomes_pecas <- c(paste0("cabelo_", 1:5), paste0("joia_", 1:5), paste0("sorriso_", 1:5),
                 paste0("brinco_", 0:4), "rosto_base", "cor_coroa")
pecas <- setNames(lapply(nomes_pecas, ler_peca), nomes_pecas)

#cortes de cada traco (mesmos da av1)
cortes <- list(joia = c(10, 20, 30, 40), cabelo = c(30, 35, 40, 45),
               sorriso = c(20, 40, 60, 80), brinco = c(5, 10, 15))

nivel <- function(x, corte) as.integer(findInterval(x, corte) + 1)

#empilha as imagens na ordem dada (a primeira fica embaixo)
empilha <- function(lista) Reduce(function(a, b) image_composite(a, b, operator = "over"), lista)

monta_rosto <- function(cabelo, joia, sorriso, brinco, cor) {
  coroa <- image_colorize(pecas[["cor_coroa"]], 100, cor)
  empilha(list(pecas[[paste0("cabelo_", cabelo)]], pecas[["rosto_base"]],
               pecas[[paste0("sorriso_", sorriso)]], pecas[[paste0("brinco_", brinco)]],
               coroa, pecas[[paste0("joia_", joia)]]))
}

#valor de cada grupo (regiao x genero do jogo) e nivel de cada traco
resumo_faces <- function(j, p) {
  base <- expand.grid(regiao = c("América do Norte", "Europa", "Japão"),
                      genero_jogo = c("Ação/aventura", "RPG"), stringsAsFactors = FALSE)
  jg <- j |> group_by(regiao, genero_jogo) |>
    summarise(n_jogos = n(), equipe = mean(pct_mulheres_equipe), nao_masc = mean(pct_nao_masc),
              prot = sum(Protagonist_Non_Male) / sum(Protagonist) * 100,
              titulos = paste(Title, collapse = " | "), .groups = "drop")
  pg <- p |> group_by(regiao, genero_jogo) |>
    summarise(sex = mean(alguma_sex) * 100, .groups = "drop")
  base |> left_join(jg, by = c("regiao", "genero_jogo")) |>
    left_join(pg, by = c("regiao", "genero_jogo")) |>
    mutate(n_jogos = coalesce(n_jogos, 0L),
           joia = nivel(equipe, cortes$joia), cabelo = nivel(nao_masc, cortes$cabelo),
           sorriso = nivel(prot, cortes$sorriso),
           brinco = if_else(sex == 0, 0L, nivel(sex, cortes$brinco)),
           cor = unname(cores_regiao[regiao]))
}

#imagens viram texto (base64) para o navegador desenhar nitido; guardadas em cache
cache_img <- new.env()
uri_png <- function(chave, cria) {
  if (is.null(cache_img[[chave]])) {
    cache_img[[chave]] <- paste0("data:image/png;base64,", jsonlite::base64_enc(image_write(cria(), format = "png")))
  }
  cache_img[[chave]]
}

rosto_uri <- function(cabelo, joia, sorriso, brinco, cor) {
  chave <- paste("rosto", cabelo, joia, sorriso, brinco, cor)
  uri_png(chave, function() monta_rosto(cabelo, joia, sorriso, brinco, cor) |>
            image_crop("750x870+0+130") |> image_resize("560x", filter = "Lanczos"))
}

#texto da faixa em que cada valor cai (a mesma regra dos cortes das faces)
faixa_txt <- function(x, corte, zero = FALSE) {
  i <- findInterval(x, corte) + 1
  rot <- c(paste0("< ", corte[1], "%"), paste0(corte[-length(corte)], "-", corte[-1], "%"), paste0("≥ ", corte[length(corte)], "%"))
  if (zero && x == 0) "nenhuma" else rot[i]
}

#grade 3 regioes x 2 generos de jogo, com os valores escritos embaixo de cada rosto
html_faces <- function(res) {
  tip <- function(r) {
    tit <- strsplit(r$titulos, " | ", fixed = TRUE)[[1]]
    lista <- if (length(tit) > 10) paste0(paste(tit[1:10], collapse = ", "), " e mais ", length(tit) - 10) else paste(tit, collapse = ", ")
    tags$div(class = "face-tip",
      HTML(paste0("<b>", r$regiao, " - ", r$genero_jogo, "</b> (", r$n_jogos, " jogos)<br>",
        "Joias: <b>", pct_txt(r$equipe), "</b> de mulheres na equipe (faixa ", faixa_txt(r$equipe, cortes$joia), ")<br>",
        "Cabelo: <b>", pct_txt(r$nao_masc), "</b> de personagens não masculinas (faixa ", faixa_txt(r$nao_masc, cortes$cabelo), ")<br>",
        "Sorriso: <b>", pct_txt(r$prot), "</b> de protagonistas não masculinos (faixa ", faixa_txt(r$prot, cortes$sorriso), ")<br>",
        "Brincos: <b>", pct_txt(r$sex), "</b> com alguma sexualização (faixa ", faixa_txt(r$sex, cortes$brinco, zero = TRUE), ")<br>",
        "<span class='tip-jogos'>", lista, "</span>")))
  }
  celula <- function(r) {
    if (r$n_jogos == 0) return(tags$div(class = "face-cel", tags$div(class = "face-vazio", "sem jogos")))
    tags$div(class = "face-cel",
      tags$img(class = "face-img", src = rosto_uri(r$cabelo, r$joia, r$sorriso, r$brinco, r$cor)),
      tags$div(class = "face-n", paste0(r$n_jogos, " jogos")),
      tags$div(class = "face-v",
               HTML(paste0("mulheres na equipe <b>", pct_txt(r$equipe), "</b> - personagens não masc. <b>", pct_txt(r$nao_masc), "</b><br>",
                           "protagonistas não masc. <b>", pct_txt(r$prot), "</b> - com sexualização <b>", pct_txt(r$sex), "</b>"))),
      tip(r))
  }
  cab <- lapply(c("América do Norte", "Europa", "Japão"), function(rg)
    tags$div(class = "face-cab", style = paste0("border-bottom: 3px solid ", cores_regiao[[rg]], ";"), rg))
  linhas <- lapply(c("Ação/aventura", "RPG"), function(gj) {
    c(list(tags$div(class = "face-lin", gj)),
      lapply(c("América do Norte", "Europa", "Japão"), function(rg)
        celula(res[res$regiao == rg & res$genero_jogo == gj, ])))
  })
  tags$div(class = "face-grade", tags$div(), cab, unlist(linhas, recursive = FALSE))
}

#legenda lateral: um rosto montado com setas apontando o que cada parte mostra
html_legenda <- function() {
  uri <- uri_png("leg_central", function()
    monta_rosto(3, 3, 3, 2, "#BFBFBF") |> image_crop("750x870+0+130") |> image_resize("420x", filter = "Lanczos"))
  rot <- function(x, y, linhas, ancora = "start")
    lapply(seq_along(linhas), function(i)
      tags$text(x = x, y = y + (i - 1) * 12.5, `text-anchor` = ancora, class = if (i == 1) "svg-tit" else "svg-txt", linhas[i]))
  seta <- function(x1, y1, x2, y2)
    list(tags$line(x1 = x1, y1 = y1, x2 = x2, y2 = y2, class = "svg-lin"),
         tags$circle(cx = x2, cy = y2, r = 2.2, class = "svg-pt"))
  tags$div(class = "leg-lateral",
    tags$div(class = "leg-titulo", "Legenda"),
    HTML(as.character(tags$svg(viewBox = "0 0 340 185", class = "leg-svg",
      tags$image(href = uri, x = 88, y = 8, width = 144, height = 167),
      seta(70, 29, 140, 29), rot(0, 20, c("Joias", "% mulheres", "na equipe")),
      seta(70, 118, 112, 121), rot(0, 104, c("Brincos", "% com alguma", "sexualização")),
      seta(240, 76, 224, 92), rot(244, 56, c("Cabelo", "% personagens", "não masculinas")),
      seta(240, 146, 164, 124), rot(244, 132, c("Sorriso", "% protagonistas", "não masculinos"))
    ))),
    tags$div(class = "leg-nota", "Quanto maior o valor, mais elaborado o traço."),
    tags$div(class = "leg-nota", "Cor da coroa = região:"),
    tags$div(class = "leg-regioes",
             lapply(c("América do Norte", "Europa", "Japão"), function(rg)
               tags$span(tags$i(style = paste0("background:", cores_regiao[[rg]], ";")), rg))),
    tags$div(class = "leg-nota", "Faixas de cada traço:"),
    tags$table(class = "leg-tab",
      lapply(list(c("Joias", "10, 20, 30, 40%"), c("Cabelo", "30, 35, 40, 45%"),
                  c("Sorriso", "20, 40, 60, 80%"), c("Brincos", "0 (nenhum), 5, 10, 15%")),
             function(l) tags$tr(tags$td(l[1]), tags$td(l[2]))))
  )
}
