#servidor: dados filtrados reativos e uma saida para cada elemento da tela
function(input, output, session) {

  #filtros globais
  jogos_f <- reactive({
    jogos |> filter(regiao %in% input$regiao, genero_jogo %in% input$genero_jogo,
                    ano >= input$anos[1], ano <= input$anos[2])
  })

  pers_f <- reactive({
    personagens |> filter(Game %in% jogos_f()$Game_Id, genero %in% input$genero_pers)
  })

  #jogos ate o ano escolhido no slider (animacao no tempo)
  tempo_f <- reactive(jogos_f() |> filter(ano <= input$ate_ano))

  #leituras dinamicas de cada grafico
  output$leitura_tempo <- renderUI(leitura_tempo(tempo_f(), input$ate_ano))
  output$leitura_equipe <- renderUI(leitura_equipe(jogos_f()))
  output$leitura_regiao <- renderUI(leitura_regiao(jogos_f()))
  output$leitura_nota <- renderUI(leitura_nota(jogos_f()))
  output$leitura_aluvial <- renderUI(leitura_aluvial(pers_f()))
  output$leitura_papel <- renderUI(leitura_papel(pers_f()))
  output$leitura_barras <- renderUI(leitura_barras(pers_f()))
  output$leitura_idade <- renderUI(leitura_idade(pers_f()))

  #textos de abertura de cada aba
  output$intro <- renderUI(intro_panorama(jogos_f(), pers_f(), input$anos))
  output$resumo_jogos <- renderUI(resumo_jogos(jogos_f()))
  output$resumo_pers <- renderUI(resumo_pers(pers_f()))

  #panorama
  faces_res <- reactive(resumo_faces(jogos_f(), pers_f()))

  output$indicadores <- renderUI({
    validate(need(nrow(jogos_f()) > 0, "Nenhum jogo com esses filtros."))
    indicadores(jogos_f(), pers_f())
  })
  output$manchete_faces <- renderUI(tags$p(class = "manchete", frase_faces(faces_res())))
  output$faces <- renderUI(html_faces(faces_res()))
  output$legenda <- renderUI(tagList(html_legenda(), destaques_faces(faces_res())))

  #personagens
  output$manchete_aluvial <- renderUI(tags$p(class = "manchete", frase_aluvial(pers_f())))
  faixa_sel <- reactiveVal(NULL)
  observeEvent(input$click_aluvial, {
    h <- estrato_em(pers_f(), input$click_aluvial)
    nova <- if (is.null(h)) NULL else list(variavel = h$variavel, cat = h$cat)
    faixa_sel(if (identical(nova, faixa_sel())) NULL else nova)
  })
  output$aluvial <- renderPlot(g_aluvial(pers_f(), faixa_sel()), res = 110)
  output$dica_aluvial <- renderUI(info_aluvial(pers_f(), input$hover_aluvial))
  output$manchete_papel <- renderUI(tags$p(class = "manchete", frase_papel(pers_f())))
  output$papel <- renderPlot(g_papel(pers_f()), res = 110)
  output$dica_papel <- renderUI(dica_papel(pers_f(), input$hover_papel))

  #jogos no tempo e na equipe
  output$manchete_tempo <- renderUI(tags$p(class = "manchete", frase_tempo(tempo_f())))
  output$tempo <- renderPlot(g_tempo(jogos_f(), input$ate_ano), res = 110)
  output$dica_tempo <- renderUI({
    pt <- nearPoints(tempo_f(), input$hover_tempo, xvar = "lancamento", yvar = "pct_nao_masc",
                     threshold = 12, maxpoints = 1)
    caixa_dica(input$hover_tempo, pt, function(d)
      paste0("<b>", d$Title, "</b><br>", d$ano, " - ", d$regiao, "<br>", d$pct_nao_masc, "% não masculinas"))
  })

  output$manchete_equipe <- renderUI(tags$p(class = "manchete", frase_equipe(jogos_f())))
  output$equipe <- renderPlot(g_equipe(jogos_f()), res = 110)
  output$dica_equipe <- renderUI({
    pt <- nearPoints(jogos_f(), input$hover_equipe, xvar = "pct_mulheres_equipe", yvar = "pct_nao_masc",
                     threshold = 12, maxpoints = 1)
    caixa_dica(input$hover_equipe, pt, function(d)
      paste0("<b>", d$Title, "</b><br>", d$pct_mulheres_equipe, "% mulheres na equipe<br>",
             d$pct_nao_masc, "% não masculinas"))
  })

  output$manchete_regiao <- renderUI(tags$p(class = "manchete", frase_regiao(jogos_f())))
  reg_f <- reactive(dados_regiao(jogos_f()))
  output$regiao <- renderPlot(g_regiao(reg_f()), res = 110)
  output$dica_regiao <- renderUI({
    pt <- nearPoints(reg_f(), input$hover_regiao, xvar = "pct_nao_masc", yvar = "ypos",
                     threshold = 12, maxpoints = 1)
    caixa_dica(input$hover_regiao, pt, function(d)
      paste0("<b>", d$Title, "</b><br>", d$ano, " - ", d$genero_jogo, "<br>", d$pct_nao_masc, "% não masculinas"))
  })
  output$manchete_nota <- renderUI(tags$p(class = "manchete", frase_nota(jogos_f())))
  output$nota <- renderPlot(g_nota(jogos_f()), res = 110)
  output$dica_nota <- renderUI({
    pt <- nearPoints(jogos_f(), input$hover_nota, xvar = "Avg_Reviews", yvar = "pct_nao_masc",
                     threshold = 12, maxpoints = 1)
    caixa_dica(input$hover_nota, pt, function(d)
      paste0("<b>", d$Title, "</b><br>nota ", d$Avg_Reviews, "<br>", d$pct_nao_masc, "% não masculinas"))
  })

  #sexualizacao e idade
  output$manchete_idade <- renderUI(tags$p(class = "manchete", frase_idade(pers_f())))
  output$idade <- renderPlot(g_idade(pers_f()), res = 110)
  output$manchete_barras <- renderUI(tags$p(class = "manchete", HTML(frase_barras(pers_f()))))
  output$barras <- renderPlot(g_barras(pers_f()), res = 110)
  output$dica_barras <- renderUI(dica_barras(pers_f(), input$hover_barras))
  output$dica_idade <- renderUI(dica_idade(pers_f(), input$hover_idade))
  output$tabela <- renderDT({
    datatable(tabela_jogos(jogos_f()), rownames = FALSE, options = list(pageLength = 5, dom = "ftp"))
  })
}
