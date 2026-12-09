#interface: cabecalho com autoria, filtros na lateral e duas abas principais
dashboardPage(
  skin = "black",
  dashboardHeader(
    title = "Gênero nos jogos", titleWidth = 230,
    tags$li(class = "dropdown autor",
            tags$span(class = "autor-nome", "José Carlos Rodrigues Junior"),
            tags$span(class = "autor-info", "Avaliação 2 - Visualização de Dados Aplicada (CE303) - UFPR 2026"))
  ),

  dashboardSidebar(
    width = 230,
    tags$div(class = "filtros",
      checkboxGroupInput("regiao", "Região do estúdio",
        choiceNames = lapply(regioes, function(r)
          tags$span(tags$span(class = "sim", style = paste0("--c:", cores_regiao[[r]], ";"), simbolos_regiao[[r]]), r)),
        choiceValues = regioes, selected = regioes),
      checkboxGroupInput("genero_jogo", "Gênero do jogo", generos_jogo, selected = generos_jogo),
      sliderInput("anos", "Ano de lançamento", min = anos[1], max = anos[2],
                  value = anos, step = 1, sep = ""),
      checkboxGroupInput("genero_pers", "Gênero do personagem", generos_pers, selected = generos_pers)
    )
  ),

  dashboardBody(
    tags$head(tags$link(rel = "stylesheet", href = "estilo.css"),
              tags$script(HTML("$(function(){ $('body').addClass('fixed'); $(window).trigger('resize'); });"))),
    uiOutput("indicadores"),
    tabsetPanel(
      id = "aba", type = "tabs",

      tabPanel("Panorama e introdução",
        tags$div(class = "aba-jogos",
          uiOutput("intro"),
          fluidRow(
            column(9, box(width = NULL, title = "Perfil de cada grupo: região x gênero do jogo",
                          uiOutput("manchete_faces"),
                          uiOutput("faces"))),
            column(3, box(width = NULL, title = NULL, uiOutput("legenda")))
          )
        )
      ),

      tabPanel("Jogos e estúdios",
        tags$div(class = "aba-jogos",
          uiOutput("resumo_jogos"),
          fluidRow(
            box(width = 6, title = "Jogos no tempo", uiOutput("manchete_tempo"), uiOutput("leitura_tempo"),
                tags$div(class = "slider-tempo",
                  sliderInput("ate_ano", NULL, min = anos[1], max = anos[2], value = anos[2],
                              step = 1, sep = "", width = "100%",
                              animate = animationOptions(interval = 900, loop = FALSE))),
                tags$div(class = "com-dica",
                         plotOutput("tempo", height = "23vh", hover = hoverOpts("hover_tempo", delay = 80, delayType = "throttle")),
                         uiOutput("dica_tempo"))),
            box(width = 6, title = "Equipe e personagens", uiOutput("manchete_equipe"), uiOutput("leitura_equipe"),
                tags$div(class = "com-dica",
                         plotOutput("equipe", height = "28vh", hover = hoverOpts("hover_equipe", delay = 80, delayType = "throttle")),
                         uiOutput("dica_equipe")))
          ),
          fluidRow(
            box(width = 6, title = "Região do estúdio", uiOutput("manchete_regiao"), uiOutput("leitura_regiao"),
                tags$div(class = "com-dica",
                         plotOutput("regiao", height = "28vh", hover = hoverOpts("hover_regiao", delay = 80, delayType = "throttle")),
                         uiOutput("dica_regiao"))),
            box(width = 6, title = "Nota da crítica", uiOutput("manchete_nota"), uiOutput("leitura_nota"),
                tags$div(class = "com-dica",
                         plotOutput("nota", height = "28vh", hover = hoverOpts("hover_nota", delay = 80, delayType = "throttle")),
                         uiOutput("dica_nota")))
          )
        )
      ),

      tabPanel("Personagens",
        tags$div(class = "aba-pers",
          uiOutput("resumo_pers"),
          fluidRow(
            box(width = 7, title = "Gênero, papel e faixa etária", uiOutput("manchete_aluvial"), uiOutput("leitura_aluvial"),
                tags$div(class = "com-dica",
                         plotOutput("aluvial", height = "29vh",
                                    hover = hoverOpts("hover_aluvial", delay = 60, delayType = "throttle"),
                                    click = "click_aluvial"),
                         uiOutput("dica_aluvial"))),
            box(width = 5, title = "Mulheres em cada papel", uiOutput("manchete_papel"), uiOutput("leitura_papel"),
                tags$div(class = "com-dica",
                         plotOutput("papel", height = "29vh", hover = hoverOpts("hover_papel", delay = 60, delayType = "throttle")),
                         uiOutput("dica_papel")))
          ),
          fluidRow(
            box(width = 6, title = "Tipos de sexualização", uiOutput("manchete_barras"), uiOutput("leitura_barras"),
                tags$div(class = "com-dica",
                         plotOutput("barras", height = "28vh", hover = hoverOpts("hover_barras", delay = 60, delayType = "throttle")),
                         uiOutput("dica_barras"))),
            box(width = 6, title = "Idade dos personagens", uiOutput("manchete_idade"), uiOutput("leitura_idade"),
                tags$div(class = "com-dica",
                         plotOutput("idade", height = "28vh", hover = hoverOpts("hover_idade", delay = 60, delayType = "throttle")),
                         uiOutput("dica_idade")))
          )
        )
      ),

      tabPanel("Dados e método",
        tags$div(class = "aba-dados",
          fluidRow(
            box(width = 5, title = "Os jogos por trás dos números", DTOutput("tabela")),
            box(width = 7, title = "Como foi construído", sobre_construcao())
          ),
          fluidRow(
            box(width = 5, title = "As faces de Chernoff e a Peach", sobre_faces()),
            box(width = 7, title = "Organização e design", sobre_organizacao())
          ),
          fluidRow(
            box(width = 12, title = "Referências", sobre_referencias())
          )
        )
      )
    )
  )
)
