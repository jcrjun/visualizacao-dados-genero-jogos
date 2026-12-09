#leitura e limpeza dos tres csv do kaggle (mesmo banco da av1)
jogos_bruto <- read_csv("dados/bruto/games.grivg.csv", show_col_types = FALSE, name_repair = "unique_quiet")
names(jogos_bruto) <- str_trim(names(jogos_bruto))

jogos <- jogos_bruto |>
  select(-starts_with("...")) |>
  mutate(
    ano        = 2000 + as.integer(str_sub(Release, -2)),
    mes        = match(str_sub(Release, 1, 3), month.abb),
    lancamento = ano + (mes - 1) / 12,
    pct_nao_masc        = parse_number(Percentage_non_male),
    pct_mulheres_equipe = parse_number(Team_percentage),
    regiao = case_when(
      Country %in% c("USA", "CAN") ~ "América do Norte",
      Country == "JPN"             ~ "Japão",
      Country %in% c("GBR", "FRA", "AUT", "SWE", "POL", "DNK", "BEL", "FIN", "NOR") ~ "Europa",
      TRUE                         ~ "Outros"),
    genero_jogo = case_when(
      Genre %in% c("Action", "Action-adventure") ~ "Ação/aventura",
      Genre == "RPG"                             ~ "RPG",
      TRUE                                       ~ "Outros")
  )

sex_tipos <- read_csv("dados/bruto/sexualization.grivg.csv", show_col_types = FALSE) |>
  select(Id, Sexualized_clothing, Trophy, `Damsel in Distress`, `Sexualized Cutscenes`)

personagens <- read_csv("dados/bruto/characters.grivg.csv", show_col_types = FALSE) |>
  left_join(jogos |> select(Game_Id, regiao, genero_jogo, ano), by = c("Game" = "Game_Id")) |>
  left_join(sex_tipos, by = "Id") |>
  mutate(
    genero = factor(
      case_when(Gender == "Female" ~ "Mulher", Gender == "Male" ~ "Homem", TRUE ~ "Outros"),
      levels = c("Mulher", "Homem", "Outros")),
    papel = factor(
      case_when(Relevance %in% c("PA", "DA", "MC") ~ "Protagonista ou principal",
                Relevance == "MA"                  ~ "Vilão principal",
                TRUE                               ~ "Aliado ou secundário"),
      levels = c("Protagonista ou principal", "Vilão principal", "Aliado ou secundário")),
    faixa = factor(
      case_when(Age_range %in% c("Infant", "Child", "Teenager") ~ "Até 17 anos",
                Age_range == "Young adult"                      ~ "Jovem adulto",
                Age_range == "Adult"                            ~ "Adulto",
                Age_range %in% c("Middle-aged", "Elderly")      ~ "Meia-idade ou idoso",
                TRUE                                            ~ "Desconhecida"),
      levels = c("Até 17 anos", "Jovem adulto", "Adulto", "Meia-idade ou idoso", "Desconhecida")),
    alguma_sex = Sexualization > 0
  )

regioes      <- c("América do Norte", "Europa", "Japão", "Outros")
generos_jogo <- c("Ação/aventura", "RPG", "Outros")
generos_pers <- c("Mulher", "Homem", "Outros")
anos         <- range(jogos$ano)
