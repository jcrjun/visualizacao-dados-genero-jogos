# Parte 2: dashboard Shiny

Dashboard interativo (shiny + shinydashboard) com os mesmos dados da parte 1: gênero em jogos de 2012 a 2022. Os rostos da Peach resumem grupos de jogos e mudam conforme os filtros.

**Aplicativo no ar:** [Gênero nos jogos](https://jcrjun.shinyapps.io/genero-jogos-dashboard/)

**Dashboard online:** https://jcrjun.shinyapps.io/genero-jogos-dashboard/

## Como rodar

1. Abra a pasta `parte2-dashboard-shiny` no RStudio e abra o `ui.R`. A pasta de trabalho precisa ser esta, senão o app não acha `dados/` e `pecas/`.
2. Instale os pacotes (uma vez só):
   ```r
   install.packages(c("shiny","shinydashboard","ggplot2","dplyr","readr","forcats",
                      "stringr","scales","ggalluvial","DT","magick"))
   ```
3. Clique em **Run App**.

O pacote `ragg` é opcional (deixa as linhas dos gráficos mais suaves).

## Estrutura

- `global.R`, `ui.R`, `server.R`: o app
- `funcoes/`: cores, dados, faces, gráficos e textos
- `dados/bruto/`: os 3 CSVs originais (veja `dados/README.md`)
- `pecas/`: partes da face da Peach (PNG, já reduzidas para 750 x 1000 px)
- `www/estilo.css`: visual

## Referências

- BR33SA. Gender Representation in Video Games. Kaggle, [s.d.]. Disponível em: https://www.kaggle.com/datasets/br33sa/gender-representation-in-video-games. Acesso em: 17 out. 2026.
- BRUNSON, Jason Cory. ggalluvial: layered grammar for alluvial plots. Journal of Open Source Software, v. 5, n. 49, art. 2017, 2020.
- CHANG, Winston et al. shiny: web application framework for R. R package. [S. l.]: CRAN, [s.d.]. Disponível em: https://CRAN.R-project.org/package=shiny. Acesso em: 29 nov. 2026.
- CHERNOFF, Herman. The use of faces to represent points in k-dimensional space graphically. Journal of the American Statistical Association, v. 68, n. 342, p. 361-368, 1973.
- LYNCH, Teresa et al. Sexy, strong, and secondary: a content analysis of female characters in video games across 31 years. Journal of Communication, v. 66, n. 4, p. 564-584, 2016. DOI: 10.1111/jcom.12237.
- OOMS, Jeroen. magick: advanced graphics and image-processing in R. R package. [S. l.]: CRAN, [s.d.]. Disponível em: https://CRAN.R-project.org/package=magick. Acesso em: 29 nov. 2026.
- R CORE TEAM. R: a language and environment for statistical computing. Vienna: R Foundation for Statistical Computing, [s.d.]. Disponível em: https://www.R-project.org/. Acesso em: 29 nov. 2026.
- SAVAGE INTERACTIVE. Procreate. Hobart: Savage Interactive, [s.d.]. Disponível em: https://procreate.com/. Acesso em: 29 nov. 2026.
- TUFTE, Edward R. The visual display of quantitative information. Cheshire: Graphics Press, 1983.
- WICKHAM, Hadley. ggplot2: elegant graphics for data analysis. New York: Springer-Verlag, 2016.
- WILKE, Claus O. Fundamentals of data visualization. Sebastopol: O'Reilly Media, 2019.
- ZEILEIS, Achim; HORNIK, Kurt; MURRELL, Paul. Escaping RGBland: selecting colors for statistical graphics. Computational Statistics & Data Analysis, v. 53, n. 9, p. 3259-3270, 2009.
