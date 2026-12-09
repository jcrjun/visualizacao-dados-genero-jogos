# Parte 1: relatório em uma folha A4

Uma página A4 com 4 gráficos sobre gênero em jogos (2012–2022), feita em R com ggplot2 e patchwork. Inclui faces de Chernoff da Princesa Peach, desenhadas à mão no Procreate, coordenadas paralelas, série temporal e diagrama aluvial.

![Relatório A4](saidas/AV1_pagina.png)

PDF em alta resolução: [saidas/AV1_pagina.pdf](saidas/AV1_pagina.pdf)

## Como reproduzir

1. Abra `relatorio-A4.Rproj` no RStudio (assim a pasta de trabalho fica certa).
2. Instale os pacotes (uma vez só):
   ```r
   install.packages(c("ggplot2","dplyr","tidyr","readr","forcats","stringr","scales",
                      "magick","ggalluvial","ggrepel","patchwork","showtext"))
   ```
3. Abra `relatorio_A4.R` e rode tudo (Source). A página sai em `saidas/` e as tabelas limpas em `dados/processado/`.

A fonte Inter é baixada do Google Fonts; sem internet, o script usa a fonte padrão e o visual muda um pouco.

## Estrutura

- `relatorio_A4.R`: limpeza, gráficos e montagem da página
- `dados/bruto/`: CSVs originais; `dados/processado/`: tabelas limpas (gerado)
- `pecas/`: partes da face da Peach (PNG com fundo transparente)
- `saidas/`: resultado (PNG e PDF)

## Referências

- BR33SA. Gender Representation in Video Games. Kaggle, [s.d.]. Disponível em: https://www.kaggle.com/datasets/br33sa/gender-representation-in-video-games. Acesso em: 17 out. 2026.
- BRUNSON, Jason Cory. ggalluvial: layered grammar for alluvial plots. Journal of Open Source Software, v. 5, n. 49, art. 2017, 2020.
- CHERNOFF, Herman. The use of faces to represent points in k-dimensional space graphically. Journal of the American Statistical Association, v. 68, n. 342, p. 361-368, 1973.
- CLEVELAND, William S.; MCGILL, Robert. Graphical perception: theory, experimentation, and application to the development of graphical methods. Journal of the American Statistical Association, v. 79, n. 387, p. 531-554, 1984.
- KOSARA, Robert; BENDIX, Fabian; HAUSER, Helwig. Parallel sets: interactive exploration and visual analysis of categorical data. IEEE Transactions on Visualization and Computer Graphics, v. 12, n. 4, p. 558-568, 2006.
- TUFTE, Edward R. The visual display of quantitative information. Cheshire: Graphics Press, 1983.
- WILKE, Claus O. Fundamentals of data visualization. Sebastopol: O'Reilly Media, 2019.
- ZEILEIS, Achim; HORNIK, Kurt; MURRELL, Paul. Escaping RGBland: selecting colors for statistical graphics. Computational Statistics & Data Analysis, v. 53, n. 9, p. 3259-3270, 2009.
