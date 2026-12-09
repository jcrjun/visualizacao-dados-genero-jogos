<h1 align="center">Representatividade de gênero em videogames, 2012–2022: faces de Chernoff, papéis e sexualização das personagens</h1>

<p align="center">
<img src="https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white" alt="R">
<img src="https://img.shields.io/badge/Shiny-1F65AC?logo=rstudioide&logoColor=white" alt="Shiny">
<img src="https://img.shields.io/badge/ggplot2-1F65AC" alt="ggplot2">
<img src="https://img.shields.io/badge/Dados-Kaggle%20%7C%20BR33SA-20BEFF?logo=kaggle&logoColor=white" alt="Dados">
<img src="https://img.shields.io/badge/UFPR-CE303-1E3A5F" alt="UFPR">
</p>

Avaliações da disciplina **CE303 - Visualização de Dados Aplicada** (UFPR, 2º semestre de 2026), com um **relatório em uma folha A4** e um **dashboard interativo em Shiny**, ambos sobre a representação de gênero em 64 jogos bem avaliados e em 637 de seus personagens.

**Docente:** Anderson Ara.

## Discente

- José Carlos Rodrigues Junior

## Links

- **Dashboard Shiny:** [Gênero nos jogos](https://jcrjun.shinyapps.io/genero-jogos-dashboard/)
- **Relatório A4 (PDF):** [AV1_pagina.pdf](parte1-relatorio-A4/saidas/AV1_pagina.pdf)

## Banco de dados

**Gender Representation in Video Games** (BR33SA, Kaggle), com 64 jogos bem avaliados, lançados de 2012 a 2022, e 637 personagens, ligados pela chave `Game_Id`. A amostra não representa toda a indústria de jogos.

- Link para o banco de dados: [Kaggle](https://www.kaggle.com/datasets/br33sa/gender-representation-in-video-games). (Acessado pela última vez em: 17/10/2026)

## Prévia do relatório A4

![Relatório A4](parte1-relatorio-A4/saidas/AV1_pagina.png)

## Como reproduzir

Cada parte roda sozinha. Instale os pacotes uma única vez em cada computador (a lista está no README de cada pasta).

1. **Relatório A4:** abra `parte1-relatorio-A4/relatorio-A4.Rproj` no RStudio, abra `relatorio_A4.R` e rode tudo (**Source**). A página sai em `saidas/` e as tabelas limpas em `dados/processado/`.
2. **Dashboard:** abra a pasta `parte2-dashboard-shiny` no RStudio, abra `ui.R` e clique em **Run App**.

## Estrutura do repositório

| Caminho | Conteúdo |
|------------------------------------|------------------------------------|
| `parte1-relatorio-A4/relatorio_A4.R` | Limpeza dos dados, gráficos e montagem da página A4 |
| `parte1-relatorio-A4/relatorio-A4.Rproj` | Projeto do RStudio (fixa a pasta de trabalho) |
| `parte1-relatorio-A4/saidas/` | Resultado: `AV1_pagina.pdf` e `AV1_pagina.png` |
| `parte1-relatorio-A4/dados/bruto/` | CSVs originais do Kaggle (nunca editados) |
| `parte1-relatorio-A4/dados/processado/` | Tabelas limpas (geradas pelo script) |
| `parte1-relatorio-A4/pecas/` | Partes da face da Peach, desenhadas no Procreate (PNG) |
| `parte2-dashboard-shiny/global.R`, `ui.R`, `server.R` | Arquivos principais do aplicativo Shiny |
| `parte2-dashboard-shiny/funcoes/` | Funções do app: cores, dados, faces, gráficos e textos |
| `parte2-dashboard-shiny/dados/bruto/` | CSVs originais do Kaggle |
| `parte2-dashboard-shiny/pecas/` | Partes da face da Peach, em tamanho reduzido para o servidor |
| `parte2-dashboard-shiny/www/estilo.css` | Visual do aplicativo |

As duas partes usam os mesmos dados, por isso há uma cópia dos CSVs em cada pasta. Assim, cada uma roda sozinha e o aplicativo pode ser publicado sem depender de arquivos de fora.

## Solução de problemas

- **O relatório ou o aplicativo não acha os dados ou as imagens:** a pasta de trabalho do R precisa ser a da própria parte. Abra o `.Rproj` (parte 1) ou abra a pasta do dashboard no RStudio (parte 2), sem mover arquivos.
- **O relatório sai com uma fonte diferente:** o script baixa a fonte Inter do Google Fonts. Sem internet, ele usa a fonte padrão, e o visual muda um pouco.
- **Erro de pacote não encontrado:** instale os pacotes da lista do README da parte correspondente e reinicie o R (*Session > Restart R*).

## Declaração de uso de IA

Ferramentas de IA (Claude e Consensus) foram usadas como apoio para entender códigos, pacotes e erros e para encontrar referências, e também para organizar o repositório. A declaração também consta na aba "Dados e método" do aplicativo.

## Referências

As referências do relatório estão em [`parte1-relatorio-A4/README.md`](parte1-relatorio-A4/README.md), e as do dashboard, em [`parte2-dashboard-shiny/README.md`](parte2-dashboard-shiny/README.md).
