# Dados

- `bruto/`: os 3 CSVs originais do dataset *Gender Representation in Video Games* (BR33SA, Kaggle). Nunca são editados.
  - `games.grivg.csv`: 64 jogos bem avaliados, lançados de 2012 a 2022.
  - `characters.grivg.csv`: 637 personagens, ligados aos jogos pela chave `Game` / `Game_Id`.
  - `sexualization.grivg.csv`: tipos de sexualização por personagem.
- `processado/`: tabelas limpas (`jogos.csv`, `personagens.csv`). São geradas pelo `relatorio_A4.R` quando ele roda.

Fonte: https://www.kaggle.com/datasets/br33sa/gender-representation-in-video-games (acesso em 17 out. 2026). Os direitos dos dados são dos autores do dataset; confira a licença na página do Kaggle antes de reutilizar.
