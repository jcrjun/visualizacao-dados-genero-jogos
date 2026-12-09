#pacotes usados no app inteiro
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(readr)
library(forcats)
library(stringr)
library(scales)
library(ggalluvial)
library(DT)
library(magick)

#funcoes do projeto, uma pasta por assunto (a ordem importa)
for (arq in c("cores", "dados", "faces", "textos", "graficos")) {
  source(file.path("funcoes", paste0(arq, ".R")), encoding = "UTF-8")
}

#linhas suaves nos graficos (precisa do pacote ragg; sem ele o shiny usa o padrao)
if (requireNamespace("ragg", quietly = TRUE)) options(shiny.useragg = TRUE)
