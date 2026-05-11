
library(PNADcIBGE)
library(survey)
library(srvyr)
library(tidyverse)
library(writexl)
library(readxl)


pnad <- function(ano, trimestre) {
  
  #Baixando os dados
  pnadc <- get_pnadc(ano, trimestre, vars = c("VD4016","V4012", "V2009", "VD4001", "VD4002", "VD4007", "V4013"))
  pnadc <- transform(pnadc$variables, VD4016_ajust = VD4016 * Habitual)
  
  #Estimando renda
  pnadc_renda <- subset(pnadc, !is.na(VD4016_ajust))
  renda_media <- svyby(formula =~VD4016_ajust, 
                       by = ~V4012 + Ano + Trimestre,
                       design = pnadc_renda,
                       FUN = svymean)
  
  #Estimando prevalências por atividades
  atvdd <- c("97", "55", "56", "45", "47", "14", "31", "33", "10", "49")
  pnadc_atividades <- update(pnadc,
                             atividade = substr(V4013,1,2))
  pnadc_atividades <- subset(pnadc_atividades,
                             atividade %in% atvdd)
  prevalencia_atividade <- svyby(formula =~V4012,
                       by =~atividade + Ano + Trimestre,
                       design = pnadc_atividades,
                       FUN = svymean)
  
  return(list(
    renda_media = renda_media,
    prevalencia_atividade = prevalencia_atividade
  ))
}
options(timeout = 300)

#Criando os dataframe que receberão os resultados da função
renda_total <- data.frame()
prevalencia_total <- data.frame()

#Rodando a função para todos os anos
for (ano in 2012:2025){
  for (trimestre in 1:4){
  
  resultado <- pnad(ano, trimestre)
  renda_total <- bind_rows(renda_total, resultado$renda_media)
  prevalencia_total <- bind_rows(prevalencia_total, resultado$prevalencia_atividade)

  }
}

#Tratando para formato de exportação
renda_export <- renda_total %>% 
  select(-se) %>% 
  filter(V4012 %in% c("Conta própria", "Empregador")) %>% 
  pivot_wider(names_from = V4012,
              values_from = VD4016_ajust)

prevalencia_export <- prevalencia_total %>% 
  select(atividade, Ano, Trimestre, `V4012Conta própria`)

#Exportando
write_xlsx(renda_export, "caminho")
write_xlsx(prevalencia_export, "caminho")
