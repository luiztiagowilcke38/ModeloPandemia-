# ============================================================================
# MÓDULO 01: CARREGAMENTO E PREPARAÇÃO DE DADOS
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

# Carregar bibliotecas necessárias
carregar_bibliotecas <- function() {
  bibliotecas <- c("tidyverse", "lubridate", "readr", "data.table")
  
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 01 carregadas com sucesso")
}

# Carregar dados do vírus Nipah
carregar_dados_nipah <- function(caminho_arquivo = "dados/dados_nipah.csv") {
  
  # Verificar se arquivo existe
  if (!file.exists(caminho_arquivo)) {
    stop("Arquivo de dados não encontrado: ", caminho_arquivo)
  }
  
  # Carregar dados
  dados <- read_csv(caminho_arquivo, show_col_types = FALSE)
  
  # Converter tipos de dados
  dados <- dados %>%
    mutate(
      ano = as.integer(ano),
      pais = as.factor(pais),
      casos = as.integer(casos),
      mortes = as.integer(mortes),
      cfr = as.numeric(cfr),
      r0_estimado = as.numeric(r0_estimado),
      tipo_transmissao = as.factor(tipo_transmissao),
      periodo_incubacao_medio = as.integer(periodo_incubacao_medio)
    )
  
  message("✓ Dados carregados: ", nrow(dados), " registros de surtos")
  return(dados)
}

# Preparar dados para análise
preparar_dados <- function(dados) {
  
  # Criar variáveis derivadas
  dados_preparados <- dados %>%
    mutate(
      # Calcular sobreviventes
      sobreviventes = casos - mortes,
      
      # Taxa de sobrevivência
      taxa_sobrevivencia = 1 - cfr,
      
      # Período temporal
      decada = floor(ano / 10) * 10,
      periodo = case_when(
        ano < 2005 ~ "Inicial (1998-2004)",
        ano < 2015 ~ "Intermediário (2005-2014)",
        TRUE ~ "Recente (2015-presente)"
      ),
      
      # Classificação de gravidade
      gravidade = case_when(
        cfr >= 0.8 ~ "Muito Alta",
        cfr >= 0.6 ~ "Alta",
        cfr >= 0.4 ~ "Moderada",
        TRUE ~ "Relativamente Baixa"
      ),
      
      # Potencial de transmissão
      potencial_transmissao = case_when(
        r0_estimado >= 0.5 ~ "Alto",
        r0_estimado >= 0.4 ~ "Moderado",
        TRUE ~ "Baixo"
      ),
      
      # Log de casos para análises
      log_casos = log(casos + 1),
      log_mortes = log(mortes + 1)
    )
  
  message("✓ Dados preparados com ", ncol(dados_preparados), " variáveis")
  return(dados_preparados)
}

# Criar resumo por país
resumo_por_pais <- function(dados) {
  resumo <- dados %>%
    group_by(pais) %>%
    summarise(
      total_surtos = n(),
      total_casos = sum(casos),
      total_mortes = sum(mortes),
      cfr_media = mean(cfr, na.rm = TRUE),
      cfr_geral = total_mortes / total_casos,
      r0_medio = mean(r0_estimado, na.rm = TRUE),
      primeiro_surto = min(ano),
      ultimo_surto = max(ano),
      .groups = "drop"
    ) %>%
    arrange(desc(total_casos))
  
  return(resumo)
}

# Criar resumo por ano
resumo_por_ano <- function(dados) {
  resumo <- dados %>%
    group_by(ano) %>%
    summarise(
      n_surtos = n(),
      total_casos = sum(casos),
      total_mortes = sum(mortes),
      cfr_media = mean(cfr, na.rm = TRUE),
      r0_medio = mean(r0_estimado, na.rm = TRUE),
      paises_afetados = n_distinct(pais),
      .groups = "drop"
    ) %>%
    arrange(ano)
  
  return(resumo)
}

# Criar série temporal
criar_serie_temporal <- function(dados) {
  # Preencher anos sem dados
  anos_completos <- data.frame(ano = seq(min(dados$ano), max(dados$ano)))
  
  serie <- dados %>%
    group_by(ano) %>%
    summarise(
      casos = sum(casos),
      mortes = sum(mortes),
      .groups = "drop"
    ) %>%
    right_join(anos_completos, by = "ano") %>%
    replace_na(list(casos = 0, mortes = 0)) %>%
    arrange(ano) %>%
    mutate(
      casos_acumulados = cumsum(casos),
      mortes_acumuladas = cumsum(mortes)
    )
  
  return(serie)
}

# Parâmetros epidemiológicos globais
parametros_globais <- list(
  # Número básico de reprodução
  R0_minimo = 0.33,
  R0_medio = 0.48,
  R0_maximo = 1.1,
  
  # Período de incubação (dias)
  incubacao_minima = 4,
  incubacao_media = 8,
  incubacao_maxima = 45,
  
  # Período infeccioso (dias)
  periodo_infeccioso = 14,
  
  # Taxa de letalidade
  CFR_minima = 0.40,
  CFR_media = 0.58,
  CFR_maxima = 0.94,
  
  # Taxa de recuperação
  gamma = 1/14,  # 1/período infeccioso
  
  # Taxa de transmissão
  beta = 0.48 * (1/14)  # R0 * gamma
)

# Exportar parâmetros para uso em outros módulos
salvar_parametros <- function(parametros, caminho = "resultados/parametros_globais.rds") {
  saveRDS(parametros, caminho)
  message("✓ Parâmetros salvos em: ", caminho)
}

# Função principal do módulo
executar_modulo_01 <- function() {
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("MÓDULO 01: CARREGAMENTO E PREPARAÇÃO DE DADOS\n")
  cat(strrep("=", 70), "\n\n")
  
  # Carregar bibliotecas
  carregar_bibliotecas()
  
  # Carregar dados
  dados_brutos <- carregar_dados_nipah()
  
  # Preparar dados
  dados <- preparar_dados(dados_brutos)
  
  # Criar resumos
  resumo_paises <- resumo_por_pais(dados)
  resumo_anos <- resumo_por_ano(dados)
  serie_temporal <- criar_serie_temporal(dados)
  
  # Exibir resumo geral
  cat("\n--- RESUMO GERAL DO DATASET ---\n")
  cat("Total de surtos registrados:", nrow(dados), "\n")
  cat("Período coberto:", min(dados$ano), "-", max(dados$ano), "\n")
  cat("Total de casos:", sum(dados$casos), "\n")
  cat("Total de mortes:", sum(dados$mortes), "\n")
  cat("Taxa de letalidade global:", round(sum(dados$mortes)/sum(dados$casos)*100, 1), "%\n")
  cat("Países afetados:", n_distinct(dados$pais), "\n")
  cat("R0 médio:", round(mean(dados$r0_estimado), 2), "\n")
  
  # Retornar lista com todos os dados
  resultado <- list(
    dados = dados,
    resumo_paises = resumo_paises,
    resumo_anos = resumo_anos,
    serie_temporal = serie_temporal,
    parametros = parametros_globais
  )
  
  # Salvar dados processados
  saveRDS(resultado, "resultados/dados_processados.rds")
  message("\n✓ Módulo 01 concluído com sucesso!")
  
  return(resultado)
}

# Executar se este for o script principal
if (sys.nframe() == 0) {
  executar_modulo_01()
}
