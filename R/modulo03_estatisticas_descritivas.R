# ============================================================================
# MÓDULO 03: ESTATÍSTICAS DESCRITIVAS
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

# Carregar bibliotecas
carregar_bibliotecas_03 <- function() {
  bibliotecas <- c("tidyverse", "moments", "psych", "e1071", "nortest")
  
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 03 carregadas")
}

# Medidas de tendência central
calcular_tendencia_central <- function(x, nome_variavel = "variável") {
  resultado <- list(
    variavel = nome_variavel,
    n = length(x),
    media = mean(x, na.rm = TRUE),
    mediana = median(x, na.rm = TRUE),
    moda = as.numeric(names(which.max(table(x)))),
    media_aparada_5 = mean(x, trim = 0.05, na.rm = TRUE),
    media_aparada_10 = mean(x, trim = 0.10, na.rm = TRUE),
    media_harmonica = 1/mean(1/x[x > 0], na.rm = TRUE),
    media_geometrica = exp(mean(log(x[x > 0]), na.rm = TRUE))
  )
  return(resultado)
}

# Medidas de dispersão
calcular_dispersao <- function(x, nome_variavel = "variável") {
  resultado <- list(
    variavel = nome_variavel,
    variancia = var(x, na.rm = TRUE),
    desvio_padrao = sd(x, na.rm = TRUE),
    coef_variacao = sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100,
    amplitude = max(x, na.rm = TRUE) - min(x, na.rm = TRUE),
    minimo = min(x, na.rm = TRUE),
    maximo = max(x, na.rm = TRUE),
    iqr = IQR(x, na.rm = TRUE),
    q1 = quantile(x, 0.25, na.rm = TRUE),
    q3 = quantile(x, 0.75, na.rm = TRUE),
    erro_padrao = sd(x, na.rm = TRUE) / sqrt(length(x[!is.na(x)])),
    mad = mad(x, na.rm = TRUE)
  )
  return(resultado)
}

# Medidas de forma
calcular_forma <- function(x, nome_variavel = "variável") {
  resultado <- list(
    variavel = nome_variavel,
    assimetria = skewness(x, na.rm = TRUE),
    curtose = kurtosis(x, na.rm = TRUE),
    excesso_curtose = kurtosis(x, na.rm = TRUE) - 3
  )
  
  # Interpretação da assimetria
  resultado$interpretacao_assimetria <- case_when(
    resultado$assimetria > 0.5 ~ "Assimetria positiva (cauda à direita)",
    resultado$assimetria < -0.5 ~ "Assimetria negativa (cauda à esquerda)",
    TRUE ~ "Aproximadamente simétrica"
  )
  
  # Interpretação da curtose
  resultado$interpretacao_curtose <- case_when(
    resultado$excesso_curtose > 0.5 ~ "Leptocúrtica (caudas pesadas)",
    resultado$excesso_curtose < -0.5 ~ "Platicúrtica (caudas leves)",
    TRUE ~ "Mesocúrtica (aproximadamente normal)"
  )
  
  return(resultado)
}

# Testes de normalidade
testar_normalidade <- function(x, nome_variavel = "variável") {
  n <- length(x[!is.na(x)])
  
  resultado <- list(variavel = nome_variavel)
  
  # Shapiro-Wilk (para n < 5000)
  if (n >= 3 && n <= 5000) {
    teste_sw <- shapiro.test(x)
    resultado$shapiro_wilk_W <- teste_sw$statistic
    resultado$shapiro_wilk_p <- teste_sw$p.value
  }
  
  # Anderson-Darling
  if (n >= 7) {
    teste_ad <- ad.test(x)
    resultado$anderson_darling_A <- teste_ad$statistic
    resultado$anderson_darling_p <- teste_ad$p.value
  }
  
  # Lilliefors (Kolmogorov-Smirnov corrigido)
  if (n >= 5) {
    teste_lf <- lillie.test(x)
    resultado$lilliefors_D <- teste_lf$statistic
    resultado$lilliefors_p <- teste_lf$p.value
  }
  
  # Jarque-Bera
  if (n >= 4) {
    jb_stat <- (n/6) * (skewness(x, na.rm = TRUE)^2 + 
                         0.25 * (kurtosis(x, na.rm = TRUE) - 3)^2)
    resultado$jarque_bera <- jb_stat
    resultado$jarque_bera_p <- pchisq(jb_stat, df = 2, lower.tail = FALSE)
  }
  
  return(resultado)
}

# Análise de outliers
analisar_outliers <- function(x, nome_variavel = "variável") {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  
  limite_inferior <- q1 - 1.5 * iqr
  limite_superior <- q3 + 1.5 * iqr
  
  limite_inferior_extremo <- q1 - 3 * iqr
  limite_superior_extremo <- q3 + 3 * iqr
  
  outliers_leves <- x[x < limite_inferior | x > limite_superior]
  outliers_extremos <- x[x < limite_inferior_extremo | x > limite_superior_extremo]
  
  resultado <- list(
    variavel = nome_variavel,
    limite_inferior = limite_inferior,
    limite_superior = limite_superior,
    n_outliers_leves = length(outliers_leves),
    outliers_leves = outliers_leves,
    n_outliers_extremos = length(outliers_extremos),
    outliers_extremos = outliers_extremos,
    pct_outliers = length(outliers_leves) / length(x) * 100
  )
  
  return(resultado)
}

# Estatísticas descritivas completas
estatisticas_completas <- function(x, nome_variavel = "variável") {
  tendencia <- calcular_tendencia_central(x, nome_variavel)
  dispersao <- calcular_dispersao(x, nome_variavel)
  forma <- calcular_forma(x, nome_variavel)
  normalidade <- testar_normalidade(x, nome_variavel)
  outliers <- analisar_outliers(x, nome_variavel)
  
  return(list(
    tendencia_central = tendencia,
    dispersao = dispersao,
    forma = forma,
    normalidade = normalidade,
    outliers = outliers
  ))
}

# Gerar tabela resumo formatada
gerar_tabela_resumo <- function(dados) {
  variaveis <- c("casos", "mortes", "cfr", "r0_estimado", "periodo_incubacao_medio")
  
  resumo <- data.frame(
    Variavel = character(),
    N = integer(),
    Media = numeric(),
    DP = numeric(),
    Mediana = numeric(),
    Min = numeric(),
    Max = numeric(),
    CV = numeric(),
    Assimetria = numeric(),
    Curtose = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (var in variaveis) {
    if (var %in% names(dados)) {
      x <- dados[[var]]
      resumo <- rbind(resumo, data.frame(
        Variavel = var,
        N = sum(!is.na(x)),
        Media = round(mean(x, na.rm = TRUE), 3),
        DP = round(sd(x, na.rm = TRUE), 3),
        Mediana = round(median(x, na.rm = TRUE), 3),
        Min = round(min(x, na.rm = TRUE), 3),
        Max = round(max(x, na.rm = TRUE), 3),
        CV = round(sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100, 1),
        Assimetria = round(skewness(x, na.rm = TRUE), 3),
        Curtose = round(kurtosis(x, na.rm = TRUE), 3)
      ))
    }
  }
  
  return(resumo)
}

# Intervalos de confiança para a média
calcular_ic_media <- function(x, confianca = 0.95) {
  n <- length(x[!is.na(x)])
  media <- mean(x, na.rm = TRUE)
  erro_padrao <- sd(x, na.rm = TRUE) / sqrt(n)
  
  # Usando distribuição t
  alfa <- 1 - confianca
  t_critico <- qt(1 - alfa/2, df = n - 1)
  
  margem_erro <- t_critico * erro_padrao
  
  return(list(
    media = media,
    erro_padrao = erro_padrao,
    t_critico = t_critico,
    margem_erro = margem_erro,
    ic_inferior = media - margem_erro,
    ic_superior = media + margem_erro,
    nivel_confianca = confianca
  ))
}

# Função principal do módulo
executar_modulo_03 <- function(dados = NULL) {
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("MÓDULO 03: ESTATÍSTICAS DESCRITIVAS\n")
  cat(strrep("=", 70), "\n\n")
  
  # Carregar bibliotecas
  carregar_bibliotecas_03()
  
  # Carregar dados se não fornecidos
  if (is.null(dados)) {
    if (file.exists("resultados/dados_processados.rds")) {
      resultado <- readRDS("resultados/dados_processados.rds")
      dados <- resultado$dados
    } else {
      source("R/modulo01_carregamento_dados.R")
      resultado <- executar_modulo_01()
      dados <- resultado$dados
    }
  }
  
  # Calcular estatísticas para cada variável
  cat("Calculando estatísticas descritivas...\n\n")
  
  est_casos <- estatisticas_completas(dados$casos, "casos")
  est_mortes <- estatisticas_completas(dados$mortes, "mortes")
  est_cfr <- estatisticas_completas(dados$cfr, "cfr")
  est_r0 <- estatisticas_completas(dados$r0_estimado, "r0_estimado")
  
  # Gerar tabela resumo
  tabela <- gerar_tabela_resumo(dados)
  
  # Exibir resultados
  cat("--- TABELA RESUMO DE ESTATÍSTICAS DESCRITIVAS ---\n")
  print(tabela)
  
  cat("\n--- TESTES DE NORMALIDADE (CFR) ---\n")
  cat("Shapiro-Wilk p-valor:", round(est_cfr$normalidade$shapiro_wilk_p, 4), "\n")
  cat("Anderson-Darling p-valor:", round(est_cfr$normalidade$anderson_darling_p, 4), "\n")
  
  cat("\n--- INTERVALOS DE CONFIANÇA (95%) ---\n")
  ic_casos <- calcular_ic_media(dados$casos)
  ic_cfr <- calcular_ic_media(dados$cfr)
  ic_r0 <- calcular_ic_media(dados$r0_estimado)
  
  cat("Casos por surto: [", round(ic_casos$ic_inferior, 2), ", ", 
      round(ic_casos$ic_superior, 2), "]\n", sep = "")
  cat("Taxa de letalidade: [", round(ic_cfr$ic_inferior, 3), ", ", 
      round(ic_cfr$ic_superior, 3), "]\n", sep = "")
  cat("R0: [", round(ic_r0$ic_inferior, 3), ", ", 
      round(ic_r0$ic_superior, 3), "]\n", sep = "")
  
  # Salvar resultados
  resultados <- list(
    tabela_resumo = tabela,
    estatisticas_casos = est_casos,
    estatisticas_mortes = est_mortes,
    estatisticas_cfr = est_cfr,
    estatisticas_r0 = est_r0,
    ic_casos = ic_casos,
    ic_cfr = ic_cfr,
    ic_r0 = ic_r0
  )
  
  saveRDS(resultados, "resultados/estatisticas_descritivas.rds")
  write.csv(tabela, "resultados/tabela_estatisticas.csv", row.names = FALSE)
  
  message("\n✓ Módulo 03 concluído!")
  
  return(resultados)
}

# Executar se este for o script principal
if (sys.nframe() == 0) {
  executar_modulo_03()
}
