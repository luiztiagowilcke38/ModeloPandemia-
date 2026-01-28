# ============================================================================
# MÓDULO 06: CÁLCULO DO R0 (Número Básico de Reprodução)
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

# Carregar bibliotecas
carregar_bibliotecas_06 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "MASS", "boot")
  
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 06 carregadas")
}

# Método 1: Cálculo de R0 pela razão de gerações
# R0 = (Casos na geração n+1) / (Casos na geração n)
calcular_r0_geracional <- function(casos_primarios, casos_secundarios) {
  if (casos_primarios == 0) return(NA)
  r0 <- casos_secundarios / casos_primarios
  return(r0)
}

# Método 2: Cálculo de R0 usando método exponencial
# Baseado no crescimento inicial da epidemia
# R0 = 1 + r * D, onde r é a taxa de crescimento e D é o período infeccioso
calcular_r0_exponencial <- function(casos_por_dia, periodo_infeccioso = 14) {
  if (length(casos_por_dia) < 3) return(NA)
  
  # Remover zeros para log
  casos_positivos <- casos_por_dia[casos_por_dia > 0]
  if (length(casos_positivos) < 3) return(NA)
  
  # Ajustar modelo exponencial
  tempo <- 1:length(casos_positivos)
  modelo <- lm(log(casos_positivos) ~ tempo)
  
  # Taxa de crescimento
  r <- coef(modelo)[2]
  
  # R0 = 1 + r * D
  r0 <- 1 + r * periodo_infeccioso
  
  return(list(
    r0 = r0,
    taxa_crescimento = r,
    r_squared = summary(modelo)$r.squared
  ))
}

# Método 3: Matriz de próxima geração
# Para modelo SEIR: R0 = beta / gamma
calcular_r0_matriz <- function(beta, gamma) {
  r0 <- beta / gamma
  return(r0)
}

# Método 4: Estimativa por cadeia de transmissão
# Usa distribuição de Poisson para número de casos secundários
estimar_r0_poisson <- function(casos_secundarios_por_primario) {
  # Estimativa de máxima verossimilhança
  lambda_mle <- mean(casos_secundarios_por_primario)
  
  # Intervalo de confiança
  n <- length(casos_secundarios_por_primario)
  erro_padrao <- sqrt(lambda_mle / n)
  
  ic_95 <- c(
    lambda_mle - 1.96 * erro_padrao,
    lambda_mle + 1.96 * erro_padrao
  )
  
  return(list(
    r0 = lambda_mle,
    erro_padrao = erro_padrao,
    ic_inferior = ic_95[1],
    ic_superior = ic_95[2]
  ))
}

# Método 5: R0 efetivo ao longo do tempo (Rt)
# Usando método de Wallinga-Teunis simplificado
calcular_rt <- function(casos_por_dia, intervalo_serial = 8, janela = 7) {
  n <- length(casos_por_dia)
  if (n < intervalo_serial + janela) return(NULL)
  
  rt <- rep(NA, n)
  
  for (t in (intervalo_serial + janela):n) {
    # Casos no período atual
    casos_atual <- sum(casos_por_dia[(t - janela + 1):t])
    
    # Casos no período anterior (uma geração atrás)
    casos_anterior <- sum(casos_por_dia[(t - janela - intervalo_serial + 1):(t - intervalo_serial)])
    
    if (casos_anterior > 0) {
      rt[t] <- casos_atual / casos_anterior
    }
  }
  
  return(data.frame(
    dia = 1:n,
    casos = casos_por_dia,
    rt = rt
  ))
}

# Bootstrap para intervalo de confiança do R0
bootstrap_r0 <- function(dados_r0, n_boot = 1000) {
  estatistica <- function(dados, indices) {
    amostra <- dados[indices]
    return(mean(amostra, na.rm = TRUE))
  }
  
  resultado_boot <- boot(dados_r0, estatistica, R = n_boot)
  
  # Intervalo de confiança
  ic <- boot.ci(resultado_boot, type = c("basic", "perc", "bca"))
  
  return(list(
    r0_medio = mean(dados_r0, na.rm = TRUE),
    r0_mediano = median(dados_r0, na.rm = TRUE),
    erro_padrao = sd(resultado_boot$t),
    ic_basico = ic$basic[4:5],
    ic_percentil = ic$percent[4:5]
  ))
}

# Gráfico de R0 por país
grafico_r0_pais <- function(dados) {
  resumo <- dados %>%
    group_by(pais) %>%
    summarise(
      r0_medio = mean(r0_estimado, na.rm = TRUE),
      r0_dp = sd(r0_estimado, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    ) %>%
    mutate(
      ic_inferior = r0_medio - 1.96 * r0_dp / sqrt(n),
      ic_superior = r0_medio + 1.96 * r0_dp / sqrt(n)
    )
  
  p <- ggplot(resumo, aes(x = reorder(pais, r0_medio), y = r0_medio)) +
    geom_col(fill = "#3498DB", alpha = 0.7, width = 0.6) +
    geom_errorbar(aes(ymin = pmax(ic_inferior, 0), ymax = ic_superior), 
                  width = 0.2, color = "#2C3E50") +
    geom_hline(yintercept = 1, linetype = "dashed", color = "#E74C3C", size = 1) +
    coord_flip() +
    annotate("text", x = 0.5, y = 1.02, label = "R0 = 1\n(limiar epidêmico)", 
             hjust = 0, size = 3, color = "#E74C3C") +
    labs(
      title = "R0 Estimado por País",
      subtitle = "Barras de erro: IC 95%",
      x = "",
      y = "R0 (Número Básico de Reprodução)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5)
    )
  
  return(p)
}

# Gráfico de evolução do R0 ao longo do tempo
grafico_r0_temporal <- function(dados) {
  resumo <- dados %>%
    group_by(ano) %>%
    summarise(
      r0_medio = mean(r0_estimado, na.rm = TRUE),
      r0_min = min(r0_estimado, na.rm = TRUE),
      r0_max = max(r0_estimado, na.rm = TRUE),
      .groups = "drop"
    )
  
  p <- ggplot(resumo, aes(x = ano, y = r0_medio)) +
    geom_ribbon(aes(ymin = r0_min, ymax = r0_max), 
                fill = "#3498DB", alpha = 0.2) +
    geom_line(color = "#2980B9", size = 1.2) +
    geom_point(color = "#2980B9", size = 3) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "#E74C3C", size = 1) +
    geom_hline(yintercept = 0.48, linetype = "dotted", color = "#27AE60", size = 1) +
    scale_x_continuous(breaks = seq(1998, 2026, by = 2)) +
    annotate("text", x = 2020, y = 1.05, label = "Limiar epidêmico (R0=1)", 
             size = 3, color = "#E74C3C") +
    annotate("text", x = 2020, y = 0.53, label = "R0 médio global = 0.48", 
             size = 3, color = "#27AE60") +
    labs(
      title = "Evolução do R0 ao Longo do Tempo",
      subtitle = "Faixa: mínimo e máximo por ano",
      x = "Ano",
      y = "R0"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5)
    )
  
  return(p)
}

# Gráfico de distribuição do R0
grafico_distribuicao_r0 <- function(dados) {
  r0_medio <- mean(dados$r0_estimado, na.rm = TRUE)
  r0_mediano <- median(dados$r0_estimado, na.rm = TRUE)
  
  p <- ggplot(dados, aes(x = r0_estimado)) +
    geom_histogram(aes(y = ..density..), bins = 12, 
                   fill = "#9B59B6", alpha = 0.7, color = "white") +
    geom_density(color = "#8E44AD", size = 1.2) +
    geom_vline(xintercept = r0_medio, color = "#E74C3C", 
               linetype = "dashed", size = 1) +
    geom_vline(xintercept = r0_mediano, color = "#F39C12", 
               linetype = "dotted", size = 1) +
    geom_vline(xintercept = 1, color = "#2C3E50", linetype = "solid", size = 1.2) +
    annotate("text", x = r0_medio + 0.03, y = max(density(dados$r0_estimado)$y) * 0.9,
             label = paste0("Média: ", round(r0_medio, 2)), color = "#E74C3C", size = 3.5) +
    annotate("text", x = 1.02, y = max(density(dados$r0_estimado)$y) * 0.7,
             label = "R0 = 1", color = "#2C3E50", size = 3.5, fontface = "bold") +
    labs(
      title = "Distribuição do R0 nos Surtos de Nipah",
      subtitle = "Histograma e curva de densidade",
      x = "R0 Estimado",
      y = "Densidade"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5)
    )
  
  return(p)
}

# Função principal do módulo
executar_modulo_06 <- function(dados = NULL) {
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("MÓDULO 06: CÁLCULO DO R0\n")
  cat(strrep("=", 70), "\n\n")
  
  # Carregar bibliotecas
  carregar_bibliotecas_06()
  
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
  
  # Calcular estatísticas do R0
  cat("Calculando estatísticas do R0...\n\n")
  
  r0_stats <- list(
    media = mean(dados$r0_estimado, na.rm = TRUE),
    mediana = median(dados$r0_estimado, na.rm = TRUE),
    dp = sd(dados$r0_estimado, na.rm = TRUE),
    minimo = min(dados$r0_estimado, na.rm = TRUE),
    maximo = max(dados$r0_estimado, na.rm = TRUE),
    q25 = quantile(dados$r0_estimado, 0.25, na.rm = TRUE),
    q75 = quantile(dados$r0_estimado, 0.75, na.rm = TRUE)
  )
  
  # Bootstrap para intervalo de confiança
  cat("Calculando intervalos de confiança via bootstrap...\n")
  r0_bootstrap <- bootstrap_r0(dados$r0_estimado)
  
  # Gerar gráficos
  cat("Gerando gráficos...\n")
  
  g1 <- grafico_r0_pais(dados)
  ggsave("graficos/15_r0_por_pais.png", g1, width = 10, height = 7, dpi = 300)
  
  g2 <- grafico_r0_temporal(dados)
  ggsave("graficos/16_r0_temporal.png", g2, width = 10, height = 7, dpi = 300)
  
  g3 <- grafico_distribuicao_r0(dados)
  ggsave("graficos/17_distribuicao_r0.png", g3, width = 10, height = 7, dpi = 300)
  
  # Exibir resultados
  cat("\n--- ESTATÍSTICAS DO R0 ---\n")
  cat("Média:", round(r0_stats$media, 3), "\n")
  cat("Mediana:", round(r0_stats$mediana, 3), "\n")
  cat("Desvio Padrão:", round(r0_stats$dp, 3), "\n")
  cat("Mínimo:", round(r0_stats$minimo, 3), "\n")
  cat("Máximo:", round(r0_stats$maximo, 3), "\n")
  cat("IC 95% (bootstrap):", round(r0_bootstrap$ic_percentil[1], 3), "-", 
      round(r0_bootstrap$ic_percentil[2], 3), "\n")
  
  cat("\n--- INTERPRETAÇÃO ---\n")
  if (r0_stats$media < 1) {
    cat("O R0 médio (", round(r0_stats$media, 2), ") é MENOR que 1.\n")
    cat("Isso indica que, em média, a epidemia tende a se extinguir naturalmente.\n")
    cat("Cada pessoa infectada transmite para menos de 1 pessoa.\n")
  } else {
    cat("O R0 médio (", round(r0_stats$media, 2), ") é MAIOR que 1.\n")
    cat("Isso indica potencial para propagação epidêmica sustentada.\n")
  }
  
  # Salvar resultados
  resultados <- list(
    estatisticas = r0_stats,
    bootstrap = r0_bootstrap,
    graficos = list(g1, g2, g3)
  )
  
  saveRDS(resultados, "resultados/analise_r0.rds")
  
  message("\n✓ Módulo 06 concluído - 3 gráficos gerados!")
  
  return(resultados)
}

# Executar se este for o script principal
if (sys.nframe() == 0) {
  executar_modulo_06()
}
