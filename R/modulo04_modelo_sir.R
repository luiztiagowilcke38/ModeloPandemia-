# ============================================================================
# MÓDULO 04: MODELO SIR (Suscetíveis-Infectados-Recuperados)
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

# Carregar bibliotecas
carregar_bibliotecas_04 <- function() {
  bibliotecas <- c("deSolve", "tidyverse", "ggplot2", "gridExtra")
  
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 04 carregadas")
}

# Sistema de equações diferenciais do modelo SIR
# dS/dt = -beta * S * I / N
# dI/dt = beta * S * I / N - gamma * I
# dR/dt = gamma * I
equacoes_sir <- function(tempo, estado, parametros) {
  with(as.list(c(estado, parametros)), {
    N <- S + I + R
    dS <- -beta * S * I / N
    dI <- beta * S * I / N - gamma * I
    dR <- gamma * I
    
    return(list(c(dS, dI, dR)))
  })
}

# Modelo SIR com mortalidade (SIRD)
# Adicionando compartimento D (mortos)
equacoes_sird <- function(tempo, estado, parametros) {
  with(as.list(c(estado, parametros)), {
    N <- S + I + R + D
    
    dS <- -beta * S * I / N
    dI <- beta * S * I / N - gamma * I - mu * I
    dR <- gamma * (1 - cfr) * I
    dD <- mu * I
    
    return(list(c(dS, dI, dR, dD)))
  })
}

# Simular modelo SIR básico
simular_sir <- function(populacao = 1000000,
                        infectados_iniciais = 10,
                        R0 = 0.48,
                        periodo_infeccioso = 14,
                        dias = 365) {
  
  # Calcular parâmetros
  gamma <- 1 / periodo_infeccioso
  beta <- R0 * gamma
  
  # Estado inicial
  estado_inicial <- c(
    S = populacao - infectados_iniciais,
    I = infectados_iniciais,
    R = 0
  )
  
  # Parâmetros
  parametros <- c(beta = beta, gamma = gamma)
  
  # Tempo de simulação
  tempos <- seq(0, dias, by = 1)
  
  # Resolver sistema de EDOs
  resultado <- ode(
    y = estado_inicial,
    times = tempos,
    func = equacoes_sir,
    parms = parametros
  )
  
  # Converter para dataframe
  df <- as.data.frame(resultado)
  names(df) <- c("tempo", "suscetiveis", "infectados", "recuperados")
  
  # Calcular taxas
  df$novos_casos <- c(0, -diff(df$suscetiveis))
  df$pico_infectados <- max(df$infectados)
  df$dia_pico <- df$tempo[which.max(df$infectados)]
  
  return(list(
    dados = df,
    parametros = list(
      R0 = R0,
      beta = beta,
      gamma = gamma,
      populacao = populacao,
      pico = max(df$infectados),
      dia_pico = df$tempo[which.max(df$infectados)],
      total_infectados = populacao - min(df$suscetiveis)
    )
  ))
}

# Simular modelo SIRD (com mortalidade)
simular_sird <- function(populacao = 1000000,
                         infectados_iniciais = 10,
                         R0 = 0.48,
                         periodo_infeccioso = 14,
                         cfr = 0.58,
                         dias = 365) {
  
  # Calcular parâmetros
  gamma <- 1 / periodo_infeccioso
  beta <- R0 * gamma
  mu <- cfr * gamma  # Taxa de mortalidade
  
  # Estado inicial
  estado_inicial <- c(
    S = populacao - infectados_iniciais,
    I = infectados_iniciais,
    R = 0,
    D = 0
  )
  
  # Parâmetros
  parametros <- c(beta = beta, gamma = gamma, mu = mu, cfr = cfr)
  
  # Tempo de simulação
  tempos <- seq(0, dias, by = 1)
  
  # Resolver sistema de EDOs
  resultado <- ode(
    y = estado_inicial,
    times = tempos,
    func = equacoes_sird,
    parms = parametros
  )
  
  # Converter para dataframe
  df <- as.data.frame(resultado)
  names(df) <- c("tempo", "suscetiveis", "infectados", "recuperados", "mortos")
  
  df$novos_casos <- c(0, -diff(df$suscetiveis))
  df$novas_mortes <- c(0, diff(df$mortos))
  
  return(list(
    dados = df,
    parametros = list(
      R0 = R0,
      beta = beta,
      gamma = gamma,
      mu = mu,
      cfr = cfr,
      populacao = populacao,
      pico_infectados = max(df$infectados),
      dia_pico = df$tempo[which.max(df$infectados)],
      total_infectados = populacao - min(df$suscetiveis),
      total_mortos = max(df$mortos)
    )
  ))
}

# Gráfico do modelo SIR
grafico_sir <- function(resultado_sir, titulo = "Modelo SIR - Vírus Nipah") {
  df <- resultado_sir$dados
  params <- resultado_sir$parametros
  
  # Transformar para formato longo
  df_longo <- df %>%
    select(tempo, suscetiveis, infectados, recuperados) %>%
    pivot_longer(cols = -tempo, names_to = "compartimento", values_to = "populacao")
  
  cores <- c("suscetiveis" = "#3498DB", "infectados" = "#E74C3C", "recuperados" = "#2ECC71")
  
  p <- ggplot(df_longo, aes(x = tempo, y = populacao, color = compartimento)) +
    geom_line(size = 1.2) +
    scale_color_manual(
      values = cores,
      labels = c("suscetiveis" = "Suscetíveis", 
                 "infectados" = "Infectados", 
                 "recuperados" = "Recuperados"),
      name = "Compartimento"
    ) +
    geom_vline(xintercept = params$dia_pico, linetype = "dashed", color = "gray40") +
    annotate("text", x = params$dia_pico + 10, y = params$pico * 0.9,
             label = paste0("Pico: dia ", round(params$dia_pico)), size = 3.5) +
    labs(
      title = titulo,
      subtitle = paste0("R0 = ", params$R0, " | γ = ", round(params$gamma, 3)),
      x = "Dias",
      y = "População",
      caption = paste0("Total infectados: ", format(round(params$total_infectados), big.mark = "."))
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "bottom"
    )
  
  return(p)
}

# Gráfico do modelo SIRD
grafico_sird <- function(resultado_sird, titulo = "Modelo SIRD - Vírus Nipah") {
  df <- resultado_sird$dados
  params <- resultado_sird$parametros
  
  # Transformar para formato longo
  df_longo <- df %>%
    select(tempo, suscetiveis, infectados, recuperados, mortos) %>%
    pivot_longer(cols = -tempo, names_to = "compartimento", values_to = "populacao")
  
  cores <- c("suscetiveis" = "#3498DB", "infectados" = "#E74C3C", 
             "recuperados" = "#2ECC71", "mortos" = "#1a1a1a")
  
  p <- ggplot(df_longo, aes(x = tempo, y = populacao, color = compartimento)) +
    geom_line(size = 1.2) +
    scale_color_manual(
      values = cores,
      labels = c("suscetiveis" = "Suscetíveis", 
                 "infectados" = "Infectados", 
                 "recuperados" = "Recuperados",
                 "mortos" = "Mortos"),
      name = "Compartimento"
    ) +
    labs(
      title = titulo,
      subtitle = paste0("R0 = ", params$R0, " | CFR = ", params$cfr * 100, "%"),
      x = "Dias",
      y = "População",
      caption = paste0("Total mortos: ", format(round(params$total_mortos), big.mark = "."))
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "bottom"
    )
  
  return(p)
}

# Comparar diferentes cenários de R0
comparar_cenarios_r0 <- function(valores_r0 = c(0.33, 0.48, 0.8, 1.0, 1.5),
                                  populacao = 1000000,
                                  dias = 365) {
  
  resultados <- list()
  
  for (r0 in valores_r0) {
    resultado <- simular_sir(
      populacao = populacao,
      R0 = r0,
      dias = dias
    )
    resultado$dados$R0 <- as.factor(r0)
    resultados[[as.character(r0)]] <- resultado$dados
  }
  
  df_combinado <- bind_rows(resultados)
  
  p <- ggplot(df_combinado, aes(x = tempo, y = infectados, color = R0)) +
    geom_line(size = 1.2) +
    scale_color_brewer(palette = "RdYlBu", direction = -1, name = "R0") +
    geom_hline(yintercept = 0, linetype = "solid", color = "gray") +
    labs(
      title = "Comparação de Cenários: Impacto do R0",
      subtitle = "Número de infectados ao longo do tempo para diferentes valores de R0",
      x = "Dias",
      y = "Número de Infectados"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "right"
    )
  
  return(list(dados = df_combinado, grafico = p))
}

# Função principal do módulo
executar_modulo_04 <- function() {
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("MÓDULO 04: MODELO SIR\n")
  cat(strrep("=", 70), "\n\n")
  
  # Carregar bibliotecas
  carregar_bibliotecas_04()
  
  # Parâmetros do vírus Nipah
  populacao <- 1000000  # População de referência
  R0_nipah <- 0.48      # R0 médio estimado
  periodo_infeccioso <- 14  # Dias
  cfr_nipah <- 0.58     # Taxa de letalidade
  
  cat("Parâmetros do modelo:\n")
  cat("- População:", format(populacao, big.mark = "."), "\n")
  cat("- R0:", R0_nipah, "\n")
  cat("- Período infeccioso:", periodo_infeccioso, "dias\n")
  cat("- CFR:", cfr_nipah * 100, "%\n\n")
  
  # Simular modelo SIR básico
  cat("1. Simulando modelo SIR básico...\n")
  resultado_sir <- simular_sir(
    populacao = populacao,
    R0 = R0_nipah,
    periodo_infeccioso = periodo_infeccioso
  )
  
  # Simular modelo SIRD com mortalidade
  cat("2. Simulando modelo SIRD com mortalidade...\n")
  resultado_sird <- simular_sird(
    populacao = populacao,
    R0 = R0_nipah,
    periodo_infeccioso = periodo_infeccioso,
    cfr = cfr_nipah
  )
  
  # Gerar gráficos
  cat("3. Gerando gráficos...\n")
  
  g_sir <- grafico_sir(resultado_sir)
  ggsave("graficos/09_modelo_sir.png", g_sir, width = 10, height = 7, dpi = 300)
  
  g_sird <- grafico_sird(resultado_sird)
  ggsave("graficos/10_modelo_sird.png", g_sird, width = 10, height = 7, dpi = 300)
  
  # Comparar cenários
  cat("4. Comparando cenários de R0...\n")
  cenarios <- comparar_cenarios_r0()
  ggsave("graficos/11_comparacao_r0.png", cenarios$grafico, width = 10, height = 7, dpi = 300)
  
  # Exibir resumo
  cat("\n--- RESULTADOS DO MODELO SIR ---\n")
  cat("Pico de infectados:", format(round(resultado_sir$parametros$pico), big.mark = "."), "\n")
  cat("Dia do pico:", resultado_sir$parametros$dia_pico, "\n")
  cat("Total infectados:", format(round(resultado_sir$parametros$total_infectados), big.mark = "."), "\n")
  
  cat("\n--- RESULTADOS DO MODELO SIRD ---\n")
  cat("Total de mortos estimado:", format(round(resultado_sird$parametros$total_mortos), big.mark = "."), "\n")
  
  # Salvar resultados
  resultados <- list(
    sir = resultado_sir,
    sird = resultado_sird,
    cenarios = cenarios
  )
  
  saveRDS(resultados, "resultados/modelo_sir.rds")
  
  message("\n✓ Módulo 04 concluído - 3 gráficos gerados!")
  
  return(resultados)
}

# Executar se este for o script principal
if (sys.nframe() == 0) {
  executar_modulo_04()
}
