# ============================================================================
# MÓDULO 05: MODELO SEIR (Suscetíveis-Expostos-Infectados-Recuperados)
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

# Carregar bibliotecas
carregar_bibliotecas_05 <- function() {
  bibliotecas <- c("deSolve", "tidyverse", "ggplot2", "gridExtra")
  
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 05 carregadas")
}

# Sistema de equações diferenciais do modelo SEIR
# dS/dt = -beta * S * I / N
# dE/dt = beta * S * I / N - sigma * E
# dI/dt = sigma * E - gamma * I
# dR/dt = gamma * I
equacoes_seir <- function(tempo, estado, parametros) {
  with(as.list(c(estado, parametros)), {
    N <- S + E + I + R
    
    dS <- -beta * S * I / N
    dE <- beta * S * I / N - sigma * E
    dI <- sigma * E - gamma * I
    dR <- gamma * I
    
    return(list(c(dS, dE, dI, dR)))
  })
}

# Modelo SEIRD (com mortalidade)
equacoes_seird <- function(tempo, estado, parametros) {
  with(as.list(c(estado, parametros)), {
    N <- S + E + I + R + D
    
    dS <- -beta * S * I / N
    dE <- beta * S * I / N - sigma * E
    dI <- sigma * E - gamma * I - mu * I
    dR <- gamma * (1 - cfr) * I
    dD <- mu * I
    
    return(list(c(dS, dE, dI, dR, dD)))
  })
}

# Simular modelo SEIR
simular_seir <- function(populacao = 1000000,
                         expostos_iniciais = 5,
                         infectados_iniciais = 5,
                         R0 = 0.48,
                         periodo_latente = 8,    # Período de incubação médio
                         periodo_infeccioso = 14,
                         dias = 365) {
  
  # Calcular parâmetros
  gamma <- 1 / periodo_infeccioso  # Taxa de recuperação
  sigma <- 1 / periodo_latente     # Taxa de progressão E -> I
  beta <- R0 * gamma               # Taxa de transmissão
  
  # Estado inicial
  estado_inicial <- c(
    S = populacao - expostos_iniciais - infectados_iniciais,
    E = expostos_iniciais,
    I = infectados_iniciais,
    R = 0
  )
  
  # Parâmetros
  parametros <- c(beta = beta, sigma = sigma, gamma = gamma)
  
  # Tempo de simulação
  tempos <- seq(0, dias, by = 1)
  
  # Resolver sistema de EDOs
  resultado <- ode(
    y = estado_inicial,
    times = tempos,
    func = equacoes_seir,
    parms = parametros
  )
  
  # Converter para dataframe
  df <- as.data.frame(resultado)
  names(df) <- c("tempo", "suscetiveis", "expostos", "infectados", "recuperados")
  
  # Calcular métricas adicionais
  df$novos_expostos <- c(0, -diff(df$suscetiveis))
  df$casos_ativos <- df$expostos + df$infectados
  
  return(list(
    dados = df,
    parametros = list(
      R0 = R0,
      beta = beta,
      sigma = sigma,
      gamma = gamma,
      periodo_latente = periodo_latente,
      periodo_infeccioso = periodo_infeccioso,
      populacao = populacao,
      pico_infectados = max(df$infectados),
      pico_expostos = max(df$expostos),
      dia_pico = df$tempo[which.max(df$infectados)],
      total_infectados = populacao - min(df$suscetiveis)
    )
  ))
}

# Simular modelo SEIRD
simular_seird <- function(populacao = 1000000,
                          expostos_iniciais = 5,
                          infectados_iniciais = 5,
                          R0 = 0.48,
                          periodo_latente = 8,
                          periodo_infeccioso = 14,
                          cfr = 0.58,
                          dias = 365) {
  
  # Calcular parâmetros
  gamma <- 1 / periodo_infeccioso
  sigma <- 1 / periodo_latente
  beta <- R0 * gamma
  mu <- cfr * gamma  # Taxa de mortalidade
  
  # Estado inicial
  estado_inicial <- c(
    S = populacao - expostos_iniciais - infectados_iniciais,
    E = expostos_iniciais,
    I = infectados_iniciais,
    R = 0,
    D = 0
  )
  
  # Parâmetros
  parametros <- c(beta = beta, sigma = sigma, gamma = gamma, mu = mu, cfr = cfr)
  
  # Tempo de simulação
  tempos <- seq(0, dias, by = 1)
  
  # Resolver sistema de EDOs
  resultado <- ode(
    y = estado_inicial,
    times = tempos,
    func = equacoes_seird,
    parms = parametros
  )
  
  # Converter para dataframe
  df <- as.data.frame(resultado)
  names(df) <- c("tempo", "suscetiveis", "expostos", "infectados", "recuperados", "mortos")
  
  df$casos_ativos <- df$expostos + df$infectados
  df$novas_mortes <- c(0, diff(df$mortos))
  
  return(list(
    dados = df,
    parametros = list(
      R0 = R0,
      beta = beta,
      sigma = sigma,
      gamma = gamma,
      mu = mu,
      cfr = cfr,
      periodo_latente = periodo_latente,
      periodo_infeccioso = periodo_infeccioso,
      populacao = populacao,
      pico_infectados = max(df$infectados),
      dia_pico = df$tempo[which.max(df$infectados)],
      total_infectados = populacao - min(df$suscetiveis),
      total_mortos = max(df$mortos)
    )
  ))
}

# Gráfico do modelo SEIR
grafico_seir <- function(resultado_seir, titulo = "Modelo SEIR - Vírus Nipah") {
  df <- resultado_seir$dados
  params <- resultado_seir$parametros
  
  # Transformar para formato longo
  df_longo <- df %>%
    select(tempo, suscetiveis, expostos, infectados, recuperados) %>%
    pivot_longer(cols = -tempo, names_to = "compartimento", values_to = "populacao")
  
  cores <- c("suscetiveis" = "#3498DB", "expostos" = "#F39C12", 
             "infectados" = "#E74C3C", "recuperados" = "#2ECC71")
  
  p <- ggplot(df_longo, aes(x = tempo, y = populacao, color = compartimento)) +
    geom_line(size = 1.2) +
    scale_color_manual(
      values = cores,
      labels = c("suscetiveis" = "Suscetíveis", 
                 "expostos" = "Expostos",
                 "infectados" = "Infectados", 
                 "recuperados" = "Recuperados"),
      name = "Compartimento"
    ) +
    geom_vline(xintercept = params$dia_pico, linetype = "dashed", color = "gray40") +
    labs(
      title = titulo,
      subtitle = paste0("R0 = ", params$R0, " | Período latente = ", params$periodo_latente, " dias"),
      x = "Dias",
      y = "População",
      caption = paste0("Pico de infectados no dia ", params$dia_pico)
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "bottom"
    )
  
  return(p)
}

# Gráfico do modelo SEIRD
grafico_seird <- function(resultado_seird, titulo = "Modelo SEIRD - Vírus Nipah") {
  df <- resultado_seird$dados
  params <- resultado_seird$parametros
  
  # Transformar para formato longo
  df_longo <- df %>%
    select(tempo, suscetiveis, expostos, infectados, recuperados, mortos) %>%
    pivot_longer(cols = -tempo, names_to = "compartimento", values_to = "populacao")
  
  cores <- c("suscetiveis" = "#3498DB", "expostos" = "#F39C12", 
             "infectados" = "#E74C3C", "recuperados" = "#2ECC71", "mortos" = "#1a1a1a")
  
  p <- ggplot(df_longo, aes(x = tempo, y = populacao, color = compartimento)) +
    geom_line(size = 1.2) +
    scale_color_manual(
      values = cores,
      labels = c("suscetiveis" = "Suscetíveis", 
                 "expostos" = "Expostos",
                 "infectados" = "Infectados", 
                 "recuperados" = "Recuperados",
                 "mortos" = "Mortos"),
      name = "Compartimento"
    ) +
    labs(
      title = titulo,
      subtitle = paste0("R0 = ", params$R0, " | CFR = ", params$cfr * 100, "% | Período latente = ", params$periodo_latente, " dias"),
      x = "Dias",
      y = "População",
      caption = paste0("Total de mortos: ", format(round(params$total_mortos), big.mark = "."))
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "bottom"
    )
  
  return(p)
}

# Comparar diferentes períodos de incubação
comparar_periodos_latentes <- function(periodos = c(4, 8, 14, 21, 30),
                                        populacao = 1000000,
                                        R0 = 0.48,
                                        dias = 365) {
  
  resultados <- list()
  
  for (p in periodos) {
    resultado <- simular_seir(
      populacao = populacao,
      R0 = R0,
      periodo_latente = p,
      dias = dias
    )
    resultado$dados$periodo_latente <- as.factor(paste0(p, " dias"))
    resultados[[as.character(p)]] <- resultado$dados
  }
  
  df_combinado <- bind_rows(resultados)
  
  g <- ggplot(df_combinado, aes(x = tempo, y = infectados, color = periodo_latente)) +
    geom_line(size = 1.2) +
    scale_color_brewer(palette = "Spectral", name = "Período Latente") +
    labs(
      title = "Impacto do Período de Incubação na Dinâmica Epidêmica",
      subtitle = paste0("R0 = ", R0, " | Comparação de diferentes períodos latentes"),
      x = "Dias",
      y = "Número de Infectados"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "right"
    )
  
  return(list(dados = df_combinado, grafico = g))
}

# Função principal do módulo
executar_modulo_05 <- function() {
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("MÓDULO 05: MODELO SEIR\n")
  cat(strrep("=", 70), "\n\n")
  
  # Carregar bibliotecas
  carregar_bibliotecas_05()
  
  # Parâmetros do vírus Nipah
  populacao <- 1000000
  R0_nipah <- 0.48
  periodo_latente <- 8   # Período de incubação médio
  periodo_infeccioso <- 14
  cfr_nipah <- 0.58
  
  cat("Parâmetros do modelo SEIR:\n")
  cat("- R0:", R0_nipah, "\n")
  cat("- Período latente:", periodo_latente, "dias\n")
  cat("- Período infeccioso:", periodo_infeccioso, "dias\n\n")
  
  # Simular modelo SEIR básico
  cat("1. Simulando modelo SEIR básico...\n")
  resultado_seir <- simular_seir(
    populacao = populacao,
    R0 = R0_nipah,
    periodo_latente = periodo_latente,
    periodo_infeccioso = periodo_infeccioso
  )
  
  # Simular modelo SEIRD
  cat("2. Simulando modelo SEIRD com mortalidade...\n")
  resultado_seird <- simular_seird(
    populacao = populacao,
    R0 = R0_nipah,
    periodo_latente = periodo_latente,
    periodo_infeccioso = periodo_infeccioso,
    cfr = cfr_nipah
  )
  
  # Gerar gráficos
  cat("3. Gerando gráficos...\n")
  
  g_seir <- grafico_seir(resultado_seir)
  ggsave("graficos/12_modelo_seir.png", g_seir, width = 10, height = 7, dpi = 300)
  
  g_seird <- grafico_seird(resultado_seird)
  ggsave("graficos/13_modelo_seird.png", g_seird, width = 10, height = 7, dpi = 300)
  
  # Comparar períodos latentes
  cat("4. Comparando diferentes períodos de incubação...\n")
  comparacao <- comparar_periodos_latentes()
  ggsave("graficos/14_comparacao_periodos_latentes.png", comparacao$grafico, 
         width = 10, height = 7, dpi = 300)
  
  # Exibir resumo
  cat("\n--- RESULTADOS DO MODELO SEIR ---\n")
  cat("Pico de expostos:", format(round(resultado_seir$parametros$pico_expostos), big.mark = "."), "\n")
  cat("Pico de infectados:", format(round(resultado_seir$parametros$pico_infectados), big.mark = "."), "\n")
  cat("Dia do pico:", resultado_seir$parametros$dia_pico, "\n")
  
  cat("\n--- RESULTADOS DO MODELO SEIRD ---\n")
  cat("Total de mortos:", format(round(resultado_seird$parametros$total_mortos), big.mark = "."), "\n")
  
  # Salvar resultados
  resultados <- list(
    seir = resultado_seir,
    seird = resultado_seird,
    comparacao_periodos = comparacao
  )
  
  saveRDS(resultados, "resultados/modelo_seir.rds")
  
  message("\n✓ Módulo 05 concluído - 3 gráficos gerados!")
  
  return(resultados)
}

# Executar se este for o script principal
if (sys.nframe() == 0) {
  executar_modulo_05()
}
