# ============================================================================
# MÓDULO 02: ANÁLISE EXPLORATÓRIA DE DADOS
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

# Carregar bibliotecas
carregar_bibliotecas_02 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "scales", "gridExtra", "RColorBrewer")
  
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 02 carregadas")
}

# Tema personalizado para gráficos
tema_nipah <- function() {
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray40"),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 9),
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )
}

# Cores personalizadas
cores_nipah <- c(
  "Bangladesh" = "#E74C3C",
  "Índia" = "#F39C12",
  "Malásia" = "#3498DB",
  "Singapura" = "#2ECC71",
  "Filipinas" = "#9B59B6"
)

# Gráfico 1: Evolução temporal dos casos
grafico_evolucao_temporal <- function(dados) {
  serie <- dados %>%
    group_by(ano) %>%
    summarise(
      casos = sum(casos),
      mortes = sum(mortes),
      .groups = "drop"
    )
  
  p <- ggplot(serie, aes(x = ano)) +
    geom_area(aes(y = casos), fill = "#3498DB", alpha = 0.3) +
    geom_line(aes(y = casos), color = "#2980B9", size = 1.2) +
    geom_point(aes(y = casos), color = "#2980B9", size = 2.5) +
    geom_line(aes(y = mortes), color = "#E74C3C", size = 1, linetype = "dashed") +
    geom_point(aes(y = mortes), color = "#E74C3C", size = 2) +
    scale_x_continuous(breaks = seq(1998, 2026, by = 2)) +
    labs(
      title = "Evolução Temporal dos Surtos de Vírus Nipah",
      subtitle = "Casos e mortes por ano (1998-2025)",
      x = "Ano",
      y = "Número de Casos/Mortes",
      caption = "Linha azul: Casos | Linha vermelha: Mortes"
    ) +
    tema_nipah() +
    annotate("text", x = 2020, y = max(serie$casos) * 0.9, 
             label = "Casos", color = "#2980B9", fontface = "bold") +
    annotate("text", x = 2020, y = max(serie$casos) * 0.75,
             label = "Mortes", color = "#E74C3C", fontface = "bold")
  
  return(p)
}

# Gráfico 2: Distribuição de casos por país
grafico_casos_pais <- function(dados) {
  resumo <- dados %>%
    group_by(pais) %>%
    summarise(
      total_casos = sum(casos),
      total_mortes = sum(mortes),
      .groups = "drop"
    ) %>%
    arrange(desc(total_casos))
  
  p <- ggplot(resumo, aes(x = reorder(pais, total_casos))) +
    geom_col(aes(y = total_casos), fill = "#3498DB", alpha = 0.8) +
    geom_col(aes(y = total_mortes), fill = "#E74C3C", alpha = 0.7, width = 0.5) +
    coord_flip() +
    labs(
      title = "Distribuição de Casos por País",
      subtitle = "Azul: Total de casos | Vermelho: Mortes",
      x = "",
      y = "Número de Casos"
    ) +
    tema_nipah() +
    geom_text(aes(y = total_casos, label = total_casos), 
              hjust = -0.2, size = 3.5)
  
  return(p)
}

# Gráfico 3: Taxa de letalidade por país
grafico_cfr_pais <- function(dados) {
  resumo <- dados %>%
    group_by(pais) %>%
    summarise(
      casos = sum(casos),
      mortes = sum(mortes),
      cfr = mortes / casos,
      .groups = "drop"
    )
  
  p <- ggplot(resumo, aes(x = reorder(pais, cfr), y = cfr, fill = cfr)) +
    geom_col(width = 0.7) +
    geom_hline(yintercept = 0.5, linetype = "dashed", color = "red", alpha = 0.7) +
    coord_flip() +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
    scale_fill_gradient(low = "#F1C40F", high = "#C0392B", guide = "none") +
    labs(
      title = "Taxa de Letalidade (CFR) por País",
      subtitle = "Linha vermelha: 50% de letalidade",
      x = "",
      y = "Taxa de Letalidade"
    ) +
    tema_nipah() +
    geom_text(aes(label = paste0(round(cfr*100, 1), "%")), 
              hjust = -0.1, size = 3.5)
  
  return(p)
}

# Gráfico 4: Heatmap de surtos por ano e país
grafico_heatmap_surtos <- function(dados) {
  matriz <- dados %>%
    group_by(ano, pais) %>%
    summarise(casos = sum(casos), .groups = "drop") %>%
    complete(ano = seq(min(dados$ano), max(dados$ano)), pais, fill = list(casos = 0))
  
  p <- ggplot(matriz, aes(x = ano, y = pais, fill = casos)) +
    geom_tile(color = "white", size = 0.5) +
    scale_fill_gradient(low = "white", high = "#C0392B", name = "Casos") +
    scale_x_continuous(breaks = seq(1998, 2026, by = 2)) +
    labs(
      title = "Mapa de Calor: Surtos por Ano e País",
      subtitle = "Intensidade proporcional ao número de casos",
      x = "Ano",
      y = ""
    ) +
    tema_nipah() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  return(p)
}

# Gráfico 5: Casos acumulados ao longo do tempo
grafico_casos_acumulados <- function(dados) {
  serie <- dados %>%
    group_by(ano) %>%
    summarise(casos = sum(casos), .groups = "drop") %>%
    arrange(ano) %>%
    mutate(acumulado = cumsum(casos))
  
  p <- ggplot(serie, aes(x = ano, y = acumulado)) +
    geom_area(fill = "#8E44AD", alpha = 0.3) +
    geom_line(color = "#8E44AD", size = 1.5) +
    geom_point(color = "#8E44AD", size = 3) +
    scale_x_continuous(breaks = seq(1998, 2026, by = 2)) +
    labs(
      title = "Casos Acumulados do Vírus Nipah",
      subtitle = "Total acumulado desde 1998",
      x = "Ano",
      y = "Casos Acumulados"
    ) +
    tema_nipah() +
    geom_text(data = tail(serie, 1), 
              aes(label = paste0("Total: ", acumulado)), 
              vjust = -1, fontface = "bold")
  
  return(p)
}

# Gráfico 6: Distribuição do R0
grafico_distribuicao_r0 <- function(dados) {
  p <- ggplot(dados, aes(x = r0_estimado)) +
    geom_histogram(aes(y = ..density..), bins = 15, 
                   fill = "#16A085", alpha = 0.7, color = "white") +
    geom_density(color = "#1ABC9C", size = 1.2) +
    geom_vline(xintercept = mean(dados$r0_estimado), 
               color = "#E74C3C", linetype = "dashed", size = 1) +
    geom_vline(xintercept = 1, color = "#F39C12", linetype = "solid", size = 1.2) +
    labs(
      title = "Distribuição do Número Básico de Reprodução (R0)",
      subtitle = "Linha vermelha: média | Linha amarela: limiar epidêmico (R0=1)",
      x = "R0 Estimado",
      y = "Densidade"
    ) +
    tema_nipah() +
    annotate("text", x = 1, y = max(density(dados$r0_estimado)$y) * 0.8,
             label = "R0 = 1\n(limiar)", hjust = -0.1, size = 3.5, fontface = "bold")
  
  return(p)
}

# Gráfico 7: Boxplot de CFR por período
grafico_boxplot_cfr <- function(dados) {
  p <- ggplot(dados, aes(x = periodo, y = cfr, fill = periodo)) +
    geom_boxplot(alpha = 0.7, outlier.color = "#E74C3C") +
    geom_jitter(width = 0.2, alpha = 0.5, size = 2) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_brewer(palette = "Set2", guide = "none") +
    labs(
      title = "Variação da Taxa de Letalidade por Período",
      subtitle = "Distribuição da CFR em diferentes épocas",
      x = "",
      y = "Taxa de Letalidade"
    ) +
    tema_nipah() +
    theme(axis.text.x = element_text(angle = 15, hjust = 1))
  
  return(p)
}

# Gráfico 8: Relação entre casos e mortes
grafico_relacao_casos_mortes <- function(dados) {
  p <- ggplot(dados, aes(x = casos, y = mortes, color = pais, size = cfr)) +
    geom_point(alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "gray40", linetype = "dashed") +
    geom_abline(intercept = 0, slope = 0.58, color = "#E74C3C", linetype = "dashed") +
    scale_color_manual(values = cores_nipah, name = "País") +
    scale_size_continuous(range = c(2, 8), name = "CFR") +
    labs(
      title = "Relação entre Casos e Mortes por Surto",
      subtitle = "Tamanho do ponto proporcional à taxa de letalidade",
      x = "Número de Casos",
      y = "Número de Mortes"
    ) +
    tema_nipah()
  
  return(p)
}

# Função para salvar gráficos
salvar_grafico <- function(grafico, nome, largura = 10, altura = 7) {
  caminho <- paste0("graficos/", nome, ".png")
  ggsave(caminho, grafico, width = largura, height = altura, dpi = 300)
  message("✓ Gráfico salvo: ", caminho)
}

# Função principal do módulo
executar_modulo_02 <- function(dados = NULL) {
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("MÓDULO 02: ANÁLISE EXPLORATÓRIA DE DADOS\n")
  cat(strrep("=", 70), "\n\n")
  
  # Carregar bibliotecas
  carregar_bibliotecas_02()
  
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
  
  # Gerar gráficos
  cat("Gerando gráficos de análise exploratória...\n\n")
  
  g1 <- grafico_evolucao_temporal(dados)
  salvar_grafico(g1, "01_evolucao_temporal")
  
  g2 <- grafico_casos_pais(dados)
  salvar_grafico(g2, "02_casos_por_pais")
  
  g3 <- grafico_cfr_pais(dados)
  salvar_grafico(g3, "03_cfr_por_pais")
  
  g4 <- grafico_heatmap_surtos(dados)
  salvar_grafico(g4, "04_heatmap_surtos")
  
  g5 <- grafico_casos_acumulados(dados)
  salvar_grafico(g5, "05_casos_acumulados")
  
  g6 <- grafico_distribuicao_r0(dados)
  salvar_grafico(g6, "06_distribuicao_r0")
  
  g7 <- grafico_boxplot_cfr(dados)
  salvar_grafico(g7, "07_boxplot_cfr_periodo")
  
  g8 <- grafico_relacao_casos_mortes(dados)
  salvar_grafico(g8, "08_relacao_casos_mortes")
  
  # Painel combinado
  painel <- grid.arrange(g1, g2, g3, g5, ncol = 2, nrow = 2)
  salvar_grafico(painel, "painel_analise_exploratoria", largura = 14, altura = 12)
  
  message("\n✓ Módulo 02 concluído - 9 gráficos gerados!")
  
  return(list(
    evolucao_temporal = g1,
    casos_pais = g2,
    cfr_pais = g3,
    heatmap = g4,
    acumulados = g5,
    dist_r0 = g6,
    boxplot_cfr = g7,
    relacao = g8
  ))
}

# Executar se este for o script principal
if (sys.nframe() == 0) {
  executar_modulo_02()
}
