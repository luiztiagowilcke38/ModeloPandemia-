# ============================================================================
# MÓDULO 10: DISTRIBUIÇÃO GEOGRÁFICA
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_10 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "maps", "sf")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 10 carregadas")
}

# Coordenadas dos países afetados
coordenadas_paises <- data.frame(
  pais = c("Bangladesh", "Índia", "Malásia", "Singapura", "Filipinas"),
  lat = c(23.6850, 20.5937, 4.2105, 1.3521, 12.8797),
  lon = c(90.3563, 78.9629, 101.9758, 103.8198, 121.7740),
  stringsAsFactors = FALSE
)

analisar_distribuicao <- function(dados) {
  resumo <- dados %>%
    group_by(pais) %>%
    summarise(
      casos = sum(casos), mortes = sum(mortes), cfr = mortes / casos,
      n_surtos = n(), primeiro_surto = min(ano), ultimo_surto = max(ano),
      .groups = "drop"
    ) %>%
    left_join(coordenadas_paises, by = "pais")
  
  return(resumo)
}

grafico_mapa_asia <- function(resumo) {
  world <- map_data("world")
  asia <- world %>% filter(long > 60, long < 150, lat > -15, lat < 45)
  
  ggplot() +
    geom_polygon(data = asia, aes(x = long, y = lat, group = group),
                 fill = "lightgray", color = "white") +
    geom_point(data = resumo, aes(x = lon, y = lat, size = casos, color = cfr),
               alpha = 0.8) +
    geom_text(data = resumo, aes(x = lon, y = lat, label = pais),
              vjust = -1.5, size = 3) +
    scale_size_continuous(range = c(5, 20), name = "Casos") +
    scale_color_gradient(low = "#F1C40F", high = "#C0392B", name = "CFR",
                         labels = scales::percent) +
    labs(title = "Distribuição Geográfica do Vírus Nipah",
         subtitle = "Tamanho: número de casos | Cor: taxa de letalidade",
         x = "Longitude", y = "Latitude") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_barras_geografico <- function(resumo) {
  df <- resumo %>%
    select(pais, casos, mortes) %>%
    pivot_longer(cols = c(casos, mortes), names_to = "tipo", values_to = "valor")
  
  ggplot(df, aes(x = reorder(pais, -valor), y = valor, fill = tipo)) +
    geom_col(position = "dodge", width = 0.7) +
    scale_fill_manual(values = c("casos" = "#3498DB", "mortes" = "#E74C3C"),
                      labels = c("Casos", "Mortes"), name = "") +
    labs(title = "Casos e Mortes por País", x = "", y = "Número") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
          axis.text.x = element_text(angle = 45, hjust = 1))
}

executar_modulo_10 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 10: DISTRIBUIÇÃO GEOGRÁFICA\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_10()
  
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
  
  resumo <- analisar_distribuicao(dados)
  
  g1 <- grafico_mapa_asia(resumo)
  ggsave("graficos/22_mapa_geografico.png", g1, width = 12, height = 8, dpi = 300)
  
  g2 <- grafico_barras_geografico(resumo)
  ggsave("graficos/23_barras_geografico.png", g2, width = 10, height = 7, dpi = 300)
  
  print(resumo %>% select(pais, casos, mortes, cfr, n_surtos))
  
  saveRDS(resumo, "resultados/distribuicao_geografica.rds")
  message("\n✓ Módulo 10 concluído!")
  return(resumo)
}

if (sys.nframe() == 0) executar_modulo_10()
