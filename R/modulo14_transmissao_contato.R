# ============================================================================
# MÓDULO 14: MODELO DE TRANSMISSÃO POR CONTATO
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_14 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "igraph")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 14 carregadas")
}

# Simular rede de contatos
simular_rede_contatos <- function(n_individuos = 100, prob_contato = 0.05) {
  g <- erdos.renyi.game(n_individuos, prob_contato, type = "gnp", directed = FALSE)
  return(g)
}

# Simular transmissão na rede
simular_transmissao_rede <- function(rede, n_iniciais = 3, prob_transmissao = 0.3,
                                      passos = 20) {
  n <- vcount(rede)
  
  # Estados: 0 = suscetível, 1 = infectado, 2 = recuperado
  estados <- rep(0, n)
  iniciais <- sample(1:n, n_iniciais)
  estados[iniciais] <- 1
  
  historico <- list(data.frame(passo = 0, suscetiveis = sum(estados == 0),
                               infectados = sum(estados == 1), recuperados = sum(estados == 2)))
  
  for (passo in 1:passos) {
    infectados <- which(estados == 1)
    
    for (i in infectados) {
      vizinhos <- neighbors(rede, i)
      suscetiveis <- vizinhos[estados[vizinhos] == 0]
      
      for (v in suscetiveis) {
        if (runif(1) < prob_transmissao) {
          estados[v] <- 1
        }
      }
      
      # Recuperação
      if (runif(1) < 0.1) {
        estados[i] <- 2
      }
    }
    
    historico[[passo + 1]] <- data.frame(
      passo = passo,
      suscetiveis = sum(estados == 0),
      infectados = sum(estados == 1),
      recuperados = sum(estados == 2)
    )
  }
  
  list(historico = bind_rows(historico), estados_finais = estados, rede = rede)
}

grafico_transmissao_rede <- function(resultado) {
  df <- resultado$historico %>%
    pivot_longer(cols = c(suscetiveis, infectados, recuperados),
                 names_to = "estado", values_to = "n")
  
  ggplot(df, aes(x = passo, y = n, color = estado)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    scale_color_manual(values = c("infectados" = "#E74C3C", "suscetiveis" = "#3498DB",
                                  "recuperados" = "#2ECC71"),
                       labels = c("Infectados", "Recuperados", "Suscetíveis")) +
    labs(title = "Transmissão em Rede de Contatos",
         x = "Passo", y = "Número de Indivíduos", color = "Estado") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_rede <- function(resultado) {
  rede <- resultado$rede
  estados <- resultado$estados_finais
  
  cores <- ifelse(estados == 0, "#3498DB", ifelse(estados == 1, "#E74C3C", "#2ECC71"))
  
  png("graficos/31_rede_contatos.png", width = 800, height = 800, res = 100)
  plot(rede, vertex.color = cores, vertex.size = 8, vertex.label = NA,
       main = "Rede de Contatos - Estado Final",
       sub = "Azul: Suscetível | Vermelho: Infectado | Verde: Recuperado")
  dev.off()
}

executar_modulo_14 <- function() {
  cat("\n", strrep("=", 70), "\nMÓDULO 14: TRANSMISSÃO POR CONTATO\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_14()
  
  set.seed(42)
  rede <- simular_rede_contatos(n_individuos = 100, prob_contato = 0.08)
  resultado <- simular_transmissao_rede(rede, n_iniciais = 3, prob_transmissao = 0.25)
  
  g <- grafico_transmissao_rede(resultado)
  ggsave("graficos/30_transmissao_rede.png", g, width = 10, height = 7, dpi = 300)
  
  grafico_rede(resultado)
  
  cat("Indivíduos na rede:", vcount(rede), "\n")
  cat("Conexões:", ecount(rede), "\n")
  cat("Taxa ataque final:", round(sum(resultado$estados_finais > 0) / 100 * 100, 1), "%\n")
  
  saveRDS(resultado, "resultados/transmissao_rede.rds")
  message("\n✓ Módulo 14 concluído!")
  return(resultado)
}

if (sys.nframe() == 0) executar_modulo_14()
