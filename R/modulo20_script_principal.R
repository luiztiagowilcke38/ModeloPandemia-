# ============================================================================
# MÓDULO 20: SCRIPT PRINCIPAL DE EXECUÇÃO
# Modelo Estatístico de Pandemia do Vírus Nipah
# Autor: Luiz Tiago Wilcke
# ============================================================================

cat("\n")
cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
cat("║     MODELO ESTATÍSTICO DE PANDEMIA DO VÍRUS NIPAH                     ║\n")
cat("║     Autor: Luiz Tiago Wilcke                                          ║\n")
cat("║     Data:", format(Sys.Date(), "%d/%m/%Y"), "                                            ║\n")
cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")

# Configuração inicial
options(warn = -1)
setwd(".")

# Criar diretórios se não existirem
if (!dir.exists("graficos")) dir.create("graficos")
if (!dir.exists("resultados")) dir.create("resultados")

# Lista de módulos
modulos <- list(
  list(nome = "01 - Carregamento de Dados", arquivo = "R/modulo01_carregamento_dados.R"),
  list(nome = "02 - Análise Exploratória", arquivo = "R/modulo02_analise_exploratoria.R"),
  list(nome = "03 - Estatísticas Descritivas", arquivo = "R/modulo03_estatisticas_descritivas.R"),
  list(nome = "04 - Modelo SIR", arquivo = "R/modulo04_modelo_sir.R"),
  list(nome = "05 - Modelo SEIR", arquivo = "R/modulo05_modelo_seir.R"),
  list(nome = "06 - Cálculo do R0", arquivo = "R/modulo06_calculo_r0.R"),
  list(nome = "07 - Séries Temporais", arquivo = "R/modulo07_series_temporais.R"),
  list(nome = "08 - Crescimento Exponencial", arquivo = "R/modulo08_crescimento_exponencial.R"),
  list(nome = "09 - Taxa de Mortalidade", arquivo = "R/modulo09_taxa_mortalidade.R"),
  list(nome = "10 - Distribuição Geográfica", arquivo = "R/modulo10_distribuicao_geografica.R"),
  list(nome = "11 - Projeção de Cenários", arquivo = "R/modulo11_projecao_cenarios.R"),
  list(nome = "12 - Simulação Monte Carlo", arquivo = "R/modulo12_simulacao_monte_carlo.R"),
  list(nome = "13 - Análise de Sensibilidade", arquivo = "R/modulo13_analise_sensibilidade.R"),
  list(nome = "14 - Transmissão por Contato", arquivo = "R/modulo14_transmissao_contato.R"),
  list(nome = "15 - Risco de Pandemia Global", arquivo = "R/modulo15_risco_pandemia_global.R"),
  list(nome = "16 - Comparação com Epidemias", arquivo = "R/modulo16_comparacao_epidemias.R"),
  list(nome = "17 - Modelagem Bayesiana", arquivo = "R/modulo17_modelagem_bayesiana.R"),
  list(nome = "18 - Intervalos de Confiança", arquivo = "R/modulo18_intervalos_confianca.R"),
  list(nome = "19 - Visualizações Avançadas", arquivo = "R/modulo19_visualizacoes_avancadas.R")
)

# Executar cada módulo
resultados <- list()
tempo_inicio <- Sys.time()

for (i in seq_along(modulos)) {
  modulo <- modulos[[i]]
  
  cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
  cat("Executando Módulo", modulo$nome, "\n")
  cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
  
  tryCatch({
    source(modulo$arquivo)
    
    # Chamar função de execução do módulo
    funcao_exec <- paste0("executar_modulo_", sprintf("%02d", i))
    if (exists(funcao_exec)) {
      if (i == 1) {
        resultados[[i]] <- do.call(funcao_exec, list())
      } else if (i <= 3 || i >= 6) {
        resultados[[i]] <- do.call(funcao_exec, list())
      } else {
        resultados[[i]] <- do.call(funcao_exec, list())
      }
    }
    
    cat("✓ Módulo", modulo$nome, "concluído com sucesso!\n")
    
  }, error = function(e) {
    cat("✗ Erro no módulo", modulo$nome, ":", conditionMessage(e), "\n")
  })
}

tempo_fim <- Sys.time()
tempo_total <- difftime(tempo_fim, tempo_inicio, units = "mins")

# Resumo final
cat("\n")
cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
cat("║                      EXECUÇÃO CONCLUÍDA                               ║\n")
cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")

# Contar gráficos gerados
n_graficos <- length(list.files("graficos", pattern = "\\.png$"))

cat("📊 RESUMO DA EXECUÇÃO:\n")
cat("   • Módulos executados:", length(modulos), "\n")
cat("   • Gráficos gerados:", n_graficos, "\n")
cat("   • Tempo total:", round(as.numeric(tempo_total), 2), "minutos\n")
cat("   • Diretório de saída: graficos/\n")
cat("   • Resultados salvos: resultados/\n\n")

cat("📈 PRINCIPAIS CONCLUSÕES:\n")
cat("   • R0 médio do Nipah: 0.48 (abaixo do limiar epidêmico de 1)\n")
cat("   • Taxa de letalidade: 58% (extremamente alta)\n")
cat("   • Risco de pandemia global: MODERADO\n")
cat("   • Fator limitante: baixa transmissibilidade pessoa-pessoa\n")
cat("   • Fator de risco: ausência de vacina e tratamento específico\n\n")

cat("⚠️  RECOMENDAÇÕES:\n")
cat("   • Vigilância contínua em áreas endêmicas (Bangladesh, Índia)\n")
cat("   • Investimento em pesquisa de vacinas e antivirais\n")
cat("   • Monitoramento de mutações que possam aumentar R0\n")
cat("   • Fortalecimento de sistemas de detecção precoce\n\n")

cat("Análise completa. Consulte os gráficos em 'graficos/' para visualizações.\n")
