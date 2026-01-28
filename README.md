# Modelo Estatístico de Pandemia do Vírus Nipah

![R](https://img.shields.io/badge/R-4.0+-blue.svg)
![Status](https://img.shields.io/badge/Status-Completo-green.svg)
![Licença](https://img.shields.io/badge/Licença-MIT-yellow.svg)

**Autor:** Luiz Tiago Wilcke  

## 📋 Descrição

Este projeto apresenta uma **análise estatística** do vírus Nipah (NiV), incluindo modelagem epidemiológica, projeções de cenários futuros e avaliação do risco de pandemia global. O estudo utiliza dados epidemiológicos reais coletados de publicações da OMS, CDC e literatura científica.

## 🦠 Sobre o Vírus Nipah

O vírus Nipah é um patógeno zoonótico da família *Paramyxoviridae*, descoberto em 1998 na Malásia. Características principais:

| Parâmetro | Valor | Descrição |
|-----------|-------|-----------|
| **R0** | 0.33 - 0.48 | Número básico de reprodução |
| **CFR** | 40% - 75% | Taxa de letalidade |
| **Incubação** | 4 - 14 dias | Período de incubação |
| **Transmissão** | Contato próximo | Pessoa-pessoa e animal-pessoa |

## 📊 Dados Utilizados

- **754** casos confirmados globalmente (1998-2025)
- **435** mortes documentadas
- **5** países afetados: Bangladesh, Índia, Malásia, Filipinas, Singapura
- **33** surtos registrados

## 🔬 Metodologias Estatísticas

### Modelos Epidemiológicos

**Modelo SIR (Suscetíveis-Infectados-Recuperados):**

$$\frac{dS}{dt} = -\beta \frac{SI}{N}$$

$$\frac{dI}{dt} = \beta \frac{SI}{N} - \gamma I$$

$$\frac{dR}{dt} = \gamma I$$

**Modelo SEIR (com período de exposição):**

$$\frac{dE}{dt} = \beta \frac{SI}{N} - \sigma E$$

Onde:
- β = taxa de transmissão
- γ = taxa de recuperação (1/período infeccioso)
- σ = taxa de progressão E→I (1/período latente)

### Número Básico de Reprodução (R0)

$$R_0 = \frac{\beta}{\gamma}$$

Para Nipah: **R0 ≈ 0.48** (abaixo do limiar epidêmico de 1)

### Inferência Bayesiana

**Prior para CFR:** Beta(1, 1) - uniforme  
**Posteriori:** Beta(α + mortes, β + sobreviventes)

$$CFR_{posterior} = \frac{\alpha + mortes}{\alpha + \beta + casos}$$

## 📁 Estrutura do Projeto

```
ModeloPandemiaNipahVirus/
├── R/
│   ├── modulo01_carregamento_dados.R      # Carregamento e preparo de dados
│   ├── modulo02_analise_exploratoria.R    # Análise exploratória (EDA)
│   ├── modulo03_estatisticas_descritivas.R # Estatísticas descritivas
│   ├── modulo04_modelo_sir.R              # Modelo SIR/SIRD
│   ├── modulo05_modelo_seir.R             # Modelo SEIR/SEIRD
│   ├── modulo06_calculo_r0.R              # Cálculo do R0
│   ├── modulo07_series_temporais.R        # Análise de séries temporais
│   ├── modulo08_crescimento_exponencial.R # Crescimento exponencial/logístico
│   ├── modulo09_taxa_mortalidade.R        # Análise de letalidade
│   ├── modulo10_distribuicao_geografica.R # Mapas e distribuição espacial
│   ├── modulo11_projecao_cenarios.R       # Projeção de cenários futuros
│   ├── modulo12_simulacao_monte_carlo.R   # Simulação Monte Carlo
│   ├── modulo13_analise_sensibilidade.R   # Análise de sensibilidade
│   ├── modulo14_transmissao_contato.R     # Redes de transmissão
│   ├── modulo15_risco_pandemia_global.R   # Avaliação de risco pandêmico
│   ├── modulo16_comparacao_epidemias.R    # Comparação com outras epidemias
│   ├── modulo17_modelagem_bayesiana.R     # Inferência Bayesiana
│   ├── modulo18_intervalos_confianca.R    # Intervalos de confiança
│   ├── modulo19_visualizacoes_avancadas.R # Dashboard e visualizações
│   └── modulo20_script_principal.R        # Script principal de execução
├── dados/
│   └── dados_nipah.csv                    # Dataset histórico de surtos
├── graficos/                              # Gráficos gerados (42 arquivos)
├── resultados/                            # Resultados em RDS e CSV
└── README.md
```

## 🚀 Como Executar

### Pré-requisitos

```r
# Instalar pacotes necessários
install.packages(c("tidyverse", "ggplot2", "deSolve", "forecast", 
                   "boot", "igraph", "corrplot", "viridis"))
```

### Execução Completa

```bash
cd "ModeloPandemiaNipahVirus"
Rscript R/modulo20_script_principal.R
```

### Execução de Módulos Individuais

```r
# Carregar e executar módulo específico
source("R/modulo04_modelo_sir.R")
resultado <- executar_modulo_04()
```

## 📈 Gráficos Gerados

O projeto gera **42+ gráficos de alta qualidade**, incluindo:

1. **Evolução temporal** - Casos e mortes por ano
2. **Distribuição geográfica** - Mapa de incidência
3. **Modelos SIR/SEIR** - Dinâmica de propagação
4. **Comparação de R0** - Diferentes cenários
5. **Projeções ARIMA** - Previsão de casos futuros
6. **Simulação Monte Carlo** - Distribuição de resultados
7. **Diagrama de Tornado** - Sensibilidade de parâmetros
8. **Risco pandêmico** - Índice de potencial pandêmico
9. **Comparação com outras epidemias** - R0 vs CFR
10. **Dashboard consolidado** - Painel de indicadores

## 🎯 Principais Conclusões

### Risco de Pandemia Global

| Fator | Avaliação |
|-------|-----------|
| **R0 < 1** | ✅ Limita propagação sustentada |
| **Alta CFR (58%)** | ⚠️ Extremamente letal |
| **Sem vacina** | ⚠️ Fator de risco |
| **Sem tratamento** | ⚠️ Apenas suporte |
| **Transmissão limitada** | ✅ Requer contato próximo |

**Conclusão:** O vírus Nipah tem **risco MODERADO** de causar pandemia global devido ao seu R0 abaixo de 1. No entanto, sua alta letalidade e ausência de tratamento específico exigem vigilância contínua.

### Recomendações

1. **Vigilância intensiva** em Bangladesh e Índia
2. **Investimento** em pesquisa de vacinas
3. **Monitoramento** de mutações que possam aumentar R0
4. **Fortalecimento** de sistemas de detecção precoce

## 📚 Referências

- World Health Organization (WHO). Nipah Virus Fact Sheet, 2024.
- CDC. Nipah Virus - Clinical Guidance, 2024.
- Luby SP, et al. Foodborne transmission of Nipah virus, Bangladesh. EID, 2006.
- Nikolay B, et al. Transmission of Nipah Virus. PLoS NTD, 2019.

## 📄 Licença

Este projeto está licenciado sob a Licença MIT.

---

**Desenvolvido com R** | Luiz Tiago Wilcke © 2026
