# =============================================================================
# PAINEL DE MONITORAMENTO – FILA DE REGULAÇÃO
# Consulta em Endocrinologia Geral | Região de Saúde Norte – DF
# Versão 1.0 | Junho 2026
# Lógica: DÉFICIT = ELEGÍVEIS (pendentes + agendados) – OFERTA DE VAGAS
# Fonte: Mapa Social do DF 
# Elaborado por Kamilla Araújo leite-Sanitarista
# Residência de Vigilância em Saúde UNB/HUB
# =============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(readr)
library(readxl)
library(plotly)
library(DT)
library(tidyr)
library(lubridate)
library(scales)
library(stats)

# =============================================================================
# CONFIGURAÇÃO – caminho da pasta
# =============================================================================

CAMINHO <- if (dir.exists("dados")) "dados" else "."

ARQUIVO_FILA  <- "lista_espera.xlsx"
ARQUIVO_AGEND <- "agendados.xlsx"

# =============================================================================
# DEFINIÇÕES DE CORES E IDENTIDADE VISUAL
# (padrão Sala de Situação – Região Norte)
# =============================================================================
COR_PRETO    <- "#050505"
COR_AZUL     <- "#0F2F59"
COR_CIANO    <- "#023E73"
COR_VERMELHO <- "#730202"
COR_VERDE    <- "#038C33"
COR_AMARELO  <- "#BF961B"
COR_ROXO     <- "#8e44ad"
COR_CINZA    <- "#868e96"


# Cores das prioridades: Vermelho / Amarelo / Verde / Azul
cores_prioridade <- c(
  "Prioridade 0" = "#730202",   # VERMELHO
  "Prioridade 1" = "#BF961B",   # AMARELO
  "Prioridade 2" = "#038C33",   # VERDE
  "Prioridade 3" = "#023E73"    # AZUL
)
# Nomes de exibição com cor HTML para legendas
label_prioridade <- c(
  "Prioridade 0" = "<span style='color:#730202;font-weight:700;'>&#11044; Prioridade 0 – Vermelho</span>",
  "Prioridade 1" = "<span style='color:#BF961B;font-weight:700;'>&#11044; Prioridade 1 – Amarelo</span>",
  "Prioridade 2" = "<span style='color:#038C33;font-weight:700;'>&#11044; Prioridade 2 – Verde</span>",
  "Prioridade 3" = "<span style='color:#023E73;font-weight:700;'>&#11044; Prioridade 3 – Azul</span>"
)

# =============================================================================
# CSS – Sala de Situação Norte
# =============================================================================
css_custom <- "
@import url('https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:wght@300;400;600;700&family=IBM+Plex+Mono:wght@400;600&display=swap');

body, .content-wrapper { font-family: 'IBM Plex Sans', sans-serif; background: #f0f2f5; }

.main-header .logo {
  background: #0F2F59 !important; font-weight: 700; font-size: 12px;
  color: #fff !important; padding: 0 8px; line-height: 1.2;
  white-space: normal; height: 60px; display: flex; align-items: center;
}
.main-header .navbar { background: #0F2F59 !important; border-bottom: 3px solid #023E73; }
.main-sidebar { background: #001d3d !important; }
.sidebar-menu li a { color: #adb5bd !important; font-size: 13px;
  border-left: 3px solid transparent; transition: all .2s; }
.sidebar-menu li:hover a, .sidebar-menu li.active a {
  color: #fff !important; background: rgba(0,180,216,.15) !important;
  border-left: 3px solid #023E73 !important; }
.sidebar-menu li a .fa { color: #023E73; }

.nav-tabs-custom .nav-tabs li.active a {
  border-top: 3px solid #023E73; font-weight: 700; color: #0F2F59; }
.nav-tabs-custom .nav-tabs li a { font-size: 13px; font-weight: 600; color: #495057; }

.card-indicador {
  background: #fff; border-radius: 8px; padding: 16px 18px 12px;
  border-left: 5px solid #023E73;
  box-shadow: 0 2px 8px rgba(0,0,0,.07); margin-bottom: 14px; }
.card-indicador .card-titulo {
  font-size: 11px; font-weight: 700; color: #6c757d;
  text-transform: uppercase; letter-spacing: .07em; margin-bottom: 4px;
  min-height: 30px; }
.card-indicador .card-valor {
  font-family: 'IBM Plex Mono', monospace; font-size: 28px;
  font-weight: 700; line-height: 1; color: #0F2F59; }
.card-indicador .card-sub  { font-size: 11px; color: #adb5bd; margin-top: 6px; }
.card-indicador .card-legenda {
  font-size: 10px; color: #868e96; margin-top: 8px;
  padding-top: 6px; border-top: 1px solid #f0f2f5; line-height: 1.4; }
.card-indicador.alerta  { border-left-color: #730202; }
.card-indicador.atencao { border-left-color: #BF961B; }
.card-indicador.ok      { border-left-color: #038C33; }
.card-indicador.neutro  { border-left-color: #0F2F59; }

.badge-prioridade {
  display: inline-block; padding: 3px 10px; border-radius: 12px;
  font-size: 11px; font-weight: 700; color: #fff; margin: 2px; }
.p0 { background: #730202; }
.p1 { background: #BF961B; }
.p2 { background: #038C33; }
.p3 { background: #023E73; }

.legenda-box {
  background: #f8f9fa; border-radius: 6px; padding: 10px 14px;
  font-size: 11px; color: #495057; margin-bottom: 12px;
  border-left: 3px solid #023E73; line-height: 1.8; }
.legenda-box strong { color: #0F2F59; }

.info-topo {
  background: #e9f5fb; border-radius: 6px; padding: 10px 16px;
  font-size: 12px; color: #0077b6; font-weight: 600;
  margin-bottom: 16px; border-left: 3px solid #023E73; }

.aviso-metodologia {
  background: #fff3cd; border-left: 4px solid #BF961B;
  border-radius: 6px; padding: 10px 14px;
  font-size: 11px; color: #856404; margin-bottom: 12px; }

.rodape-fonte {
  font-size: 11px; color: #868e96; margin-top: 8px;
  padding-top: 6px; border-top: 1px dashed #dee2e6; }

.box { border-top: 3px solid #023E73 !important; border-radius: 8px; }
.box-header .box-title { font-weight: 700; font-size: 14px; color: #0F2F59; }

.tabela-reg { width: 100%; border-collapse: collapse; font-size: 12px; }
.tabela-reg th {
  background: #0F2F59; color: #fff; padding: 9px 12px;
  text-align: left; font-weight: 600; font-size: 11px;
  text-transform: uppercase; letter-spacing: .04em; }
.tabela-reg td { padding: 8px; background: #f8f9fa; }
.tabela-reg td.deficit-pos { color: #730202; font-weight: 700; }
.tabela-reg td.deficit-neg { color: #038C33; font-weight: 700; }

.sidebar-label {
  color: #6c757d; font-size: 11px; font-weight: 700;
  text-transform: uppercase; letter-spacing: .06em; margin: 0 0 6px; }

.plotly .modebar { display: none !important; }
.selectize-input, .form-control {
  border-radius: 6px !important; border-color: #ced4da !important; font-size: 13px; }

.rodape-painel {
  background: #001d3d;
  color: #adb5bd;
  font-size: 11px;
  font-family: 'IBM Plex Sans', sans-serif;
  padding: 10px 24px;
  margin-top: 24px;
  border-top: 3px solid #023E73;
  display: flex;
  justify-content: space-between;
  align-items: center;
  flex-wrap: wrap;
  gap: 6px;
}
.rodape-painel .rodape-esq { line-height: 1.6; }
.rodape-painel .rodape-dir {
  text-align: right;
  line-height: 1.6;
}
.rodape-painel strong { color: #fff; }
.rodape-painel a { color: #023E73; text-decoration: none; }
.rodape-painel .rodape-tag {
  display: inline-block;
  background: rgba(0,180,216,0.15);
  border: 1px solid #023E73;
  color: #023E73;
  border-radius: 10px;
  padding: 1px 8px;
  font-size: 10px;
  font-weight: 700;
  letter-spacing: .04em;
  margin-left: 4px;
}

"

# =============================================================================
# FUNÇÕES DE LEITURA
# =============================================================================
# =============================================================================
# FUNÇÕES DE LEITURA
# =============================================================================
ler_fila <- function() {
  arq <- file.path(CAMINHO, "lista_espera.xlsx")
  if (!file.exists(arq)) { warning(paste("Arquivo não encontrado:", arq)); return(NULL) }
  
  df <- read_excel(arq)
  
  df <- df %>%
    rename(
      unidade_solicitante = `Nome Unidade Solicitante`,
      grupo_procedimento   = `Grupo Procedimento`,
      procedimento         = `Procedimento`,
      codigo_unificado     = `Código Unificado`,
      risco                = `Risco`,
      data_solicitacao     = `Data da Solicitação`,
      posicao_lista        = `Posição (Lista)`,
      codigo_solicitacao   = `Código Solicitação`,
      cns_usuario          = `CNS Usuário`,
      central_reguladora   = `Central Reguladora`,
      cid                  = `CID`
    ) %>%
    mutate(
      data_solicitacao = as.Date(data_solicitacao),
      mes_ano = format(data_solicitacao, "%Y-%m"),
      ano = year(data_solicitacao),
      mes = month(data_solicitacao),
      status = "PENDENTE"
    )
  
  df
}

ler_agendados <- function() {
  arq <- file.path(CAMINHO, "agendados.xlsx")
  if (!file.exists(arq)) { warning(paste("Arquivo não encontrado:", arq)); return(NULL) }
  
  df <- read_excel(arq)
  
  df <- df %>%
    rename(
      unidade_solicitante = `Unidade Solicitante`,
      unidade_executante   = `Unidade Executante`,
      codigo_procedimento  = `Código Procedimento`,
      descricao_proced     = `Descrição (Procedimento)`,
      codigo_unificado     = `Código Unificado`,
      risco                = `Risco`,
      codigo_solicitacao   = `Código Solicitação`,
      cns_usuario          = `CNS usuário`,
      data_solicitacao     = `Data da Solicitação`,
      tempo_espera_dias    = `Tempo de Espera (Dias)`,
      data_agendamento     = `Data do Atendimento`,
      cid                  = `CID`
    ) %>%
    mutate(
      data_solicitacao = as.Date(data_solicitacao),
      data_agendamento = as.Date(data_agendamento),
      mes_ano_solic = format(data_solicitacao, "%Y-%m"),
      mes_ano_atend = format(data_agendamento, "%Y-%m"),
      ano_solic = year(data_solicitacao),
      ano_atend = year(data_agendamento),
      risco = case_when(
        risco %in% c("P0", "Prioridade 0", "0") ~ "Prioridade 0",
        risco %in% c("P1", "Prioridade 1", "1") ~ "Prioridade 1",
        risco %in% c("P2", "Prioridade 2", "2") ~ "Prioridade 2",
        risco %in% c("P3", "Prioridade 3", "3") ~ "Prioridade 3",
        TRUE ~ NA_character_
      ),
      status = "AGENDADO"
    )
  
  df
}

carregar_dados <- function() {
  fila  <- ler_fila()
  agend <- ler_agendados()
  list(fila = fila, agendados = agend)
}

# =============================================================================
# FUNÇÕES DE CÁLCULO – TEORIA DAS FILAS
# DÉFICIT = ELEGÍVEIS (pendentes + agendados p/ mês) – Autorizado (agendados saídos p/ mês)
# =============================================================================
calcular_serie_mensal <- function(fila, agend, ano_sel = "Todos", periodo_min = "2022-01") {
  
  # ------------------------------------------------------------------
  # Gerar série a partir dos dados brutos (garante todos os meses)
  # ------------------------------------------------------------------
  if (!is.null(ano_sel) && ano_sel != "Todos") {
    fila_f  <- fila  %>% filter(ano == as.integer(ano_sel))
    agend_f <- agend %>% filter(ano_solic == as.integer(ano_sel))
  } else {
    fila_f  <- fila
    agend_f <- agend
  }
  
  # Pendentes por mês de solicitação (lista de espera)
  pend <- fila_f %>%
    filter(!is.na(mes_ano)) %>%
    count(mes_ano, name = "pendentes")
  
  # Agendados por mês de solicitação (saíram da fila)
  agnd <- agend_f %>%
    filter(!is.na(mes_ano_solic)) %>%
    count(mes_ano_solic, name = "agendados") %>%
    rename(mes_ano = mes_ano_solic)
  
  # Autorizado = vagas consumidas por mês de ATENDIMENTO
  # Sempre usa todos os agendados (não filtra por ano de solicitação)
  ofrt <- agend %>%
    filter(!is.na(mes_ano_atend)) %>%
    count(mes_ano_atend, name = "Autorizado") %>%
    rename(mes_ano = mes_ano_atend)
  
  # Criar grade completa de meses para não perder nenhum
  todos_meses <- sort(unique(c(pend$mes_ano, agnd$mes_ano, ofrt$mes_ano)))
  grade <- data.frame(mes_ano = todos_meses, stringsAsFactors = FALSE)
  
  serie <- grade %>%
    left_join(pend, by = "mes_ano") %>%
    left_join(agnd, by = "mes_ano") %>%
    left_join(ofrt, by = "mes_ano") %>%
    mutate(
      pendentes = replace_na(pendentes, 0L),
      agendados = replace_na(agendados, 0L),
      Autorizado    = replace_na(Autorizado, 0L),
      elegiveis = pendentes + agendados,
      deficit   = elegiveis - Autorizado
    ) %>%
    filter(mes_ano >= periodo_min) %>%
    filter(mes_ano <= format(Sys.Date(), "%Y-%m")) %>%
    arrange(mes_ano)
  
  serie
}

calcular_kpis <- function(fila, agend) {
  pendentes_total  <- nrow(fila)
  agendados_total  <- nrow(agend)
  elegiveis_total  <- pendentes_total + agendados_total
  Autorizado_total     <- agendados_total   # simplificação para KPI global
  deficit_total    <- pendentes_total   # déficit atual = quem ainda está na fila
  tempo_medio      <- round(mean(agend$tempo_espera_dias, na.rm = TRUE), 1)
  list(
    pendentes  = pendentes_total,
    agendados  = agendados_total,
    elegiveis  = elegiveis_total,
    Autorizado     = Autorizado_total,
    deficit    = deficit_total,
    tempo_medio = tempo_medio
  )
}

# =============================================================================
# FUNÇÕES DE GRÁFICO
# =============================================================================
plotar_serie_tendencia <- function(serie) {
  if (nrow(serie) < 3) return(plotly_empty())
  serie <- serie %>% mutate(idx = row_number())
  
  # Regressão linear
  mod_e <- lm(elegiveis ~ idx, data = serie)
  mod_o <- lm(Autorizado    ~ idx, data = serie)
  mod_d <- lm(deficit   ~ idx, data = serie)
  serie <- serie %>% mutate(
    tend_e = predict(mod_e),
    tend_o = predict(mod_o),
    tend_d = predict(mod_d)
  )
  
  # Labels a cada 3 meses
  ticks_vis <- ifelse(seq_along(serie$mes_ano) %% 3 == 1, serie$mes_ano, "")
  
  plot_ly(serie, x = ~mes_ano) %>%
    # Área suave de fundo no déficit
    add_trace(y = ~pmax(deficit, 0), type = "bar", name = "Déficit positivo",
              marker = list(color = "rgba(231,76,60,0.15)"), showlegend = FALSE) %>%
    # Séries reais
    add_lines(y = ~elegiveis, name = "Elegíveis",
              line = list(color = COR_PRETO, width = 2.5),
              marker = list(size = 5)) %>%
    add_lines(y = ~Autorizado, name = "Autorizado",
              line = list(color = COR_CIANO, width = 2.5),
              marker = list(size = 5)) %>%
    add_lines(y = ~deficit, name = "Déficit",
              line = list(color = COR_VERMELHO, width = 2.5),
              marker = list(size = 5)) %>%
    # Tendências
    add_lines(y = ~tend_e, name = "Tend. Elegíveis",
              line = list(color = COR_PRETO, width = 1.5, dash = "dash"),
              opacity = 0.7) %>%
    add_lines(y = ~tend_o, name = "Tend. Autorizado",
              line = list(color = COR_CIANO, width = 1.5, dash = "dash"),
              opacity = 0.7) %>%
    add_lines(y = ~tend_d, name = "Tend. Déficit",
              line = list(color = COR_VERMELHO, width = 1.5, dash = "dash"),
              opacity = 0.7) %>%
    # Linha zero
    add_lines(y = rep(0, nrow(serie)), name = "Zero",
              line = list(color = "#adb5bd", width = 1, dash = "dot"),
              showlegend = FALSE) %>%
    layout(
      xaxis = list(title = "Mês/Ano", ticktext = ticks_vis,
                   tickvals = serie$mes_ano, tickangle = -45,
                   tickfont = list(family = "IBM Plex Sans", size = 10)),
      yaxis = list(title = "Nº de Solicitações",
                   tickfont = list(family = "IBM Plex Sans", size = 11)),
      legend = list(orientation = "h", y = -0.28, x = 0,
                    font = list(family = "IBM Plex Sans", size = 11)),
      margin = list(l = 60, r = 20, t = 20, b = 100),
      paper_bgcolor = "#fff", plot_bgcolor = "#fff",
      font = list(family = "IBM Plex Sans"),
      barmode = "overlay"
    ) %>% config(displayModeBar = FALSE)
}

plotar_controle <- function(serie, variavel = "deficit") {
  if (nrow(serie) < 5) return(plotly_empty())
  serie <- serie %>% mutate(idx = row_number())
  y <- serie[[variavel]]
  media <- mean(y, na.rm = TRUE)
  dp    <- sd(y, na.rm = TRUE)
  lcs   <- media + 2 * dp
  lci   <- media - 2 * dp
  fora  <- y > lcs | y < lci
  cores_pts <- ifelse(fora, COR_VERMELHO, COR_PRETO)
  ticks_vis <- ifelse(seq_along(serie$mes_ano) %% 3 == 1, serie$mes_ano, "")
  
  nome_var <- switch(variavel, deficit = "Déficit", elegiveis = "Elegíveis",
                     Autorizado = "Autorizado", variavel)
  plot_ly(serie, x = ~mes_ano) %>%
    add_trace(
      x = c(serie$mes_ano, rev(serie$mes_ano)),
      y = c(rep(lcs, nrow(serie)), rep(lci, nrow(serie))),
      type = "scatter", mode = "lines", fill = "toself",
      fillcolor = "rgba(0,180,216,0.10)",
      line = list(color = "rgba(0,0,0,0)"),
      name = paste0("Faixa ±2DP (", round(lci,0)," a ", round(lcs,0),")"),
      showlegend = TRUE) %>%
    add_lines(y = rep(lcs, nrow(serie)), name = paste0("LCS=", round(lcs,0)),
              line = list(color = COR_CIANO, width = 1.2, dash = "dash")) %>%
    add_lines(y = rep(lci, nrow(serie)), name = paste0("LCI=", round(lci,0)),
              line = list(color = COR_CIANO, width = 1.2, dash = "dash")) %>%
    add_lines(y = rep(media, nrow(serie)), name = paste0("Média=", round(media,1)),
              line = list(color = COR_PRETO, width = 1.8, dash = "dot")) %>%
    add_lines(y = y, name = nome_var,
              line = list(color = COR_PRETO, width = 2.5),
              marker = list(size = 7, color = cores_pts)) %>%
    add_markers(data = serie[fora, ], y = serie[[variavel]][fora],
                name = paste0("Fora de controle (n=", sum(fora), ")"),
                marker = list(size = 13, color = COR_VERMELHO,
                              symbol = "circle-open",
                              line = list(width = 2.5, color = COR_VERMELHO))) %>%
    layout(
      xaxis = list(title = "Mês/Ano", ticktext = ticks_vis,
                   tickvals = serie$mes_ano, tickangle = -45,
                   tickfont = list(family = "IBM Plex Sans", size = 10)),
      yaxis = list(title = nome_var,
                   tickfont = list(family = "IBM Plex Sans", size = 11)),
      legend = list(orientation = "h", y = -0.28, x = 0,
                    font = list(family = "IBM Plex Sans", size = 11)),
      margin = list(l = 60, r = 20, t = 20, b = 100),
      paper_bgcolor = "#fff", plot_bgcolor = "#fff",
      font = list(family = "IBM Plex Sans")
    ) %>% config(displayModeBar = FALSE)
}

plotar_barras_ano <- function(serie) {
  if (nrow(serie) == 0) return(plotly_empty())
  df <- serie %>%
    mutate(ano = substr(mes_ano, 1, 4)) %>%
    group_by(ano) %>%
    summarise(elegiveis = sum(elegiveis), Autorizado = sum(Autorizado),
              deficit = sum(deficit), .groups = "drop")
  
  plot_ly(df, x = ~ano) %>%
    add_bars(y = ~elegiveis, name = "Elegíveis",
             marker = list(color = COR_PRETO, opacity = 0.85)) %>%
    add_bars(y = ~Autorizado, name = "Autorizado",
             marker = list(color = COR_CIANO, opacity = 0.85)) %>%
    add_trace(y = ~deficit, type = "scatter", mode = "lines+markers",
              name = "Déficit", line = list(color = COR_VERMELHO, width = 2.5),
              marker = list(size = 8, color = COR_VERMELHO)) %>%
    layout(
      barmode = "group",
      xaxis = list(title = "Ano", tickfont = list(family = "IBM Plex Sans", size = 12)),
      yaxis = list(title = "Nº de Solicitações",
                   tickfont = list(family = "IBM Plex Sans", size = 11)),
      legend = list(orientation = "h", y = -0.2, x = 0,
                    font = list(family = "IBM Plex Sans", size = 12)),
      margin = list(l = 60, r = 20, t = 10, b = 70),
      paper_bgcolor = "#fff", plot_bgcolor = "#fff",
      font = list(family = "IBM Plex Sans")
    ) %>% config(displayModeBar = FALSE)
}

plotar_pizza_prioridade <- function(fila) {
  if (nrow(fila) == 0 || !"risco" %in% names(fila)) return(plotly_empty())
  
  df <- fila %>%
    mutate(
      risco = as.character(risco),
      risco = case_when(
        risco %in% c("P0", "Prioridade 0", "0") ~ "Prioridade 0",
        risco %in% c("P1", "Prioridade 1", "1") ~ "Prioridade 1",
        risco %in% c("P2", "Prioridade 2", "2") ~ "Prioridade 2",
        risco %in% c("P3", "Prioridade 3", "3") ~ "Prioridade 3",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(risco)) %>%
    count(risco, name = "n") %>%
    mutate(risco = factor(risco, levels = c("Prioridade 0", "Prioridade 1", "Prioridade 2", "Prioridade 3"))) %>%
    arrange(risco) %>%
    mutate(risco = as.character(risco))
  
  df$cor <- cores_prioridade[df$risco]
  df$cor[is.na(df$cor)] <- "#adb5bd"
  
  nomes_display <- c(
    "Prioridade 0" = "P0 - Vermelho",
    "Prioridade 1" = "P1 - Amarelo",
    "Prioridade 2" = "P2 - Verde",
    "Prioridade 3" = "P3 - Azul"
  )
  df$label_display <- nomes_display[df$risco]
  df$label_display[is.na(df$label_display)] <- df$risco[is.na(df$label_display)]
  
  pull_vals <- ifelse(df$risco == "Prioridade 0", 0.07, 0)
  
  plot_ly(df, labels = ~label_display, values = ~n, type = "pie",
          marker = list(colors = df$cor, line = list(color = "#fff", width = 3)),
          texttemplate = "<b>%{label}</b><br>%{value} (%{percent})",
          textfont = list(size = 12), textposition = "outside",
          pull = pull_vals) %>%
    layout(
      showlegend = TRUE,
      legend = list(orientation = "h", y = -0.18, x = 0.1,
                    font = list(family = "IBM Plex Sans", size = 12)),
      margin = list(l = 60, r = 60, t = 10, b = 60),
      paper_bgcolor = "#fff",
      font = list(family = "IBM Plex Sans")
    ) %>% config(displayModeBar = FALSE)
}

plotar_tempo_espera <- function(agend) {
  if (nrow(agend) == 0) return(plotly_empty())
  
  resumo <- agend %>%
    mutate(
      risco = as.character(risco),
      risco = case_when(
        risco %in% c("P0", "Prioridade 0", "0") ~ "Prioridade 0",
        risco %in% c("P1", "Prioridade 1", "1") ~ "Prioridade 1",
        risco %in% c("P2", "Prioridade 2", "2") ~ "Prioridade 2",
        risco %in% c("P3", "Prioridade 3", "3") ~ "Prioridade 3",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(risco)) %>%
    group_by(risco) %>%
    summarise(
      media = round(mean(tempo_espera_dias, na.rm = TRUE), 0),
      mediana = round(median(tempo_espera_dias, na.rm = TRUE), 0),
      n = n(),
      .groups = "drop"
    ) %>%
    mutate(risco = factor(risco, levels = c("Prioridade 0", "Prioridade 1", "Prioridade 2", "Prioridade 3"))) %>%
    arrange(risco) %>%
    mutate(risco = as.character(risco))
  
  resumo$cor <- cores_prioridade[resumo$risco]
  resumo$cor[is.na(resumo$cor)] <- "#adb5bd"
  
  nomes_display <- c(
    "Prioridade 0" = "P0 - Vermelho",
    "Prioridade 1" = "P1 - Amarelo",
    "Prioridade 2" = "P2 - Verde",
    "Prioridade 3" = "P3 - Azul"
  )
  resumo$label_display <- nomes_display[resumo$risco]
  resumo$label_display[is.na(resumo$label_display)] <- resumo$risco[is.na(resumo$label_display)]
  
  plot_ly(resumo, x = ~label_display) %>%
    add_bars(y = ~media, name = "Média (dias)",
             marker = list(color = resumo$cor, opacity = 0.85),
             text = paste0(resumo$media, " d"),
             textposition = "outside",
             textfont = list(size = 12)) %>%
    add_trace(y = ~mediana, type = "scatter", mode = "markers",
              name = "Mediana (dias)",
              marker = list(size = 11, color = COR_PRETO,
                            symbol = "diamond",
                            line = list(width = 2, color = COR_PRETO))) %>%
    layout(
      xaxis = list(title = "Prioridade"),
      yaxis = list(title = "Dias de Espera"),
      legend = list(orientation = "h", y = -0.2, x = 0.2),
      margin = list(l = 60, r = 20, t = 10, b = 70),
      paper_bgcolor = "#fff", plot_bgcolor = "#fff"
    ) %>% config(displayModeBar = FALSE)
}

plotar_tempo_loess <- function(serie, variavel = "deficit") {
  if (nrow(serie) < 6) return(plotly_empty())
  serie <- serie %>% mutate(idx = row_number())
  y <- serie[[variavel]]
  loess_fit <- tryCatch(loess(y ~ serie$idx, span = 0.5), error = function(e) NULL)
  loess_vals <- if (!is.null(loess_fit)) predict(loess_fit) else rep(NA, nrow(serie))
  nome_var <- switch(variavel, deficit = "Déficit", elegiveis = "Elegíveis",
                     Autorizado = "Autorizado", variavel)
  cor_var <- switch(variavel, deficit = COR_VERMELHO, elegiveis = COR_PRETO,
                    Autorizado = COR_CIANO, COR_PRETO)
  ticks_vis <- ifelse(seq_along(serie$mes_ano) %% 3 == 1, serie$mes_ano, "")
  
  plot_ly(serie, x = ~mes_ano) %>%
    add_bars(y = y, name = nome_var,
             marker = list(color = cor_var, opacity = 0.35)) %>%
    add_lines(y = loess_vals, name = "Tendência LOESS",
              line = list(color = cor_var, width = 3.5)) %>%
    layout(
      xaxis = list(title = "Mês/Ano", ticktext = ticks_vis,
                   tickvals = serie$mes_ano, tickangle = -45,
                   tickfont = list(family = "IBM Plex Sans", size = 10)),
      yaxis = list(title = nome_var,
                   tickfont = list(family = "IBM Plex Sans", size = 11)),
      legend = list(orientation = "h", y = -0.25, x = 0,
                    font = list(family = "IBM Plex Sans", size = 12)),
      margin = list(l = 60, r = 20, t = 10, b = 90),
      paper_bgcolor = "#fff", plot_bgcolor = "#fff",
      font = list(family = "IBM Plex Sans")
    ) %>% config(displayModeBar = FALSE)
}

# =============================================================================
# COMPONENTE: CARD DE INDICADOR
# =============================================================================
card_ind <- function(titulo, valor, unidade = "", sub = "", legenda = "", classe = "neutro") {
  tags$div(class = paste("card-indicador", classe),
           tags$div(class = "card-titulo", titulo),
           tags$div(class = "card-valor",
                    format(valor, big.mark = ".", decimal.mark = ",")),
           if (unidade != "") tags$div(class = "card-sub", unidade),
           if (sub != "") tags$div(class = "card-sub", sub),
           if (legenda != "") tags$div(class = "card-legenda", HTML(legenda))
  )
}

# =============================================================================
# COMPONENTE: LEGENDA METODOLÓGICA
# =============================================================================
legenda_metodologia <- function() {
  tags$div(class = "legenda-box",
           tags$strong("Conceitos da Teoria das Filas:"), tags$br(),
           HTML("
    <span class='badge-prioridade p0'>●</span>
    <strong>Elegíveis</strong> = Pendentes (em fila) + Agendados (saíram) &nbsp;|&nbsp;
    <span class='badge-prioridade p2'>●</span>
    <strong>Autorizado</strong> = Vagas consumidas (agendados por mês de atendimento) &nbsp;|&nbsp;
    <span style='color:#730202;font-weight:700;'>▲</span>
    <strong>Déficit</strong> = Elegíveis − Autorizado
    <br><br>
    <strong>Status dos agendados:</strong>
    <em>Realizados</em> = atendidos com baixa na chave &nbsp;|&nbsp;
    <em>Faltosos</em> = paciente não compareceu &nbsp;|&nbsp;
    <em>Sem chave</em> = atendimento não confirmado &nbsp;|&nbsp;
    <em>Autor./Cancelados</em> = autorizado mas não atendido/cancelado pelo autorizador
    ")
  )
}


# =============================================================================
# RODAPÉ INSTITUCIONAL 
# =============================================================================
rodape_painel <- function(data_extracao = "Junho de 2026") {
  tags$div(class = "rodape-painel",
           tags$div(class = "rodape-esq",
                    HTML(paste0(
                      "<strong>Sala de Situação em Saúde – Região de Saúde Norte | SES-DF</strong><br>",
                      "Painel de Monitoramento da Fila de Regulação &nbsp;",
                      "<span class='rodape-tag'>Endocrinologia Geral</span>",
                      "<span class='rodape-tag'>Região Norte</span><br>",
                      "Fontes: <strong>Mapa Social do DF</strong> (pendentes) | ",
                      "<strong>SISREG</strong> (agendamentos) &nbsp;|&nbsp; ",
                      "Extração: <strong>", data_extracao, "</strong>"
                    ))
           ),
           tags$div(class = "rodape-dir",
                    HTML(paste0(
                      "Atualizado em: <strong>", format(Sys.Date(), "%d/%m/%Y"), "</strong><br>",
                      "Desenvolvido por: <strong>Kamilla Araújo Leite-Sanitarista -Residência Multiprofissional de Vigilância em Saúde UNB/HUB-</strong><br>",
                      "<span style='color:#6c757d;font-size:10px;'>",
                      "Dados: <strong>Mapa Social/DF</strong>. ",
                      "Sujeito a revisão.</span>"
                    ))
           )
  )
}

# =============================================================================
# UI
# =============================================================================
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = HTML("<span style='font-size:11px;line-height:1.3'>
      SALA DE SITUAÇÃO<br>REGULAÇÃO – NORTE<br>
      <span style='font-weight:400;font-size:10px;opacity:.8'>Endocrinologia Geral</span>
    </span>"),
    titleWidth = 260
  ),
  dashboardSidebar(
    width = 260,
    sidebarMenu(id = "menu",
                menuItem("Visão Geral",       tabName = "aba_geral",  icon = icon("chart-pie")),
                menuItem("Série Temporal",    tabName = "aba_serie",  icon = icon("chart-line")),
                menuItem("Tend. & Controle",  tabName = "aba_tend",   icon = icon("chart-area")),
                menuItem("Tempo de Espera",   tabName = "aba_tempo",  icon = icon("clock")),
                menuItem("CID na Fila",       tabName = "aba_cid",    icon = icon("notes-medical")),
                menuItem("Tabela de Dados",   tabName = "aba_tabela", icon = icon("table"))
    ),
    hr(style = "border-color: #2c3e50; margin: 8px 0;"),
    tags$div(style = "padding: 0 14px 10px 14px;",
             tags$p(class = "sidebar-label", "Filtros"),
             selectInput("filtro_ano", "Ano de referência",
                         choices = c("Todos","2022","2023","2024","2025","2026"),
                         selected = "Todos", width = "100%"),
             selectInput("filtro_periodo_min", "Início da série (mês/ano)",
                         choices = c("Jan/2022" = "2022-01",
                                     "Fev/2022" = "2022-02",
                                     "Mar/2022" = "2022-03",
                                     "Abr/2022" = "2022-04",
                                     "Mai/2022" = "2022-05",
                                     "Jun/2022" = "2022-06",
                                     "Jul/2022" = "2022-07",
                                     "Ago/2022" = "2022-08",
                                     "Set/2022" = "2022-09",
                                     "Out/2022" = "2022-10",
                                     "Nov/2022" = "2022-11",
                                     "Dez/2022" = "2022-12",
                                     "Jan/2023" = "2023-01",
                                     "Fev/2023" = "2023-02",
                                     "Mar/2023" = "2023-03",
                                     "Abr/2023" = "2023-04",
                                     "Mai/2023" = "2023-05",
                                     "Jun/2023" = "2023-06",
                                     "Jul/2023" = "2023-07",
                                     "Ago/2023" = "2023-08",
                                     "Set/2023" = "2023-09",
                                     "Out/2023" = "2023-10",
                                     "Nov/2023" = "2023-11",
                                     "Dez/2023" = "2023-12",
                                     "Jan/2024" = "2024-01",
                                     "Fev/2024" = "2024-02",
                                     "Mar/2024" = "2024-03",
                                     "Abr/2024" = "2024-04",
                                     "Mai/2024" = "2024-05",
                                     "Jun/2024" = "2024-06",
                                     "Jul/2024" = "2024-07",
                                     "Ago/2024" = "2024-08",
                                     "Set/2024" = "2024-09",
                                     "Out/2024" = "2024-10",
                                     "Nov/2024" = "2024-11",
                                     "Dez/2024" = "2024-12",
                                     "Jan/2025" = "2025-01",
                                     "Fev/2025" = "2025-02",
                                     "Mar/2025" = "2025-03",
                                     "Abr/2025" = "2025-04",
                                     "Mai/2025" = "2025-05",
                                     "Jun/2025" = "2025-06",
                                     "Jul/2025" = "2025-07",
                                     "Ago/2025" = "2025-08",
                                     "Set/2025" = "2025-09",
                                     "Out/2025" = "2025-10",
                                     "Nov/2025" = "2025-11",
                                     "Dez/2025" = "2025-12",
                                     "Jan/2026" = "2026-01",
                                     "Fev/2026" = "2026-02",
                                     "Mar/2026" = "2026-03",
                                     "Abr/2026" = "2026-04",
                                     "Mai/2026" = "2026-05",
                                     "Jun/2026" = "2026-06"),
                         selected = "2022-01", width = "100%"),
             selectInput("filtro_variavel", "Variável (Tend./Controle)",
                         choices = c("Déficit"    = "deficit",
                                     "Elegíveis"  = "elegiveis",
                                     "Autorizado"     = "Autorizado"),
                         selected = "deficit", width = "100%"),
             hr(style = "border-color: #2c3e50; margin: 8px 0;"),
             actionButton("btn_reload", "Recarregar Dados",
                          icon = icon("sync"),
                          style = "width:100%;background:#0077b6;color:#fff;border:none;
                            border-radius:6px;padding:7px;font-size:12px;"),
             tags$div(class = "legenda-box", style = "margin-top:10px;font-size:10px;",
                      HTML("<strong>Classificação por Prioridade:</strong><br>
          <span class='badge-prioridade p0'>P0</span>
          <span style='color:#730202;font-weight:700;'>Vermelho</span> – Urgente<br>
          <span class='badge-prioridade p1'>P1</span>
          <span style='color:#BF961B;font-weight:700;'>Amarelo</span> – Prioritário<br>
          <span class='badge-prioridade p2'>P2</span>
          <span style='color:#038C33;font-weight:700;'>Verde</span> – Eletivo<br>
          <span class='badge-prioridade p3'>P3</span>
          <span style='color:#023E73;font-weight:700;'>Azul</span> – Agendado")
             )
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML(css_custom))),
    tabItems(
      
      # ---- ABA 1: VISÃO GERAL ------------------------------------------------
      tabItem(tabName = "aba_geral",
              uiOutput("topo_geral"),
              legenda_metodologia(),
              fluidRow(
                column(2, uiOutput("card_pendentes")),
                column(2, uiOutput("card_agendados")),
                column(2, uiOutput("card_elegiveis")),
                column(2, uiOutput("card_Autorizado")),
                column(2, uiOutput("card_deficit")),
                column(2, uiOutput("card_tempo"))
              ),
              fluidRow(
                column(7,
                       box(width = 12, title = "Série Mensal – Elegíveis × Autorizado × Déficit (2024–2026)",
                           status = "primary",
                           plotlyOutput("g_serie_geral", height = "320px"),
                           tags$p(class = "rodape-fonte",
                                  "Linha tracejada = tendência linear. Déficit = Elegíveis − Autorizado de vagas. Fonte: Mapa Social/DF."))
                ),
                column(5,
                       box(width = 12, title = "Fila Atual – Distribuição por Prioridade",
                           status = "primary",
                           plotlyOutput("g_risco_geral", height = "320px"),
                           tags$p(class = "rodape-fonte",
                                  paste0("Total de pendentes: ", tags$strong("1.049"), " solicitações. Fonte: Mapa Social/DF.")))
                )
              ),
              fluidRow(
                column(12,
                       box(width = 12, title = "Acumulado Anual – Elegíveis × Autorizado × Déficit",
                           status = "primary",
                           plotlyOutput("g_anual", height = "260px"),
                           tags$p(class = "rodape-fonte",
                                  "Elegíveis = total de solicitações por ano de entrada. Autorizado = vagas atendidas por ano. Fonte: MAPA SOCIAL/DF."))
                )
              )
      ),
      
      # ---- ABA 2: SÉRIE TEMPORAL ---------------------------------------------
      tabItem(tabName = "aba_serie",
              legenda_metodologia(),
              tabBox(width = 12, id = "tabs_serie",
                     tabPanel("Demanda × Autorizado × Déficit",
                              box(width = 12,
                                  title = "Série Mensal – Elegíveis, Autorizado e Déficit com Linha de Tendência Linear",
                                  status = "primary",
                                  plotlyOutput("g_serie_completa", height = "420px"),
                                  tags$p(class = "rodape-fonte",
                                         "Elegíveis = pendentes + agendados com data de solicitação no mês. ",
                                         "Autorizado = agendamentos por mês de atendimento. ",
                                         "Linha tracejada = regressão linear OLS. Fonte: Mapa Social/DF.")
                              )
                     ),
                     tabPanel("Acumulado por Ano",
                              box(width = 12, title = "Comparativo Anual – Elegíveis × Autorizado × Déficit",
                                  status = "primary",
                                  plotlyOutput("g_comparativo_ano", height = "420px"),
                                  tags$p(class = "rodape-fonte",
                                         "Agregação anual das séries mensais. Fonte: Mapa Social/DF.")
                              )
                     )
              )
      ),
      
      # ---- ABA 3: TENDÊNCIA & CONTROLE --------------------------------------
      tabItem(tabName = "aba_tend",
              tags$div(class = "aviso-metodologia",
                       tags$strong("Sobre os gráficos de tendência: "),
                       "A regressão linear mostra a direção geral da série. ",
                       "A suavização LOESS captura padrões locais sem assumir linearidade. ",
                       "O diagrama de controle (Shewhart) sinaliza meses estatisticamente fora do padrão (± 2 desvios-padrão). ",
                       "Selecione a variável de interesse no painel lateral."
              ),
              tabBox(width = 12, id = "tabs_tend",
                     tabPanel("Regressão Linear",
                              box(width = 12,
                                  title = "Série com Tendência Linear – Todas as Variáveis",
                                  status = "primary",
                                  plotlyOutput("g_tend_linear", height = "400px"),
                                  tags$p(class = "rodape-fonte",
                                         "Linha tracejada = tendência linear calculada por regressão OLS (mínimos quadrados ordinários). Fonte: Mapa Social/DF.")
                              )
                     ),
                     tabPanel("LOESS (Suavização Local)",
                              box(width = 12,
                                  title = "Tendência LOESS – Suavização Local da Série Selecionada",
                                  status = "primary",
                                  plotlyOutput("g_tend_loess", height = "400px"),
                                  tags$p(class = "rodape-fonte",
                                         "LOESS (Locally Estimated Scatterplot Smoothing): curva ponderada localmente, mais sensível a variações sazonais. ",
                                         "Barras = valores mensais reais. Linha = tendência suavizada. Fonte: Mapa Social/DF.")
                              )
                     ),
                     tabPanel("Diagrama de Controle",
                              box(width = 12,
                                  title = "Diagrama de Controle (Shewhart) – Detecção de Meses Fora do Padrão",
                                  status = "primary",
                                  plotlyOutput("g_controle", height = "400px"),
                                  tags$p(class = "rodape-fonte",
                                         HTML("Faixa azul = zona de controle (média ± 2 DP). ",
                                              "<span style='color:#730202;font-weight:700;'>●</span> Pontos fora da faixa = meses que merecem atenção. ",
                                              "Linha pontilhada = média do período. Fonte: Mapa Social/DF."))
                              )
                     )
              )
      ),
      
      # ---- ABA 4: TEMPO DE ESPERA -------------------------------------------
      tabItem(tabName = "aba_tempo",
              fluidRow(
                column(12,
                       tags$div(class = "aviso-metodologia",
                                tags$strong("Nota: "),
                                "O tempo de espera é calculado com base nos agendados (data de solicitação → data de atendimento). ",
                                " Mapa Social-MPDFT ",
                                "Solicitações analisadas referem-se ao período de jan/2022 a jun/2026."
                       )
                )
              ),
              fluidRow(
                column(6,
                       box(width = 12, title = "Tempo de Espera por Prioridade – Média e Mediana",
                           status = "primary",
                           plotlyOutput("g_tempo_prioridade", height = "350px"),
                           tags$p(class = "rodape-fonte",
                                  "Barras = média em dias. ◆ = mediana. Fonte: Mapa Social/DF")
                       )
                ),
                column(6,
                       box(width = 12, title = "Distribuição por Prioridade – Agendados (2022–2026)",
                           status = "primary",
                           plotlyOutput("g_risco_agend", height = "350px"),
                           tags$p(class = "rodape-fonte",
                                  "Base: 4.027 agendamentos. Fonte: MAPA SOCIAL/DF.")
                       )
                )
              ),
              fluidRow(
                column(12,
                       box(width = 12,
                           title = "Tabela de Resumo – Tempo de Espera por Prioridade",
                           status = "primary",
                           uiOutput("tabela_resumo_tempo")
                       )
                )
              )
      ),
      
      # ---- ABA 5: CID NA FILA -----------------------------------------------
      tabItem(tabName = "aba_cid",
              fluidRow(column(12,
                              box(width = 12, title = "Top 15 CIDs – Fila de Espera Atual (Pendentes)",
                                  status = "primary",
                                  plotlyOutput("g_cid", height = "500px"),
                                  tags$p(class = "rodape-fonte",
                                         "CIDs dos 1.049 pacientes pendentes em fila. Fonte: Mapa Social/DF.")
                              )
              ))
      ),
      
      # ---- ABA 6: TABELA DE DADOS -------------------------------------------
      tabItem(tabName = "aba_tabela",
              tabBox(width = 12, id = "tabs_tabela",
                     tabPanel("Série Mensal (Déficit)",
                              box(width = 12, title = "Série Mensal – Elegíveis, Autorizado e Déficit",
                                  status = "primary",
                                  DTOutput("tabela_serie"))
                     ),
                     tabPanel("Lista de Espera",
                              box(width = 12, title = "Pendentes em Fila – Lista de Espera",
                                  status = "primary",
                                  DTOutput("tabela_fila"))
                     ),
                     tabPanel("Agendados",
                              box(width = 12, title = "Agendamentos (2022–2026)",
                                  status = "primary",
                                  DTOutput("tabela_agend"))
                     )
              )
      )
    )
  )
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {
  
  # --- Dados reativos --------------------------------------------------------
  dados_rv <- reactiveVal(NULL)
  observeEvent(TRUE, { dados_rv(carregar_dados()) }, once = TRUE)
  observeEvent(input$btn_reload, {
    dados_rv(carregar_dados())
    showNotification("Dados recarregados com sucesso!", type = "message", duration = 3)
  })
  
  fila_r <- reactive({
    req(dados_rv()); d <- dados_rv()$fila; req(d); d
  })
  agend_r <- reactive({
    req(dados_rv()); d <- dados_rv()$agendados; req(d); d
  })
  serie_r <- reactive({
    req(fila_r(), agend_r())
    calcular_serie_mensal(fila_r(), agend_r(),
                          ano_sel = input$filtro_ano,
                          periodo_min = input$filtro_periodo_min)
  })
  kpis_r <- reactive({
    req(fila_r(), agend_r())
    calcular_kpis(fila_r(), agend_r())
  })
  
  # --- Topo informativo -------------------------------------------------------
  output$topo_geral <- renderUI({
    k <- kpis_r()
    tags$div(class = "info-topo",
             tags$strong(paste0("Fila de Regulação – Consulta em Endocrinologia Geral | ",
                                "Região de Saúde Norte | Atualizado em: ",
                                format(Sys.Date(), "%d/%m/%Y"))),
             tags$br(),
             paste0("Pendentes em fila: ", k$pendentes, " | ",
                    "Total agendados (histórico): ", k$agendados, " | ",
                    "Tempo médio de espera: ", k$tempo_medio, " dias")
    )
  })
  
  # --- Cards de KPI ----------------------------------------------------------
  output$card_pendentes <- renderUI({
    card_ind("Pendentes em Fila", kpis_r()$pendentes, "solicitações ativas",
             legenda = "Elegíveis ainda aguardando na fila (Mapa Social/DF)", classe = "atencao")
  })
  output$card_agendados <- renderUI({
    card_ind("Já Agendados", kpis_r()$agendados, "histórico total",
             legenda = "Saíram da fila: realizados + faltosos + sem chave + autor./canc.", classe = "ok")
  })
  output$card_elegiveis <- renderUI({
    card_ind("Elegíveis (Total)", kpis_r()$elegiveis, "pendentes + agendados",
             legenda = "Total de solicitações que passaram pela fila no período", classe = "neutro")
  })
  output$card_Autorizado <- renderUI({
    card_ind("Autorizado de Vagas", kpis_r()$Autorizado, "vagas consumidas",
             legenda = "Agendamentos realizados = consumo real de vagas", classe = "ok")
  })
  output$card_deficit <- renderUI({
    k <- kpis_r()
    cls <- if (k$deficit > 0) "alerta" else "ok"
    card_ind("Déficit Atual", k$deficit, "elegíveis − Autorizado",
             legenda = "Déficit atual = pacientes pendentes ainda aguardando vaga", classe = cls)
  })
  output$card_tempo <- renderUI({
    k <- kpis_r()
    cls <- if (k$tempo_medio > 180) "alerta" else if (k$tempo_medio > 90) "atencao" else "ok"
    card_ind("Tempo Médio Espera", k$tempo_medio, "dias",
             legenda = "Calculado sobre os 4.027 agendamentos históricos (Mapa Social/DF)", classe = cls)
  })
  
  # --- Gráficos Visão Geral --------------------------------------------------
  output$g_serie_geral     <- renderPlotly({ plotar_serie_tendencia(serie_r()) })
  output$g_risco_geral     <- renderPlotly({ plotar_pizza_prioridade(fila_r()) })
  output$g_anual           <- renderPlotly({ plotar_barras_ano(serie_r()) })
  
  # --- Série Temporal --------------------------------------------------------
  output$g_serie_completa  <- renderPlotly({ plotar_serie_tendencia(serie_r()) })
  output$g_comparativo_ano <- renderPlotly({ plotar_barras_ano(serie_r()) })
  
  # --- Tendência & Controle --------------------------------------------------
  output$g_tend_linear <- renderPlotly({ plotar_serie_tendencia(serie_r()) })
  output$g_tend_loess  <- renderPlotly({
    plotar_tempo_loess(serie_r(), variavel = input$filtro_variavel)
  })
  output$g_controle    <- renderPlotly({
    plotar_controle(serie_r(), variavel = input$filtro_variavel)
  })
  
  # --- Tempo de Espera -------------------------------------------------------
  output$g_tempo_prioridade <- renderPlotly({ plotar_tempo_espera(agend_r()) })
  output$g_risco_agend <- renderPlotly({
    plotar_pizza_prioridade(agend_r())
  })
  output$tabela_resumo_tempo <- renderUI({
    resumo <- agend_r() %>%
      mutate(
        risco = as.character(risco),
        risco = case_when(
          risco %in% c("P0", "Prioridade 0", "0") ~ "Prioridade 0",
          risco %in% c("P1", "Prioridade 1", "1") ~ "Prioridade 1",
          risco %in% c("P2", "Prioridade 2", "2") ~ "Prioridade 2",
          risco %in% c("P3", "Prioridade 3", "3") ~ "Prioridade 3",
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(risco)) %>%
      mutate(risco = factor(risco, levels = c("Prioridade 0","Prioridade 1","Prioridade 2","Prioridade 3"))) %>%
      arrange(risco) %>%
      mutate(risco = as.character(risco)) %>%
      arrange(risco) %>%
      mutate(risco = as.character(risco)) %>%
      group_by(risco) %>%
      summarise(n = n(),
                media  = round(mean(tempo_espera_dias, na.rm = TRUE), 1),
                mediana = round(median(tempo_espera_dias, na.rm = TRUE), 1),
                min    = round(min(tempo_espera_dias, na.rm = TRUE), 0),
                max    = round(max(tempo_espera_dias, na.rm = TRUE), 0),
                .groups = "drop") %>%
      arrange(risco)
    tags$table(class = "tabela-reg",
               tags$thead(tags$tr(
                 tags$th("Prioridade"), tags$th("Nº Agendados"),
                 tags$th("Média (dias)"), tags$th("Mediana (dias)"),
                 tags$th("Mín. (dias)"), tags$th("Máx. (dias)")
               )),
               tags$tbody(
                 lapply(seq_len(nrow(resumo)), function(i) {
                   tags$tr(
                     tags$td(resumo$risco[i]),
                     tags$td(resumo$n[i]),
                     tags$td(resumo$media[i]),
                     tags$td(resumo$mediana[i]),
                     tags$td(resumo$min[i]),
                     tags$td(resumo$max[i])
                   )
                 })
               )
    )
  })
  
  # --- CID -------------------------------------------------------------------
  output$g_cid <- renderPlotly({ plotar_cid(fila_r()) })
  
  # --- Tabelas DT ------------------------------------------------------------
  dt_opts <- list(
    language  = list(url = "//cdn.datatables.net/plug-ins/1.10.11/i18n/Portuguese-Brasil.json"),
    pageLength = 20, scrollX = TRUE,
    dom = "Bfrtip", buttons = c("csv", "excel")
  )
  
  output$tabela_serie <- renderDT({
    df <- serie_r() %>%
      select(mes_ano, pendentes, agendados, elegiveis, Autorizado, deficit) %>%
      rename(
        `Mês/Ano` = mes_ano, `Pendentes` = pendentes,
        `Agendados` = agendados, `Elegíveis` = elegiveis,
        `Autorizado` = Autorizado, `Déficit` = deficit
      )
    datatable(df, options = dt_opts, rownames = FALSE,
              class = "tabela-reg display stripe hover compact",
              extensions = "Buttons") %>%
      formatStyle("Déficit",
                  color = styleInterval(0, c("#038C33", "#730202")),
                  fontWeight = "bold")
  })
  
  output$tabela_fila <- renderDT({
    datatable(fila_r(), options = dt_opts, rownames = FALSE,
              class = "tabela-reg display stripe hover compact",
              extensions = "Buttons")
  })
  
  output$tabela_agend <- renderDT({
    datatable(agend_r(), options = dt_opts, rownames = FALSE,
              class = "tabela-reg display stripe hover compact",
              extensions = "Buttons")
  })
}

# =============================================================================
shinyApp(ui = ui, server = server)
