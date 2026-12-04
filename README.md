# Painel da Fila de Regulação — Endocrinologia Geral (Região de Saúde Norte, DF)

Painel em **R Shiny** que monitora a **fila de regulação ambulatorial para consulta em Endocrinologia Geral** na Região de Saúde Norte do DF. O painel compara a demanda (quem entra na fila) com a oferta de vagas (quem é atendido) mês a mês, para mostrar **se a fila cresce ou diminui**, quanto tempo se espera e para quais diagnósticos.

Foi desenvolvido na Sala de Situação de Saúde da Região Norte, no âmbito da Residência Multiprofissional em Vigilância em Saúde (UnB/HUB).

---

## Magnitude

| Item | Valor |
|---|---|
| Código | cerca de 1.180 linhas de R (`app.R`) |
| Dados de exemplo | 1.049 solicitações em fila (fev/2022 a jun/2026) e 4.027 agendamentos (2018 a mai/2026), de cerca de 40 unidades solicitantes |
| Abas | 6: Visão Geral, Série Temporal, Tendência e Controle, Tempo de Espera, CID na Fila e Tabela de Dados |
| Análises | Série mensal de déficit, regressão linear, LOESS, diagrama de controle, tempo de espera por prioridade e CID mais frequentes |

## Lógica de cálculo

A fila é tratada como um sistema de entrada e saída:

```
DÉFICIT  =  ELEGÍVEIS  −  OFERTA
ELEGÍVEIS = pendentes + agendados   (pelo mês da SOLICITAÇÃO)
OFERTA    = vagas consumidas        (pelo mês do ATENDIMENTO)
```

- **Pendentes:** solicitações que continuam na lista de espera, contadas no mês em que entraram.
- **Agendados:** solicitações que já saíram da fila, contadas no mês em que foram solicitadas.
- **Oferta (autorizado):** agendamentos contados no mês em que o atendimento ocorreu, ou seja, as vagas efetivamente usadas.
- **Déficit positivo** significa que, naquele mês, entrou mais gente na fila do que foi atendida.

A **prioridade** de cada solicitação segue a classificação de risco da regulação: P0 = vermelho, P1 = amarelo, P2 = verde, P3 = azul.

## Abas

| Aba | O que mostra |
|---|---|
| **Visão Geral** | Pendentes, agendados, elegíveis, déficit atual e tempo médio de espera; distribuição por prioridade |
| **Série Temporal** | Demanda × autorizado × déficit por mês; acumulado por ano |
| **Tendência e Controle** | **Regressão linear** (tendência de elegíveis, oferta e déficit); **LOESS** (suavização local, span = 0,5); **diagrama de controle** com média ± 2 desvios-padrão, destacando os meses fora dos limites |
| **Tempo de Espera** | Tempo entre solicitação e atendimento por prioridade (média, mediana, mínimo e máximo) |
| **CID na Fila** | CID mais frequentes entre os pendentes |
| **Tabela de Dados** | Série mensal, lista de espera e agendados, com exportação para CSV e Excel |

**Sobre os métodos de tendência:**
- A **regressão linear** indica a direção geral da série.
- O **LOESS** (Cleveland, 1979) mostra a tendência sem impor uma reta.
- O **diagrama de controle** usa limites de ±2 desvios-padrão, que na literatura de controle estatístico de processos são os "limites de alerta" (Montgomery, 2019). Por isso é um critério mais sensível que o tradicional ±3 DP.

## Estrutura

```
painel-fila-endocrinologia/
├── app.R
└── dados/
    ├── lista_espera.xlsx   # solicitações pendentes (Mapa Social DF / SISREG)
    └── agendados.xlsx      # solicitações agendadas
```

Nos arquivos de dados, a coluna **CNS do usuário foi esvaziada** antes da publicação.

## Como replicar

1. **Pacotes:**

   ```r
   install.packages(c("shiny","shinydashboard","dplyr","readr","readxl",
                      "plotly","DT","tidyr","lubridate","scales"))
   ```

2. Exporte do Mapa Social do DF / SISREG a lista de espera e os agendados da especialidade desejada. Salve como `dados/lista_espera.xlsx` e `dados/agendados.xlsx`, com os mesmos nomes de coluna dos arquivos de exemplo.
3. Abra o `app.R` e clique em **Run App**.

O painel serve para qualquer especialidade regulada: basta trocar os arquivos de dados.

## Referências

- CLEVELAND, W. S. Robust locally weighted regression and smoothing scatterplots. *Journal of the American Statistical Association*, v. 74, n. 368, p. 829–836, 1979.
- MONTGOMERY, D. C. *Introduction to Statistical Quality Control*. 8. ed. Hoboken: Wiley, 2019.
- BRASIL. Ministério da Saúde. *Política Nacional de Regulação do Sistema Único de Saúde* (Portaria GM/MS nº 1.559/2008).

## Autoria

**Kamilla Araújo Leite** — Sanitarista, Residência Multiprofissional em Vigilância em Saúde (UnB/FS).
Sala de Situação de Saúde da Região de Saúde Norte — SES-DF.
