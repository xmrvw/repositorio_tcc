library(DiagrammeR)

library(gt)
library(tibble)

quadro2 <- tribble(
  ~"Dimensão analítica",
  ~"Indicadores selecionados",
  ~Fonte,
  ~"Relação com a Agenda Teresina 2030",
  ~"Finalidade analítica",
  
  "Vulnerabilidade climática",
  "Temperatura média, máxima, mínima e precipitação",
  "NASA POWER",
  "Resiliência e sustentabilidade",
  "Avaliar tendências climáticas e a exposição do município aos eventos climáticos extremos.",
  
  "Infraestrutura urbana",
  "Abastecimento de água, coleta e tratamento de esgoto, hidrometração e perdas na distribuição",
  "SNIS/SINISA",
  "Sustentabilidade urbana",
  "Mensurar as condições materiais da infraestrutura urbana e dos serviços essenciais.",
  
  "Transformação territorial",
  "Área urbanizada e cobertura vegetal",
  "MapBiomas",
  "Resiliência ambiental e planejamento territorial",
  "Avaliar os efeitos da expansão urbana sobre a cobertura vegetal e a dinâmica do uso do solo.",
  
  "Contexto demográfico e socioeconômico",
  "População, estrutura etária e IDHM",
  "IBGE",
  "Desenvolvimento humano e inclusão social",
  "Contextualizar as condições socioeconômicas e as pressões demográficas sobre a cidade.",
  
  "Capacidade estatal",
  "Receita própria e transferências intergovernamentais",
  "SICONFI",
  "Governança e capacidade institucional",
  "Avaliar a autonomia financeira e a capacidade de implementação de políticas públicas."
)

gt(quadro2) |>
  tab_header(
    title = md("**Quadro 2 – Operacionalização das dimensões analíticas, indicadores e fontes de dados**")
  ) |>
  cols_label(
    `Dimensão analítica` = "Dimensão analítica",
    `Indicadores selecionados` = "Indicadores",
    Fonte = "Fonte",
    `Relação com a Agenda Teresina 2030` = "Eixo da Agenda 2030",
    `Finalidade analítica` = "Finalidade"
  ) |>
  cols_width(
    `Dimensão analítica` ~ px(180),
    `Indicadores selecionados` ~ px(280),
    Fonte ~ px(110),
    `Relação com a Agenda Teresina 2030` ~ px(180),
    `Finalidade analítica` ~ px(260)
  ) |>
  tab_options(
    table.font.size = px(12),
    heading.title.font.size = px(16),
    data_row.padding = px(8),
    table.border.top.width = px(1),
    table.border.bottom.width = px(1)
  )