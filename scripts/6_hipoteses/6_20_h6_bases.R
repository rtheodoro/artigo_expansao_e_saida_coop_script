# H6 (determinantes da saída): painel de risco ----
# Desenho (texto, Seção de estratégia empírica da H6): riscos competitivos por causa
# específica (liquidação e incorporação), com as variáveis da cooperativa medidas no
# balancete de dezembro do ano anterior (Austin, Latouche e Fine, 2020; o modelo para a
# subdistribuição de Fine e Gray, 1999, entra só como complemento descritivo).
#
# Unidade: cooperativa-ano y (intervalo de 31/12/(y-1) a 31/12/y), com as variáveis de
# y - 1. Escala de tempo: idade da cooperativa, em anos, desde o início de atividade da
# matriz (RFB). Entrada tardia: cada cooperativa entra no risco na idade em 31/12 do
# primeiro ano com balancete, a partir de 2002 (primeiro intervalo: 2003), como no texto;
# a análise é condicional à sobrevivência até a entrada.
#
# Evento
# - incorporação: incorporação, cisão e incorporação/fusão/cisão identificada na RFB;
# - liquidação: encerramento, omissão de declarações, ausência de balancete e outra
#   (como em 6_07). Robustez: ausência de balancete e outra como censura.
# - Data: data da saída (3_02). Quando a data formal é mais de um ano posterior ao último
#   balancete de dezembro (incorporações com formalização tardia), o evento é atribuído
#   ao ano seguinte ao último balancete, pois a atividade é definida pelo balancete com PL;
#   a idade no evento é a de 31/12 desse ano. `saida_reposicionada` marca esses casos.
# - Ativas em 31/12/2024: censura.
# Anos sem balancete no meio da vida da cooperativa: o intervalo do ano seguinte fica
# fora do risco (sem variáveis de y - 1); `lacuna` conta esses intervalos na cobertura.
#
# Variáveis (todas de y - 1, salvo indicação)
# - Desempenho e porte (funcoes_indicadores.R): ln ativo, PL/ativo, ROA, liquidez,
#   PCLD/carteira, PL negativo; razões winsorizadas a 1% e 99% em cada ano.
# - Afastamentos acumulados até 31/12/(y-1), entre as aberturas de filiais da cooperativa
#   (trajetoria_aberturas, 4_03; aberturas_h3, 6_06): número de aberturas e proporção de
#   saltos distantes (H4), de aberturas sobrepostas à própria rede (H3b) e de entradas após
#   rival a até 5 km nos 24 meses anteriores (H3a); cooperativas sem abertura: proporção 0
#   e indicador `sem_abertura`. Sobreposição e entrada após rival só existem para as aberturas
#   da base da H3 (desde 2000): as duas proporções têm como denominador as aberturas
#   classificadas, e não todas (116 aberturas de 1983 a 1999 ficam fora; 29/11/2026). A classificação do salto como posto isolado (4_03) usa a
#   trajetória posterior e não é usada aqui; o salto distante é a medida disponível em y - 1.
# - Incorporações recebidas acumuladas (3_02).
# - Entrada de outras instituições no município-sede: entradas de outras cooperativas
#   (abertura de filial, 6_10) de y - 3 a y - 1 e variação do número de agências bancárias
#   (ESTBAN) de y - 4 a y - 1; a variação líquida não é afetada pela troca de CNPJ nas
#   fusões bancárias, que distorce a contagem de entradas por instituição (6_10, 6_11).
#   Controles do município-sede em y - 1: ln população, ln PIB per capita, cooperativas
#   presentes. Como o painel municipal começa em 2002, as janelas de três anos só existem a
#   partir de y = 2005 (entradas) e y = 2006 (agências); `entradas_coop_1a` e
#   `var_agencias_1a` (só y - 1) cobrem os primeiros anos, que concentram as liquidações.
# - Heterogeneidade da carteira (IF.data, dezembro, a partir de 2014): 1 - HHI das
#   participações da pessoa física e dos nove setores de atividade da pessoa jurídica
#   no total classificado; participação da pessoa jurídica; variação de y - 3 a y - 1.
# - Quadro social (cadastro do Bacen, 2016-2023): ln cooperados e crescimento de y - 3 a
#   y - 1 (disponível de 2019 em diante). O crescimento nos primeiros anos só é
#   observado para as cooperativas constituídas a partir de 2016; `cresc_ativo_2a`
#   (crescimento do ativo de y - 3 a y - 1) cobre todo o período.
# - Sistema de três níveis, livre admissão, regime regulatório de y.
#
# Entradas
# - output/painel/cooperativa_ano.parquet (3_03); output/classificacao/{saida_cooperativas,
#   incorporacoes_eventos}.parquet (3_02)
# - output/expansao/trajetoria_aberturas.parquet (4_03); output/h3/aberturas_h3.parquet (6_06)
# - output/h3/painel_municipio_h3.parquet (6_10, não versionado)
# - data/data_tidy/{sede_cooperativa_ano,cc_ativa_pj_cnae_coop,cc_ativa_pf_modalidade_coop}.parquet
# Saídas (output/h6/)
# - h6_painel.parquet: cooperativa-ano em risco, com início, fim, evento e variáveis
# - h6_cobertura.parquet: eventos e cooperativas por período e disponibilidade das variáveis

source("scripts/0_utils/parametros.R")
source("scripts/0_utils/funcoes_trajetoria.R")
source("scripts/0_utils/funcoes_indicadores.R")

dir_h6 <- "output/h6"
fs::dir_create(dir_h6)
fim_ano <- \(a) as.Date(ifelse(is.na(a), NA_character_, paste0(a, "-12-31")))
anos_risco <- 2003:2024
formas_incorporacao <- c("incorporacao", "cisao", "incorporacao_fusao_cisao_rfb")

# Saídas e início de atividade -----------------------------------------------------------

painel_bruto <- arrow::read_parquet("output/painel/cooperativa_ano.parquet")
saida <- arrow::read_parquet("output/classificacao/saida_cooperativas.parquet") |>
  dplyr::semi_join(dplyr::distinct(painel_bruto, cnpj_basico), by = "cnpj_basico") |>
  dplyr::left_join(
    dplyr::summarise(painel_bruto, primeiro_balancete = min(ano), ultimo_balancete = max(ano), .by = cnpj_basico),
    by = "cnpj_basico"
  ) |>
  dplyr::mutate(
    inicio = data_inicio_atividade,
    evento_tipo = dplyr::case_when(
      forma_saida == "ativa" ~ "censura",
      forma_saida %in% formas_incorporacao ~ "incorporacao",
      TRUE ~ "liquidacao"
    ),
    ano_saida_formal = as.integer(format(data_saida, "%Y")),
    ano_evento = dplyr::if_else(evento_tipo == "censura", NA_integer_, pmin(ano_saida_formal, ultimo_balancete + 1L)),
    saida_reposicionada = evento_tipo != "censura" & ano_saida_formal > ultimo_balancete + 1L,
    data_evento = dplyr::case_when(
      evento_tipo == "censura" ~ as.Date(NA),
      saida_reposicionada ~ fim_ano(ano_evento),
      TRUE ~ data_saida
    )
  )

# Desempenho e porte (y - 1) ----------------------------------------------------------------

indicadores <- painel_bruto |>
  calcular_indicadores() |>
  dplyr::left_join(
    dplyr::select(painel_bruto, cnpj_basico, ano, livre_admissao, code_muni_sede),
    by = c("cnpj_basico", "ano")
  ) |>
  dplyr::arrange(cnpj_basico, ano) |>
  dplyr::mutate(
    ln_ativo_t3 = ln_ativo[match(ano - 2L, ano)],
    ln_cooperados_t3 = ln_cooperados[match(ano - 2L, ano)],
    .by = cnpj_basico
  ) |>
  dplyr::mutate(
    cresc_ativo_2a = ln_ativo - ln_ativo_t3,
    cresc_cooperados_2a = ln_cooperados - ln_cooperados_t3,
    tres_niveis = as.numeric(sistema %in% c("Sicoob", "Sicredi", "Cresol", "Unicred")),
    livre_admissao = as.numeric(dplyr::coalesce(as.logical(livre_admissao), FALSE))
  ) |>
  dplyr::mutate(
    dplyr::across(c(roa, liquidez, pl_ativo, pcld, cresc_ativo_2a, cresc_cooperados_2a), winsorizar, .names = "{.col}_w"),
    .by = ano
  ) |>
  dplyr::select(
    cnpj_basico, ano, sistema, tres_niveis, livre_admissao, code_muni_sede, pl_negativo,
    ln_ativo, ln_filiais, roa_w, liquidez_w, pl_ativo_w, pcld_w, ln_cooperados,
    cresc_ativo_2a_w, cresc_cooperados_2a_w
  )

# Afastamentos e incorporações acumulados até 31/12/(y-1) -----------------------------------

aberturas <- arrow::read_parquet(
  "output/expansao/trajetoria_aberturas.parquet",
  col_select = c("cnpj", "cnpj_basico", "data_abertura", "classe_trajetoria")
) |>
  dplyr::left_join(
    arrow::read_parquet("output/h3/aberturas_h3.parquet", col_select = c("cnpj", "sobreposicao", "rival_5km_24m")),
    by = "cnpj"
  ) |>
  dplyr::transmute(
    cnpj_basico = as.integer(cnpj_basico),
    ano_abertura = as.integer(format(data_abertura, "%Y")),
    salto_sapo = classe_trajetoria %in% "salto de sapo",
    classificada_h3 = !is.na(sobreposicao) & !is.na(rival_5km_24m),
    sobreposicao = dplyr::coalesce(as.logical(sobreposicao), FALSE),
    apos_rival = dplyr::coalesce(as.logical(rival_5km_24m), FALSE)
  )
incorporacoes <- arrow::read_parquet("output/classificacao/incorporacoes_eventos.parquet") |>
  dplyr::filter(tipo_evento == "incorporacao") |>
  dplyr::transmute(cnpj_basico = as.integer(cnpj_incorporadora), ano_incorporacao = as.integer(ano))

acumular <- function(eventos, col_ano, grade) {
  grade |>
    dplyr::left_join(eventos, by = "cnpj_basico", relationship = "many-to-many") |>
    dplyr::mutate(ate_ano = dplyr::coalesce(.data[[col_ano]] <= ano, FALSE))
}
grade <- dplyr::distinct(indicadores, cnpj_basico, ano)
afastamentos <- acumular(aberturas, "ano_abertura", grade) |>
  dplyr::summarise(
    n_aberturas = sum(ate_ano),
    n_salto_sapo = sum(ate_ano & salto_sapo),
    n_classificadas_h3 = sum(ate_ano & classificada_h3),
    n_sobreposicao = sum(ate_ano & classificada_h3 & sobreposicao),
    n_apos_rival = sum(ate_ano & classificada_h3 & apos_rival),
    .by = c(cnpj_basico, ano)
  ) |>
  dplyr::mutate(
    sem_abertura = as.numeric(n_aberturas == 0),
    ln_aberturas = log1p(n_aberturas),
    prop_salto_sapo = dplyr::if_else(n_aberturas > 0, n_salto_sapo / n_aberturas, 0),
    prop_sobreposicao = dplyr::if_else(n_classificadas_h3 > 0, n_sobreposicao / n_classificadas_h3, 0),
    prop_apos_rival = dplyr::if_else(n_classificadas_h3 > 0, n_apos_rival / n_classificadas_h3, 0)
  )
incorporou <- acumular(incorporacoes, "ano_incorporacao", grade) |>
  dplyr::summarise(n_incorporacoes = sum(ate_ano), .by = c(cnpj_basico, ano))

# Município-sede ------------------------------------------------------------------------------

municipio <- arrow::read_parquet(
  "output/h3/painel_municipio_h3.parquet",
  col_select = c("code_muni", "ano", "ln_pop", "ln_pib_pc", "agencias_bancos", "coop_entradas", "coop_presentes")
) |>
  dplyr::arrange(code_muni, ano) |>
  dplyr::mutate(
    entradas_coop_3a = coop_entradas + dplyr::lag(coop_entradas, 1L) + dplyr::lag(coop_entradas, 2L),
    var_agencias_3a = agencias_bancos - dplyr::lag(agencias_bancos, 3L),
    var_agencias_1a = agencias_bancos - dplyr::lag(agencias_bancos, 1L),
    .by = code_muni
  ) |>
  dplyr::transmute(
    code_muni_sede = code_muni, ano, ln_pop_sede = ln_pop, ln_pib_pc_sede = ln_pib_pc,
    ln_coop_presentes_sede = log1p(coop_presentes), entradas_coop_3a, var_agencias_3a,
    entradas_coop_1a = coop_entradas, var_agencias_1a
  )

# Heterogeneidade da carteira (IF.data, a partir de 2014) -------------------------------------

carteira_pj <- arrow::read_parquet("data/data_tidy/cc_ativa_pj_cnae_coop.parquet")
setores <- grep("_total$", names(carteira_pj), value = TRUE)
setores <- setdiff(setores, c("total_exterior_pessoa_juridica"))
heterogeneidade <- carteira_pj |>
  dplyr::select(cnpj, ano_mes, dplyr::all_of(setores)) |>
  dplyr::inner_join(
    arrow::read_parquet("data/data_tidy/cc_ativa_pf_modalidade_coop.parquet", col_select = c("cnpj", "ano_mes", "total_da_carteira_de_pessoa_fisica")),
    by = c("cnpj", "ano_mes")
  ) |>
  dplyr::filter(substr(ano_mes, 5, 6) == "12") |>
  dplyr::mutate(cnpj_basico = as.integer(cnpj), ano = as.integer(substr(ano_mes, 1, 4))) |>
  tidyr::pivot_longer(c(dplyr::all_of(setores), total_da_carteira_de_pessoa_fisica), names_to = "categoria", values_to = "valor") |>
  dplyr::mutate(valor = pmax(dplyr::coalesce(valor, 0), 0)) |>
  dplyr::summarise(
    total = sum(valor),
    hhi = sum((valor / sum(valor))^2),
    part_pj = sum(valor[categoria != "total_da_carteira_de_pessoa_fisica"]) / sum(valor),
    .by = c(cnpj_basico, ano)
  ) |>
  dplyr::filter(total > 0) |>
  dplyr::arrange(cnpj_basico, ano) |>
  dplyr::mutate(
    heterogeneidade = 1 - hhi,
    var_heterogeneidade_2a = heterogeneidade - heterogeneidade[match(ano - 2L, ano)],
    .by = cnpj_basico
  ) |>
  dplyr::select(cnpj_basico, ano, heterogeneidade, var_heterogeneidade_2a, part_pj)

# Painel de risco -----------------------------------------------------------------------------

covariaveis <- indicadores |>
  dplyr::left_join(afastamentos, by = c("cnpj_basico", "ano")) |>
  dplyr::left_join(incorporou, by = c("cnpj_basico", "ano")) |>
  dplyr::left_join(municipio, by = c("code_muni_sede", "ano")) |>
  dplyr::left_join(heterogeneidade, by = c("cnpj_basico", "ano")) |>
  dplyr::mutate(ln_incorporacoes = log1p(n_incorporacoes), ano = ano + 1L)

h6_painel <- saida |>
  dplyr::select(cnpj_basico, inicio, primeiro_balancete, ultimo_balancete, forma_saida, evento_tipo, ano_evento, data_evento, saida_reposicionada) |>
  tidyr::expand_grid(ano = anos_risco) |>
  dplyr::filter(ano > primeiro_balancete, is.na(ano_evento) | ano <= ano_evento, ano <= ultimo_balancete + 1L) |>
  dplyr::inner_join(covariaveis, by = c("cnpj_basico", "ano")) |>
  dplyr::mutate(
    evento = dplyr::if_else(!is.na(ano_evento) & ano == ano_evento, evento_tipo, "censura"),
    fim = dplyr::if_else(evento != "censura", data_evento, fim_ano(ano)),
    idade_inicio = as.numeric(fim_ano(ano - 1L) - inicio) / 365.25,
    idade_fim = as.numeric(fim - inicio) / 365.25,
    idade_fim = pmax(idade_fim, idade_inicio + 1 / 365.25),
    evento_liquidacao = as.integer(evento == "liquidacao"),
    evento_incorporacao = as.integer(evento == "incorporacao"),
    evento_liquidacao_rob = as.integer(evento == "liquidacao" & !forma_saida %in% c("sem_balancete", "outra")),
    jovem = as.numeric(idade_inicio < 5),
    regime = regime_regulatorio(fim_ano(ano))
  ) |>
  dplyr::filter(!is.na(inicio), idade_inicio >= 0) |>
  dplyr::arrange(cnpj_basico, ano)

# Intervalos perdidos por lacuna de balancete
esperados <- saida |>
  dplyr::filter(!is.na(inicio)) |>
  tidyr::expand_grid(ano = anos_risco) |>
  dplyr::filter(ano > primeiro_balancete, is.na(ano_evento) | ano <= ano_evento, ano <= ultimo_balancete + 1L)
lacunas <- dplyr::anti_join(esperados, h6_painel, by = c("cnpj_basico", "ano"))

arrow::write_parquet(h6_painel, fs::path(dir_h6, "h6_painel.parquet"))

# Cobertura: eventos por período e disponibilidade das variáveis -------------------------------

cobertura <- h6_painel |>
  dplyr::mutate(
    periodo = dplyr::case_when(ano <= 2014 ~ "2003-2014", ano <= 2018 ~ "2015-2018", TRUE ~ "2019-2024"),
    com_heterogeneidade = !is.na(var_heterogeneidade_2a),
    com_cooperados = !is.na(cresc_cooperados_2a_w)
  ) |>
  dplyr::summarise(
    cooperativas = dplyr::n_distinct(cnpj_basico),
    cooperativas_ano = dplyr::n(),
    liquidacoes = sum(evento_liquidacao),
    incorporacoes = sum(evento_incorporacao),
    .by = c(periodo, com_heterogeneidade, com_cooperados)
  ) |>
  dplyr::arrange(periodo, com_heterogeneidade, com_cooperados) |>
  dplyr::bind_rows(tibble::tibble(
    periodo = "lacunas", cooperativas = dplyr::n_distinct(lacunas$cnpj_basico), cooperativas_ano = nrow(lacunas),
    liquidacoes = sum(lacunas$ano == lacunas$ano_evento & lacunas$evento_tipo == "liquidacao", na.rm = TRUE),
    incorporacoes = sum(lacunas$ano == lacunas$ano_evento & lacunas$evento_tipo == "incorporacao", na.rm = TRUE)
  ))
arrow::write_parquet(cobertura, fs::path(dir_h6, "h6_cobertura.parquet"))
print(cobertura, n = Inf)
message(
  "Eventos: ", sum(h6_painel$evento_liquidacao), " liquidações e ", sum(h6_painel$evento_incorporacao),
  " incorporações; reposicionadas: ", sum(h6_painel$saida_reposicionada & h6_painel$evento != "censura")
)
