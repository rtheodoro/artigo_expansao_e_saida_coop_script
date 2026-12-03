# Indicadores de desempenho e de porte por cooperativa-ano ----
# Base comum das descritivas (5_06) e das hipóteses (6_08), a partir do painel de 3_03
# (balancete de dezembro, que acumula o resultado do exercício).
# - Ativo total: 10000007 + 20000004; PL: 60000002; receitas: 70000009; despesas: 80000006.
# - Resultado = receitas + despesas (despesas com sinal negativo no balancete).
# - Despesas administrativas: 81700006 (em módulo).
# - PCLD: 16900008 (provisão para operações de crédito, em módulo); carteira bruta =
#   16000001 (líquida da provisão) + PCLD, como em 5_01.
# - Liquidez: disponibilidades (11000006), aplicações interfinanceiras (12000005) e TVM
#   (13000004) sobre o ativo.
# - Cooperados: só a partir de 2016 (cadastro do Bacen).
# - Contas ausentes (13/11/2026): 2,6% das cooperativas-ano não têm a conta 20000004 (ativo
#   permanente) no balancete, sobretudo as pequenas, e o ativo ficava ausente; a conta ausente
#   vale zero, como em 5_01 e 6_01. A provisão (16900008) ausente com carteira (16000001)
#   registrada vale zero (0,9%); sem carteira registrada (1,2%), PCLD/carteira fica ausente.
# - Ativo implausível (17/11/2026): ativo total inferior a ativo_minimo_plausivel (R$ 1,
#   parametros.R) vale ausente, e todos os indicadores da cooperativa-ano ficam ausentes
#   (4 cooperativas-ano, todas com a conta 20000004 ausente).
# - Valores monetários a preços de dezembro de 2024 (IPCA, fator_ipca de 3_03).
# - Taxas (resultados secundários, 13/11/2026): taxa dos empréstimos = rendas de operações de
#   crédito (71100001) sobre a carteira bruta média (dezembro de t e de t - 1; só a de t quando
#   não há balancete de t - 1); custo da captação = despesas de captação (81100008, em módulo)
#   sobre os depósitos médios (41000007), ausente sem depósitos; spread = diferença entre as
#   duas. Valores nominais do próprio ano. As despesas de captação incluem instrumentos além
#   dos depósitos (como LCA), o que eleva o custo medido nas cooperativas que os emitem.
#   Conta de despesas de captação ausente com depósitos: custo zero. O balancete não lista
#   contas sem saldo (nenhuma cooperativa-ano registra a conta com valor zero); 471
#   cooperativas-ano (2,2% das com depósitos), quase todas de 2000 a 2012 e de depósitos
#   pequenos (mediana de R$ 56 mil). Conferido em 29/11/2026.

ativo_total_balancete <- \(ativo_circulante, ativo_permanente) {
  ativo <- ativo_circulante + dplyr::coalesce(ativo_permanente, 0)
  dplyr::if_else(ativo >= ativo_minimo_plausivel, ativo, NA_real_)
}

calcular_indicadores <- function(painel) {
  painel |>
    dplyr::transmute(
      cnpj_basico, ano, sistema, pl_negativo, n_filiais, total_cooperados, fator_ipca,
      implausivel = !is.na(`10000007`) & is.na(ativo_total_balancete(`10000007`, `20000004`)),
      ativo = ativo_total_balancete(`10000007`, `20000004`), pl = `60000002`, receitas = `70000009`, despesas = `80000006`,
      desp_adm_v = abs(`81700006`),
      pcld_v = dplyr::if_else(!is.na(`16000001`), abs(dplyr::coalesce(`16900008`, 0)), NA_real_),
      carteira = `16000001` + abs(dplyr::coalesce(`16900008`, 0)),
      liquidos = dplyr::coalesce(`11000006`, 0) + dplyr::coalesce(`12000005`, 0) + dplyr::coalesce(`13000004`, 0),
      rendas_credito = `71100001`, despesas_captacao = abs(`81100008`), depositos = `41000007`
    ) |>
    dplyr::arrange(cnpj_basico, ano) |>
    dplyr::mutate(
      carteira_media = dplyr::if_else(dplyr::lag(ano) == ano - 1L & !is.na(dplyr::lag(carteira)), (carteira + dplyr::lag(carteira)) / 2, carteira, carteira),
      depositos_media = dplyr::if_else(dplyr::lag(ano) == ano - 1L & !is.na(dplyr::lag(depositos)), (depositos + dplyr::lag(depositos)) / 2, depositos, depositos),
      .by = cnpj_basico
    ) |>
    dplyr::mutate(
      taxa_emprestimo = dplyr::if_else(carteira_media > 0, rendas_credito / carteira_media, NA_real_),
      custo_captacao = dplyr::if_else(depositos_media > 0, dplyr::coalesce(despesas_captacao, 0) / depositos_media, NA_real_),
      spread = taxa_emprestimo - custo_captacao,
      resultado = receitas + despesas,
      roa = resultado / ativo,
      sobras_pl = dplyr::if_else(pl > 0, resultado / pl, NA_real_),
      desp_adm = dplyr::if_else(receitas > 0, desp_adm_v / receitas, NA_real_),
      pcld = dplyr::if_else(carteira > 0, pcld_v / carteira, NA_real_),
      ln_carteira = dplyr::if_else(carteira > 0, log(carteira * fator_ipca), NA_real_),
      ln_cooperados = dplyr::if_else(ano >= 2016L & total_cooperados > 0, log(total_cooperados), NA_real_),
      ln_ativo = log(ativo * fator_ipca),
      pl_ativo = pl / ativo,
      liquidez = liquidos / ativo,
      ln_filiais = log1p(n_filiais)
    ) |>
    dplyr::mutate(
      dplyr::across(
        c(taxa_emprestimo, custo_captacao, spread, resultado, roa, sobras_pl, desp_adm, pcld, ln_carteira, ln_cooperados, pl_ativo, liquidez),
        \(x) dplyr::if_else(implausivel, NA_real_, x)
      )
    ) |>
    dplyr::select(-implausivel)
}

winsorizar <- \(x, p = 0.01) {
  q <- stats::quantile(x, c(p, 1 - p), na.rm = TRUE)
  pmin(pmax(x, q[1]), q[2])
}
