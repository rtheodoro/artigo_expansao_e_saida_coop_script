# H6 (determinantes da saída): estimação ----
# (1) Incidência acumulada de cada forma de saída por idade (estimador de Aalen-Johansen, com
#     entrada tardia), descritiva.
# (2) Modelo principal: Cox por causa específica (liquidação; incorporação), 2003-2024,
#     escala de tempo = idade, intervalos (idade em 31/12 de y - 1, idade no fim do ano ou
#     na saída], variáveis de y - 1, erros-padrão robustos agrupados por cooperativa (Lin e
#     Wei, 1989). O evento concorrente é tratado como censura no modelo de cada causa
#     (Austin, Latouche e Fine, 2020).
# (3) Proporcionalidade: teste de Grambsch e Therneau (1994) sobre os resíduos de Schoenfeld
#     escalonados contra o log do tempo; variável com p < 0,01 é reestimada com interação com
#     o log da idade, avaliada em cada tempo de evento (survival::coxph com tt()).
# (4) Robustez: liquidação sem ausência de balancete e "outra" (censura); janelas de três
#     anos para as entradas no município-sede (y >= 2006); risco de base estratificado por
#     regime; saídas com data reposicionada tratadas como censura no fim do ano
#     reatribuído; sem o crescimento do ativo, que exige três balancetes e exclui as
#     cooperativas mais jovens.
# (5) Submodelo 2017-2024 (incorporação): heterogeneidade da carteira e sua variação; 2019-2024:
#     também o quadro social. Controles centrais (dez eventos por variável ou mais) e completos.
#     Liquidação no período: só descritiva (menos de 40 eventos com as variáveis observadas;
#     menos de dez eventos por variável, Peduzzi et al., 1995).
# (6) Fine e Gray (1999), descritivo: uma linha por cooperativa, variáveis do ano de entrada
#     na amostra, por causa.
#
# Entradas: output/h6/h6_painel.parquet (6_20)
# Saídas (output/h6/): h6_{incidencia,cox,ph,robustez,sub,sub_descritiva,finegray}.parquet,
#   tab_h6_{cox,robustez_liquidacao,robustez_incorporacao,sub,incidencia}.tex

source("scripts/0_utils/funcoes_tabelas.R")

dir_h6 <- "output/h6"
painel <- arrow::read_parquet("output/h6/h6_painel.parquet") |>
  dplyr::mutate(
    cresc_ativo_jovem = cresc_ativo_2a_w * jovem,
    ln_entradas_coop_1a = log1p(entradas_coop_1a),
    ln_entradas_coop_3a = log1p(entradas_coop_3a),
    aumento_agencias_1a = as.numeric(var_agencias_1a > 0),
    aumento_agencias_3a = as.numeric(var_agencias_3a > 0),
    regime = factor(regime),
    pl_negativo = as.numeric(pl_negativo),
    evento_fator = factor(evento, levels = c("censura", "liquidacao", "incorporacao"))
  )

# A idade é a escala de tempo: o indicador de cooperativa jovem (menos de 5 anos) é quase
# constante dentro de cada conjunto de risco e fica absorvido no risco de base; entra só
# na interação com o crescimento do ativo.
base_vars <- c(
  "ln_ativo", "pl_ativo_w", "roa_w", "liquidez_w", "pcld_w", "pl_negativo",
  "tres_niveis", "livre_admissao", "ln_filiais", "ln_incorporacoes",
  "cresc_ativo_2a_w", "cresc_ativo_jovem",
  "sem_abertura", "prop_salto_sapo", "prop_sobreposicao", "prop_apos_rival",
  "ln_entradas_coop_1a", "aumento_agencias_1a",
  "ln_pop_sede", "ln_pib_pc_sede", "ln_coop_presentes_sede"
)

# Variável binária ou proporção com menos de cinco eventos da causa com valor diferente de zero
# (por exemplo, quase nenhuma cooperativa liquidada havia feito salto distante) tende a não ser
# estimável (separação): é retirada do modelo daquela causa, e as retiradas são listadas na nota
# da tabela. A regra é prática, e não condição de separação.
sem_variacao <- \(d, evento, vars) vars[vapply(vars, \(v) {
  x <- d[[v]][d[[evento]] == 1L]
  sum(x != 0, na.rm = TRUE) < 5L && all(d[[v]] >= 0, na.rm = TRUE)
}, logical(1))]

ajustar <- function(dados, evento, vars, estratos = NULL, tt_vars = character()) {
  d <- tidyr::drop_na(dados, dplyr::all_of(c(vars, evento))) |> dplyr::mutate(regime = droplevels(regime))
  vars <- setdiff(vars, sem_variacao(d, evento, vars))
  termos <- c(vars, if (length(tt_vars)) paste0("tt(", intersect(tt_vars, vars), ")"))
  rhs <- paste(c(termos, if (is.null(estratos)) "regime" else paste0("strata(", estratos, ")")), collapse = " + ")
  f <- stats::as.formula(paste0("Surv(idade_inicio, idade_fim, ", evento, ") ~ ", rhs),
                         env = list2env(list(Surv = survival::Surv, strata = survival::strata)))
  m <- survival::coxph(f, data = d, cluster = cnpj_basico, ties = "efron",
                       tt = \(x, t, ...) x * log(t), control = survival::coxph.control(iter.max = 100))
  list(modelo = m, dados = d)
}
coeficientes <- function(ajuste, modelo) {
  s <- summary(ajuste$modelo)$coefficients
  tibble::tibble(
    modelo, termo = rownames(s), coef = s[, "coef"], ep = s[, "robust se"], p = s[, "Pr(>|z|)"],
    eventos = ajuste$modelo$nevent, n = ajuste$modelo$n, cooperativas = dplyr::n_distinct(ajuste$dados$cnpj_basico)
  )
}

# (1) Incidência acumulada ---------------------------------------------------------------------

# Uma linha por cooperativa, da entrada à saída ou censura: os anos sem balancete no meio da
# vida (6_20) não interrompem o risco na descrição.
por_cooperativa <- painel |>
  dplyr::arrange(cnpj_basico, ano) |>
  dplyr::summarise(idade_inicio = dplyr::first(idade_inicio), idade_fim = dplyr::last(idade_fim), evento_fator = dplyr::last(evento_fator), .by = cnpj_basico)
aj <- survival::survfit(survival::Surv(idade_inicio, idade_fim, evento_fator) ~ 1, data = por_cooperativa, id = cnpj_basico)
idades <- c(5, 10, 20, 30, 40)
s_aj <- summary(aj, times = idades, extend = TRUE)
incidencia <- tibble::tibble(
  idade = rep(s_aj$time, 2),
  evento = rep(c("liquidacao", "incorporacao"), each = length(s_aj$time)),
  incidencia = c(s_aj$pstate[, which(aj$states == "liquidacao")], s_aj$pstate[, which(aj$states == "incorporacao")]),
  li = c(s_aj$lower[, which(aj$states == "liquidacao")], s_aj$lower[, which(aj$states == "incorporacao")]),
  ls = c(s_aj$upper[, which(aj$states == "liquidacao")], s_aj$upper[, which(aj$states == "incorporacao")])
)

# (2) e (3) Modelo principal e proporcionalidade ---------------------------------------------

causas <- c(liquidacao = "evento_liquidacao", incorporacao = "evento_incorporacao")
principal <- purrr::map(causas, \(ev) ajustar(painel, ev, base_vars))
ph <- purrr::imap_dfr(principal, \(a, nome) {
  z <- survival::cox.zph(a$modelo, transform = "log", terms = FALSE)$table
  tibble::tibble(modelo = nome, termo = rownames(z), qui2 = z[, "chisq"], gl = z[, "df"], p = z[, "p"])
})
nao_prop <- ph |>
  dplyr::filter(p < 0.01, termo %in% base_vars) |>
  dplyr::summarise(vars = list(termo), .by = modelo)
principal_tt <- purrr::imap(causas, \(ev, nome) {
  v <- unlist(nao_prop$vars[nao_prop$modelo == nome])
  if (length(v)) ajustar(painel, ev, base_vars, tt_vars = v) else principal[[nome]]
})
cox <- dplyr::bind_rows(
  purrr::imap_dfr(principal, coeficientes) |> dplyr::mutate(especificacao = "proporcional"),
  purrr::imap_dfr(principal_tt, coeficientes) |> dplyr::mutate(especificacao = "com interacao no tempo")
)

# (4) Robustez -------------------------------------------------------------------------------

vars_3a <- c(setdiff(base_vars, c("ln_entradas_coop_1a", "aumento_agencias_1a")), "ln_entradas_coop_3a", "aumento_agencias_3a")
reposicionadas <- painel |>
  dplyr::mutate(
    evento_liquidacao = dplyr::if_else(saida_reposicionada, 0L, evento_liquidacao),
    evento_incorporacao = dplyr::if_else(saida_reposicionada, 0L, evento_incorporacao)
  )
robustez <- dplyr::bind_rows(
  coeficientes(ajustar(painel, "evento_liquidacao_rob", base_vars), "liquidacao") |> dplyr::mutate(especificacao = "liquidacao_estrita"),
  purrr::imap_dfr(causas, \(ev, nome) coeficientes(ajustar(dplyr::filter(painel, ano >= 2006), ev, vars_3a), nome)) |>
    dplyr::mutate(especificacao = "janelas_3a"),
  purrr::imap_dfr(causas, \(ev, nome) coeficientes(ajustar(painel, ev, base_vars, estratos = "regime"), nome)) |>
    dplyr::mutate(especificacao = "estratos_regime"),
  purrr::imap_dfr(causas, \(ev, nome) coeficientes(ajustar(reposicionadas, ev, base_vars), nome)) |>
    dplyr::mutate(especificacao = "sem_reposicionadas"),
  purrr::imap_dfr(causas, \(ev, nome) coeficientes(ajustar(painel, ev, setdiff(base_vars, c("cresc_ativo_2a_w", "cresc_ativo_jovem"))), nome)) |>
    dplyr::mutate(especificacao = "sem_crescimento")
)

# (5) Submodelo recente -----------------------------------------------------------------------

# Com 225 incorporações de 2017 a 2024 e 142 de 2019 a 2024, o conjunto completo de controles
# fica abaixo de dez eventos por variável no segundo período (Peduzzi et al., 1995); a
# especificação principal usa os controles centrais, e a completa é reportada ao lado.
vars_nucleo <- c("ln_ativo", "pl_ativo_w", "roa_w", "liquidez_w", "tres_niveis", "cresc_ativo_2a_w", "sem_abertura")
vars_completo <- setdiff(base_vars, c("livre_admissao"))
vars_het <- c("heterogeneidade", "var_heterogeneidade_2a")
vars_coop <- c(vars_het, "ln_cooperados", "cresc_cooperados_2a_w")
sub_het <- dplyr::filter(painel, ano >= 2017)
sub_coop <- dplyr::filter(painel, ano >= 2019)
sub <- dplyr::bind_rows(
  coeficientes(ajustar(sub_het, "evento_incorporacao", c(vars_nucleo, vars_het)), "incorporacao") |>
    dplyr::mutate(especificacao = "2017-2024 central"),
  coeficientes(ajustar(sub_coop, "evento_incorporacao", c(vars_nucleo, vars_coop)), "incorporacao") |>
    dplyr::mutate(especificacao = "2019-2024 central"),
  coeficientes(ajustar(sub_het, "evento_incorporacao", c(vars_completo, vars_het)), "incorporacao") |>
    dplyr::mutate(especificacao = "2017-2024 completo"),
  coeficientes(ajustar(sub_coop, "evento_incorporacao", c(vars_completo, vars_coop)), "incorporacao") |>
    dplyr::mutate(especificacao = "2019-2024 completo")
) |>
  dplyr::mutate(eventos_por_variavel = eventos / dplyr::n(), .by = especificacao)
sub_descritiva <- sub_het |>
  dplyr::mutate(grupo = dplyr::case_when(evento == "liquidacao" ~ "liquidada", evento == "incorporacao" ~ "incorporada", TRUE ~ "demais")) |>
  dplyr::summarise(
    dplyr::across(c(heterogeneidade, var_heterogeneidade_2a, ln_cooperados, cresc_cooperados_2a_w), \(x) mean(x, na.rm = TRUE)),
    n = dplyr::n(), .by = grupo
  )

# (6) Fine e Gray, descritivo ------------------------------------------------------------------

# Entrada no primeiro ano com todas as variáveis observadas (o crescimento do ativo exige
# três balancetes), com entrada tardia nessa idade.
entrada <- painel |>
  dplyr::arrange(cnpj_basico, ano) |>
  dplyr::mutate(idade_fim_total = dplyr::last(idade_fim), evento_total = dplyr::last(evento_fator), .by = cnpj_basico) |>
  tidyr::drop_na(dplyr::all_of(base_vars)) |>
  dplyr::slice_head(n = 1, by = cnpj_basico) |>
  dplyr::transmute(
    cnpj_basico, dplyr::across(dplyr::all_of(base_vars)),
    # poucas entradas no último regime, sem eventos posteriores: agrupado ao anterior
    regime = droplevels(forcats::fct_collapse(regime, `3_2012_2024` = c("3_2012_2022", "4_desde_2022"))),
    idade_inicio, idade_fim = idade_fim_total, evento_fator = evento_total
  ) |>
  as.data.frame()
finegray_coef <- purrr::map_dfr(c("liquidacao", "incorporacao"), \(causa) {
  fg <- survival::finegray(survival::Surv(idade_inicio, idade_fim, evento_fator) ~ ., data = entrada, etype = causa, id = cnpj_basico)
  v <- setdiff(base_vars, sem_variacao(dplyr::mutate(entrada, ev = as.integer(evento_fator == causa)), "ev", base_vars))
  m <- survival::coxph(stats::as.formula(paste("survival::Surv(fgstart, fgstop, fgstatus) ~", paste(c(v, "regime"), collapse = " + "))), data = fg, weights = fgwt)
  s <- summary(m)$coefficients
  tibble::tibble(modelo = causa, termo = rownames(s), coef = s[, "coef"], ep = s[, "se(coef)"], p = s[, "Pr(>|z|)"], eventos = m$nevent, n = nrow(entrada))
})

list(
  h6_incidencia = incidencia, h6_cox = cox, h6_ph = ph, h6_robustez = robustez,
  h6_sub = sub, h6_sub_descritiva = sub_descritiva, h6_finegray = finegray_coef
) |>
  purrr::iwalk(\(x, nome) arrow::write_parquet(x, fs::path(dir_h6, paste0(nome, ".parquet"))))

# Tabelas ------------------------------------------------------------------------------------

razao <- \(coef, p) dplyr::if_else(is.na(coef), "--", paste0(fmt(exp(coef), 3), " (", fmt_p(p), ")"))
rot <- c(
  ln_ativo = "Ativo total (ln)", pl_ativo_w = "PL/ativo", roa_w = "ROA", liquidez_w = "Liquidez", pcld_w = "PCLD/carteira",
  pl_negativo = "PL negativo", tres_niveis = "Sistema de três níveis", livre_admissao = "Livre admissão",
  ln_filiais = "Filiais (ln)", ln_incorporacoes = "Incorporações recebidas (ln)",
  cresc_ativo_2a_w = "Crescimento do ativo (2 anos)", jovem = "Jovem (menos de 5 anos)",
  cresc_ativo_jovem = "Crescimento do ativo $\\times$ jovem", sem_abertura = "Sem abertura de filial",
  prop_salto_sapo = "Proporção de saltos distantes", prop_sobreposicao = "Proporção de sobreposições",
  prop_apos_rival = "Proporção de entradas após rival", ln_entradas_coop_1a = "Entradas de cooperativas no município-sede (ln)",
  aumento_agencias_1a = "Aumento de agências no município-sede", ln_entradas_coop_3a = "Entradas de cooperativas, 3 anos (ln)",
  aumento_agencias_3a = "Aumento de agências, 3 anos", ln_pop_sede = "População do município-sede (ln)",
  ln_pib_pc_sede = "PIB per capita do município-sede (ln)", ln_coop_presentes_sede = "Cooperativas no município-sede (ln)",
  heterogeneidade = "Heterogeneidade da carteira", var_heterogeneidade_2a = "Variação da heterogeneidade (2 anos)",
  ln_cooperados = "Cooperados (ln)", cresc_cooperados_2a_w = "Crescimento dos cooperados (2 anos)"
)
rotular <- \(t) {
  base <- sub("^tt\\((.*)\\)$", "\\1", t)
  r <- dplyr::coalesce(unname(rot[base]), base)
  dplyr::if_else(grepl("^tt\\(", t), paste(r, "$\\times$ ln idade"), r)
}
linhas_n <- \(d, chave) d |>
  dplyr::distinct(.data[[chave]], eventos, n, cooperativas) |>
  dplyr::transmute(.data[[chave]], `Eventos / cooperativas-ano` = paste0(eventos, " / ", fmt(n))) |>
  tidyr::pivot_longer(-dplyr::all_of(chave), names_to = "termo") |>
  tidyr::pivot_wider(names_from = dplyr::all_of(chave), values_from = value)

retiradas <- purrr::imap_chr(principal, \(a, nome) {
  v <- sem_variacao(a$dados, causas[[nome]], base_vars)
  paste0(c(liquidacao = "liquidação", incorporacao = "incorporação")[[nome]], ": ",
         if (length(v)) tolower(paste(rot[v], collapse = ", ")) else "nenhuma")
})
tab_cox <- cox |>
  dplyr::filter(!grepl("^regime", termo)) |>
  dplyr::mutate(col = paste(modelo, especificacao, sep = "|"))
cols_cox <- c("liquidacao|proporcional", "incorporacao|proporcional", "liquidacao|com interacao no tempo", "incorporacao|com interacao no tempo")
tab_cox |>
  dplyr::mutate(valor = razao(coef, p), termo = rotular(termo)) |>
  dplyr::select(termo, col, valor) |>
  tidyr::pivot_wider(names_from = col, values_from = valor, values_fill = "--") |>
  dplyr::bind_rows(linhas_n(tab_cox, "col")) |>
  dplyr::select(termo, dplyr::all_of(cols_cox)) |>
  tabela_tex(
    "tab_h6_cox.tex", "H6: riscos de saída por causa específica", "tab:h6-cox",
    paste(
      "& \\multicolumn{2}{c}{Proporcional} & \\multicolumn{2}{c}{Com interação no tempo} \\\\",
      "Variável (y - 1) & Liquidação & Incorporação & Liquidação & Incorporação"
    ),
    "lrrrr",
    paste(
      "Razão de riscos (exp do coeficiente) do modelo de Cox por causa específica, 2003--2024, com a idade como escala de tempo",
      "e entrada tardia; p entre parênteses, com erros-padrão robustos agrupados por cooperativa. O evento concorrente é tratado",
      "como censura. Todas as especificações incluem o regime regulatório. Colunas 3 e 4: variáveis cuja proporcionalidade é",
      "rejeitada a 1\\% (Grambsch e Therneau, 1994) interagidas com o log da idade. Proporções de aberturas acumuladas até y - 1;",
      "entradas no município-sede em y - 1. Razões winsorizadas a 1\\% e 99\\% por ano. Retiradas do modelo da causa por terem",
      paste0("menos de cinco eventos com valor diferente de zero (", paste(retiradas, collapse = "; "), ").")
    ),
    dir = dir_h6, fonte = "\\footnotesize", espaco = "2pt"
  )

nota_rob <- c(
  liquidacao_estrita = "Liquidação estrita: ausência de balancete e outras formas tratadas como censura.",
  janelas_3a = "Janelas de 3 anos: entradas de cooperativas de y - 3 a y - 1 e aumento de agências de y - 4 a y - 1, de 2006 em diante.",
  estratos_regime = "Estratos por regime: risco de base próprio de cada regime regulatório, em vez do regime como covariável.",
  sem_reposicionadas = "Sem reposicionadas: saídas cuja data formal é mais de um ano posterior ao último balancete tratadas como censura.",
  sem_crescimento = "Sem crescimento: sem o crescimento do ativo, que exige três balancetes e exclui as cooperativas mais jovens."
)
rot_rob <- c(
  liquidacao_estrita = "Liq. estrita", janelas_3a = "Janelas de 3 anos", estratos_regime = "Estratos por regime",
  sem_reposicionadas = "Sem reposicionadas", sem_crescimento = "Sem crescimento"
)
tab_rob <- robustez |> dplyr::filter(!grepl("^regime", termo))
purrr::iwalk(c(liquidacao = "liquidação", incorporacao = "incorporação"), \(rotulo, causa) {
  d <- dplyr::filter(tab_rob, modelo == causa)
  esp <- intersect(names(rot_rob), unique(d$especificacao))
  d |>
    dplyr::mutate(valor = razao(coef, p), termo = rotular(termo)) |>
    dplyr::select(termo, especificacao, valor) |>
    tidyr::pivot_wider(names_from = especificacao, values_from = valor, values_fill = "--") |>
    dplyr::bind_rows(linhas_n(d, "especificacao")) |>
    dplyr::select(termo, dplyr::all_of(esp)) |>
    tabela_tex(
      paste0("tab_h6_robustez_", causa, ".tex"), paste("H6: robustez do risco de", rotulo),
      paste0("tab:h6-robustez-", causa),
      paste("Variável (y - 1) &", paste(rot_rob[esp], collapse = " & ")),
      paste0("l", strrep("r", length(esp))),
      paste("Como na Tabela~\\ref{tab:h6-cox}, coluna", if (causa == "liquidacao") "1." else "2.", paste(nota_rob[esp], collapse = " ")),
      dir = dir_h6, fonte = "\\footnotesize", espaco = "3pt"
    )
})

sub_cols <- c("2017-2024 central", "2019-2024 central", "2017-2024 completo", "2019-2024 completo")
sub |>
  dplyr::filter(!grepl("^regime", termo)) |>
  dplyr::mutate(valor = razao(coef, p), termo = rotular(termo)) |>
  dplyr::select(termo, especificacao, valor) |>
  tidyr::pivot_wider(names_from = especificacao, values_from = valor, values_fill = "--") |>
  dplyr::bind_rows(
    linhas_n(sub, "especificacao"),
    sub |>
      dplyr::distinct(especificacao, eventos_por_variavel) |>
      dplyr::transmute(especificacao, termo = "Eventos por variável", value = fmt(eventos_por_variavel, 1)) |>
      tidyr::pivot_wider(names_from = especificacao, values_from = value)
  ) |>
  dplyr::select(termo, dplyr::all_of(sub_cols)) |>
  tabela_tex(
    "tab_h6_sub.tex", "H6: risco de incorporação no período recente", "tab:h6-sub",
    paste(
      "& \\multicolumn{2}{c}{Controles centrais} & \\multicolumn{2}{c}{Controles completos} \\\\",
      "Variável (y - 1) & 2017--2024 & 2019--2024 & 2017--2024 & 2019--2024"
    ),
    "lrrrr",
    paste(
      "Como na Tabela~\\ref{tab:h6-cox}, coluna 2. Controles centrais: porte, PL/ativo, ROA, liquidez, sistema de três níveis,",
      "crescimento do ativo e ausência de abertura, para manter ao menos dez eventos por variável (Peduzzi et al., 1995);",
      "controles completos: os da Tabela~\\ref{tab:h6-cox}, sem a livre admissão, quase universal no período. Heterogeneidade:",
      "1 menos o índice de Herfindahl-Hirschman das participações da pessoa física e dos nove setores de atividade da pessoa",
      "jurídica na carteira (IF.data, dezembro). Cooperados: cadastro do Bacen, a partir de 2016. A liquidação não é estimada no",
      "período (menos de 40 eventos com as variáveis observadas)."
    ),
    dir = dir_h6, fonte = "\\footnotesize", espaco = "2pt"
  )

incidencia |>
  dplyr::mutate(valor = paste0(fmt(100 * incidencia, 1), " [", fmt(100 * li, 1), "; ", fmt(100 * ls, 1), "]")) |>
  dplyr::select(idade, evento, valor) |>
  tidyr::pivot_wider(names_from = evento, values_from = valor) |>
  dplyr::mutate(idade = fmt(idade)) |>
  tabela_tex(
    "tab_h6_incidencia.tex", "H6: incidência acumulada de cada forma de saída por idade", "tab:h6-incidencia",
    "Idade (anos) & Liquidação (\\%) & Incorporação (\\%)", "lrr",
    paste(
      "Estimador não paramétrico da incidência acumulada com riscos competitivos, com entrada tardia na idade em 31/12 do ano anterior ao primeiro intervalo (2003--2024);",
      "intervalo de confiança de 95\\% entre colchetes. A incidência acumulada condiciona-se à sobrevivência até a entrada na amostra."
    ),
    dir = dir_h6
  )

print(ph |> dplyr::filter(termo == "GLOBAL" | p < 0.01), n = Inf)
print(nao_prop)
