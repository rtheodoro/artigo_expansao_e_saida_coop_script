# Funções de trajetória de expansão (eixo 1: relação da abertura com a própria rede) ----
#
# Referências da classificação:
# - Ohls, J. C.; Pines, D. (1975). Discontinuous urban development and economic
#   efficiency. Land Economics, 51(3), 224-234. Salto (leapfrog) definido de forma
#   relativa: ocupação que deixa área vaga entre a nova unidade e a área existente.
# - Glockmann, M. et al. (2022). Quantitative evidence for leapfrogging in urban
#   growth. Environment and Planning B, 49(1), 352-367. O salto é identificado pela
#   distribuição das distâncias à área existente, como domínio distante dela.
# - Holmes, T. J. (2011). The diffusion of Wal-Mart and economies of density.
#   Econometrica, 79(1), 253-302. Padrão de referência contíguo; o salto é o desvio.
# - Tukey, J. W. (1977). Exploratory data analysis. Limite superior Q3 + 1,5 IQR.
# - Hägerstrand, T. (1967). Innovation diffusion as a spatial process.
#   Difusão por contágio (vizinhança) vs. hierárquica.
# - IBGE (2017). Regiões geográficas imediatas: critério alternativo de salto.
# - Abras, A. et al. (2026). Lakes and deserts: understanding bank presence in Brazil.
#   Journal of Economics and Business, 138, 106260. Critério alternativo de 20 km.

# Regimes regulatórios: intervalos em que vigora a mesma regra sobre onde a cooperativa
# pode instalar dependências (Seção "Dados e período de análise" da tese).
# - principal: Res. CMN 3.859 (27/05/2010), Res. CMN 4.072 (26/04/2012), LC 196 (24/08/2022).
#   São os três marcos com justificativa institucional nas regras de localização.
# - com_2015 (robustez): acrescenta só o corte de 05/08/2015 (Res. CMN 4.434). A norma
#   não altera as regras de localização; 2015 entra como possível quebra estrutural
#   observada nos dados, para verificar se os resultados atribuídos a 2010, 2012 e 2022
#   se mantêm (decisão de 06/11/2026, com o orientador).
# - desdobrado (robustez): acrescenta Res. CMN 3.106 (25/06/2003, livre admissão) e
#   Res. CMN 4.434 (05/08/2015). A livre admissão também é tratada no nível da
#   cooperativa (livre_admissao no painel, 3_03), pois a adoção é escalonada.
# - agregado (robustez): postos restritos à área de atuação (até 26/04/2012) e postos por
#   comunicação ao Bacen (a partir de 26/04/2012); evita comparar os regimes curtos de
#   2010-2012 e 2022-2024.
cortes_regime <- list(
  principal = c(
    "1_ate_2010" = "2000-01-01", "2_2010_2012" = "2010-05-27",
    "3_2012_2022" = "2012-04-26", "4_desde_2022" = "2022-08-24"
  ),
  com_2015 = c(
    "1_ate_2010" = "2000-01-01", "2_2010_2012" = "2010-05-27", "3_2012_2015" = "2012-04-26",
    "4_2015_2022" = "2015-08-05", "5_desde_2022" = "2022-08-24"
  ),
  desdobrado = c(
    "1_ate_2003" = "2000-01-01", "2_2003_2010" = "2003-06-25", "3_2010_2012" = "2010-05-27",
    "4_2012_2015" = "2012-04-26", "5_2015_2022" = "2015-08-05", "6_desde_2022" = "2022-08-24"
  ),
  agregado = c("1_ate_2012" = "2000-01-01", "2_desde_2012" = "2012-04-26")
)

regime_regulatorio <- function(data, versao = "principal") {
  inicios <- as.Date(cortes_regime[[versao]])
  names(cortes_regime[[versao]])[pmax(findInterval(data, inicios), 1L)]
}

# Coluna de cada versão nas bases de eventos e acrescenta todas as versões a uma base
coluna_regime <- \(versao) if (versao == "principal") "regime" else paste0("regime_", versao)

adicionar_regimes <- function(dados, data) {
  for (v in names(cortes_regime)) dados[[coluna_regime(v)]] <- regime_regulatorio(dados[[data]], v)
  dados
}

rotulos_versao <- c(
  principal = "Quatro regimes", com_2015 = "Cinco regimes (2015)",
  desdobrado = "Seis regimes", agregado = "Dois regimes"
)

# Rótulos com mês e ano dos cortes: os anos de corte (2003, 2010, 2012, 2015, 2022)
# pertencem a dois regimes; eventos são alocados pela data e dados anuais (balancete de
# dezembro), pelo regime vigente em 31/12.
rotulos_regime_todos <- c(
  "1_ate_2010" = "2000--mai./2010", "2_2010_2012" = "mai./2010--abr./2012",
  "3_2012_2022" = "abr./2012--ago./2022", "4_desde_2022" = "ago./2022--2024",
  "3_2012_2015" = "abr./2012--ago./2015", "4_2015_2022" = "ago./2015--ago./2022", "5_desde_2022" = "ago./2022--2024",
  "1_ate_2003" = "2000--jun./2003", "2_2003_2010" = "jun./2003--mai./2010", "3_2010_2012" = "mai./2010--abr./2012",
  "4_2012_2015" = "abr./2012--ago./2015", "5_2015_2022" = "ago./2015--ago./2022", "6_desde_2022" = "ago./2022--2024",
  "1_ate_2012" = "2000--abr./2012", "2_desde_2012" = "abr./2012--2024"
)

# Início e fim de cada regime (fim = início do seguinte; o último vai até 2025-01-01)
regimes_tabela <- function(versao = "principal") {
  inicios <- as.Date(cortes_regime[[versao]])
  tibble::tibble(
    versao = versao,
    regime = names(cortes_regime[[versao]]),
    inicio = inicios,
    fim = c(inicios[-1], as.Date("2025-01-01"))
  )
}

# Posição de cada abertura em relação à rede própria em funcionamento na data de abertura.
# unidades: cnpj, cnpj_basico, id_matriz_filial, incorporacao (0 = sede/abertura,
#           1 = incorporação, 2 = cisão), data_inicio, data_fim (NA se ativa),
#           code_muni, code_immediate, lat, lon
# A rede inclui todas as unidades; só as aberturas (filial com incorporacao == 0) são
# classificadas e contam para a trajetória posterior.
# vizinhos: code_muni, code_muni_vizinho
posicao_na_rede <- function(unidades, vizinhos, data_referencia, janela_anos = 5) {
  viz <- split(vizinhos$code_muni_vizinho, vizinhos$code_muni)
  vizinhos_de <- \(m) viz[[as.character(m)]]

  unidades |>
    dplyr::filter(!is.na(data_inicio), !is.na(lat), !is.na(lon)) |>
    split(~cnpj_basico) |>
    purrr::map(\(u) {
      abertura <- u$id_matriz_filial == 2 & u$incorporacao == 0L
      f <- which(abertura)
      if (length(f) == 0) return(NULL)

      dist_km <- geosphere::distm(
        cbind(u$lon[f], u$lat[f]),
        cbind(u$lon, u$lat),
        fun = geosphere::distGeo
      ) / 1000

      ativa_antes <- outer(u$data_inicio[f], u$data_inicio, `>`) &
        outer(u$data_inicio[f], dplyr::coalesce(u$data_fim, as.Date("9999-12-31")), `<`)

      purrr::map(seq_along(f), \(k) {
        i <- f[k]
        previas <- which(ativa_antes[k, ])
        mun <- u$code_muni[i]
        mun_rede <- unique(u$code_muni[previas])
        viz_i <- vizinhos_de(mun)

        posteriores <- which(
          abertura &
            u$data_inicio > u$data_inicio[i] &
            u$data_inicio <= u$data_inicio[i] + lubridate::years(janela_anos) &
            u$code_muni %in% c(mun, viz_i)
        )

        tibble::tibble(
          cnpj = u$cnpj[i],
          cnpj_basico = u$cnpj_basico[i],
          data_abertura = u$data_inicio[i],
          code_muni = mun,
          n_unidades_rede = length(previas),
          dist_rede_km = if (length(previas)) min(dist_km[k, previas]) else NA_real_,
          novo_municipio = !mun %in% mun_rede,
          contigua = any(viz_i %in% mun_rede),
          nova_regiao_imediata = !u$code_immediate[i] %in% u$code_immediate[previas],
          trajetoria_censurada = u$data_inicio[i] + lubridate::years(janela_anos) > data_referencia,
          aberturas_entorno_posteriores = length(posteriores)
        )
      }) |>
        purrr::list_rbind()
    }) |>
    purrr::list_rbind() |>
    adicionar_regimes("data_abertura")
}

# Limite de Tukey (1977) sobre ln(distância à rede), entre as aberturas em
# municípios não atendidos. O limite é comum a todos os regimes regulatórios,
# para que a frequência de saltos possa ser comparada entre eles; um limite por
# regime tornaria essa frequência aproximadamente constante por construção.
# O limite na escala linear entra como critério alternativo. Também registra o
# percentil 95 da distância dos saltos distantes, usado no conjunto de escolha J_i
# da hipótese de salto territorial; é comum aos regimes porque alguns regimes têm
# poucos saltos.
limiares_salto <- function(posicoes) {
  d <- posicoes |>
    dplyr::filter(novo_municipio, dist_rede_km > 0) |>
    dplyr::pull(dist_rede_km)

  limite_tukey <- \(x) stats::quantile(x, 0.75) + 1.5 * stats::IQR(x)
  limiar_salto_km <- unname(exp(limite_tukey(log(d))))
  limiar_linear_km <- unname(limite_tukey(d))
  p95_salto_km <- stats::quantile(d[d > limiar_salto_km], 0.95, names = FALSE)

  posicoes |>
    dplyr::filter(novo_municipio, dist_rede_km > 0) |>
    dplyr::summarise(
      n_aberturas = dplyr::n(),
      n_saltos_sapo = sum(dist_rede_km > limiar_salto_km),
      .by = regime
    ) |>
    dplyr::mutate(
      limiar_salto_km = limiar_salto_km,
      limiar_linear_km = limiar_linear_km,
      p95_salto_km = p95_salto_km
    ) |>
    dplyr::arrange(regime)
}

# Classe principal e critérios alternativos de robustez.
# A distância precede a contiguidade porque, em municípios extensos (Região Norte),
# a fronteira comum é compatível com grandes distâncias entre as unidades.
classificar_trajetoria <- function(posicoes, limiares) {
  posicoes |>
    dplyr::left_join(dplyr::select(limiares, regime, limiar_salto_km, limiar_linear_km), by = "regime") |>
    dplyr::mutate(
      classe_trajetoria = dplyr::case_when(
        is.na(dist_rede_km) ~ "sem rede previa",
        !novo_municipio ~ "densificacao",
        # Contiguidade (fronteira com município da rede) prevalece sobre a distância
        # (decisão de 08/11/2026); nenhuma abertura contígua supera o limiar
        contigua ~ "mancha de oleo",
        # Valor interno mantido como "salto de sapo"; nos rótulos e no texto, "salto distante" (19/11/2026)
        dist_rede_km > limiar_salto_km ~ "salto de sapo",
        .default = "salto curto"
      ),
      salto = classe_trajetoria %in% c("salto curto", "salto de sapo"),
      trajetoria_pos_salto = dplyr::case_when(
        !salto | trajetoria_censurada ~ NA_character_,
        aberturas_entorno_posteriores > 0 ~ "cabeca de ponte",
        .default = "posto isolado"
      ),
      salto_sapo_tukey_linear = novo_municipio & dist_rede_km > limiar_linear_km,
      salto_sapo_regiao_imediata = novo_municipio & nova_regiao_imediata,
      salto_sapo_20km = novo_municipio & dist_rede_km > 20,
      salto_sapo_50km = novo_municipio & dist_rede_km > 50
    )
}
