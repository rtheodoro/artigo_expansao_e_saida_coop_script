# Parâmetros e tabelas manuais compartilhados pelo pipeline ----
# Carregado por 0_executar_pipeline.R e pelos scripts que dependem destes valores.

data_referencia <- as.Date("2024-12-31")
anos_analise <- 2000:2024
mes_base_deflacao <- 202412

# Incorporações: filial da incorporadora registrada no mesmo endereço de uma unidade
# da incorporada, na janela em torno da data do evento (Unicad).
# Janela calibrada nos pares com endereço idêntico (2002-2024): defasagem mediana de
# 63 dias; [-180, 730] cobre 96% dos pares ([-180, 365] cobria 88%).
janela_incorporacao_dias <- c(-180, 730)
# Similaridade mínima entre nomes de logradouro (1 - Levenshtein / maior comprimento):
# mesmo número e logradouro parecido (grafia, abreviação); logradouro sem número
similaridade_logradouro <- 0.85
similaridade_logradouro_sem_numero <- 0.9
# Continuidade (critério principal desde 27/11/2026; 8_01): filial no mesmo município, sem
# pareamento pelo endereço, com evidência de que é a mesma unidade da incorporada: coordenadas
# a até dist_continuidade_m, com as duas geocodificadas no número; logradouro com similaridade
# >= similaridade_continuidade; ou o mesmo CEP, exceto o CEP geral do município (final 000)
dist_continuidade_m <- 200
similaridade_continuidade <- 0.7
precisoes_continuidade <- c("numero", "numero_aproximado")

abreviacoes_logradouro <- c(
  AV = "AVENIDA", R = "RUA", ROD = "RODOVIA", PCA = "PRACA", PC = "PRACA",
  TV = "TRAVESSA", AL = "ALAMEDA", EST = "ESTRADA"
)
romanos <- stats::setNames(as.character(1:20), as.character(utils::as.roman(1:20)))

normalizar_logradouro <- function(tipo, logradouro) {
  tipo <- normalizar(dplyr::coalesce(tipo, "")) |> stringr::str_replace_all("[^A-Z0-9 ]", " ") |> stringr::str_squish()
  tipo <- dplyr::coalesce(unname(abreviacoes_logradouro[tipo]), tipo)
  nome <- normalizar(dplyr::coalesce(logradouro, "")) |> stringr::str_replace_all("[^A-Z0-9 ]", " ") |> stringr::str_squish()
  nome <- stringr::str_remove(nome, paste0("^(", paste(c(names(abreviacoes_logradouro), abreviacoes_logradouro), collapse = "|"), ") "))
  nome <- vapply(strsplit(nome, " "), \(p) paste(dplyr::coalesce(unname(romanos[p]), p), collapse = " "), character(1))
  stringr::str_squish(paste(tipo, nome))
}

normalizar_numero <- function(numero) {
  inteiro <- suppressWarnings(as.integer(as.numeric(numero)))
  dplyr::if_else(
    is.na(inteiro),
    stringr::str_remove(stringr::str_remove_all(dplyr::coalesce(as.character(numero), ""), "\\D"), "^0+"),
    as.character(inteiro)
  )
}

similaridade_texto <- function(a, b) {
  1 - mapply(\(x, y) utils::adist(x, y)[1, 1], a, b, USE.NAMES = FALSE) / pmax(nchar(a), nchar(b), 1)
}

# Classe definida manualmente (prevalece sobre cadastro e nome)
classe_manual <- tibble::tribble(
  ~cnpj_basico , ~classe_manual
)

# Sistema da central de filiação, quando o nome não contém a marca do sistema.
# Preencher a partir de output/classificacao/filiacao_sem_sistema.csv.
filiacao_sistema_manual <- tibble::tribble(
  ~filiacao                  , ~sistema_manual ,
  "CCC ESTADO SP - CECRESP"  , "Sicoob"        , # Sicoob Central Cecresp
  "CCC ESTADO MG - CECREMGE" , "Sicoob"        , # Sicoob Central Cecremge
  "CCC DE GOIAS LTDA", "Sicoob", # 33.416.108 Sicoob Nova Central
  "CCC DO ESTADO DE SÃO PAULO", "Sicoob", # 63.917.579 Sicoob São Paulo
  "CCC DO RIO DE JANEIRO LTDA.", "Sicoob", # 14.568.725 Sicoob Unimais Rio
  "CCC BRASIL CENTRAL", "Unicred", # 4.243.780; filiadas Unicred até 2014; vira Central Sicoob Uni só em 2018
  "CCEC PLANALTO CENTRAL LTDA", "Sicoob", # 692.214 Sicoob Planalto Central
  "CCC MINAS GERAIS - CREDIMINAS", "Sicoob", # 25.683.434 Sicoob Central Crediminas
  "CCC NOROESTE BRASILEIRO LTDA.", "Credisis", # 4.632.856 Credisis Central
  "CCC URBANO", "Ailos", # 5.463.212 Cecred, atual Ailos
  "CCECM PROF.SAUDE NIVEL SUP.MG", "Unicred", # 184.068 Unicred Central Multirregional
  "CONFEDERACAO NAC DAS CCC SOL", "Cresol" # 10.398.952 Cresol Confederação
)
# Centrais sem sistema (permanecem Independente): Cecresul (3.618.104; "CCCM DO RIO
# GRANDE DO SUL", "CCCM DO RS, SC E PR"), Cecoop (5.790.149; "CENTRAL COOPERATIVA DE
# CRÉDITO NO ESTADO DO ESPÍRITO SANTO", "CENTRAL CECM ESP. SANTO") e Crehnor Central
# (5.879.577; "CCCR HORIZONTES NOVOS"). Correspondência pela razão social das centrais
# no cadastro do Bacen e na RFB, pela marca das filiadas e pela filiação em outros anos.

# Cooperativa sem sistema identificado em nenhum ano (nome, filiação ou RFB)
rotulo_independente <- "Independente"

padrao_central <- paste0(
  "COOPERATIVA CENTRAL|COOP\\.? CENTRAL|CENTRAL DAS COOPERATIVAS|",
  "CENTRAL DE COOPERATIVAS|CENTRAL COOPERATIVA|CONFEDERACAO"
)
padrao_excecao_central <- "(EMPREGADOS|SERVIDORES|FUNCIONARIOS) D[AO]S? COOPERATIVA CENTRAL"

sistemas <- c(
  Sicoob = "SICOOB",
  Sicredi = "SICREDI",
  Cresol = "CRESOL",
  Unicred = "UNICRED",
  Ailos = "AILOS|CECRED|VIACREDI",
  Uniprime = "UNIPRIME",
  Ascoob = "ASCOOB",
  Credisis = "CREDISIS"
)

normalizar <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    toupper() |>
    stringr::str_squish()
}

identificar_sistema <- function(x) {
  x <- normalizar(x)
  purrr::reduce2(
    names(sistemas),
    unname(sistemas),
    \(acc, nome, padrao) {
      dplyr::if_else(is.na(acc) & stringr::str_detect(x, padrao), nome, acc)
    },
    .init = rep(NA_character_, length(x))
  )
}

# Balancetes com ativo total inferior a R$ 1 (17/11/2026): valores implausíveis (4 cooperativas-ano,
# CNPJ básico 4160724 em 2000, 5296712 em 2021 e 2022, 5644916 em 2012), tratados como ausentes
# (Adams et al., 2019, Tabela 3, item 6; Leone et al., 2019, nota 5); ver funcoes_indicadores.R
ativo_minimo_plausivel <- 1
