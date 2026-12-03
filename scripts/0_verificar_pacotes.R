# Pacotes usados no pipeline da tese ----
# Uso, a partir da raiz do repositório:
#   Rscript scripts/0_verificar_pacotes.R             # lista instalados e ausentes
#   Rscript scripts/0_verificar_pacotes.R --instalar  # instala os ausentes
#   Rscript scripts/0_verificar_pacotes.R --instalar --todos  # inclui downloads e mapas interativos
# Levantamento de 18/11/2026: todas as chamadas pacote::funcao() e library() em scripts/.
# Pacotes base (base, stats, utils, grid, parallel) não entram na lista.
# No Linux, sf requer as bibliotecas de sistema GDAL, GEOS e PROJ
# (Ubuntu: sudo apt install libgdal-dev libgeos-dev libproj-dev libudunits2-dev).

pacotes <- list(
  nucleo = c(
    "arrow", "collapse", "data.table", "dplyr", "forcats", "fs", "lubridate", "purrr",
    "readr", "readxl", "rlang", "stringi", "stringr", "tibble", "tidyr", "withr", "janitor"
  ),
  espacial = c("sf", "geobr", "censobr", "geosphere", "RANN", "spdep", "ggplot2"),
  estimacao = c(
    "MASS", "survival", "lme4", "car", "sandwich", "lmtest", "clubSandwich",
    "numDeriv", "strucchange"
  ),
  geocodificacao = c("geocodebr"),
  downloads = c("bacenR", "basedosdados", "rbcb", "httr2", "dotenv"),
  mapas_interativos = c("leaflet", "leaftime", "htmlwidgets", "htmltools", "geojsonio")
)

descricao <- c(
  nucleo = "Núcleo do pipeline (todos os scripts)",
  espacial = "Dados e operações espaciais, mapas estáticos",
  estimacao = "Estimação das hipóteses",
  geocodificacao = "Geocodificação (2_03, 2_04; só se os Parquet geocodificados não existirem)",
  downloads = "Downloads (baixar = TRUE / --baixar; os Parquet versionados dispensam)",
  mapas_interativos = "Mapas interativos 7_01 e 7_02 (fora do executor)"
)

args <- commandArgs(trailingOnly = TRUE)
instalar <- "--instalar" %in% args
todos <- "--todos" %in% args

# Só R base daqui em diante: o script precisa rodar num computador sem nenhum pacote.
instalado <- \(p) nzchar(system.file(package = p))

situacao <- data.frame(
  grupo = rep(names(pacotes), lengths(pacotes)),
  pacote = unlist(pacotes, use.names = FALSE)
)
situacao$instalado <- vapply(situacao$pacote, instalado, logical(1))
situacao$versao <- ifelse(
  situacao$instalado,
  vapply(situacao$pacote, \(p) if (instalado(p)) as.character(utils::packageVersion(p)) else "", character(1)),
  "AUSENTE"
)

cat("R", as.character(getRversion()), "\n")
for (g in names(pacotes)) {
  s <- situacao[situacao$grupo == g, ]
  cat("\n==", descricao[[g]], "\n")
  cat(sprintf("  %-14s %s\n", s$pacote, s$versao), sep = "")
}

opcionais <- c("downloads", "mapas_interativos")
ausentes <- situacao$pacote[!situacao$instalado & (todos | !situacao$grupo %in% opcionais)]

cat("\nAusentes", if (!todos) " (sem downloads e mapas interativos; --todos os inclui)", ": ",
    if (length(ausentes) == 0) "nenhum" else paste(ausentes, collapse = ", "), "\n", sep = "")

if (instalar && length(ausentes) > 0) {
  repos <- "https://cloud.r-project.org"
  cran <- setdiff(ausentes, names(github))
  if (length(cran) > 0) utils::install.packages(cran, repos = repos)  
  falta <- ausentes[!vapply(ausentes, instalado, logical(1))]
  cat("\nAinda ausentes: ", if (length(falta) == 0) "nenhum" else paste(falta, collapse = ", "), "\n", sep = "")
} else if (length(ausentes) > 0) {
  cat("Para instalar: Rscript scripts/0_verificar_pacotes.R --instalar\n")
}
