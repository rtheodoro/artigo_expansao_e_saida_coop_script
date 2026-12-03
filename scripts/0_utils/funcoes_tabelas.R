# Formatação de números e tabelas LaTeX para o texto da tese ----
# Mesma estrutura das tabelas do 5_01 e do 5_02 (table [H], nota e fonte em \parbox).
# ajustar = TRUE reduz a tabela à largura do texto (\resizebox) apenas quando ela é mais larga.

fmt <- \(x, dig = 0) {
  dplyr::if_else(
    is.na(x), "--",
    formatC(x, format = "f", digits = dig, big.mark = ".", decimal.mark = ",")
  )
}

fmt_p <- \(p) dplyr::case_when(is.na(p) ~ "--", p < 0.001 ~ "<0,001", .default = fmt(p, 3))

tabela_tex <- function(
  dados, arquivo, legenda, rotulo, cabecalho, alinhamento, nota,
  fonte_dados = "Bacen e RFB", dir = "output/descritivas", fonte = "\\small", espaco = "4pt",
  ajustar = TRUE
) {
  linhas <- dados |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    purrr::pmap_chr(\(...) paste(c(...), collapse = " & ")) |>
    paste0(" \\\\")
  c(
    "\\begin{table}[H]",
    "  \\centering",
    paste0("  \\caption{", legenda, "}"),
    paste0("  \\label{", rotulo, "}"),
    paste0("  ", fonte),
    paste0("  \\setlength{\\tabcolsep}{", espaco, "}"),
    if (ajustar) "  \\resizebox{\\ifdim\\width>\\linewidth\\linewidth\\else\\width\\fi}{!}{%",
    paste0("  \\begin{tabular}{", alinhamento, "}"),
    "    \\hline",
    paste0("    ", cabecalho, " \\\\"),
    "    \\hline",
    paste0("    ", linhas),
    "    \\hline",
    paste0("  \\end{tabular}", if (ajustar) "%\n  }" else ""),
    "  \\par\\vspace{2pt}",
    paste0(
      "  \\parbox{\\linewidth}{\\footnotesize Nota: ", nota,
      " \\newline Fonte: elaboração própria com dados do ", fonte_dados, ".}"
    ),
    "\\end{table}"
  ) |>
    writeLines(file.path(dir, arquivo), useBytes = TRUE)
}

# Centra as colunas de uma matriz na média de cada grupo (efeito fixo), em R base.
# Substitui collapse::fwithin, para não depender de um pacote a mais; o resultado é o mesmo.
centrar_por_grupo <- function(m, f) {
  f <- as.integer(factor(f))
  m <- as.matrix(m)
  m - (rowsum(m, f, reorder = TRUE) / as.vector(table(f)))[f, , drop = FALSE]
}
