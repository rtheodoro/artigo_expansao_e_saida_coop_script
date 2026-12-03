# Expansão territorial e saída das cooperativas de crédito brasileiras (scripts)

Código e bases do artigo derivado da tese de doutorado de Ricardo Theodoro (FEA-RP/USP), *Padrão de expansão geográfica das cooperativas de crédito brasileiras*. A hipótese sobre a saída (H6 da tese) foi retirada da tese em 30/11/2026 e será desenvolvida neste artigo depois da entrega (11/12/2026).

**Texto do artigo:** [rtheodoro/artigo_expansao_e_saida_coop_texto](https://github.com/rtheodoro/artigo_expansao_e_saida_coop_texto).

## Hipótese (versão da tese)

**H1 – Determinantes da saída.** O risco de saída da cooperativa é maior quando o crescimento do quadro social é baixo nos primeiros anos, quando a heterogeneidade do quadro aumenta no estágio de crescimento, quando a expansão concentra saltos distantes, sobreposição à própria rede e entradas após rival, e quando outras instituições entram no município-sede; os determinantes diferem entre liquidação e incorporação.

## Scripts

Executar a partir da raiz do repositório, no terminal:

```bash
Rscript scripts/0_verificar_pacotes.R
Rscript scripts/6_hipoteses/6_20_h6_bases.R      # monta o painel cooperativa-ano (output/h6/h6_painel.parquet)
Rscript scripts/6_hipoteses/6_21_h6_estimacao.R  # estimação e tabelas (output/h6)
```

| Script | O que faz |
|---|---|
| `6_20_h6_bases.R` | Painel cooperativa-ano com idade, evento (liquidação, incorporação ou censura), covariáveis em t − 1, proporções de saltos distantes, sobreposições e entradas após rival, entrada de outras instituições no município-sede, heterogeneidade da carteira e cooperados |
| `6_21_h6_estimacao.R` | Incidência acumulada (Aalen–Johansen), Cox por causa específica com `survival::tt()`, robustezes, submodelos de 2017–2024 e 2019–2024 e Fine e Gray |
| `0_utils/` | Parâmetros, indicadores de balancete, trajetória e formatação de tabelas (cópia da tese) |

Convenções: R com pipe nativo `|>` e `pacote::funcao()`, sem `library()`.

## Bases

| Arquivo | Origem no pipeline da tese |
|---|---|
| `output/painel/cooperativa_ano.parquet` | Balancetes do Bacen por cooperativa-ano |
| `output/classificacao/saida_cooperativas.parquet` | Forma e data de saída (Unicad, cadastro do Bacen, RFB) |
| `output/classificacao/incorporacoes_eventos.parquet` | Eventos de incorporação |
| `output/expansao/trajetoria_aberturas.parquet` | Aberturas e classe da trajetória (salto distante) |
| `data/data_tidy/cc_ativa_*_coop.parquet` | Carteira por setor (IF.data), para a heterogeneidade |
| `output/h6/h6_painel.parquet` | Painel pronto para o `6_21` (rodada de 29/11/2026) |
| `output/h3/aberturas_h3.parquet`, `output/h3/painel_municipio_h3.parquet` | **Não incluídos** (gerados pelos scripts `6_06` e `6_10` da tese); necessários só para refazer o `6_20` |

O `6_21` roda só com o `h6_painel.parquet` incluído; as saídas reproduzem as tabelas da tese. Para refazer o `6_20`, copiar os dois arquivos de `output/h3` gerados pelo pipeline da tese.

## Origem

- Scripts da tese: [rtheodoro/tese_expansao_scripts](https://github.com/rtheodoro/tese_expansao_scripts), branch `backup-seis-hipoteses-20261202`.
- Texto da tese: [rtheodoro/tese_expansao_texto](https://github.com/rtheodoro/tese_expansao_texto), branch `backup-seis-hipoteses-20261202`.
