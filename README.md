# Rprojects

Analyses written in R during my Statistics degree at UFPE.

## Efficiency of police patrol areas in Pernambuco (DEA)

**File:** [`Po_Qua_simp.R`](Po_Qua_simp.R) · **Data:** [`TabuModelo 1.xlsx`](TabuModelo%201.xlsx)

Data Envelopment Analysis (DEA) of the 26 Integrated Security Areas (AIS) of Pernambuco, month by month from January 2018 to December 2021 (1,248 AIS-month observations). It asks which areas turn their police resources into the most results, which areas are benchmarks for the others, and how much each inefficient area could improve.

This analysis is the basis of the paper ["Análise de fronteira não paramétricas em dados em painéis para a identificação de benchmarking estratégicos na gestão da segurança pública em Pernambuco"](https://proceedings.sbmac.org.br/sbmac/article/view/4465), presented at CNMAC XLIII (SBMAC, September 2024). See also [Frontier-Analysis-of-Police-Dispatchment-in-Pernambuco](https://github.com/Caleshi/Frontier-Analysis-of-Police-Dispatchment-in-Pernambuco).

### Model

| | Variables |
|---|---|
| **Inputs** | Officers (`Oficiais`), enlisted police (`Praça`), patrol vehicles (`Viaturas`) |
| **Outputs** | Warrants served, CVLI (intentional violent lethal crimes), CVP (violent property crimes), illegal gun possession, drug trafficking |
| **Specification** | Output-oriented, variable returns to scale (VRS), `Benchmarking::dea()` |

Outputs get `+ 0.1` to avoid zeros. Efficiency scores are reported as `1 / Farrell` so they range from 0 to 1, where 1 means the AIS-month is on the frontier. Missing January 2018 staffing is filled from February, and months with zero vehicles are filled with the next observed value (`zoo::na.locf`).

### What the script computes

1. Efficiency of every AIS-month against the full 2018 to 2021 frontier, and by year.
2. Share of observations in each efficiency range (below 0.25, 0.25 to 0.5, 0.5 to 0.75, 0.75 to 1, and 1).
3. Most and least efficient AIS per year (top 10% and bottom 5 to 10%).
4. Year with the largest and smallest spread of efficiency.
5. Improvement potential per output, `(1 − score) × output`, summed by year.
6. Peer units (benchmarks) for each inefficient AIS-month, with `peers()`.
7. Frontier plots with `dea.plot()`.

Results are written to `results_eff` (an Excel file, despite the `.csv` name in the script).

### How to run

R 4.x with:

```r
install.packages(c("Benchmarking", "car", "readxl", "writexl", "dplyr", "zoo"))
```

The script reads and writes files using absolute paths from my own computer (lines 8, 227 and 228). Change them to the folder where you cloned this repository, then run it with `source("Po_Qua_simp.R")` or step by step in RStudio.

### Data

`TabuModelo 1.xlsx` holds the monthly police staffing and activity counts per AIS that feed the model.

## License

See [LICENSE](LICENSE).
