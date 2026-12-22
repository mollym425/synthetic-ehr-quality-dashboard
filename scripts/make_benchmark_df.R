library(tidyverse)

benchmarks <- tibble(
  metric = c(
    "BP Control",
    "A1C Poor Control",
    "Obesity",
    "Elevated PHQ"
  ),
  benchmark_source = c(
    "Healthy People 2030 HDS-05",
    "Healthy People 2030 D-03",
    "NCHS NHANES",
    "NCHS NHANES"
  ),
  geography = c(
    "United States",
    "United States",
    "United States",
    "United States"
  ),
  year = c(
    "2030 target",
    "2030 target",
    "2021-2023",
    "2021-2023"
  ),
  benchmark_value = c(
    18.9,
    11.6,
    40.3,
    13.1
  ),
  benchmark_type = c(
    "National target",
    "National target",
    "National prevalence",
    "National prevalence"
  ),
  notes = c(
    "Adults with hypertension whose BP is controlled; HP2030 uses <130/<80 definition, so compare cautiously.",
    "Adults with diagnosed diabetes who have A1C >9%; lower is better.",
    "Adults age 20+ with obesity.",
    "Adolescents and adults age 12+ with PHQ score >=10."
  )
)

write_csv(benchmarks, "../data/processed/benchmarks.csv")
