# simulate_pop() engine validation

gstudio 1.17.0, 2026-12-04, 20 replicates per arm (realized m: 40).  Written by `validation/simulate_pop_engines.R`.

Expected: Ne about 20.5 (wright_fisher) and 39 (equal_family) for N = 20; F_ST ratio (simulated / exact island recursion, 10 demes of 20, Nm = 1) near 1; realized m = 0.08.  Drift in isolated demes does not involve the migration model.

| engine | migration | mating | Ne (SE) | F_ST ratio (SE) | realized m (SE) |
|---|---|---|---|---|---|
| data.frame | individual | wright_fisher | 20.7 (0.3) | 1.171 (0.014) | 0.0774 (0.0016) |
| matrix | individual | wright_fisher | 20.4 (0.2) | 1.169 (0.017) | 0.0782 (0.0013) |
| data.frame | parental | wright_fisher |  | 1.015 (0.013) | 0.0821 (0.0013) |
| matrix | parental | wright_fisher |  | 1.018 (0.013) | 0.0798 (0.0016) |
| data.frame | individual | equal_family | 38.8 (0.8) | 1.339 (0.017) | 0.0777 (0.0011) |
| matrix | individual | equal_family | 38.9 (0.6) | 1.337 (0.014) | 0.0819 (0.0014) |
| data.frame | parental | equal_family |  | 1.308 (0.017) | 0.0815 (0.0014) |
| matrix | parental | equal_family |  | 1.302 (0.019) | 0.0806 (0.0015) |

## Speed, 25 demes of 100 diploids, 20 loci, wright_fisher

| engine | migration | seconds per generation |
|---|---|---|
| data.frame | individual | 0.0731 |
| data.frame | parental | 0.0688 |
| matrix | individual | 0.0020 |
| matrix | parental | 0.0020 |

Population Graph of one census: 0.589 s from the data.frame (`to_mv()` on locus columns), 0.026 s from the genotype_matrix.  One census as an .rds file: 22 KB (data.frame), 20 KB (genotype_matrix).
