# Event-date update: federalizations and the BANAP first exit

**Scope:** main panel, 1996-2012; twenty loss-of-control states and five
retained-bank states; state and year FE; state-clustered standard errors.

## Changes to the event dictionary

| State | Bank | Selected event | First full post-event year | Later event (not treatment) |
|---|---|---|---|---|
| AM | BEA | Federalization 1999 (unchanged) | 2000 | Private auction 24 Jan 2002 |
| GO | BEG | Federalization 1999 (unchanged) | 2000 | Private auction 4 Dec 2001 |
| CE | BEC | Federalization 1999 (unchanged) | 2000 | Private auction 21 Dec 2005 |
| PI | BEP | Federalization 2000 (unchanged) | 2001 | Incorporation by Banco do Brasil 28 Nov 2008 |
| AP | BANAP | Extrajudicial liquidation **3 Sep 1997** (formerly ordinary liquidation 28 Jul 1999) | **1998** (formerly 2000) | Ordinary liquidation 28 Jul 1999 |

The four federalizations were already used in the project's metadata and
processed panel. Their later ownership changes affect interpretation only;
they do not become separate treatment events. The BCB confirms the BEP transfer
to the Union in March 2000. For AM, CE and GO, the exact legal share-transfer
date is still a question worth checking from original transfer instruments.

## Estimator consequences

With `treatment_lag = 1`, AP changes from cohort 2000 to cohort 1998. It
remains a liquidation event. The sample is unchanged at 425 observations,
25 states and 17 years. AP has only 1996 entirely before its selected
institutional event; 1997 is the reference/transition year, which may already
contain partial effects. This weakens AP's individual pre-trend support.

The comparison of the TWFE coefficient and Sun-Abraham ATT uses the same data,
reference year, clustering and model settings in both scenarios.

| Outcome | Method | AP 1999 estimate | AP 1997 estimate | Difference (new - old) |
|---|---|---:|---:|---:|
| Financial debt/GDP (percentage points) | TWFE | -2.1284 | -2.6533 | -0.5248 |
| Financial debt/GDP (percentage points) | Sun-Abraham | -3.0855 | -3.1659 | -0.0804 |
| Union debt/GDP (percentage points) | TWFE | -2.8166 | -3.1746 | -0.3580 |
| Union debt/GDP (percentage points) | Sun-Abraham | -3.0346 | -3.2748 | -0.2401 |
| 100 x log(financial debt/GDP) | TWFE | -6.3258 | -10.8081 | -4.4823 |
| 100 x log(financial debt/GDP) | Sun-Abraham | -5.1443 | -5.3044 | -0.1601 |

**Numerical verification note:** The archived R output was reproduced to
machine precision with an independent OLS calculation of the same TWFE and
Sun-Abraham cohort-interaction specifications, including fixest's default
state-cluster finite-sample correction. The updated estimates above were
calculated with the same verified numerical implementation. An R executable
was unavailable in the comparison environment, so the native R scripts were
not executed there. Run the R sensitivity script to regenerate results on your
machine. The figures and CSVs in `outputs/robustness/event_date_sensitivity/`
are independently checked numerical calculations, not native R exports.

For the financial-debt/GDP outcome, the revised TWFE p-value is 0.0804
(formerly 0.1553), while the revised Sun-Abraham p-value is 0.0529
(formerly 0.0726). Neither meets the conventional 5% threshold with
state-clustered standard errors. Results must not be interpreted as proof
of a causal effect without assessing parallel trends and co-occurring reforms.

## Files to run

```r
source("scripts/tests/01_verify_event_dates.R")
source("scripts/models/01_twfe.R")
source("scripts/models/02_sun_abraham.R")
source("scripts/03_compare_models.R")
source("scripts/robustness/08_event_date_sensitivity.R")
```

If old cached files are present and fail the validation check, run
`source("scripts/01_prepare_data.R")` before the commands above.

## Official historical sources

- [BCB, *Bancos estaduais: dos problemas crônicos ao PROES*, table 6,
  printed p. 59](https://www.bcb.gov.br/htms/public/BancosEstaduais/livro_bancos_estaduais.pdf):
  BANAP 3 Sep 1997 and 28 Jul 1999.
- [BCB, state-bank auction proceeds](https://www.bcb.gov.br/lid/gedes/receitasPrivatizacaodolares.ASP?frame=1&id=):
  BEG 4 Dec 2001 and BEA 24 Jan 2002.
- [BNDES desestatization history](https://www.bndes.gov.br/wps/portal/site/home/transparencia/desestatizacao/projetos-encerrados/historico):
  BEC auction 21 Dec 2005.
- [BCB/CMN, Ata 749, Voto 127/2002](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0749_CMN.pdf):
  BEP control transfer in March 2000.
- [Banco do Brasil, BEP incorporation](https://ri.bb.com.br/faq/incorporacao-bep/):
  28 November 2008.
