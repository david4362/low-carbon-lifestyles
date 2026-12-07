# Reviewer Response Draft

**Manuscript:** *Low-carbon lifestyles show substantially lower emissions with no sign of rebound*
**Status:** Draft for author review. The revised LaTeX source and SI are in progress; several data-dependent points below remain open. The editor's SharePoint revision table could not be accessed without organisational sign-in, so this is not yet a substitute for completing that table.

## Editor

**Novel insight beyond previous work.** We have narrowed the novelty claim. The revision now acknowledges prior Nordic household-rebound work, including Ottelin, Heinonen and Junnila (2017), as well as recent transaction and footprint comparisons. The contribution is framed as transaction-derived spending linked to registry and survey data, compared with an explicit proportional re-spending benchmark and examined alongside ESI associations. We no longer claim that the design is superior to prior studies or that it establishes within-person rebound.

**Support for rebound conclusions, cross-sectional design, and savings.** The title, abstract, Results, and Discussion now describe cross-sectional associations and state that the study cannot identify within-person or causal effects of adopting a lifestyle. We replace “no sign/absence of rebound” with the narrower finding that estimates for car-free and flight-free participants fall below the proportional benchmark; the intervals still allow modest positive non-focal effects. We clarify that the benchmark is built from adjusted between-group spending differences and is not a measured release of funds. The data do not show whether any difference is saved, invested, used to repay debt, or spent later, and do not capture second-tier effects through lending or investment.

**Methods and statistical transparency.** The SI now reports the Equation 1 lifestyle estimates with HC3 SEs, 95% CIs, p-values, R-squared, and complete-case N. Full model-term exports, including control coefficients and model-fit statistics, are identified as separate CSV supplements. The Methods and SI distinguish recorded transaction-value classification from verified coverage of all household spending, and explain the shared self-report basis of the meat-free indicator and grocery-emissions calibration. The SI is provided as a standalone document, not only in an archive.

## Reviewer 2

1. **“No sign of rebound” is too strong.** We agree and have changed the title, abstract, and body. We report benchmark exclusion for the two mobility contrasts, not the absence of all rebound. The confidence intervals allow modest positive non-focal differences, and the meat-free benchmark is close to zero.

2. **Transaction data, self-report, and validation.** We clarify that spending is observed in linked bank records but merchant categories and emission intensities are estimated; diet is self-reported and used both to define meat-free status and calibrate grocery intensity. The 90% rule applies to categorised value within observed records. It is not independent validation of 90% total household coverage. The aviation recategorisation and uncategorised-share sensitivity analyses are internal robustness checks, not a gold-standard transaction audit.

3. **Other cards and flight purchases.** We now state that an unlinked card may be absent or visible only as a credit-card transfer. Excluding 14 households with observed transfers above 30% of spending does not verify that all remaining cards/accounts are linked. The current data do not establish whether flights paid through unlinked cards were captured.

4. **Comparison with Ottelin et al. (2017).** We acknowledge the prior Nordic study and have removed the implication that our design is superior. We position this paper's contribution as the transaction/registry/survey linkage and explicit proportional re-spending benchmark, while noting that the cross-sectional design cannot identify individual rebound.

5. **Diet and food budget.** Grocery transactions do not identify meat products or quantities. The SI now explains the survey-based diet calibration and notes that the diet indicator and emissions calibration share self-reported inputs. The estimated focal grocery-spending difference for meat-free participants is +518 SEK/year (HC3 SE 1,575; p = 0.742). This imprecise estimate is not evidence that food budgets are equal.

6. **Savings and second-tier rebound.** We now state that the study does not observe disposition of unspent funds, savings balances, investment, or lending-mediated emissions. These are explicit limitations and priorities for longitudinal or quasi-experimental work, not effects estimated here.

7–8. **Households with children and single-adult restriction.** We clarify that “one-adult household” can include children up to age 14. The outcome is the participant-linked household account bundle, not per-capita child emissions. Spending by children on linked accounts and costs paid by a non-resident parent or an unlinked account are not separately observed. We state that the sample cannot establish patterns for multi-adult households and avoid treating the one-adult restriction as a population-wide result.

## Reviewer 3

- **Cross-sectional design and causal interpretation:** The abstract and Introduction now state the design and estimand upfront. The Results and Discussion use between-participant association language, not adoption-effect language.
- **ESI interpretation:** We distinguish the ESI main effect from the ESI-by-lifestyle interaction. The high/low ESI figures compare predicted values with a common ESI-neutral non-adopter reference; those contrasts do not by themselves establish that ESI changes emissions among adopters. The interaction is the direct test of that claim and is not significant.
- **Meat identification:** We explain that supermarket transaction categories do not reveal product-level meat purchases; grocery intensity is calibrated with the app's self-reported diet information.
- **Descriptives and sample flow:** The SI reports monthly spending, income, emissions, sociodemographics, recruitment funnel, response/retention counts, and lifestyle shares. We add the non-mutually-exclusive lifestyle overlaps and state that sample shares are not national prevalence estimates.
- **Regression reporting:** The SI now includes the headline additive-model lifestyle coefficients, HC3 SEs, 95% CIs, p-values, R-squared, and complete-case N. Full additive CSV exports include all model terms. The main and SI distinguish emissions from spending.
- **Re-spending example and figure interpretation:** The Results gives a numerical car-free example: 18,579 SEK adjusted focal-domain spending gap multiplied by 0.0138 kg CO2e/SEK non-focal intensity gives a 256 kg CO2e benchmark. Figure captions clarify that negative plotted values are differences from a reference, not negative absolute emissions.
- **Demand response and the law of demand:** We do not dispute that a lower effective price can increase demand for the same service. The revision distinguishes this service-demand response from the separate question of whether income associated with foregoing a whole domain is reallocated to other goods. It also notes that holding total consumption expenditure fixed is a model closure, not evidence about the household saving decision.

## Author Actions Still Needed

1. Run `82_account_coverage.R` in the TRE and review its outputs. The existing script examines reported connected-account counts, account-count balance by lifestyle/ESI, and spending-to-income restrictions, but it has not been run for this revision. Do not describe it as a validated audit of every card or household purchase.
2. If available, provide an independent audit of app/account linkage and category accuracy (for example, receipt or bank-statement validation for a disclosed sample), especially for air travel paid on credit cards. Otherwise keep this as an explicit limitation.
3. Decide whether to retain “second-tier rebound” as a brief limitation or add a carefully scoped literature paragraph; no savings/investment emissions are estimated here.
4. Verify all numbers and wording against the final TRE run and current result exports, particularly that reported complete-case model N is 1,296 while the eligible analytical sample is 1,297.
5. Review the statistical-reporting checklist directly. The Nature guidelines URL redirected to an identity-provider page in this environment, so journal-specific requirements beyond the supplied editor letter have not been independently checked.
6. Complete the editor's protected SharePoint revision table and upload the clean manuscript, marked-up manuscript, standalone SI PDF, and standalone CSV supplements. The SharePoint document requires an authorised login and was inaccessible here.
7. Confirm with co-authors that the original title is retained while the abstract and body use the narrower, benchmark-specific interpretation.
