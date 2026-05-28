# List of variations for dynamic branching
variants <- tibble(
  variant = c(
    "_aggregated",
    "_mask",
    "_distancing",
    "_vaccination",
    "_costs",
    "_media_attitude",
    "_media_trust",
    "_media_risk"
  ),
  name = c(
    "Aggregated",
    "Mask",
    "Distancing",
    "Vaccination",
    "Costs",
    "Media Attitude",
    "Media Trust",
    "Media Risk"
  ),
  output_file = c(
    "reports/SEM_report_aggregated.html",
    "reports/SEM_report_mask.html",
    "reports/SEM_report_distancing.html",
    "reports/SEM_report_vaccination.html",
    "reports/SEM_report_costs.html",
    "reports/SEM_report_media_attitude.html",
    "reports/SEM_report_media_trust.html",
    "reports/SEM_report_media_risk.html"
  )
)

# List of variations for dynamic branching
contexts <- tibble(
  context = c(
    "Household_Mask",
    "Household_Distancing",
    "Household_Vaccination",
    "Friends_Mask",
    "Friends_Distancing",
    "Friends_Vaccination",
    "Work_Mask",
    "Work_Distancing",
    "Work_Vaccination",
    "Country_Mask",
    "Country_Distancing",
    "Country_Vaccination"
  ),
  name = c(
    "Household - Mask",
    "Household - Distancing",
    "Household - Vaccination",
    "Friends - Mask",
    "Friends - Distancing",
    "Friends - Vaccination",
    "Work - Mask",
    "Work - Distancing",
    "Work - Vaccination",
    "Country - Mask",
    "Country - Distancing",
    "Country - Vaccination"
  ),
  output_file = c(
    "reports/IRF_report_household_mask.html",
    "reports/IRF_report_household_distancing.html",
    "reports/IRF_report_household_vaccination.html",
    "reports/IRF_report_friends_mask.html",
    "reports/IRF_report_friends_distancing.html",
    "reports/IRF_report_friends_vaccination.html",
    "reports/IRF_report_work_mask.html",
    "reports/IRF_report_work_distancing.html",
    "reports/IRF_report_work_vaccination.html",
    "reports/IRF_report_country_mask.html",
    "reports/IRF_report_country_distancing.html",
    "reports/IRF_report_country_vaccination.html"
  )
)