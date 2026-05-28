library(seminr)

# Function to create a modified model with specific MeasuresSelf indicator
create_model_costs <- function(indicator) {
  
  sm <- relationships(
    paths(
      from = c(
        "RiskPerception",
        "Attitude",
        "CostsSelfOneTime",
        "CostsSelfRecurring",
        "TrustInInstitutions",
        "SocialInfluence",
        "MediaFrequency"
      ),
      to = "MeasuresSelf"
    ))
  
  # Define measurement model with a single indicator for MeasuresSelf
  mm <- constructs(
    reflective("RiskPerception", c("C19Self_C19Risk")),
    composite(
      "Attitude",
      c("C19Self_C19Mask", "C19Self_C19Measures", "C19Self_C19Comm"),
      weights = mode_B
    ),
    composite(
      "TrustInInstitutions",
      c(
        "TrustInstitutions_Phd",
        "TrustInstitutions_Shm",
        "TrustInstitutions_Fhm",
        "TrustInstitutions_Rki",
        "TrustInstitutions_Bzg",
        "TrustInstitutions_Med",
        "TrustInstitutions_Sci",
        "TrustInstitutions_Sgo",
        "TrustInstitutions_Fgo",
        "TrustInstitutions_Who",
        "TrustInstitutions_Stiko",
        "TrustInstitutions_Gen"
      ),
      weights = mode_B
    ),
    composite("CostsSelfOneTime",
              c(
                "CostsSelf_Vaccination"
              )
    ),
    composite("CostsSelfRecurring",
              c(
                "CostsSelf_Mask",
                "CostsSelf_Distancing"
              ),
              weights = mode_B
    ),
    composite(
      "MeasuresSelf",
      c(indicator),  # Only the indicators specified in the function call
      weights = ifelse(length(indicator) > 1, mode_B, mode_A) # weights mode_B only if more than one indicator
    ),
    higher_composite(
      "SocialInfluence",
      c(
        "MeasuresHousehold",
        "MeasuresFriends",
        "MeasuresWork",
        "MeasuresCountry"
      ),
      weights = mode_B
    ),
    composite(
      "MeasuresHousehold",
      c(
        "MeasuresHousehold_Mask",
        "MeasuresHousehold_Distancing",
        "MeasuresHousehold_Vaccination"
      ),
      weights = mode_B
    ),
    composite(
      "MeasuresFriends",
      c(
        "MeasuresFriends_Mask",
        "MeasuresFriends_Distancing",
        "MeasuresFriends_Vaccination"
      ),
      weights = mode_B
    ),
    composite(
      "MeasuresWork",
      c(
        "MeasuresWork_Mask",
        "MeasuresWork_Distancing",
        "MeasuresWork_Vaccination"
      ),
      weights = mode_B
    ),
    composite(
      "MeasuresCountry",
      c(
        "MeasuresCountry_Mask",
        "MeasuresCountry_Distancing",
        "MeasuresCountry_Vaccination"
      ),
      weights = mode_B
    ),
    composite(
      "MediaFrequency",
      c("MediaFrequency_Trad", "MediaFrequency_New"),
      weights = mode_B
    ))
  
  # Specify and return the model
  specify_model(mm, sm)
}