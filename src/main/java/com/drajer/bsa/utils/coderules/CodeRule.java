package com.drajer.bsa.utils.coderules;

import java.util.Arrays;
import java.util.Optional;
import org.hl7.fhir.r4.model.ResourceType;

/**
 * The named code rules used when R4 data is sorted into the lists that the CDA and FHIR eICR
 * generators read (for example the occupation or chief complaint Observations).
 *
 * <p>The rule names are fixed in code because each one feeds a specific section of the eICR. The
 * codes behind each rule are data: they are loaded from {@code code-rules/default-code-rules.json}
 * and can be extended or replaced per deployment through the {@code ecr.code-rules.file} property.
 * See {@link CodeRuleRegistry}.
 */
public enum CodeRule {
  OCCUPATION("occupation", ResourceType.Observation),
  TRAVEL_HISTORY("travelHistory", ResourceType.Observation),
  PREGNANCY_OBSERVATION("pregnancyObservation", ResourceType.Observation),
  PREGNANCY_CONDITION("pregnancyCondition", ResourceType.Condition),
  PREGNANCY_STATUS("pregnancyStatus", ResourceType.Observation),
  PREGNANCY_INTENTION("pregnancyIntention", ResourceType.Observation),
  LAST_MENSTRUAL_PERIOD("lastMenstrualPeriod", ResourceType.Observation),
  POSTPARTUM_STATUS("postpartumStatus", ResourceType.Observation),
  PREGNANCY_OUTCOME("pregnancyOutcome", ResourceType.Observation),
  HOMELESS("homeless", ResourceType.Observation),
  DISABILITY("disability", ResourceType.Observation),
  VACCINE_CREDENTIAL("vaccineCredential", ResourceType.Observation),
  RESIDENCY("residency", ResourceType.Observation),
  NATIONALITY("nationality", ResourceType.Observation),
  CHIEF_COMPLAINT("chiefComplaint", ResourceType.Observation),
  HISTORY_OF_PRESENT_ILLNESS("historyOfPresentIllness", ResourceType.Observation);

  private final String ruleName;
  private final ResourceType resourceType;

  CodeRule(String ruleName, ResourceType resourceType) {
    this.ruleName = ruleName;
    this.resourceType = resourceType;
  }

  /** The name used for this rule in the JSON rule files. */
  public String getRuleName() {
    return ruleName;
  }

  /** The FHIR resource type whose code this rule is matched against. */
  public ResourceType getResourceType() {
    return resourceType;
  }

  public static Optional<CodeRule> fromRuleName(String name) {
    return Arrays.stream(values()).filter(r -> r.ruleName.equals(name)).findFirst();
  }
}
