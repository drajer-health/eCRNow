package com.drajer.bsa.utils;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.drajer.sof.model.LaunchDetails;
import com.drajer.sof.model.R4FhirData;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import org.hl7.fhir.r4.model.Bundle;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.Coding;
import org.hl7.fhir.r4.model.Observation;
import org.hl7.fhir.r4.model.Resource;
import org.hl7.fhir.r4.model.ResourceType;
import org.hl7.fhir.r4.model.StringType;
import org.junit.Test;

/**
 * Locks the code checks of {@link R3ToR2DataConverterUtils} to the codes that were hard-coded
 * before they moved to code-rules/default-code-rules.json, and checks the new chief complaint and
 * history of present illness routing.
 */
public class R3ToR2DataConverterUtilsCodeRuleTest {

  private static final String LOINC = "http://loinc.org";
  private static final String SNOMED = "http://snomed.info/sct";
  private static final String CATEGORY_SYSTEM =
      "http://terminology.hl7.org/CodeSystem/observation-category";

  /** Check name -> (check, list of {system, code}) as hard-coded before the change. */
  private static Map<String, Map.Entry<Function<CodeableConcept, Boolean>, String[][]>> legacy() {
    Map<String, Map.Entry<Function<CodeableConcept, Boolean>, String[][]>> m =
        new LinkedHashMap<>();
    m.put(
        "occupation",
        Map.entry(
            R3ToR2DataConverterUtils::isOccupationObservation,
            new String[][] {
              {LOINC, "11295-3"},
              {LOINC, "11341-5"},
              {LOINC, "21843-8"},
              {LOINC, "74165-2"},
              {SNOMED, "224362002"},
              {SNOMED, "364703007"}
            }));
    m.put(
        "travel",
        Map.entry(
            R3ToR2DataConverterUtils::isTravelObservation,
            new String[][] {
              {SNOMED, "161085007"},
              {SNOMED, "161086008"},
              {SNOMED, "420008001"},
              {SNOMED, "46521000175102"},
              {SNOMED, "34831000175105"},
              {SNOMED, "443846001"}
            }));
    m.put(
        "pregnancy",
        Map.entry(
            R3ToR2DataConverterUtils::isPregnancyObservation,
            new String[][] {
              {LOINC, "90767-5"}, {SNOMED, "146799005"}, {SNOMED, "60001007"}, {SNOMED, "77386006"}
            }));
    m.put(
        "pregnancyCondition",
        Map.entry(
            R3ToR2DataConverterUtils::isPregnancyCondition,
            new String[][] {{SNOMED, "77386006"}, {SNOMED, "146799005"}, {SNOMED, "60001007"}}));
    m.put(
        "pregnancyStatus",
        Map.entry(
            R3ToR2DataConverterUtils::isPregnancyStatusObservation,
            new String[][] {{LOINC, "82810-3"}}));
    m.put(
        "pregnancyIntention",
        Map.entry(
            R3ToR2DataConverterUtils::isPregnancyIntentionObservation,
            new String[][] {{LOINC, "86645-9"}}));
    m.put(
        "lmp",
        Map.entry(
            R3ToR2DataConverterUtils::isLastMenstrualPeriodObservation,
            new String[][] {{LOINC, "8665-2"}}));
    m.put(
        "postpartum",
        Map.entry(
            R3ToR2DataConverterUtils::isPostPartumStatusObservation,
            new String[][] {{SNOMED, "249197004"}}));
    m.put(
        "pregnancyOutcome",
        Map.entry(
            R3ToR2DataConverterUtils::isPregnancyOutcomeObservation,
            new String[][] {{SNOMED, "17369002"}, {SNOMED, "21243004"}, {SNOMED, "237364002"}}));
    m.put(
        "homeless",
        Map.entry(
            R3ToR2DataConverterUtils::isHomelessObservation,
            new String[][] {{SNOMED, "32911000"}, {SNOMED, "105526001"}}));
    m.put(
        "disability",
        Map.entry(
            R3ToR2DataConverterUtils::isDisabilityObservation,
            new String[][] {
              {LOINC, "69856-3"},
              {LOINC, "69857-1"},
              {LOINC, "69858-9"},
              {LOINC, "69859-7"},
              {LOINC, "69860-5"},
              {LOINC, "69861-3"}
            }));
    m.put(
        "vaccineCred",
        Map.entry(
            R3ToR2DataConverterUtils::isVaccineCredObservation,
            new String[][] {{LOINC, "11370-4"}}));
    m.put(
        "residency",
        Map.entry(
            R3ToR2DataConverterUtils::isResidencyObservation, new String[][] {{LOINC, "77983-5"}}));
    m.put(
        "nationality",
        Map.entry(
            R3ToR2DataConverterUtils::isNationalityObservation,
            new String[][] {{SNOMED, "186034007"}}));
    m.put(
        "chiefComplaint",
        Map.entry(
            R3ToR2DataConverterUtils::isChiefComplaintObservation,
            new String[][] {{LOINC, "10154-3"}}));
    m.put(
        "historyOfPresentIllness",
        Map.entry(
            R3ToR2DataConverterUtils::isHistoryOfPresentIllnessObservation,
            new String[][] {{LOINC, "10164-2"}}));
    return m;
  }

  @Test
  public void everyLegacyCodeStillMatchesItsCheck() {
    legacy()
        .forEach(
            (name, e) -> {
              for (String[] sc : e.getValue()) {
                assertTrue(name + " " + sc[1], e.getKey().apply(concept(sc[0], sc[1])));
              }
            });
  }

  @Test
  public void eachCheckMatchesOnlyItsOwnCodes() {
    Map<String, Map.Entry<Function<CodeableConcept, Boolean>, String[][]>> all = legacy();
    all.forEach(
        (name, e) -> {
          Set<String> own = new LinkedHashSet<>();
          for (String[] sc : e.getValue()) own.add(sc[0] + "|" + sc[1]);
          all.forEach(
              (other, oe) -> {
                for (String[] sc : oe.getValue()) {
                  if (!own.contains(sc[0] + "|" + sc[1])) {
                    assertFalse(
                        name + " must not match " + other + " code " + sc[1],
                        e.getKey().apply(concept(sc[0], sc[1])));
                  }
                }
              });
        });
  }

  @Test
  public void codeInWrongSystemDoesNotMatch() {
    assertFalse(R3ToR2DataConverterUtils.isOccupationObservation(concept(SNOMED, "11295-3")));
    assertFalse(R3ToR2DataConverterUtils.isChiefComplaintObservation(concept(SNOMED, "10154-3")));
    assertFalse(R3ToR2DataConverterUtils.isChiefComplaintObservation(null));
  }

  @Test
  public void oidSystemNowMatches() {
    assertTrue(
        R3ToR2DataConverterUtils.isChiefComplaintObservation(
            concept("urn:oid:2.16.840.1.113883.6.1", "10154-3")));
  }

  @Test
  public void chiefComplaintAndHpiObservationsAreRouted() {

    Observation cc = textObservation("cc-1", "10154-3", "Fever and cough for 3 days", "exam");
    Observation hpi = textObservation("hpi-1", "10164-2", "Started after travel", null);
    Observation lab = textObservation("lab-1", "10154-3", "lab with cc code", "laboratory");

    R4FhirData r4 = convert(cc, hpi, lab);

    assertEquals(1, r4.getChiefComplaintObservations().size());
    assertEquals("cc-1", r4.getChiefComplaintObservations().get(0).getIdElement().getIdPart());
    assertEquals(1, r4.getHistoryOfPresentIllnessObservations().size());
    assertEquals(
        "hpi-1", r4.getHistoryOfPresentIllnessObservations().get(0).getIdElement().getIdPart());
    // Category routing is unchanged: the laboratory Observation is a lab result.
    assertEquals(1, r4.getLabResults().size());
  }

  @Test
  public void otherObservationsDoNotReachTheNewLists() {
    R4FhirData r4 = convert(textObservation("occ-1", "11295-3", "Teacher", "social-history"));
    assertTrue(r4.getChiefComplaintObservations().isEmpty());
    assertTrue(r4.getHistoryOfPresentIllnessObservations().isEmpty());
    assertEquals(1, r4.getOccupationObs().size());
  }

  private static R4FhirData convert(Observation... observations) {
    R4FhirData r4 = new R4FhirData();
    Set<Resource> resources = new LinkedHashSet<>(List.of(observations));
    Map<String, List<String>> ids = new HashMap<>();
    R3ToR2DataConverterUtils.addResourcesToR4FhirData(
        "1",
        new Bundle(),
        r4,
        new LaunchDetails(),
        resources,
        ResourceType.Observation.toString(),
        ids);
    return r4;
  }

  static Observation textObservation(String id, String loinc, String text, String category) {
    Observation o = new Observation();
    o.setId(id);
    o.setCode(concept(LOINC, loinc));
    o.setValue(new StringType(text));
    if (category != null) {
      o.addCategory(new CodeableConcept(new Coding(CATEGORY_SYSTEM, category, null)));
    }
    return o;
  }

  private static CodeableConcept concept(String system, String code) {
    return new CodeableConcept(new Coding(system, code, null));
  }
}
