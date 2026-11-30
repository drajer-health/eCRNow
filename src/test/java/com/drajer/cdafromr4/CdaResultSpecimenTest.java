package com.drajer.cdafromr4;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.drajer.cda.utils.CdaGeneratorConstants;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.DateTimeType;
import org.hl7.fhir.r4.model.DiagnosticReport;
import org.hl7.fhir.r4.model.Observation;
import org.hl7.fhir.r4.model.Quantity;
import org.hl7.fhir.r4.model.Reference;
import org.hl7.fhir.r4.model.Specimen;
import org.junit.Test;

/**
 * Checks that a Specimen referenced by a lab Observation is written into the eICR result entry as a
 * Specimen Collection Procedure (template 2.16.840.1.113883.10.20.22.4.415), with its type, body
 * site and collection date, and that nothing is written when the reference or the Specimen is
 * missing.
 */
public class CdaResultSpecimenTest extends BaseGeneratorTest {

  private static final String SPECIMEN_TEMPLATE = "2.16.840.1.113883.10.20.22.4.415";
  private static final String SPECIMEN_TYPE_CODE = "119297000"; // SNOMED: Blood specimen
  private static final String BODY_SITE_CODE = "368208006"; // SNOMED: Left upper arm structure
  // classCode="SPEC" on the specimen participantRole: written once per Specimen with a type
  private static final String SPECIMEN_ROLE = "\"SPEC\"";

  private static Specimen specimen(String id) {
    Specimen spec = new Specimen();
    spec.setId(id);
    spec.setType(
        new CodeableConcept()
            .addCoding(
                new org.hl7.fhir.r4.model.Coding(
                    "http://snomed.info/sct", SPECIMEN_TYPE_CODE, "Blood specimen")));
    spec.getCollection().setCollected(new DateTimeType("2025-03-15T10:15:00Z"));
    spec.getCollection()
        .setBodySite(
            new CodeableConcept()
                .addCoding(
                    new org.hl7.fhir.r4.model.Coding(
                        "http://snomed.info/sct", BODY_SITE_CODE, "Left upper arm structure")));
    return spec;
  }

  private static Observation labObservation(String specimenReference) {
    Observation obs = new Observation();
    obs.setId("lab-obs-1");
    obs.setStatus(Observation.ObservationStatus.FINAL);
    obs.getCode()
        .addCoding()
        .setSystem("http://loinc.org")
        .setCode("2345-7")
        .setDisplay("Glucose [Mass/volume] in Serum or Plasma");
    obs.setValue(
        new Quantity()
            .setValue(95)
            .setUnit("mg/dL")
            .setSystem("http://unitsofmeasure.org")
            .setCode("mg/dL"));
    obs.setEffective(new DateTimeType("2025-03-15T10:30:00Z"));
    if (specimenReference != null) {
      obs.setSpecimen(new Reference(specimenReference));
    }
    return obs;
  }

  private String resultEntryXml(Observation obs, List<Specimen> fetchedSpecimens, String version) {
    r4FhirData.setSpecimenList(new ArrayList<>(fetchedSpecimens));
    StringBuilder entries = new StringBuilder();
    CdaResultGenerator.getXmlForLabObservation(
        obs, obs.getCode(), launchDetails, 1, entries, r4FhirData, version);
    return entries.toString();
  }

  // ---------------- the Specimen element itself ----------------

  @Test
  public void specimenXml_containsTemplateTypeBodySiteAndCollectionDate() {
    String xml = CdaResultGenerator.getSpecimenXml(specimen("Specimen/spec-1"), launchDetails);

    assertTrue("Specimen Collection Procedure template", xml.contains(SPECIMEN_TEMPLATE));
    assertTrue(
        "specimen collection procedure code",
        xml.contains(CdaGeneratorConstants.SPECIMEN_COLLECTION_CODE));
    assertTrue("specimen role", xml.contains("\"SPEC\""));
    assertTrue("specimen type from Specimen.type", xml.contains(SPECIMEN_TYPE_CODE));
    assertTrue("body site from Specimen.collection.bodySite", xml.contains("targetSiteCode"));
    assertTrue("body site code", xml.contains(BODY_SITE_CODE));
    assertTrue("collection date from Specimen.collection.collected", xml.contains("20250315"));
  }

  @Test
  public void specimenXml_withoutTypeOrBodySite_hasNoParticipantOrTargetSite() {
    Specimen spec = new Specimen();
    spec.setId("Specimen/spec-2");

    String xml = CdaResultGenerator.getSpecimenXml(spec, launchDetails);

    assertTrue(xml.contains(SPECIMEN_TEMPLATE));
    assertFalse("no type participant without Specimen.type", xml.contains("\"SPEC\""));
    assertFalse("no target site without bodySite", xml.contains("targetSiteCode"));
  }

  // ---------------- in the lab result entry ----------------

  @Test
  public void labObservationWithSpecimenReference_includesSpecimen_R11() {
    String xml =
        resultEntryXml(
            labObservation("Specimen/spec-1"),
            Collections.singletonList(specimen("Specimen/spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R11);

    assertTrue(xml.contains(SPECIMEN_TEMPLATE));
    assertTrue(xml.contains(SPECIMEN_TYPE_CODE));
  }

  @Test
  public void labObservationWithSpecimenReference_includesSpecimen_R31() {
    String xml =
        resultEntryXml(
            labObservation("Specimen/spec-1"),
            Collections.singletonList(specimen("Specimen/spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertTrue(xml.contains(SPECIMEN_TEMPLATE));
    assertTrue(xml.contains(SPECIMEN_TYPE_CODE));
  }

  @Test
  public void labObservationWithoutSpecimenReference_hasNoSpecimen() {
    String xml =
        resultEntryXml(
            labObservation(null),
            Collections.singletonList(specimen("Specimen/spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertFalse(
        "a Specimen is only added through Observation.specimen", xml.contains(SPECIMEN_TEMPLATE));
  }

  @Test
  public void specimenReferencedButNotFetched_hasNoSpecimen() {
    String xml =
        resultEntryXml(
            labObservation("Specimen/spec-1"),
            Collections.emptyList(),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertFalse(
        "nothing is written when the Specimen was not loaded from the EHR",
        xml.contains(SPECIMEN_TEMPLATE));
  }

  // ---------------- whole Results section: Observation route and DiagnosticReport route
  // ----------------

  private static DiagnosticReport diagnosticReport(
      String specimenReference, Observation... results) {
    DiagnosticReport dr = new DiagnosticReport();
    dr.setId("dr-1");
    dr.setStatus(DiagnosticReport.DiagnosticReportStatus.FINAL);
    dr.getCode()
        .addCoding()
        .setSystem("http://loinc.org")
        .setCode("24323-8")
        .setDisplay("Comprehensive metabolic 2000 panel - Serum or Plasma");
    dr.setIssuedElement(new org.hl7.fhir.r4.model.InstantType("2025-03-15T11:00:00Z"));
    for (Observation o : results) {
      dr.addResult(new Reference("Observation/" + o.getIdElement().getIdPart()));
    }
    if (specimenReference != null) {
      dr.addSpecimen(new Reference(specimenReference));
    }
    return dr;
  }

  private String resultsSection(
      List<Observation> labResults,
      List<DiagnosticReport> reports,
      List<Specimen> fetchedSpecimens,
      String version) {
    r4FhirData.setLabResults(new ArrayList<>(labResults));
    r4FhirData.setDiagReports(new ArrayList<>(reports));
    r4FhirData.setSpecimenList(new ArrayList<>(fetchedSpecimens));
    return CdaResultGenerator.generateResultsSection(r4FhirData, launchDetails, version);
  }

  private static int count(String xml, String text) {
    int n = 0;
    for (int i = xml.indexOf(text); i >= 0; i = xml.indexOf(text, i + text.length())) {
      n++;
    }
    return n;
  }

  @Test
  public void section_standaloneLabObservationWithSpecimen_includesSpecimen() {
    Observation obs = labObservation("Specimen/spec-1");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(),
            List.of(specimen("spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains(SPECIMEN_TYPE_CODE));
  }

  @Test
  public void section_diagnosticReportWithSpecimen_includesSpecimen() {
    Observation obs = labObservation(null);

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(specimen("spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains(SPECIMEN_TYPE_CODE));
  }

  @Test
  public void section_diagnosticReportResultObservationWithSpecimen_includesSpecimen() {
    // Common EHR shape: the Specimen is referenced by the result Observation, not by the report.
    Observation obs = labObservation("Specimen/spec-1");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport(null, obs)),
            List.of(specimen("spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(
        "Observation.specimen of a DiagnosticReport result is written",
        1,
        count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains(SPECIMEN_TYPE_CODE));
  }

  @Test
  public void section_sameSpecimenOnReportAndObservation_isWrittenOnce() {
    Observation obs = labObservation("Specimen/spec-1");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(specimen("spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R11);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
  }

  @Test
  public void section_differentSpecimensOnReportAndObservation_writesOnlyTheReportSpecimen() {
    // eICR R3.1.1: at most one Specimen Collection Procedure per organizer (CONF:4527-450).
    Observation obs = labObservation("Specimen/spec-2");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(specimen("spec-1"), specimen("spec-2")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue("the report's specimen is used", xml.contains("spec-1"));
    assertFalse(xml.contains("spec-2"));
  }

  @Test
  public void section_twoResultObservationsWithDifferentSpecimens_writesOnlyTheFirst() {
    Observation first = labObservation("Specimen/spec-1");
    Observation second = labObservation("Specimen/spec-2");
    second.setId("lab-obs-2");

    String xml =
        resultsSection(
            List.of(first, second),
            List.of(diagnosticReport(null, first, second)),
            List.of(specimen("spec-1"), specimen("spec-2")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains("spec-1"));
    assertFalse(xml.contains("spec-2"));
  }

  @Test
  public void section_reportSpecimenNotLoaded_usesTheObservationSpecimen() {
    Observation obs = labObservation("Specimen/spec-2");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(specimen("spec-2")), // spec-1 could not be read from the EHR
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains("spec-2"));
  }

  @Test
  public void section_enteredInErrorSpecimen_isSkipped_nextValidOneIsUsed() {
    Observation obs = labObservation("Specimen/spec-2");
    Specimen wrong = specimen("spec-1");
    wrong.setStatus(Specimen.SpecimenStatus.ENTEREDINERROR);

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(wrong, specimen("spec-2")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains("spec-2"));
    assertFalse(xml.contains("spec-1"));
  }

  @Test
  public void section_specimenWithoutDetails_isPassedOverForOneWithDetails() {
    Observation obs = labObservation("Specimen/spec-2");
    Specimen empty = new Specimen(); // loaded, but no type, collection date or body site
    empty.setId("spec-1");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(empty, specimen("spec-2")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertEquals(1, count(xml, SPECIMEN_ROLE));
    assertTrue(xml.contains("spec-2"));
  }

  @Test
  public void section_onlySpecimenWithoutDetails_isStillWritten() {
    Observation obs = labObservation(null);
    Specimen empty = new Specimen();
    empty.setId("spec-1");

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport("Specimen/spec-1", obs)),
            List.of(empty),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertTrue("the procedure is written", xml.contains(SPECIMEN_TEMPLATE));
    assertEquals("no type participant without Specimen.type", 0, count(xml, SPECIMEN_ROLE));
  }

  @Test
  public void section_diagnosticReportWithoutAnySpecimen_hasNoSpecimen() {
    Observation obs = labObservation(null);

    String xml =
        resultsSection(
            List.of(obs),
            List.of(diagnosticReport(null, obs)),
            List.of(specimen("spec-1")),
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    assertFalse(xml.contains(SPECIMEN_TEMPLATE));
  }
}
