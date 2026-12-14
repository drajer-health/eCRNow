package com.drajer.bsa.kar.action;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import ca.uhn.fhir.context.FhirContext;
import ca.uhn.fhir.parser.IParser;
import com.drajer.bsa.model.BsaTypes.SectionTypeEnum;
import com.drajer.bsa.utils.R3ToR2DataConverterUtils;
import com.drajer.sof.model.LaunchDetails;
import com.drajer.sof.model.R4FhirData;
import com.drajer.test.util.TestUtils;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.hl7.fhir.r4.model.Bundle;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.Coding;
import org.hl7.fhir.r4.model.Composition;
import org.hl7.fhir.r4.model.Composition.SectionComponent;
import org.hl7.fhir.r4.model.DateTimeType;
import org.hl7.fhir.r4.model.Observation;
import org.hl7.fhir.r4.model.Resource;
import org.hl7.fhir.r4.model.StringType;
import org.javatuples.Pair;
import org.junit.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/** FHIR eICR Chief Complaint and History of Present Illness section narratives. */
public class EcrReportCreatorNarrativeTest {

  private static final Logger logger = LoggerFactory.getLogger(EcrReportCreatorNarrativeTest.class);
  private static final String CHIEF_COMPLAINT_AND_HPI_BUNDLE =
      "CdaTestData/bundle/chiefComplaintAndHpi.json";
  private static final String EXPECTED_SECTIONS_FILE =
      "Bsa/report/ecr-report/chiefComplaintAndHpiSections.json";

  private final EcrReportCreator creator = new EcrReportCreator();

  @Test
  public void chiefComplaintSectionShowsObservationText() {
    R4FhirData r4 = new R4FhirData();
    r4.setChiefComplaintObservations(
        List.of(obs("cc-1", "10154-3", "Fever & cough", "2026-12-01T10:15:00+05:30")));

    SectionComponent sc =
        creator.getSection(
            SectionTypeEnum.CHIEF_COMPLAINT, null, new Pair<>(r4, new LaunchDetails()));

    String div = sc.getText().getDivAsString();
    assertEquals("10154-3", sc.getCode().getCodingFirstRep().getCode());
    assertTrue(div, div.contains("<th>Chief Complaint</th>"));
    assertTrue(div, div.contains("Fever &amp; cough"));
    assertTrue(div, div.contains("2026-12-01T10:15:00+05:30"));
    assertFalse(div.contains("No Chief Complaint Information"));
  }

  @Test
  public void chiefComplaintWithoutObservationsKeepsDefaultText() {
    SectionComponent sc =
        creator.getSection(
            SectionTypeEnum.CHIEF_COMPLAINT,
            null,
            new Pair<>(new R4FhirData(), new LaunchDetails()));
    assertTrue(sc.getText().getDivAsString().contains("No Chief Complaint Information"));

    SectionComponent nullData = creator.getSection(SectionTypeEnum.CHIEF_COMPLAINT, null, null);
    assertTrue(nullData.getText().getDivAsString().contains("No Chief Complaint Information"));
  }

  @Test
  public void hpiSectionShowsObservationText() {
    R4FhirData r4 = new R4FhirData();
    r4.setHistoryOfPresentIllnessObservations(
        List.of(obs("hpi-1", "10164-2", "Started after travel", "2026-12-01")));

    SectionComponent sc =
        creator.getSection(
            SectionTypeEnum.HISTORY_OF_PRESENT_ILLNESS, null, new Pair<>(r4, new LaunchDetails()));

    String div = sc.getText().getDivAsString();
    assertEquals("10164-2", sc.getCode().getCodingFirstRep().getCode());
    assertTrue(div, div.contains("<th>History of Present Illness</th>"));
    assertTrue(div, div.contains("Started after travel"));
    assertTrue(div, div.contains("2026-12-01"));
  }

  @Test
  public void hpiWithoutObservationsSaysNoInformation() {
    SectionComponent sc =
        creator.getSection(
            SectionTypeEnum.HISTORY_OF_PRESENT_ILLNESS,
            null,
            new Pair<>(new R4FhirData(), new LaunchDetails()));
    assertTrue(sc.getText().getDivAsString().contains("No History of Present Illness Information"));
  }

  /**
   * Chief Complaint and History of Present Illness sections built from the Observations in
   * CdaTestData/bundle/chiefComplaintAndHpi.json, compared with chiefComplaintAndHpiSections.json.
   * Edit the bundle to see how other data looks; the generated sections are written to the log.
   */
  @Test
  public void sectionsFromObservationBundle() {

    Bundle source = TestUtils.loadBundleFromFile(CHIEF_COMPLAINT_AND_HPI_BUNDLE);
    R4FhirData r4 = new R4FhirData();
    LaunchDetails details = new LaunchDetails();
    Map<String, List<String>> ids = new HashMap<>();
    Set<Resource> observations = new LinkedHashSet<>();
    source.getEntry().forEach(e -> observations.add(e.getResource()));
    R3ToR2DataConverterUtils.addResourcesToR4FhirData(
        "1", new Bundle(), r4, details, observations, "Observation", ids);
    Pair<R4FhirData, LaunchDetails> data = new Pair<>(r4, details);

    Composition comp = new Composition();
    comp.addSection(creator.getSection(SectionTypeEnum.CHIEF_COMPLAINT, null, data));
    comp.addSection(creator.getSection(SectionTypeEnum.HISTORY_OF_PRESENT_ILLNESS, null, data));

    IParser parser = FhirContext.forR4Cached().newJsonParser().setPrettyPrint(true);
    String actual = parser.encodeResourceToString(comp);
    logger.info("Chief Complaint and HPI sections:\n{}", actual);

    String expected =
        parser.encodeResourceToString(
            parser.parseResource(
                Composition.class, TestUtils.getFileContentAsString(EXPECTED_SECTIONS_FILE)));
    assertEquals(expected, actual);
  }

  private static Observation obs(String id, String loinc, String text, String date) {
    Observation o = new Observation();
    o.setId(id);
    o.setCode(new CodeableConcept(new Coding("http://loinc.org", loinc, null)));
    o.setValue(new StringType(text));
    o.setEffective(new DateTimeType(date));
    return o;
  }
}
