package com.drajer.cdafromr4;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.drajer.cda.utils.CdaGeneratorConstants;
import com.drajer.sof.model.R4FhirData;
import java.io.StringReader;
import java.util.List;
import javax.xml.parsers.DocumentBuilderFactory;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.Coding;
import org.hl7.fhir.r4.model.DateTimeType;
import org.hl7.fhir.r4.model.Observation;
import org.hl7.fhir.r4.model.StringType;
import org.junit.Test;
import org.xml.sax.InputSource;

/** Chief Complaint and History of Present Illness CDA sections built from Observations. */
public class CdaObservationNarrativeSectionsTest {

  @Test
  public void chiefComplaintSectionShowsObservationText() throws Exception {
    R4FhirData data = new R4FhirData();
    data.setChiefComplaintObservations(
        List.of(obs("cc-1", "10154-3", "Fever & cough <3 days>", "2026-12-01T10:15:00+05:30")));

    String xml =
        CdaChiefComplaintGenerator.generateChiefComplaintSection(
            data, null, CdaGeneratorConstants.CDA_EICR_VERSION_R11);

    assertWellFormed(xml);
    assertFalse("section must not be nullFlavor", xml.contains("nullFlavor"));
    assertTrue(xml.contains("1.3.6.1.4.1.19376.1.5.3.1.1.13.2.1"));
    assertTrue(xml.contains("<th>Chief Complaint</th>"));
    assertTrue(xml.contains("<content ID=\"chiefComplaint1\">Fever &amp; cough &lt;3 days&gt;"));
    assertTrue(xml.contains("<content ID=\"chiefComplaintDate1\">20261201101500+0530"));
  }

  @Test
  public void chiefComplaintRowsAreOldestFirst() throws Exception {
    R4FhirData data = new R4FhirData();
    data.setChiefComplaintObservations(
        List.of(
            obs("cc-2", "10154-3", "Second", "2026-12-02"),
            obs("cc-1", "10154-3", "First", "2026-12-01")));

    String xml = CdaChiefComplaintGenerator.generateChiefComplaintSection(data, null, "R31");

    assertWellFormed(xml);
    assertTrue(xml.indexOf(">First") < xml.indexOf(">Second"));
    assertTrue(xml.contains("chiefComplaint2"));
  }

  @Test
  public void chiefComplaintWithoutTextKeepsEmptySection() {
    R4FhirData data = new R4FhirData();
    Observation noText = obs("cc-1", "10154-3", null, null);
    data.setChiefComplaintObservations(List.of(noText));

    String xml = CdaChiefComplaintGenerator.generateChiefComplaintSection(data, null, "R31");

    assertEquals(CdaChiefComplaintGenerator.generatEmpyChiefComplaintSection(), xml);
  }

  @Test
  public void chiefComplaintWithNoDataKeepsEmptySection() {
    assertEquals(
        CdaChiefComplaintGenerator.generatEmpyChiefComplaintSection(),
        CdaChiefComplaintGenerator.generateChiefComplaintSection(new R4FhirData(), null, "R31"));
    assertEquals(
        CdaChiefComplaintGenerator.generatEmpyChiefComplaintSection(),
        CdaChiefComplaintGenerator.generateChiefComplaintSection(null, null, "R31"));
  }

  @Test
  public void hpiSectionShowsObservationTextAndNotes() throws Exception {
    R4FhirData data = new R4FhirData();
    Observation fromNote = obs("hpi-2", "10164-2", null, "2026-12-02");
    fromNote.addNote().setText("Symptoms worsened overnight");
    data.setHistoryOfPresentIllnessObservations(
        List.of(obs("hpi-1", "10164-2", "Started after travel", "2026-12-01"), fromNote));

    String xml =
        CdaHistoryOfPresentIllnessGenerator.generateHistoryOfPresentIllnessSection(
            data, CdaGeneratorConstants.CDA_EICR_VERSION_R11);

    assertWellFormed(xml);
    assertFalse(xml.contains("nullFlavor"));
    assertTrue(xml.contains("<th>History of Present Illness</th>"));
    assertTrue(xml.contains("<content ID=\"historyOfPresentIllness1\">Started after travel"));
    assertTrue(
        xml.contains("<content ID=\"historyOfPresentIllness2\">Symptoms worsened overnight"));
    assertTrue(xml.contains("<content ID=\"historyOfPresentIllnessDate1\">20261201"));
  }

  @Test
  public void hpiWithNoDataKeepsEmptySection() {
    assertEquals(
        CdaHistoryOfPresentIllnessGenerator.generateEmptyHistoryOfPresentIllness(),
        CdaHistoryOfPresentIllnessGenerator.generateHistoryOfPresentIllnessSection(
            new R4FhirData(), "R31"));
  }

  @Test
  public void codedValueUsesTextThenDisplay() throws Exception {
    R4FhirData data = new R4FhirData();
    Observation coded = obs("cc-1", "10154-3", null, null);
    coded.setValue(new CodeableConcept(new Coding("http://snomed.info/sct", "386661006", "Fever")));
    data.setChiefComplaintObservations(List.of(coded));

    String xml = CdaChiefComplaintGenerator.generateChiefComplaintSection(data, null, "R31");

    assertWellFormed(xml);
    assertTrue(xml.contains(">Fever<"));
    assertTrue(
        xml.contains("<content ID=\"chiefComplaintDate1\">" + CdaGeneratorConstants.UNKNOWN_VALUE));
  }

  static Observation obs(String id, String loinc, String text, String date) {
    Observation o = new Observation();
    o.setId(id);
    o.setCode(new CodeableConcept(new Coding("http://loinc.org", loinc, null)));
    if (text != null) o.setValue(new StringType(text));
    if (date != null) o.setEffective(new DateTimeType(date));
    return o;
  }

  private static void assertWellFormed(String xml) throws Exception {
    DocumentBuilderFactory.newInstance()
        .newDocumentBuilder()
        .parse(new InputSource(new StringReader("<root>" + xml + "</root>")));
  }
}
