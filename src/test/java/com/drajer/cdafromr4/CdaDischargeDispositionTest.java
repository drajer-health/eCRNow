package com.drajer.cdafromr4;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import com.drajer.cda.utils.CdaGeneratorConstants;
import java.util.List;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.Coding;
import org.junit.Test;

/** sdtc:dischargeDispositionCode: NUBC is the primary code, other codings are translations. */
public class CdaDischargeDispositionTest {

  private static final String FHIR_DD =
      "http://terminology.hl7.org/CodeSystem/discharge-disposition";
  // NUBC Patient Discharge Status URL of US Core 6.0.0 / 6.1.0, the one eCRNow maps
  private static final String NUBC = "http://www.nubc.org/patient-discharge";
  // URL used by US Core 7.0.0 and later; not mapped
  private static final String NUBC_US_CORE_7 = "https://www.nubc.org/CodeSystem/PatDischargeStatus";
  private static final String HL7_0112 = "http://terminology.hl7.org/CodeSystem/v2-0112";

  private static CodeableConcept fhirThenNubc(String nubcSystem) {
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(new Coding(FHIR_DD, "home", "home"));
    cc.addCoding(
        new Coding(nubcSystem, "01", "01 DISCHARGED TO HOME OR SELF CARE (ROUTINE DISCHARGE)"));
    return cc;
  }

  private static String xml(CodeableConcept cc) {
    return CdaFhirUtilities.getCodeableConceptXml(
        List.of(CdaEncounterGenerator.getDischargeDispositionForCda(cc)),
        CdaGeneratorConstants.SDTC_DISCHARGE_DISPOSITION,
        false);
  }

  @Test
  public void hl7DischargeDisposition_isRecognised() {
    assertEquals(
        "2.16.840.1.113883.12.112",
        CdaGeneratorConstants.getCodeSystemFromUrl(HL7_0112).getValue0());
  }

  @Test
  public void nubcIsPrimary_fhirCodeIsTranslation() {
    String xml = xml(fhirThenNubc(NUBC));
    int code = xml.indexOf("code=\"01\"");
    int translation = xml.indexOf("<translation");
    assertTrue(xml, code >= 0 && translation > code);
    assertTrue(xml, xml.indexOf("codeSystem=\"2.16.840.1.113883.6.301.5\"") < translation);
    assertTrue(xml, xml.indexOf("code=\"home\"") > translation);
  }

  @Test
  public void hl7IsPrimary_whenNoNubc() {
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(new Coding(FHIR_DD, "home", "home"));
    cc.addCoding(new Coding(HL7_0112, "01", "Discharged to home"));

    List<Coding> ordered = CdaEncounterGenerator.getDischargeDispositionForCda(cc).getCoding();

    assertEquals(HL7_0112, ordered.get(0).getSystem());
    assertEquals(FHIR_DD, ordered.get(1).getSystem());
  }

  @Test
  public void singleOrOtherCodings_keepTheirOrder() {
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(new Coding(FHIR_DD, "home", "home"));
    assertEquals(
        FHIR_DD,
        CdaEncounterGenerator.getDischargeDispositionForCda(cc).getCodingFirstRep().getSystem());
  }

  @Test
  public void encounterValueIsNotChanged() {
    CodeableConcept original = fhirThenNubc(NUBC);
    CdaEncounterGenerator.getDischargeDispositionForCda(original);
    assertEquals(FHIR_DD, original.getCodingFirstRep().getSystem());
  }

  @Test
  public void usCore7NubcUrl_isNotRecognised() {
    // Only the US Core 6.0.0 / 6.1.0 NUBC URL is mapped; the US Core 7.0.0+ URL is not.
    String xml = xml(fhirThenNubc(NUBC_US_CORE_7));
    assertTrue(xml, xml.contains("code=\"home\""));
    assertTrue(xml, !xml.contains("2.16.840.1.113883.6.301.5"));
  }

  @Test
  public void nubcUrl_resolvesToNubcOidAndName() {
    assertEquals(
        "2.16.840.1.113883.6.301.5", CdaGeneratorConstants.getCodeSystemFromUrl(NUBC).getValue0());
    assertEquals("NUBC", CdaGeneratorConstants.getCodeSystemFromUrl(NUBC).getValue1());
  }

  @Test
  public void usCore610NubcOnly_isWrittenAsNubcNotNullFlavor() {
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(new Coding(NUBC, "01", "Discharged to home or self care"));
    String xml = xml(cc);
    assertTrue(xml, xml.contains("codeSystem=\"2.16.840.1.113883.6.301.5\""));
    assertTrue(xml, !xml.contains("nullFlavor"));
  }

  @Test
  public void missingData_doesNotThrow() {
    // null, empty, coding without system / code
    assertTrue(CdaEncounterGenerator.getDischargeDispositionForCda(null).getCoding().isEmpty());
    assertTrue(
        CdaEncounterGenerator.getDischargeDispositionForCda(new CodeableConcept())
            .getCoding()
            .isEmpty());

    CodeableConcept textOnly = new CodeableConcept().setText("Home");
    assertEquals("Home", CdaEncounterGenerator.getDischargeDispositionForCda(textOnly).getText());

    CodeableConcept incomplete = new CodeableConcept();
    incomplete.addCoding(new Coding().setCode("01"));
    incomplete.addCoding(new Coding().setSystem(NUBC));
    incomplete.addCoding(new Coding(FHIR_DD, "home", "home"));
    CodeableConcept ordered = CdaEncounterGenerator.getDischargeDispositionForCda(incomplete);
    // codings without a system or a code are left out
    assertEquals(1, ordered.getCoding().size());
    assertEquals("home", ordered.getCodingFirstRep().getCode());

    // XML generation with these inputs does not throw either
    xml(new CodeableConcept());
    xml(incomplete);
  }

  private static final String NULL_FLAVOR_NI = "nullFlavor=\"NI\"";

  @Test
  public void missing_isWrittenAsNullFlavorNI() {
    assertTrue(xml(new CodeableConcept()).contains(NULL_FLAVOR_NI));
    assertTrue(xml(new CodeableConcept().setText("Home")).contains(NULL_FLAVOR_NI));
  }

  @Test
  public void unknownCodeSystem_isWrittenAsNullFlavorNI() {
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(new Coding("http://example.org/local-discharge", "H", "Home"));
    assertTrue(xml(cc).contains(NULL_FLAVOR_NI));
  }

  @Test
  public void nullFlavorOrDataAbsentCoding_isWrittenAsNullFlavorNI() {
    CodeableConcept unk = new CodeableConcept();
    unk.addCoding(
        new Coding("http://terminology.hl7.org/CodeSystem/v3-NullFlavor", "UNK", "unknown"));
    String xml = xml(unk);
    assertTrue(xml, xml.contains(NULL_FLAVOR_NI));
    assertTrue(xml, !xml.contains("code=\"UNK\""));

    CodeableConcept dar = new CodeableConcept();
    dar.addCoding(
        new Coding(
            "http://terminology.hl7.org/CodeSystem/data-absent-reason", "unknown", "Unknown"));
    assertTrue(xml(dar).contains(NULL_FLAVOR_NI));
  }

  @Test
  public void unknownCoding_withValidNubc_nubcIsUsed() {
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(
        new Coding("http://terminology.hl7.org/CodeSystem/v3-NullFlavor", "UNK", "unknown"));
    cc.addCoding(new Coding(NUBC, "01", "Discharged to home"));
    String xml = xml(cc);
    assertTrue(xml, xml.contains("code=\"01\""));
    assertTrue(xml, !xml.contains("code=\"UNK\""));
  }
}
