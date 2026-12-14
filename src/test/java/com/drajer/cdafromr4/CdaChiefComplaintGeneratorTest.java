package com.drajer.cdafromr4;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import com.drajer.cda.utils.CdaGeneratorConstants;
import com.drajer.sof.model.R4FhirData;
import com.drajer.test.util.TestUtils;
import org.junit.Test;

public class CdaChiefComplaintGeneratorTest extends BaseGeneratorTest {

  static final String PLAN_OF_TREATMENT_BUNDLE_RESOURCE_FILE =
      "CdaTestData/PlanOfTreatment/plan_of_treatment_bundle_resource.json";
  static final String CHEIF_COMPLAINT_CDA_FILE =
      "CdaTestData//Cda//cheif_Complaint//cheifComplaint.xml";
  static final String CHIEF_COMPLAINT_AND_HPI_BUNDLE =
      "CdaTestData/bundle/chiefComplaintAndHpi.json";
  static final String CHIEF_COMPLAINT_FROM_OBSERVATIONS_CDA_FILE =
      "CdaTestData/Cda/cheif_Complaint/chiefComplaintFromObservations.xml";

  @Test
  public void testGenerateChiefComplaintSection() {
    String expectedXml = TestUtils.getFileContentAsString(CHEIF_COMPLAINT_CDA_FILE);
    String actualXml =
        CdaChiefComplaintGenerator.generateChiefComplaintSection(
            null, null, CdaGeneratorConstants.CDA_EICR_VERSION_R11);

    assertXmlEquals(expectedXml, actualXml);
  }

  @Test
  public void testgenerateChiefComplaintHeader_withNullNf() {

    String expectedXml =
        """
        <component>
        <section>
        <templateId root="1.3.6.1.4.1.19376.1.5.3.1.1.13.2.1"/>
        <code code="10154-3" codeSystem="2.16.840.1.113883.6.1" codeSystemName="LOINC" displayName="CHIEF COMPLAINT"/>
        <title>CHIEF COMPLAINT</title>
        """;
    String actualXml = CdaChiefComplaintGenerator.generateChiefComplaintHeader(null);

    assertXmlEquals(expectedXml, actualXml);
  }

  @Test
  public void testGenerateChiefComplaintHeader_nullFlavorArm() {
    String nf =
        CdaChiefComplaintGenerator.generateChiefComplaintHeader(CdaGeneratorConstants.NF_NI);
    assertNotNull(nf);
    assertTrue("nullFlavor section must be emitted", nf.contains(CdaGeneratorConstants.NF_NI));

    String normal = CdaChiefComplaintGenerator.generateChiefComplaintHeader("");
    assertNotNull(normal);
    assertTrue("a plain section must be opened", normal.contains("<section"));

    String nullArg = CdaChiefComplaintGenerator.generateChiefComplaintHeader(null);
    assertNotNull("a null nf must take the plain arm", nullArg);
  }

  /**
   * Chief Complaint section built from the Observations in chiefComplaintAndHpi.json. To see the
   * section for other data, edit the bundle and compare with (or regenerate)
   * chiefComplaintFromObservations.xml; the generated XML is also written to the test log.
   */
  @Test
  public void testGenerateChiefComplaintSection_fromObservationBundle() {

    R4FhirData data = buildR4FhirDataUsingConverter(CHIEF_COMPLAINT_AND_HPI_BUNDLE);

    // cc-1 (valueString), cc-2 (OID system, coded value) and cc-3 (no value) are chief complaint
    // Observations; lab-1 and the HPI Observations are not.
    assertEquals(3, data.getChiefComplaintObservations().size());

    String actualXml =
        CdaChiefComplaintGenerator.generateChiefComplaintSection(
            data, launchDetails, CdaGeneratorConstants.CDA_EICR_VERSION_R11);
    logger.info("Chief Complaint section:\n{}", actualXml);

    String expectedXml =
        TestUtils.getFileContentAsString(CHIEF_COMPLAINT_FROM_OBSERVATIONS_CDA_FILE);
    assertXmlEquals(expectedXml, actualXml);
  }
}
