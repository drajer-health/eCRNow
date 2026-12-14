package com.drajer.cdafromr4;

import com.drajer.bsa.utils.ObservationNarrativeUtils;
import com.drajer.cda.utils.CdaGeneratorConstants;
import com.drajer.cda.utils.CdaGeneratorUtils;
import com.drajer.sof.model.LaunchDetails;
import com.drajer.sof.model.R4FhirData;
import java.util.List;
import org.hl7.fhir.r4.model.Observation;

public class CdaChiefComplaintGenerator {

  /**
   * Generates the Chief Complaint section from the chief complaint Observations (code rule {@code
   * chiefComplaint}). Falls back to the empty section with nullFlavor when there are none, or none
   * that carry text.
   */
  public static String generateChiefComplaintSection(
      R4FhirData data, LaunchDetails details, String version) {

    List<Observation> observations =
        ObservationNarrativeUtils.withNarrativeText(
            data == null ? null : data.getChiefComplaintObservations());

    if (observations.isEmpty()) {
      return generatEmpyChiefComplaintSection();
    }

    StringBuilder sb = new StringBuilder(1000);
    sb.append(generateChiefComplaintHeader(null));
    sb.append(
        CdaObservationNarrativeGenerator.generateTextTable(
            observations,
            CdaGeneratorConstants.CHIEF_COMPLAINT_TABLE_COL_1_TITLE,
            CdaGeneratorConstants.CHIEF_COMPLAINT_TABLE_COL_2_TITLE,
            CdaGeneratorConstants.CHIEF_COMPLAINT_BODY_CONTENT,
            CdaGeneratorConstants.CHIEF_COMPLAINT_DATE_BODY_CONTENT));
    sb.append(generateChiefComplaintEndHeader());

    return sb.toString();
  }

  public static String generatEmpyChiefComplaintSection() {

    StringBuilder sb = new StringBuilder();

    sb.append(generateChiefComplaintHeader(CdaGeneratorConstants.NF_NI));

    // Add Narrative Text
    sb.append(
        CdaGeneratorUtils.getXmlForText(
            CdaGeneratorConstants.TEXT_EL_NAME, "No Chief Complaint Information"));

    sb.append(generateChiefComplaintEndHeader());

    return sb.toString();
  }

  public static String generateChiefComplaintHeader(String nf) {

    StringBuilder sb = new StringBuilder();

    // Generate the component and section end tags
    sb.append(CdaGeneratorUtils.getXmlForStartElement(CdaGeneratorConstants.COMP_EL_NAME));

    if (nf != null && !nf.isEmpty()) {
      sb.append(
          CdaGeneratorUtils.getXmlForNFSection(
              CdaGeneratorConstants.SECTION_EL_NAME, CdaGeneratorConstants.NF_NI));
    } else {
      sb.append(CdaGeneratorUtils.getXmlForStartElement(CdaGeneratorConstants.SECTION_EL_NAME));
    }

    sb.append(
        CdaGeneratorUtils.getXmlForTemplateId(
            CdaGeneratorConstants.CHIEF_COMPLAINT_SEC_TEMPLATE_ID));

    sb.append(
        CdaGeneratorUtils.getXmlForCD(
            CdaGeneratorConstants.CODE_EL_NAME,
            CdaGeneratorConstants.CHIEF_COMPLAINT_SEC_CODE,
            CdaGeneratorConstants.LOINC_CODESYSTEM_OID,
            CdaGeneratorConstants.LOINC_CODESYSTEM_NAME,
            CdaGeneratorConstants.CHIEF_COMPLAINT_SEC_CODE_NAME));

    // Add Title
    sb.append(
        CdaGeneratorUtils.getXmlForText(
            CdaGeneratorConstants.TITLE_EL_NAME, CdaGeneratorConstants.CHIEF_COMPLAINT_SEC_TITLE));

    return sb.toString();
  }

  public static String generateChiefComplaintEndHeader() {

    StringBuilder sb = new StringBuilder();

    // Complete the section end tags.
    sb.append(CdaGeneratorUtils.getXmlForEndElement(CdaGeneratorConstants.SECTION_EL_NAME));
    sb.append(CdaGeneratorUtils.getXmlForEndElement(CdaGeneratorConstants.COMP_EL_NAME));

    return sb.toString();
  }
}
