package com.drajer.cdafromr4;

import com.drajer.bsa.utils.ObservationNarrativeUtils;
import com.drajer.cda.utils.CdaGeneratorConstants;
import com.drajer.cda.utils.CdaGeneratorUtils;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.hl7.fhir.r4.model.BaseDateTimeType;
import org.hl7.fhir.r4.model.Observation;

/**
 * Builds the {@code <text>} table for narrative-only CDA sections made from free-text Observations
 * (Chief Complaint, History of Present Illness). One row per Observation, oldest first.
 */
public final class CdaObservationNarrativeGenerator {

  private CdaObservationNarrativeGenerator() {}

  /**
   * @param observations Observations that already have narrative text (see {@link
   *     ObservationNarrativeUtils#withNarrativeText(List)})
   * @return the {@code <text>} element, values XML-escaped
   */
  public static String generateTextTable(
      List<Observation> observations,
      String textColumnTitle,
      String dateColumnTitle,
      String textContentId,
      String dateContentId) {

    StringBuilder sb = new StringBuilder(1000);

    sb.append(CdaGeneratorUtils.getXmlForStartElement(CdaGeneratorConstants.TEXT_EL_NAME));

    List<String> headers = new ArrayList<>();
    headers.add(textColumnTitle);
    headers.add(dateColumnTitle);
    sb.append(
        CdaGeneratorUtils.getXmlForTableHeader(
            headers, CdaGeneratorConstants.TABLE_BORDER, CdaGeneratorConstants.TABLE_WIDTH));

    sb.append(CdaGeneratorUtils.getXmlForStartElement(CdaGeneratorConstants.TABLE_BODY_EL_NAME));

    int rowNum = 1;
    for (Observation obs : observations) {

      BaseDateTimeType date = ObservationNarrativeUtils.getNarrativeDate(obs);

      // addTableRow escapes the values.
      Map<String, String> bodyvals = new LinkedHashMap<>();
      bodyvals.put(textContentId, ObservationNarrativeUtils.getNarrativeText(obs));
      bodyvals.put(
          dateContentId,
          date == null
              ? CdaGeneratorConstants.UNKNOWN_VALUE
              : CdaGeneratorUtils.getStringForDateTime(date.getValue(), date.getTimeZone()));

      sb.append(CdaGeneratorUtils.addTableRow(bodyvals, rowNum));
      ++rowNum;
    }

    sb.append(CdaGeneratorUtils.getXmlForEndElement(CdaGeneratorConstants.TABLE_BODY_EL_NAME));
    sb.append(CdaGeneratorUtils.getXmlForEndElement(CdaGeneratorConstants.TABLE_EL_NAME));
    sb.append(CdaGeneratorUtils.getXmlForEndElement(CdaGeneratorConstants.TEXT_EL_NAME));

    return sb.toString();
  }
}
