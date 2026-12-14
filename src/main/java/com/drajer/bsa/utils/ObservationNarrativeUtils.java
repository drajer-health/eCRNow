package com.drajer.bsa.utils;

import com.drajer.cda.utils.CdaGeneratorConstants;
import com.drajer.cdafromr4.CdaFhirUtilities;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.Date;
import java.util.List;
import java.util.stream.Collectors;
import org.apache.commons.lang3.StringUtils;
import org.hl7.fhir.r4.model.Annotation;
import org.hl7.fhir.r4.model.BaseDateTimeType;
import org.hl7.fhir.r4.model.Observation;
import org.hl7.fhir.r4.model.Period;

/**
 * Builds the narrative text for sections that are made from free-text Observations, such as Chief
 * Complaint and History of Present Illness. Used by both the CDA and the FHIR eICR generators so
 * the two formats show the same text.
 */
public final class ObservationNarrativeUtils {

  private ObservationNarrativeUtils() {}

  /**
   * The text to show for an Observation, or {@code null} when it has none. Order: valueString,
   * valueCodeableConcept (text, then display), any other value, then note text.
   */
  public static String getNarrativeText(Observation obs) {

    if (obs == null) {
      return null;
    }

    if (obs.hasValueStringType() && StringUtils.isNotBlank(obs.getValueStringType().getValue())) {
      return obs.getValueStringType().getValue().trim();
    }

    if (obs.hasValueCodeableConcept()) {
      String v = CdaFhirUtilities.getDisplayStringForCodeableConcept(obs.getValueCodeableConcept());
      if (isUsable(v)) {
        return v;
      }
    }

    if (obs.hasValue() && !obs.hasValueStringType() && !obs.hasValueCodeableConcept()) {
      String v = CdaFhirUtilities.getStringForType(obs.getValue());
      if (isUsable(v)) {
        return v;
      }
    }

    if (obs.hasNote()) {
      String notes =
          obs.getNote().stream()
              .map(Annotation::getText)
              .filter(StringUtils::isNotBlank)
              .map(String::trim)
              .collect(Collectors.joining("; "));
      if (StringUtils.isNotBlank(notes)) {
        return notes;
      }
    }

    return null;
  }

  /**
   * The date the Observation applies to: effectiveDateTime, effectiveInstant, the start (or end) of
   * effectivePeriod, otherwise issued. {@code null} when none is present.
   */
  public static BaseDateTimeType getNarrativeDate(Observation obs) {

    if (obs == null) {
      return null;
    }

    if (obs.hasEffectiveDateTimeType() && obs.getEffectiveDateTimeType().getValue() != null) {
      return obs.getEffectiveDateTimeType();
    }
    if (obs.hasEffectiveInstantType() && obs.getEffectiveInstantType().getValue() != null) {
      return obs.getEffectiveInstantType();
    }
    if (obs.hasEffectivePeriod()) {
      Period p = obs.getEffectivePeriod();
      if (p.hasStart()) return p.getStartElement();
      if (p.hasEnd()) return p.getEndElement();
    }
    if (obs.hasIssued()) {
      return obs.getIssuedElement();
    }
    return null;
  }

  /**
   * The Observations that have narrative text, oldest first; ones without a date go last. Returns
   * an empty list for {@code null}.
   */
  public static List<Observation> withNarrativeText(List<Observation> observations) {

    List<Observation> result = new ArrayList<>();
    if (observations == null) {
      return result;
    }
    for (Observation o : observations) {
      if (getNarrativeText(o) != null) {
        result.add(o);
      }
    }
    result.sort(
        Comparator.comparing(
            (Observation o) -> {
              BaseDateTimeType d = getNarrativeDate(o);
              return d == null ? null : d.getValue();
            },
            Comparator.nullsLast(Comparator.<Date>naturalOrder())));
    return result;
  }

  private static boolean isUsable(String v) {
    return StringUtils.isNotBlank(v) && !CdaGeneratorConstants.UNKNOWN_VALUE.equals(v);
  }
}
