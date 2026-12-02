package com.drajer.cdafromr4;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.drajer.cda.utils.CdaGeneratorConstants;
import java.math.BigDecimal;
import org.apache.commons.text.StringEscapeUtils;
import org.hl7.fhir.r4.model.Quantity;
import org.junit.Test;

/**
 * Issue #1167: doseQuantity/@unit is validated against the CDA UnitsOfMeasureCaseSensitive value
 * set (2.16.840.1.113883.1.11.12839); a unit outside it is dropped and the dose is unitless.
 */
public class CdaDoseQuantityTest {

  private static final String UCUM = "http://unitsofmeasure.org";
  private static final String EL = CdaGeneratorConstants.DOSE_QUANTITY_EL_NAME;

  private static Quantity qty(String value, String system, String code, String unit) {
    Quantity q = new Quantity();
    if (value != null) q.setValue(new BigDecimal(value));
    if (system != null) q.setSystem(system);
    if (code != null) q.setCode(code);
    if (unit != null) q.setUnit(unit);
    return q;
  }

  private static String dose(Quantity q) {
    return CdaFhirUtilities.getDoseQuantityXml(q, EL).trim();
  }

  @Test
  public void ticketExample_tbl_isWrittenUnitless() {
    assertEquals("<doseQuantity value=\"1\"/>", dose(qty("1", UCUM, "{tbl}", "tablet")));
  }

  @Test
  public void ticketDoseFormCodes_areNotInValueSet_andAreWrittenUnitless() {
    for (String code :
        new String[] {
          "{tbl}", "{Capsule}", "{Patch}", "{Pill}", "{Package}", "{Scoop}", "{spray}",
          "{Applicator}", "{Bottle}", "{Vial}", "{Dose}", "{Each}", "{minidrp}", "{puff}"
        }) {
      assertFalse(code, dose(qty("2", UCUM, code, null)).contains("unit="));
    }
  }

  @Test
  public void valueSetCode_isKept() {
    assertEquals("<doseQuantity value=\"500\" unit=\"mg\"/>", dose(qty("500", UCUM, "mg", "mg")));
    assertEquals("<doseQuantity value=\"1.25\" unit=\"mL\"/>", dose(qty("1.25", UCUM, "mL", null)));
  }

  @Test
  public void otherValueSetCodes_areKept() {
    for (String code :
        new String[] {
          "ug",
          "g",
          "L",
          "[drp]",
          "[tsp_us]",
          "[IU]",
          "U",
          "meq",
          "mmol",
          "mg/kg",
          "mg/m2",
          "mL/h",
          "{#}",
          "{count}",
          "%{dose}"
        }) {
      assertTrue(
          code,
          dose(qty("1", UCUM, code, null))
              .contains("unit=\"" + StringEscapeUtils.escapeXml10(code) + "\""));
    }
  }

  @Test
  public void validUcumButNotInValueSet_isWrittenUnitless() {
    for (String code : new String[] {"[iU]", "U/kg", "mU", "mcg", "{dose}", "MG", "ML"}) {
      assertFalse(code, dose(qty("1", UCUM, code, null)).contains("unit="));
    }
  }

  @Test
  public void valueSetCode_withoutSystem_isWrittenUnitless() {
    // FHIR qty-3: a coded unit needs a system; without UCUM the code is not trusted.
    assertEquals("<doseQuantity value=\"500\"/>", dose(qty("500", null, "mg", "mg")));
  }

  @Test
  public void validCode_isUsed_freeTextIsIgnored() {
    assertEquals("<doseQuantity value=\"500\" unit=\"mg\"/>", dose(qty("500", UCUM, "mg", "gram")));
  }

  @Test
  public void invalidUcumCode_isNotRescuedByFreeText() {
    assertEquals("<doseQuantity value=\"2\"/>", dose(qty("2", UCUM, "[iU]", "international unit")));
  }

  @Test
  public void nonUcumSystem_isNotRescuedByFreeText() {
    assertEquals(
        "<doseQuantity value=\"1\"/>",
        dose(qty("1", "http://snomed.info/sct", "258684004", "milligram")));
  }

  @Test
  public void unitTextThatIsAValueSetCode_isUsed() {
    assertEquals("<doseQuantity value=\"5\" unit=\"mL\"/>", dose(qty("5", null, null, "mL")));
  }

  @Test
  public void unitDisplayText_isMappedToValueSetCode() {
    assertEquals(
        "<doseQuantity value=\"500\" unit=\"mg\"/>", dose(qty("500", null, null, "Milligram")));
    assertEquals(
        "<doseQuantity value=\"2\" unit=\"[IU]\"/>",
        dose(qty("2", null, null, "international unit")));
  }

  @Test
  public void ticketExample_unitTextTab_staysUnitless() {
    assertEquals("<doseQuantity value=\"1.0\"/>", dose(qty("1.0", UCUM, "{tbl}", "tab")));
  }

  @Test
  public void nonUcumSystem_isWrittenUnitless() {
    assertEquals(
        "<doseQuantity value=\"1\"/>",
        dose(qty("1", "http://terminology.hl7.org/CodeSystem/v3-orderableDrugForm", "TAB", "tab")));
  }

  @Test
  public void freeTextUnitOnly_isWrittenUnitless() {
    assertEquals("<doseQuantity value=\"1\"/>", dose(qty("1", null, null, "tablet")));
  }

  @Test
  public void noValue_isNullFlavorNI() {
    assertTrue(dose(qty(null, UCUM, "mg", null)).contains("nullFlavor=\"NI\""));
    assertTrue(CdaFhirUtilities.getDoseQuantityXml(null, EL).contains("nullFlavor=\"NI\""));
  }

  @Test
  public void valueSetFile_isLoaded() {
    String vs = CdaGeneratorConstants.UnitsOfMeasureCaseSensitiveValueset;
    assertTrue(CdaGeneratorConstants.isCodePresentInValueSet(vs, "mg"));
    assertTrue(CdaGeneratorConstants.isCodePresentInValueSet(vs, "{#}"));
    assertFalse(CdaGeneratorConstants.isCodePresentInValueSet(vs, "{tbl}"));
    assertEquals("ug", CdaGeneratorConstants.getUcumCodeForDisplay("microgram"));
  }

  @Test
  public void observationValues_stillUseGetQuantityXml_unchanged() {
    // Regression guard: getQuantityXml (vital signs / results) is not affected by the dose fix.
    String xml =
        CdaFhirUtilities.getQuantityXml(qty("98.6", UCUM, "[degF]", "degF"), "value", true);
    assertTrue(xml.contains("unit=\"[degF]\""));
    assertTrue(
        CdaFhirUtilities.getQuantityXml(qty("1", UCUM, "{tbl}", null), EL, false)
            .contains("unit=\"{tbl}\""));
  }
}
