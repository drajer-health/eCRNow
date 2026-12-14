package com.drajer.bsa.utils.coderules;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.Coding;
import org.junit.After;
import org.junit.Test;

public class CodeRuleRegistryTest {

  private static final String LOINC = "http://loinc.org";
  private static final String SNOMED = "http://snomed.info/sct";

  @After
  public void tearDown() {
    CodeRuleRegistry.resetForTests();
  }

  @Test
  public void defaultsLoadEveryRule() {
    CodeRuleRegistry r = CodeRuleRegistry.load(null);
    for (CodeRule rule : CodeRule.values()) {
      assertFalse("no codes for " + rule, r.getCodes(rule).isEmpty());
    }
  }

  @Test
  public void chiefComplaintAndHpiCodesAreLoaded() {
    CodeRuleRegistry r = CodeRuleRegistry.load(null);
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, "10154-3"));
    assertTrue(r.matches(CodeRule.HISTORY_OF_PRESENT_ILLNESS, LOINC, "10164-2"));
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, "10164-2"));
    assertFalse(r.matches(CodeRule.HISTORY_OF_PRESENT_ILLNESS, LOINC, "10154-3"));
  }

  @Test
  public void systemMustMatchNotJustCode() {
    CodeRuleRegistry r = CodeRuleRegistry.load(null);
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, SNOMED, "10154-3"));
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, null, "10154-3"));
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, null));
  }

  @Test
  public void oidAndTrailingSlashSystemsMatch() {
    CodeRuleRegistry r = CodeRuleRegistry.load(null);
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, "urn:oid:2.16.840.1.113883.6.1", "10154-3"));
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, "2.16.840.1.113883.6.1", "10154-3"));
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, "http://loinc.org/", "10154-3"));
    assertTrue(r.matches(CodeRule.HOMELESS, "urn:oid:2.16.840.1.113883.6.96", "32911000"));
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, " http://loinc.org ", " 10154-3 "));
  }

  @Test
  public void normalizeSystemKeepsUnknownOids() {
    assertEquals("urn:oid:1.2.3.4.5", CodeRuleRegistry.normalizeSystem("1.2.3.4.5"));
    assertEquals("urn:oid:1.2.3.4.5", CodeRuleRegistry.normalizeSystem("urn:oid:1.2.3.4.5"));
    assertEquals(LOINC, CodeRuleRegistry.normalizeSystem("URN:OID:2.16.840.1.113883.6.1"));
  }

  @Test
  public void anyCodingOfTheConceptMatches() {
    CodeRuleRegistry r = CodeRuleRegistry.load(null);
    CodeableConcept cc = new CodeableConcept();
    cc.addCoding(new Coding("http://local.ehr/codes", "CC", "Chief complaint"));
    cc.addCoding(new Coding(LOINC, "10154-3", null));
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, cc));
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, new CodeableConcept()));
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, (CodeableConcept) null));
  }

  @Test
  public void overrideAddsCodesAndKeepsDefaults() throws IOException {
    Path f =
        write(
            "{\"rules\":[{\"rule\":\"chiefComplaint\",\"include\":[{\"system\":"
                + "\"urn:oid:1.2.840.114350.1.13.0.1.7.2.768282\",\"codes\":[\"CC-1\"]}]}]}");
    CodeRuleRegistry r = CodeRuleRegistry.load(f.toString());
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, "10154-3"));
    assertTrue(
        r.matches(CodeRule.CHIEF_COMPLAINT, "urn:oid:1.2.840.114350.1.13.0.1.7.2.768282", "CC-1"));
  }

  @Test
  public void overrideReplaceDropsDefaults() throws IOException {
    Path f =
        write(
            "{\"rules\":[{\"rule\":\"chiefComplaint\",\"resourceType\":\"Observation\","
                + "\"mode\":\"replace\",\"include\":[{\"system\":\"http://loinc.org\","
                + "\"codes\":[\"8661-1\"]}]}]}");
    CodeRuleRegistry r = CodeRuleRegistry.load(f.toString());
    assertFalse(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, "10154-3"));
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, "8661-1"));
    // other rules untouched
    assertTrue(r.matches(CodeRule.HISTORY_OF_PRESENT_ILLNESS, LOINC, "10164-2"));
  }

  @Test
  public void initializePublishesTheRegistry() throws IOException {
    Path f =
        write(
            "{\"rules\":[{\"rule\":\"homeless\",\"include\":[{\"system\":\"http://snomed.info/sct\","
                + "\"codes\":[\"160700001\"]}]}]}");
    CodeRuleRegistry r = CodeRuleRegistry.initialize(f.toString());
    assertSame(r, CodeRuleRegistry.getInstance());
    assertTrue(CodeRuleRegistry.getInstance().matches(CodeRule.HOMELESS, SNOMED, "160700001"));
  }

  @Test
  public void blankOverrideMeansDefaultsOnly() {
    CodeRuleRegistry r = CodeRuleRegistry.initialize("  ");
    assertTrue(r.matches(CodeRule.CHIEF_COMPLAINT, LOINC, "10154-3"));
  }

  @Test
  public void unknownRuleStopsStartup() throws IOException {
    expectInvalid(
        "{\"rules\":[{\"rule\":\"chiefComplain\",\"include\":[{\"system\":\"http://loinc.org\","
            + "\"codes\":[\"1\"]}]}]}",
        "unknown rule \"chiefComplain\"");
  }

  @Test
  public void wrongResourceTypeStopsStartup() throws IOException {
    expectInvalid(
        "{\"rules\":[{\"rule\":\"chiefComplaint\",\"resourceType\":\"Condition\","
            + "\"include\":[{\"system\":\"http://loinc.org\",\"codes\":[\"1\"]}]}]}",
        "applies to Observation, not Condition");
  }

  @Test
  public void unknownModeStopsStartup() throws IOException {
    expectInvalid(
        "{\"rules\":[{\"rule\":\"chiefComplaint\",\"mode\":\"merge\","
            + "\"include\":[{\"system\":\"http://loinc.org\",\"codes\":[\"1\"]}]}]}",
        "unknown mode \"merge\"");
  }

  @Test
  public void missingSystemOrCodesStopsStartup() throws IOException {
    expectInvalid(
        "{\"rules\":[{\"rule\":\"chiefComplaint\",\"include\":[{\"codes\":[\"1\"]}]}]}",
        "without a \"system\"");
    expectInvalid(
        "{\"rules\":[{\"rule\":\"chiefComplaint\",\"include\":[{\"system\":\"http://loinc.org\","
            + "\"codes\":[]}]}]}",
        "non-empty \"codes\"");
    expectInvalid(
        "{\"rules\":[{\"rule\":\"chiefComplaint\",\"include\":[{\"system\":\"http://loinc.org\","
            + "\"codes\":[\"\"]}]}]}",
        "empty or non-text code");
    expectInvalid("{\"rules\":[{\"rule\":\"chiefComplaint\"}]}", "non-empty \"include\"");
  }

  @Test
  public void duplicateRuleStopsStartup() throws IOException {
    String rule =
        "{\"rule\":\"homeless\",\"include\":[{\"system\":\"http://snomed.info/sct\","
            + "\"codes\":[\"1\"]}]}";
    expectInvalid("{\"rules\":[" + rule + "," + rule + "]}", "listed more than once");
  }

  @Test
  public void malformedJsonStopsStartup() throws IOException {
    expectInvalid("{\"rules\":[", "not valid JSON");
    expectInvalid("{}", "\"rules\" array");
  }

  @Test
  public void missingOverrideFileStopsStartup() {
    try {
      CodeRuleRegistry.load("/no/such/dir/code-rules.json");
      fail("expected failure");
    } catch (IllegalStateException e) {
      assertTrue(e.getMessage(), e.getMessage().contains("does not exist"));
    }
  }

  @Test
  public void failedInitializeKeepsPreviousRules() throws IOException {
    CodeRuleRegistry good = CodeRuleRegistry.initialize(null);
    Path bad = write("{\"rules\":[");
    try {
      CodeRuleRegistry.initialize(bad.toString());
      fail("expected failure");
    } catch (IllegalStateException expected) {
      // expected
    }
    assertSame(good, CodeRuleRegistry.getInstance());
  }

  private static void expectInvalid(String json, String messagePart) throws IOException {
    Path f = write(json);
    try {
      CodeRuleRegistry.load(f.toString());
      fail("expected failure for " + json);
    } catch (IllegalStateException e) {
      assertTrue(e.getMessage(), e.getMessage().contains(messagePart));
    }
  }

  private static Path write(String json) throws IOException {
    Path f = Files.createTempFile("code-rules", ".json");
    f.toFile().deleteOnExit();
    Files.write(f, json.getBytes(StandardCharsets.UTF_8));
    return f;
  }
}
