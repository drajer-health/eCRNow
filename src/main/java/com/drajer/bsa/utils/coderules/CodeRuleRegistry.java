package com.drajer.bsa.utils.coderules;

import com.drajer.cda.utils.CdaGeneratorConstants;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;
import org.apache.commons.lang3.StringUtils;
import org.hl7.fhir.r4.model.CodeableConcept;
import org.hl7.fhir.r4.model.Coding;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Holds the codes behind each {@link CodeRule} and answers "does this code belong to this rule".
 *
 * <p>The codes are loaded once, at start-up, from the default rule file on the classpath ({@value
 * #DEFAULT_RULES_RESOURCE}) and, optionally, an external override file named by the {@code
 * ecr.code-rules.file} property. After loading, every lookup is a set lookup on {@code
 * system|code}.
 *
 * <p>Rule file format:
 *
 * <pre>
 * {
 *   "rules": [
 *     {
 *       "rule": "chiefComplaint",
 *       "resourceType": "Observation",
 *       "mode": "add",
 *       "include": [ { "system": "http://loinc.org", "codes": ["10154-3"] } ]
 *     }
 *   ]
 * }
 * </pre>
 *
 * <ul>
 *   <li>{@code rule} must be one of the {@link CodeRule} names. An unknown name stops start-up so
 *       that a typo is not silently ignored.
 *   <li>{@code resourceType} is optional; when present it must match the rule.
 *   <li>{@code mode} is only used in the override file: {@code add} (default) adds the codes to the
 *       default ones, {@code replace} replaces them.
 *   <li>Code systems are normalised on both sides, so {@code urn:oid:2.16.840.1.113883.6.1}, the
 *       bare OID and {@code http://loinc.org/} all match {@code http://loinc.org}.
 * </ul>
 *
 * <p>The registry is immutable once built and published through a volatile field, so lookups from
 * concurrent jobs need no locking.
 */
public final class CodeRuleRegistry {

  private static final Logger logger = LoggerFactory.getLogger(CodeRuleRegistry.class);

  public static final String DEFAULT_RULES_RESOURCE = "code-rules/default-code-rules.json";

  static final String MODE_ADD = "add";
  static final String MODE_REPLACE = "replace";

  private static final String KEY_SEPARATOR = "|";
  private static final String URN_OID_PREFIX = "urn:oid:";
  private static final Pattern OID_PATTERN = Pattern.compile("^[0-2](\\.\\d+)+$");
  private static final ObjectMapper MAPPER = new ObjectMapper();

  private static volatile CodeRuleRegistry instance;

  private final Map<CodeRule, Set<String>> keysByRule;

  private CodeRuleRegistry(Map<CodeRule, Set<String>> keysByRule) {
    Map<CodeRule, Set<String>> copy = new EnumMap<>(CodeRule.class);
    keysByRule.forEach((rule, keys) -> copy.put(rule, Collections.unmodifiableSet(keys)));
    this.keysByRule = Collections.unmodifiableMap(copy);
  }

  /**
   * Returns the active registry. If start-up has not initialised it (for example in a plain unit
   * test), the default rules are loaded on first use.
   */
  public static CodeRuleRegistry getInstance() {
    CodeRuleRegistry current = instance;
    if (current == null) {
      synchronized (CodeRuleRegistry.class) {
        current = instance;
        if (current == null) {
          current = load(null);
          instance = current;
        }
      }
    }
    return current;
  }

  /**
   * Loads the default rules plus the optional override file and makes them the active rules.
   *
   * @param overrideFile path of the external rule file, or blank for defaults only
   * @throws IllegalStateException when a rule file is missing, unreadable or invalid
   */
  public static synchronized CodeRuleRegistry initialize(String overrideFile) {
    CodeRuleRegistry loaded = load(overrideFile);
    instance = loaded;
    return loaded;
  }

  /** Builds a registry without publishing it. */
  static CodeRuleRegistry load(String overrideFile) {

    Map<CodeRule, Set<String>> rules = new EnumMap<>(CodeRule.class);
    for (CodeRule rule : CodeRule.values()) {
      rules.put(rule, new LinkedHashSet<>());
    }

    JsonNode defaults = readClasspath(DEFAULT_RULES_RESOURCE);
    applyRules(rules, defaults, DEFAULT_RULES_RESOURCE, false);

    List<CodeRule> missing = new ArrayList<>();
    rules.forEach(
        (rule, keys) -> {
          if (keys.isEmpty()) missing.add(rule);
        });
    if (!missing.isEmpty()) {
      throw new IllegalStateException(
          "Default code rule file " + DEFAULT_RULES_RESOURCE + " has no codes for " + missing);
    }

    if (StringUtils.isNotBlank(overrideFile)) {
      JsonNode override = readFile(overrideFile.trim());
      applyRules(rules, override, overrideFile.trim(), true);
    }

    warnAboutOverlaps(rules);

    CodeRuleRegistry registry = new CodeRuleRegistry(rules);
    logger.info(
        "Loaded {} code rules with {} codes (override file: {})",
        rules.size(),
        rules.values().stream().mapToInt(Set::size).sum(),
        StringUtils.isNotBlank(overrideFile) ? overrideFile.trim() : "none");
    return registry;
  }

  /** True when any coding of the concept belongs to the rule. */
  public boolean matches(CodeRule rule, CodeableConcept concept) {
    if (rule == null || concept == null || !concept.hasCoding()) {
      return false;
    }
    for (Coding c : concept.getCoding()) {
      if (matches(rule, c)) {
        return true;
      }
    }
    return false;
  }

  /** True when the coding has a system and code and belongs to the rule. */
  public boolean matches(CodeRule rule, Coding coding) {
    return coding != null
        && coding.hasSystem()
        && coding.hasCode()
        && matches(rule, coding.getSystem(), coding.getCode());
  }

  /** True when the system and code belong to the rule. */
  public boolean matches(CodeRule rule, String system, String code) {
    if (rule == null || StringUtils.isBlank(system) || StringUtils.isBlank(code)) {
      return false;
    }
    Set<String> keys = keysByRule.get(rule);
    return keys != null && keys.contains(key(system, code));
  }

  /** The {@code system|code} keys of a rule, with systems normalised. */
  public Set<String> getCodes(CodeRule rule) {
    return keysByRule.getOrDefault(rule, Collections.emptySet());
  }

  /**
   * Normalises a code system so that the OID and URI forms compare equal: strips {@code urn:oid:},
   * maps known OIDs to their URI (from {@code oid-uri-mapping-r4.properties}) and removes a
   * trailing slash.
   */
  public static String normalizeSystem(String system) {
    if (system == null) {
      return null;
    }
    String s = system.trim();
    String oid =
        s.regionMatches(true, 0, URN_OID_PREFIX, 0, URN_OID_PREFIX.length())
            ? s.substring(URN_OID_PREFIX.length())
            : s;
    if (OID_PATTERN.matcher(oid).matches()) {
      String uri = CdaGeneratorConstants.getURI(oid).getValue0();
      s = StringUtils.isNotBlank(uri) ? uri : URN_OID_PREFIX + oid;
    }
    while (s.endsWith("/")) {
      s = s.substring(0, s.length() - 1);
    }
    return s;
  }

  private static String key(String system, String code) {
    return normalizeSystem(system) + KEY_SEPARATOR + code.trim();
  }

  private static void applyRules(
      Map<CodeRule, Set<String>> rules, JsonNode root, String source, boolean isOverride) {

    JsonNode ruleNodes = root == null ? null : root.get("rules");
    if (ruleNodes == null || !ruleNodes.isArray()) {
      throw invalid(source, "the file must have a \"rules\" array");
    }

    Set<CodeRule> seen = new HashSet<>();
    for (JsonNode node : ruleNodes) {

      String name = text(node, "rule");
      CodeRule rule =
          CodeRule.fromRuleName(name)
              .orElseThrow(
                  () ->
                      invalid(
                          source,
                          "unknown rule \"" + name + "\". Valid rules: " + validRuleNames()));

      if (!seen.add(rule)) {
        throw invalid(source, "rule \"" + name + "\" is listed more than once");
      }

      String resourceType = text(node, "resourceType");
      if (resourceType != null && !resourceType.equals(rule.getResourceType().name())) {
        throw invalid(
            source,
            "rule \""
                + name
                + "\" applies to "
                + rule.getResourceType().name()
                + ", not "
                + resourceType);
      }

      String mode = text(node, "mode");
      if (mode == null) {
        mode = MODE_ADD;
      }
      if (!MODE_ADD.equals(mode) && !MODE_REPLACE.equals(mode)) {
        throw invalid(source, "rule \"" + name + "\" has unknown mode \"" + mode + "\"");
      }
      if (!isOverride && MODE_REPLACE.equals(mode)) {
        throw invalid(source, "\"mode\" is only allowed in the override file");
      }

      Set<String> keys = readIncludes(node, name, source);
      if (MODE_REPLACE.equals(mode)) {
        rules.get(rule).clear();
        logger.info("Code rule {} replaced by {} with {} codes", name, source, keys.size());
      } else if (isOverride) {
        logger.info("Code rule {} extended by {} with {} codes", name, source, keys.size());
      }
      rules.get(rule).addAll(keys);
    }
  }

  private static Set<String> readIncludes(JsonNode node, String name, String source) {

    JsonNode includes = node.get("include");
    if (includes == null || !includes.isArray() || includes.isEmpty()) {
      throw invalid(source, "rule \"" + name + "\" needs a non-empty \"include\" array");
    }

    Set<String> keys = new LinkedHashSet<>();
    for (JsonNode include : includes) {
      String system = text(include, "system");
      if (StringUtils.isBlank(system)) {
        throw invalid(source, "rule \"" + name + "\" has an include without a \"system\"");
      }
      JsonNode codes = include.get("codes");
      if (codes == null || !codes.isArray() || codes.isEmpty()) {
        throw invalid(
            source,
            "rule \"" + name + "\" system " + system + " needs a non-empty \"codes\" array");
      }
      for (JsonNode code : codes) {
        if (!code.isTextual() || StringUtils.isBlank(code.asText())) {
          throw invalid(
              source, "rule \"" + name + "\" system " + system + " has an empty or non-text code");
        }
        keys.add(key(system, code.asText()));
      }
    }
    return keys;
  }

  /**
   * Logs codes that belong to more than one rule for the same resource type. This is allowed (the
   * resource is then placed in both lists) but is usually a mistake in an override file.
   */
  private static void warnAboutOverlaps(Map<CodeRule, Set<String>> rules) {
    Map<String, Set<String>> rulesByKey = new HashMap<>();
    rules.forEach(
        (rule, keys) -> {
          for (String k : keys) {
            rulesByKey
                .computeIfAbsent(rule.getResourceType() + " " + k, x -> new TreeSet<>())
                .add(rule.getRuleName());
          }
        });
    rulesByKey.forEach(
        (k, names) -> {
          if (names.size() > 1) {
            logger.warn("Code {} belongs to more than one code rule: {}", k, names);
          }
        });
  }

  private static JsonNode readClasspath(String resource) {
    try (InputStream in = CodeRuleRegistry.class.getClassLoader().getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Code rule file " + resource + " not found on classpath");
      }
      return MAPPER.readTree(in);
    } catch (IOException e) {
      throw new IllegalStateException(
          "Code rule file " + resource + " is not valid JSON: " + e.getMessage(), e);
    }
  }

  private static JsonNode readFile(String file) {
    Path path = Path.of(file);
    if (!Files.isRegularFile(path) || !Files.isReadable(path)) {
      throw new IllegalStateException(
          "Code rule override file "
              + file
              + " (ecr.code-rules.file) does not exist or is not readable");
    }
    try (InputStream in = Files.newInputStream(path)) {
      return MAPPER.readTree(in);
    } catch (IOException e) {
      throw new IllegalStateException(
          "Code rule override file " + file + " is not valid JSON: " + e.getMessage(), e);
    }
  }

  private static String text(JsonNode node, String field) {
    JsonNode v = node == null ? null : node.get(field);
    return v == null || v.isNull() ? null : v.asText();
  }

  private static String validRuleNames() {
    List<String> names = new ArrayList<>();
    for (CodeRule r : CodeRule.values()) names.add(r.getRuleName());
    return String.join(", ", names);
  }

  private static IllegalStateException invalid(String source, String message) {
    return new IllegalStateException("Invalid code rule file " + source + ": " + message);
  }

  /** Clears the active registry. Tests only. */
  static synchronized void resetForTests() {
    instance = null;
  }
}
