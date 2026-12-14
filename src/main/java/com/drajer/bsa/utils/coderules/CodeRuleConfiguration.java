package com.drajer.bsa.utils.coderules;

import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.annotation.Configuration;

/**
 * Loads the code rules at start-up so that a missing or invalid override file stops the application
 * before any job runs, instead of failing on the first eICR.
 *
 * <p>Property: {@code ecr.code-rules.file} - optional path of an external JSON rule file that adds
 * to or replaces the default codes. See {@link CodeRuleRegistry} for the format.
 */
@Configuration
public class CodeRuleConfiguration {

  public CodeRuleConfiguration(@Value("${ecr.code-rules.file:}") String overrideFile) {
    CodeRuleRegistry.initialize(overrideFile);
  }
}
