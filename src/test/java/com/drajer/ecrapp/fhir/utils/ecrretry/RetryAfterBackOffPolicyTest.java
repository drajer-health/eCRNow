package com.drajer.ecrapp.fhir.utils.ecrretry;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import ca.uhn.fhir.rest.server.exceptions.BaseServerResponseException;
import ca.uhn.fhir.rest.server.exceptions.InternalErrorException;
import com.drajer.ecrapp.fhir.utils.RetryableException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import org.junit.Test;

public class RetryAfterBackOffPolicyTest {

  private static RetryableException withRetryAfter(String value) {
    BaseServerResponseException hapi = new InternalErrorException("busy");
    hapi.addResponseHeader("Retry-After", value);
    return new RetryableException(hapi, 429, "GET");
  }

  @Test
  public void retryAfter_isHonoured_upToTheMaximum() {
    RetryAfterBackOffPolicy policy = new RetryAfterBackOffPolicy(1000, 10_000, 20, ms -> {});
    assertEquals(3_000, policy.waitMillis(withRetryAfter("3")));
    assertEquals(10_000, policy.waitMillis(withRetryAfter("60")));
  }

  @Test
  public void withoutRetryAfter_waitsThePeriodWithJitter() {
    RetryAfterBackOffPolicy policy = new RetryAfterBackOffPolicy(1000, 10_000, 20, ms -> {});
    for (int i = 0; i < 100; i++) {
      long wait = policy.waitMillis(new RetryableException("busy", 503, "GET"));
      assertTrue(wait >= 800 && wait <= 1200);
    }
  }

  @Test
  public void noJitter_keepsTheFixedPeriod() {
    RetryAfterBackOffPolicy policy = new RetryAfterBackOffPolicy(1000, 10_000, 0, ms -> {});
    assertEquals(1000, policy.waitMillis(null));
    policy.setBackOffPeriod(2000);
    assertEquals(2000, policy.waitMillis(null));
  }

  @Test
  public void backOff_sleepsTheComputedWait() {
    List<Long> sleeps = new ArrayList<>();
    RetryAfterBackOffPolicy policy = new RetryAfterBackOffPolicy(1000, 10_000, 0, sleeps::add);
    policy.backOff(policy.start(null));
    assertEquals(List.of(1000L), sleeps);
  }

  @Test
  public void parse_acceptsSecondsAndRejectsGarbage() {
    assertEquals(Duration.ofSeconds(5), RetryAfterBackOffPolicy.parse("5"));
    assertNull(RetryAfterBackOffPolicy.parse("soon"));
    assertNull(RetryAfterBackOffPolicy.parse(" "));
  }
}
