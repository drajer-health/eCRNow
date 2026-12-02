package com.drajer.bsa.scheduler;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.time.Duration;
import org.junit.Test;

public class BackoffFailureHandlerTest {

  @Test
  public void delay_growsExponentially_withJitter_andIsCapped() {
    BackoffFailureHandler<Object> handler =
        new BackoffFailureHandler<>(Duration.ofMinutes(5), 2.0, Duration.ofMinutes(60), 20);
    for (int i = 0; i < 100; i++) {
      long first = handler.delayAfter(0).toSeconds(); // 300 s +/- 20%
      long second = handler.delayAfter(1).toSeconds(); // 600 s +/- 20%
      long capped = handler.delayAfter(10).toSeconds(); // 3600 s +/- 20%
      assertTrue(first >= 240 && first <= 360);
      assertTrue(second >= 480 && second <= 720);
      assertTrue(capped >= 2880 && capped <= 4320);
    }
  }

  @Test
  public void withoutJitter_firstRetryMatchesTheFiveMinutesUsedBefore() {
    BackoffFailureHandler<Object> handler =
        new BackoffFailureHandler<>(Duration.ofMinutes(5), 2.0, Duration.ofMinutes(60), 0);
    assertEquals(Duration.ofMinutes(5), handler.delayAfter(0));
    assertEquals(Duration.ofMinutes(10), handler.delayAfter(1));
  }

  @Test
  public void invalidSettings_fallBackToFiveMinutes() {
    BackoffFailureHandler<Object> handler = new BackoffFailureHandler<>(Duration.ZERO, 0, null, 0);
    assertEquals(Duration.ofMinutes(5), handler.delayAfter(0));
    assertEquals(Duration.ofMinutes(5), handler.delayAfter(3));
  }
}
