package com.drajer.bsa.auth;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.net.ConnectException;
import java.net.SocketTimeoutException;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import org.junit.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.web.client.HttpClientErrorException;
import org.springframework.web.client.HttpServerErrorException;
import org.springframework.web.client.ResourceAccessException;

public class TokenEndpointRetryTest {

  private static final String URL = "https://ehr.example.org/token";
  private static final Set<Integer> CODES = Set.of(429, 500, 502, 503, 504);

  private final List<Long> sleeps = new ArrayList<>();
  private final AtomicLong now = new AtomicLong(1_000_000);

  /** Retry with a fake clock: sleeping advances the clock instead of waiting. */
  private TokenEndpointRetry retry(int maxRetries, long budgetMillis) {
    return new TokenEndpointRetry(
        maxRetries,
        500,
        5_000,
        CODES,
        budgetMillis,
        millis -> {
          sleeps.add(millis);
          now.addAndGet(millis);
        },
        now::get);
  }

  /** Retry with a 30 s cooldown (max 300 s) after a failed request. */
  private TokenEndpointRetry withCooldown(int maxRetries) {
    return new TokenEndpointRetry(
        maxRetries,
        500,
        5_000,
        CODES,
        60_000,
        millis -> {
          sleeps.add(millis);
          now.addAndGet(millis);
        },
        now::get,
        30_000,
        300_000);
  }

  private static HttpClientErrorException tooManyRequests(String retryAfter) {
    HttpHeaders headers = new HttpHeaders();
    if (retryAfter != null) {
      headers.add(HttpHeaders.RETRY_AFTER, retryAfter);
    }
    return HttpClientErrorException.create(
        HttpStatus.TOO_MANY_REQUESTS,
        "Too Many Requests",
        headers,
        new byte[0],
        StandardCharsets.UTF_8);
  }

  private static HttpServerErrorException serverError(HttpStatus status) {
    return HttpServerErrorException.create(
        status, status.getReasonPhrase(), new HttpHeaders(), new byte[0], StandardCharsets.UTF_8);
  }

  /** A call that fails with the given exceptions in turn, then returns "token". */
  private static class FailingCall implements java.util.function.Supplier<String> {
    private final RuntimeException[] failures;
    private final AtomicInteger calls = new AtomicInteger();

    FailingCall(RuntimeException... failures) {
      this.failures = failures;
    }

    @Override
    public String get() {
      int call = calls.getAndIncrement();
      if (call < failures.length) {
        throw failures[call];
      }
      return "token";
    }
  }

  @Test
  public void tooManyRequests_thenSuccess_isRetried() {
    FailingCall call = new FailingCall(tooManyRequests(null));

    assertEquals("token", retry(2, 5_000).execute(URL, call));
    assertEquals(2, call.calls.get());
    assertEquals(1, sleeps.size());
  }

  @Test
  public void serverErrors_areRetried_untilAttemptsUsedUp() {
    HttpServerErrorException last = serverError(HttpStatus.SERVICE_UNAVAILABLE);
    FailingCall call =
        new FailingCall(
            serverError(HttpStatus.BAD_GATEWAY),
            serverError(HttpStatus.GATEWAY_TIMEOUT),
            last,
            serverError(HttpStatus.SERVICE_UNAVAILABLE));

    RuntimeException thrown =
        assertThrows(RuntimeException.class, () -> retry(2, 60_000).execute(URL, call));

    assertSame(last, thrown);
    assertEquals(3, call.calls.get()); // first call + 2 retries
    assertEquals(2, sleeps.size());
  }

  @Test
  public void unauthorized_isNotRetried() {
    FailingCall call =
        new FailingCall(
            HttpClientErrorException.create(
                HttpStatus.UNAUTHORIZED,
                "Unauthorized",
                new HttpHeaders(),
                new byte[0],
                StandardCharsets.UTF_8));

    assertThrows(HttpClientErrorException.class, () -> retry(2, 60_000).execute(URL, call));
    assertEquals(1, call.calls.get());
    assertTrue(sleeps.isEmpty());
  }

  @Test
  public void retryAfterSeconds_isUsedAsTheWait() {
    FailingCall call = new FailingCall(tooManyRequests("2"));

    assertEquals("token", retry(2, 60_000).execute(URL, call));
    assertEquals(List.of(2_000L), sleeps);
  }

  @Test
  public void retryAfterLongerThanMaxBackoff_isNotRetried() {
    FailingCall call = new FailingCall(tooManyRequests("60"));

    assertThrows(HttpClientErrorException.class, () -> retry(2, 600_000).execute(URL, call));
    assertEquals(1, call.calls.get());
    assertTrue(sleeps.isEmpty());
  }

  @Test
  public void connectFailures_areRetried() {
    FailingCall call =
        new FailingCall(
            new ResourceAccessException("refused", new ConnectException("Connection refused")),
            new ResourceAccessException(
                "timeout", new SocketTimeoutException("Connect timed out")));

    assertEquals("token", retry(2, 60_000).execute(URL, call));
    assertEquals(3, call.calls.get());
  }

  @Test
  public void readTimeout_isNotRetried() {
    FailingCall call =
        new FailingCall(
            new ResourceAccessException("timeout", new SocketTimeoutException("Read timed out")));

    assertThrows(ResourceAccessException.class, () -> retry(2, 60_000).execute(URL, call));
    assertEquals(1, call.calls.get());
  }

  @Test
  public void retryThatDoesNotFitTheLockBudget_isNotMade() {
    FailingCall call = new FailingCall(tooManyRequests("2"));

    // Budget of 1 s: waiting 2 s would leave too little time before the lock timeout.
    assertThrows(HttpClientErrorException.class, () -> retry(2, 1_000).execute(URL, call));
    assertEquals(1, call.calls.get());
  }

  @Test
  public void disabled_makesOneCall() {
    FailingCall call = new FailingCall(tooManyRequests(null));

    assertThrows(
        HttpClientErrorException.class,
        () -> TokenEndpointRetry.orDisabled(null).execute(URL, call));
    assertEquals(1, call.calls.get());
  }

  @Test
  public void backoff_isExponentialWithJitter_andCapped() {
    TokenEndpointRetry retry = retry(5, 60_000);
    for (int i = 0; i < 200; i++) {
      long first = retry.backoffWithJitter(1); // 500 ms -> 250..500
      long second = retry.backoffWithJitter(2); // 1000 ms -> 500..1000
      long capped = retry.backoffWithJitter(10); // capped at 5000 -> 2500..5000
      assertTrue(first >= 250 && first <= 500);
      assertTrue(second >= 500 && second <= 1_000);
      assertTrue(capped >= 2_500 && capped <= 5_000);
    }
  }

  @Test
  public void retryAfter_parsesSecondsAndIgnoresInvalidValues() {
    assertEquals(Duration.ofSeconds(7), TokenEndpointRetry.retryAfter(tooManyRequests("7")));
    assertNull(TokenEndpointRetry.retryAfter(tooManyRequests("soon")));
    assertNull(TokenEndpointRetry.retryAfter(tooManyRequests(null)));
    assertNull(TokenEndpointRetry.retryAfter(new IllegalStateException("not http")));
  }

  @Test
  public void statusCodes_areParsedFromTheProperty() {
    assertEquals(Set.of(429, 503), TokenEndpointRetry.parseStatusCodes(" 429, 503 ,abc"));
    assertTrue(TokenEndpointRetry.parseStatusCodes("").isEmpty());
    assertFalse(TokenEndpointRetry.parseStatusCodes("429").contains(500));
  }

  @Test
  public void afterFailure_endpointIsNotCalledDuringCooldown() {
    TokenEndpointRetry retry = withCooldown(0);
    FailingCall first = new FailingCall(tooManyRequests(null));
    assertThrows(HttpClientErrorException.class, () -> retry.execute(URL, first));

    now.addAndGet(10_000); // within the 30 s (+/- 20%) cooldown
    FailingCall second = new FailingCall();
    assertThrows(TokenEndpointCooldownException.class, () -> retry.execute(URL, second));
    assertEquals(0, second.calls.get());
  }

  @Test
  public void afterCooldown_endpointIsCalledAgain_andSuccessEndsTheCooldown() {
    TokenEndpointRetry retry = withCooldown(0);
    assertThrows(
        HttpClientErrorException.class,
        () -> retry.execute(URL, new FailingCall(tooManyRequests(null))));

    now.addAndGet(40_000); // past the longest first cooldown (36 s)
    FailingCall call = new FailingCall();
    assertEquals("token", retry.execute(URL, call));
    assertEquals("token", retry.execute(URL, new FailingCall()));
  }

  @Test
  public void cooldown_usesRetryAfter() {
    TokenEndpointRetry retry = withCooldown(2);
    assertThrows(
        HttpClientErrorException.class,
        () -> retry.execute(URL, new FailingCall(tooManyRequests("120"))));

    now.addAndGet(100_000);
    assertThrows(TokenEndpointCooldownException.class, () -> retry.execute(URL, new FailingCall()));
    now.addAndGet(21_000);
    assertEquals("token", retry.execute(URL, new FailingCall()));
  }

  @Test
  public void cooldown_isPerEndpoint() {
    TokenEndpointRetry retry = withCooldown(0);
    assertThrows(
        HttpClientErrorException.class,
        () -> retry.execute(URL, new FailingCall(tooManyRequests(null))));

    assertEquals("token", retry.execute("https://other.example.org/token", new FailingCall()));
  }

  @Test
  public void unauthorized_startsNoCooldown() {
    TokenEndpointRetry retry = withCooldown(0);
    FailingCall call =
        new FailingCall(
            HttpClientErrorException.create(
                HttpStatus.UNAUTHORIZED,
                "Unauthorized",
                new HttpHeaders(),
                new byte[0],
                StandardCharsets.UTF_8));
    assertThrows(HttpClientErrorException.class, () -> retry.execute(URL, call));

    assertEquals("token", retry.execute(URL, new FailingCall()));
  }
}
