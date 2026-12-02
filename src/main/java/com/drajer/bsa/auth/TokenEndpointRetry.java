package com.drajer.bsa.auth;

import java.net.ConnectException;
import java.net.SocketTimeoutException;
import java.time.Duration;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.util.Arrays;
import java.util.Collections;
import java.util.Locale;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ThreadLocalRandom;
import java.util.function.LongSupplier;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.HttpHeaders;
import org.springframework.stereotype.Component;
import org.springframework.web.client.HttpStatusCodeException;
import org.springframework.web.client.ResourceAccessException;

/**
 * Retries calls to EHR token and SMART configuration endpoints that fail with a temporary error.
 *
 * <p>Retried: HTTP status codes in {@code ecr.ehr.token.retry.status-codes} (default 429, 500, 502,
 * 503, 504), connection refused and connect timeouts. Not retried: other 4xx responses (for example
 * 400 or 401 for invalid client credentials, which a retry cannot fix) and read timeouts (the
 * caller has already waited the full read timeout).
 *
 * <p>Between attempts the thread waits an exponential backoff with jitter: for attempt n the delay
 * is between half and all of {@code min(max-backoff-ms, initial-backoff-ms x 2^(n-1))}, so that
 * instances retrying at the same time are spread out. If the response has a {@code Retry-After}
 * header, that wait is used instead; if it is longer than {@code max-backoff-ms}, the call is not
 * retried and fails at once, and the scheduler retries the job later.
 *
 * <p>The thread calling the token endpoint holds the per-server token lock in {@link
 * EhrAccessTokenCache}, so a retry is only made if the elapsed time, the wait and one more call
 * (connect + read timeout) fit within {@code ecr.ehr.token.lock-timeout-seconds}.
 *
 * <p>{@code ecr.ehr.token.retry.max-attempts=0} turns retries off.
 *
 * <p><b>Cooldown.</b> When a call still fails with a retryable error after its retries, no further
 * call is made to that endpoint from this instance until the cooldown ends: the {@code Retry-After}
 * of the response (up to {@code ecr.ehr.token.max-cooldown-seconds}), otherwise {@code
 * ecr.ehr.token.cooldown-seconds}, doubled for each further consecutive failure, with jitter. A
 * call during the cooldown fails at once with {@link TokenEndpointCooldownException}, so jobs
 * waiting for a token do not each call a rate-limited or failing token endpoint. The next
 * successful call ends the cooldown. {@code ecr.ehr.token.cooldown-seconds=0} turns it off.
 */
@Component
public class TokenEndpointRetry {

  private static final Logger logger = LoggerFactory.getLogger(TokenEndpointRetry.class);

  static final int DEFAULT_MAX_RETRIES = 2;
  static final long DEFAULT_INITIAL_BACKOFF_MILLIS = 500;
  static final long DEFAULT_MAX_BACKOFF_MILLIS = 5_000;

  /** Waits the given number of milliseconds. Replaced in tests. */
  @FunctionalInterface
  interface Sleeper {
    void sleep(long millis) throws InterruptedException;
  }

  private final int maxRetries;
  private final long initialBackoffMillis;
  private final long maxBackoffMillis;
  private final Set<Integer> retryStatusCodes;
  private final long budgetMillis;
  private final Sleeper sleeper;
  private final LongSupplier clockMillis;
  private final long cooldownMillis;
  private final long maxCooldownMillis;

  /** Endpoint → cooldown after its last retryable failure. */
  private final ConcurrentHashMap<String, Cooldown> cooldowns = new ConcurrentHashMap<>();

  private record Cooldown(long untilMillis, int consecutiveFailures, String cause) {}

  @Autowired
  public TokenEndpointRetry(
      @Value("${ecr.ehr.token.retry.max-attempts:" + DEFAULT_MAX_RETRIES + "}") int maxRetries,
      @Value("${ecr.ehr.token.retry.initial-backoff-ms:" + DEFAULT_INITIAL_BACKOFF_MILLIS + "}")
          long initialBackoffMillis,
      @Value("${ecr.ehr.token.retry.max-backoff-ms:" + DEFAULT_MAX_BACKOFF_MILLIS + "}")
          long maxBackoffMillis,
      @Value("${ecr.ehr.token.retry.status-codes:429,500,502,503,504}") String retryStatusCodes,
      @Value("${ecr.ehr.token.connect-timeout-ms:15000}") int connectTimeoutMillis,
      @Value("${ecr.ehr.token.read-timeout-ms:120000}") int readTimeoutMillis,
      @Value("${ecr.ehr.token.lock-timeout-seconds:140}") long lockTimeoutSeconds,
      @Value("${ecr.ehr.token.cooldown-seconds:30}") long cooldownSeconds,
      @Value("${ecr.ehr.token.max-cooldown-seconds:300}") long maxCooldownSeconds) {
    this(
        maxRetries,
        initialBackoffMillis,
        maxBackoffMillis,
        parseStatusCodes(retryStatusCodes),
        lockTimeoutSeconds * 1000
            - TokenEndpointHttp.effectiveConnectTimeout(connectTimeoutMillis)
            - TokenEndpointHttp.effectiveReadTimeout(readTimeoutMillis),
        Thread::sleep,
        System::currentTimeMillis,
        cooldownSeconds * 1000,
        maxCooldownSeconds * 1000);
  }

  TokenEndpointRetry(
      int maxRetries,
      long initialBackoffMillis,
      long maxBackoffMillis,
      Set<Integer> retryStatusCodes,
      long budgetMillis,
      Sleeper sleeper,
      LongSupplier clockMillis) {
    this(
        maxRetries,
        initialBackoffMillis,
        maxBackoffMillis,
        retryStatusCodes,
        budgetMillis,
        sleeper,
        clockMillis,
        0,
        0);
  }

  TokenEndpointRetry(
      int maxRetries,
      long initialBackoffMillis,
      long maxBackoffMillis,
      Set<Integer> retryStatusCodes,
      long budgetMillis,
      Sleeper sleeper,
      LongSupplier clockMillis,
      long cooldownMillis,
      long maxCooldownMillis) {
    this.cooldownMillis = Math.max(0, cooldownMillis);
    this.maxCooldownMillis = Math.max(this.cooldownMillis, maxCooldownMillis);
    this.maxRetries = Math.max(0, maxRetries);
    this.initialBackoffMillis = Math.max(1, initialBackoffMillis);
    this.maxBackoffMillis = Math.max(this.initialBackoffMillis, maxBackoffMillis);
    this.retryStatusCodes = retryStatusCodes;
    this.budgetMillis = budgetMillis;
    this.sleeper = sleeper;
    this.clockMillis = clockMillis;
  }

  /** No retries: the call is made once. Used when no retry component is available. */
  public static TokenEndpointRetry disabled() {
    return new TokenEndpointRetry(
        0, 1, 1, Collections.emptySet(), 0, millis -> {}, System::currentTimeMillis, 0, 0);
  }

  /** Returns the retry component, or one with retries disabled when it is null. */
  public static TokenEndpointRetry orDisabled(TokenEndpointRetry retry) {
    return retry != null ? retry : disabled();
  }

  /**
   * Makes the call, retrying temporary failures as described in the class documentation.
   *
   * @param endpoint the URL called, used only in log messages.
   * @param call the HTTP call.
   * @return the result of the first successful call.
   * @throws RuntimeException the last failure when the call is not retried or retries are used up.
   */
  public <T> T execute(String endpoint, Supplier<T> call) {
    long started = clockMillis.getAsLong();
    checkCooldown(endpoint, started);
    int attempt = 0;
    while (true) {
      attempt++;
      try {
        T result = call.get();
        cooldowns.remove(endpoint);
        return result;
      } catch (RuntimeException e) {
        long waitMillis = waitBeforeRetry(e, attempt, started, endpoint);
        if (waitMillis < 0) {
          startCooldown(endpoint, e);
          throw e;
        }
        logger.warn(
            "Token endpoint {} failed ({}), attempt {} of {}; retrying in {} ms",
            endpoint,
            describe(e),
            attempt,
            maxRetries + 1,
            waitMillis);
        sleep(waitMillis, e);
      }
    }
  }

  /** Fails at once, without calling the endpoint, while its cooldown lasts. */
  private void checkCooldown(String endpoint, long now) {
    Cooldown c = cooldowns.get(endpoint);
    if (c != null && now < c.untilMillis()) {
      throw new TokenEndpointCooldownException(
          "Token endpoint "
              + endpoint
              + " is not called for another "
              + ((c.untilMillis() - now + 999) / 1000)
              + " s after "
              + c.consecutiveFailures()
              + " failed request(s) ("
              + c.cause()
              + ")");
    }
  }

  /** After a retryable failure, no call to the endpoint is made until the cooldown ends. */
  private void startCooldown(String endpoint, RuntimeException e) {
    if (cooldownMillis <= 0 || !isRetryable(e)) {
      return;
    }
    Duration retryAfter = retryAfter(e);
    long now = clockMillis.getAsLong();
    Cooldown next =
        cooldowns.compute(
            endpoint,
            (key, previous) -> {
              int failures = previous == null ? 1 : previous.consecutiveFailures() + 1;
              long length;
              if (retryAfter != null) {
                length = Math.min(retryAfter.toMillis(), maxCooldownMillis);
              } else {
                long exponential = cooldownMillis << Math.min(failures - 1, 20);
                long capped = Math.min(maxCooldownMillis, exponential);
                long spread = capped / 5; // +/- 20%
                length = capped - spread + ThreadLocalRandom.current().nextLong(2 * spread + 1);
              }
              return new Cooldown(now + length, failures, describe(e));
            });
    logger.warn(
        "Token endpoint {} failed ({}); no further request to it for {} ms",
        endpoint,
        next.cause(),
        next.untilMillis() - now);
  }

  /** Returns how long to wait before the next attempt, or -1 if the call is not retried. */
  private long waitBeforeRetry(RuntimeException e, int attempt, long started, String endpoint) {
    if (attempt > maxRetries || !isRetryable(e)) {
      return -1;
    }
    long waitMillis;
    Duration retryAfter = retryAfter(e);
    if (retryAfter != null) {
      waitMillis = retryAfter.toMillis();
      if (waitMillis > maxBackoffMillis) {
        logger.warn(
            "Token endpoint {} returned {} with Retry-After of {} s, longer than"
                + " ecr.ehr.token.retry.max-backoff-ms; not retrying now",
            endpoint,
            describe(e),
            retryAfter.toSeconds());
        return -1;
      }
    } else {
      waitMillis = backoffWithJitter(attempt);
    }
    long elapsed = clockMillis.getAsLong() - started;
    if (elapsed + waitMillis > budgetMillis) {
      logger.warn(
          "Token endpoint {} failed ({}); not retrying because another attempt would not finish"
              + " within ecr.ehr.token.lock-timeout-seconds",
          endpoint,
          describe(e));
      return -1;
    }
    return waitMillis;
  }

  /** Exponential backoff with jitter: between half and all of the capped exponential delay. */
  long backoffWithJitter(int attempt) {
    long exponential = initialBackoffMillis << Math.min(attempt - 1, 20);
    long capped = Math.min(maxBackoffMillis, exponential);
    long half = capped / 2;
    return half + ThreadLocalRandom.current().nextLong(capped - half + 1);
  }

  boolean isRetryable(RuntimeException e) {
    if (e instanceof HttpStatusCodeException statusException) {
      return retryStatusCodes.contains(statusException.getStatusCode().value());
    }
    if (e instanceof ResourceAccessException) {
      Throwable cause = e.getCause();
      if (cause instanceof ConnectException) {
        return true; // connection refused: the request never reached the server
      }
      return cause instanceof SocketTimeoutException
          && StringUtils.containsIgnoreCase(cause.getMessage(), "connect");
    }
    return false;
  }

  /** The Retry-After header of an HTTP error response (seconds or HTTP date), or null. */
  static Duration retryAfter(RuntimeException e) {
    if (!(e instanceof HttpStatusCodeException statusException)) {
      return null;
    }
    HttpHeaders headers = statusException.getResponseHeaders();
    String value = headers == null ? null : headers.getFirst(HttpHeaders.RETRY_AFTER);
    if (StringUtils.isBlank(value)) {
      return null;
    }
    value = value.trim();
    try {
      return Duration.ofSeconds(Math.max(0, Long.parseLong(value)));
    } catch (NumberFormatException notSeconds) {
      try {
        Duration untilDate =
            Duration.between(
                ZonedDateTime.now(),
                ZonedDateTime.parse(value, DateTimeFormatter.RFC_1123_DATE_TIME));
        return untilDate.isNegative() ? Duration.ZERO : untilDate;
      } catch (DateTimeParseException notDate) {
        return null;
      }
    }
  }

  private void sleep(long millis, RuntimeException failure) {
    try {
      sleeper.sleep(millis);
    } catch (InterruptedException interrupted) {
      Thread.currentThread().interrupt();
      failure.addSuppressed(interrupted);
      throw failure;
    }
  }

  private static String describe(RuntimeException e) {
    if (e instanceof HttpStatusCodeException statusException) {
      return "HTTP " + statusException.getStatusCode().value();
    }
    Throwable cause = e.getCause() != null ? e.getCause() : e;
    return cause.getClass().getSimpleName();
  }

  static Set<Integer> parseStatusCodes(String codes) {
    if (StringUtils.isBlank(codes)) {
      return Collections.emptySet();
    }
    return Arrays.stream(codes.split(","))
        .map(String::trim)
        .filter(StringUtils::isNumeric)
        .map(Integer::valueOf)
        .collect(Collectors.toUnmodifiableSet());
  }

  @Override
  public String toString() {
    return String.format(
        Locale.ROOT,
        "TokenEndpointRetry[maxRetries=%d, initialBackoffMs=%d, maxBackoffMs=%d, statusCodes=%s,"
            + " budgetMs=%d]",
        maxRetries,
        initialBackoffMillis,
        maxBackoffMillis,
        retryStatusCodes,
        budgetMillis);
  }
}
