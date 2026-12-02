package com.drajer.ecrapp.fhir.utils.ecrretry;

import ca.uhn.fhir.rest.server.exceptions.BaseServerResponseException;
import java.time.Duration;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ThreadLocalRandom;
import org.apache.commons.lang3.StringUtils;
import org.springframework.retry.RetryContext;
import org.springframework.retry.backoff.BackOffContext;
import org.springframework.retry.backoff.BackOffInterruptedException;
import org.springframework.retry.backoff.BackOffPolicy;

/**
 * Back-off between retries of a FHIR request to the EHR.
 *
 * <p>If the failed response carried a {@code Retry-After} header (seconds or an HTTP date), the
 * retry waits that long, up to {@code ecrfhirretrytemplate.retryAfterMaxMillis}. Otherwise it waits
 * the configured period ({@code retryWaitTimeInMillis}) varied by up to {@code jitterPercent} in
 * either direction, so that many jobs retrying the same EHR at the same moment are spread out.
 */
public class RetryAfterBackOffPolicy implements BackOffPolicy {

  /** Waits the given number of milliseconds. Replaced in tests. */
  @FunctionalInterface
  public interface Sleeper {
    void sleep(long millis) throws InterruptedException;
  }

  private static final class Context implements BackOffContext {
    private static final long serialVersionUID = 1L;
    private final transient RetryContext retryContext;

    Context(RetryContext retryContext) {
      this.retryContext = retryContext;
    }
  }

  private volatile long backOffPeriod;
  private final long retryAfterMaxMillis;
  private final int jitterPercent;
  private final Sleeper sleeper;

  public RetryAfterBackOffPolicy(
      long backOffPeriod, long retryAfterMaxMillis, int jitterPercent, Sleeper sleeper) {
    this.backOffPeriod = Math.max(0, backOffPeriod);
    this.retryAfterMaxMillis = Math.max(0, retryAfterMaxMillis);
    this.jitterPercent = Math.max(0, Math.min(100, jitterPercent));
    this.sleeper = sleeper;
  }

  public RetryAfterBackOffPolicy(long backOffPeriod, long retryAfterMaxMillis, int jitterPercent) {
    this(backOffPeriod, retryAfterMaxMillis, jitterPercent, Thread::sleep);
  }

  /** Sets the wait used when the response has no Retry-After header. */
  public void setBackOffPeriod(long backOffPeriod) {
    this.backOffPeriod = Math.max(0, backOffPeriod);
  }

  public long getBackOffPeriod() {
    return backOffPeriod;
  }

  @Override
  public BackOffContext start(RetryContext context) {
    return new Context(context);
  }

  @Override
  public void backOff(BackOffContext backOffContext) {
    Throwable last =
        backOffContext instanceof Context ctx && ctx.retryContext != null
            ? ctx.retryContext.getLastThrowable()
            : null;
    try {
      sleeper.sleep(waitMillis(last));
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new BackOffInterruptedException("Interrupted while waiting to retry", e);
    }
  }

  /** The wait before the next attempt after the given failure. */
  long waitMillis(Throwable failure) {
    Duration retryAfter = retryAfter(failure);
    if (retryAfter != null) {
      return Math.min(retryAfter.toMillis(), retryAfterMaxMillis);
    }
    long period = backOffPeriod;
    long spread = period * jitterPercent / 100;
    if (spread <= 0) {
      return period;
    }
    return Math.max(0, period - spread + ThreadLocalRandom.current().nextLong(2 * spread + 1));
  }

  /** The Retry-After of the HAPI response behind the failure, or null. */
  static Duration retryAfter(Throwable failure) {
    Throwable t = failure;
    for (int depth = 0; t != null && depth < 10; depth++, t = t.getCause()) {
      if (t instanceof BaseServerResponseException serverException) {
        return parse(header(serverException.getResponseHeaders(), "Retry-After"));
      }
    }
    return null;
  }

  private static String header(Map<String, List<String>> headers, String name) {
    if (headers == null) {
      return null;
    }
    for (Map.Entry<String, List<String>> e : headers.entrySet()) {
      if (name.equalsIgnoreCase(e.getKey()) && e.getValue() != null && !e.getValue().isEmpty()) {
        return e.getValue().get(0);
      }
    }
    return null;
  }

  static Duration parse(String value) {
    if (StringUtils.isBlank(value)) {
      return null;
    }
    String v = value.trim();
    try {
      return Duration.ofSeconds(Math.max(0, Long.parseLong(v)));
    } catch (NumberFormatException notSeconds) {
      try {
        Duration d =
            Duration.between(
                ZonedDateTime.now(), ZonedDateTime.parse(v, DateTimeFormatter.RFC_1123_DATE_TIME));
        return d.isNegative() ? Duration.ZERO : d;
      } catch (DateTimeParseException notDate) {
        return null;
      }
    }
  }
}
