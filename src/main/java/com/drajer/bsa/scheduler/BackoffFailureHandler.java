package com.drajer.bsa.scheduler;

import com.github.kagkarlsson.scheduler.task.ExecutionComplete;
import com.github.kagkarlsson.scheduler.task.ExecutionOperations;
import com.github.kagkarlsson.scheduler.task.FailureHandler;
import java.time.Duration;
import java.time.Instant;
import java.util.concurrent.ThreadLocalRandom;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Reschedules a failed scheduled job with exponential backoff and jitter.
 *
 * <p>The first retry waits {@code initialDelay}; each further retry waits {@code multiplier} times
 * longer, up to {@code maxDelay}. The wait is varied by up to {@code jitterPercent} in either
 * direction, so that jobs that failed together (for example during an EHR outage) do not all run
 * again at the same moment. How many times a job is retried is still limited by {@code
 * timer.retries}.
 */
public class BackoffFailureHandler<T> implements FailureHandler<T> {

  private static final Logger logger = LoggerFactory.getLogger(BackoffFailureHandler.class);

  private final Duration initialDelay;
  private final double multiplier;
  private final Duration maxDelay;
  private final int jitterPercent;

  public BackoffFailureHandler(
      Duration initialDelay, double multiplier, Duration maxDelay, int jitterPercent) {
    this.initialDelay =
        initialDelay == null || initialDelay.isNegative() || initialDelay.isZero()
            ? Duration.ofMinutes(5)
            : initialDelay;
    this.multiplier = multiplier < 1 ? 1 : multiplier;
    this.maxDelay =
        maxDelay == null || maxDelay.compareTo(this.initialDelay) < 0
            ? this.initialDelay
            : maxDelay;
    this.jitterPercent = Math.max(0, Math.min(100, jitterPercent));
  }

  @Override
  public void onFailure(ExecutionComplete executionComplete, ExecutionOperations<T> operations) {
    int previousFailures = executionComplete.getExecution().consecutiveFailures;
    Duration delay = delayAfter(previousFailures);
    Instant nextTry = executionComplete.getTimeDone().plus(delay);
    logger.info(
        "Execution {} failed (consecutive failures {}); retrying in {} s at {}",
        executionComplete.getExecution().taskInstance,
        previousFailures + 1,
        delay.toSeconds(),
        nextTry);
    operations.reschedule(executionComplete, nextTry);
  }

  /** The wait before the next attempt after the given number of earlier consecutive failures. */
  Duration delayAfter(int previousFailures) {
    double factor = Math.pow(multiplier, Math.max(0, Math.min(previousFailures, 30)));
    long base = (long) Math.min(maxDelay.toMillis(), initialDelay.toMillis() * factor);
    long spread = base * jitterPercent / 100;
    long millis =
        spread <= 0 ? base : base - spread + ThreadLocalRandom.current().nextLong(2 * spread + 1);
    return Duration.ofMillis(Math.max(1000, millis));
  }
}
