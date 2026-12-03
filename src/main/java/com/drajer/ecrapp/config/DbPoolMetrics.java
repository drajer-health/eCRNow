package com.drajer.ecrapp.config;

import com.zaxxer.hikari.HikariPoolMXBean;
import com.zaxxer.hikari.metrics.IMetricsTracker;
import com.zaxxer.hikari.metrics.MetricsTrackerFactory;
import com.zaxxer.hikari.metrics.PoolStats;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Supplier;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Database connection pool metrics without Actuator or Micrometer.
 *
 * <p>Hikari calls this tracker on every connection borrow, return and timeout, so the numbers are
 * exact rather than sampled. It records:
 *
 * <ul>
 *   <li>live pool state: active (in use), idle, total, max and threads waiting for a connection;
 *   <li>per window (the log interval) and since start: borrows, timeouts, peak active, peak
 *       waiting, longest and average wait to get a connection, longest and average time a
 *       connection was held, and holds longer than the long-hold threshold.
 * </ul>
 *
 * <p>A summary line is logged every log interval (WARN when threads waited, a borrow timed out or
 * the pool was full; INFO otherwise). {@link #snapshot()} returns the same data for the REST
 * endpoint.
 */
public class DbPoolMetrics implements MetricsTrackerFactory, AutoCloseable {

  private static final Logger logger = LoggerFactory.getLogger(DbPoolMetrics.class);

  private final long logIntervalSeconds;
  private final long longHoldMillis;

  private volatile String poolName = "unknown";
  private volatile Supplier<HikariPoolMXBean> poolSupplier = () -> null;
  private volatile int maxPoolSize;
  private final long startedAtMillis = System.currentTimeMillis();

  private final Counters sinceStart = new Counters();
  private final AtomicReference<Counters> window = new AtomicReference<>(new Counters());
  private volatile Map<String, Object> lastWindow = new LinkedHashMap<>();
  private volatile long windowStartedAtMillis = System.currentTimeMillis();

  private ScheduledExecutorService reporter;

  public DbPoolMetrics(long logIntervalSeconds, long longHoldMillis) {
    this.logIntervalSeconds = logIntervalSeconds;
    this.longHoldMillis = longHoldMillis;
  }

  /**
   * Gives the metrics access to the live pool. A supplier is used because Hikari creates the pool
   * lazily on the first borrow.
   */
  public void bind(String name, int maxSize, Supplier<HikariPoolMXBean> pool) {
    this.poolName = name;
    this.maxPoolSize = maxSize;
    this.poolSupplier = pool;
  }

  /** Starts the periodic log line. A value of 0 or less for the interval disables it. */
  public void start() {
    if (logIntervalSeconds <= 0 || reporter != null) {
      return;
    }
    reporter =
        Executors.newSingleThreadScheduledExecutor(
            r -> {
              Thread t = new Thread(r, "db-pool-metrics");
              t.setDaemon(true);
              return t;
            });
    reporter.scheduleAtFixedRate(
        this::logAndRoll, logIntervalSeconds, logIntervalSeconds, TimeUnit.SECONDS);
  }

  @Override
  public void close() {
    if (reporter != null) {
      reporter.shutdownNow();
    }
  }

  @Override
  public IMetricsTracker create(String name, PoolStats poolStats) {
    this.poolName = name;
    if (maxPoolSize <= 0) {
      maxPoolSize = poolStats.getMaxConnections();
    }
    return new IMetricsTracker() {
      @Override
      public void recordConnectionAcquiredNanos(long elapsedAcquiredNanos) {
        onAcquired(TimeUnit.NANOSECONDS.toMillis(elapsedAcquiredNanos));
      }

      @Override
      public void recordConnectionUsageMillis(long elapsedBorrowedMillis) {
        onReleased(elapsedBorrowedMillis);
      }

      @Override
      public void recordConnectionTimeout() {
        onTimeout();
      }
    };
  }

  void onAcquired(long waitMillis) {
    int active = -1;
    int waiting = -1;
    HikariPoolMXBean pool = poolSupplier.get();
    if (pool != null) {
      active = pool.getActiveConnections();
      waiting = pool.getThreadsAwaitingConnection();
    }
    sinceStart.acquired(waitMillis, active, waiting);
    window.get().acquired(waitMillis, active, waiting);
  }

  void onReleased(long heldMillis) {
    boolean longHold = longHoldMillis > 0 && heldMillis >= longHoldMillis;
    sinceStart.released(heldMillis, longHold);
    window.get().released(heldMillis, longHold);
  }

  void onTimeout() {
    int waiting = -1;
    HikariPoolMXBean pool = poolSupplier.get();
    if (pool != null) {
      waiting = pool.getThreadsAwaitingConnection();
    }
    sinceStart.timedOut(waiting);
    window.get().timedOut(waiting);
  }

  /** Logs the finished window and starts a new one. */
  void logAndRoll() {
    try {
      long now = System.currentTimeMillis();
      Counters finished = window.getAndSet(new Counters());
      long seconds = Math.max(1, (now - windowStartedAtMillis) / 1000);
      windowStartedAtMillis = now;
      Map<String, Object> current = current();
      Map<String, Object> w = finished.toMap();
      w.put("windowSeconds", seconds);
      lastWindow = w;

      String line =
          String.format(
              "DB pool [%s] now: active=%s idle=%s total=%s max=%s waiting=%s | last %ss:"
                  + " borrows=%s timeouts=%s peakActive=%s peakWaiting=%s maxWaitMs=%s"
                  + " avgWaitMs=%s maxHoldMs=%s avgHoldMs=%s longHolds=%s",
              poolName,
              current.get("active"),
              current.get("idle"),
              current.get("total"),
              current.get("max"),
              current.get("waiting"),
              seconds,
              w.get("borrows"),
              w.get("timeouts"),
              w.get("peakActive"),
              w.get("peakWaiting"),
              w.get("maxWaitMs"),
              w.get("avgWaitMs"),
              w.get("maxHoldMs"),
              w.get("avgHoldMs"),
              w.get("longHolds"));

      if (isUnderPressure(finished)) {
        logger.warn(line);
      } else {
        logger.info(line);
      }
    } catch (RuntimeException e) {
      logger.debug("Could not log DB pool metrics", e);
    }
  }

  private boolean isUnderPressure(Counters c) {
    return c.timeouts.get() > 0
        || c.peakWaiting.get() > 0
        || (maxPoolSize > 0 && c.peakActive.get() >= maxPoolSize);
  }

  /** Live pool state, the last finished window and totals since start. */
  public Map<String, Object> snapshot() {
    Map<String, Object> result = new LinkedHashMap<>();
    result.put("pool", poolName);
    result.put("now", current());
    result.put("lastWindow", lastWindow);
    Map<String, Object> all = sinceStart.toMap();
    all.put("sinceSeconds", (System.currentTimeMillis() - startedAtMillis) / 1000);
    result.put("sinceStart", all);
    result.put("longHoldThresholdMs", longHoldMillis);
    return result;
  }

  private Map<String, Object> current() {
    Map<String, Object> m = new LinkedHashMap<>();
    HikariPoolMXBean pool = poolSupplier.get();
    m.put("max", maxPoolSize);
    if (pool == null) {
      m.put("active", 0);
      m.put("idle", 0);
      m.put("total", 0);
      m.put("waiting", 0);
      return m;
    }
    m.put("active", pool.getActiveConnections());
    m.put("idle", pool.getIdleConnections());
    m.put("total", pool.getTotalConnections());
    m.put("waiting", pool.getThreadsAwaitingConnection());
    return m;
  }

  static final class Counters {
    final AtomicLong borrows = new AtomicLong();
    final AtomicLong totalWaitMillis = new AtomicLong();
    final AtomicLong maxWaitMillis = new AtomicLong();
    final AtomicLong releases = new AtomicLong();
    final AtomicLong totalHoldMillis = new AtomicLong();
    final AtomicLong maxHoldMillis = new AtomicLong();
    final AtomicLong longHolds = new AtomicLong();
    final AtomicLong timeouts = new AtomicLong();
    final AtomicInteger peakActive = new AtomicInteger();
    final AtomicInteger peakWaiting = new AtomicInteger();

    void acquired(long waitMillis, int active, int waiting) {
      borrows.incrementAndGet();
      totalWaitMillis.addAndGet(waitMillis);
      maxWaitMillis.accumulateAndGet(waitMillis, Math::max);
      if (active >= 0) {
        peakActive.accumulateAndGet(active, Math::max);
      }
      if (waiting >= 0) {
        peakWaiting.accumulateAndGet(waiting, Math::max);
      }
    }

    void released(long heldMillis, boolean longHold) {
      releases.incrementAndGet();
      totalHoldMillis.addAndGet(heldMillis);
      maxHoldMillis.accumulateAndGet(heldMillis, Math::max);
      if (longHold) {
        longHolds.incrementAndGet();
      }
    }

    void timedOut(int waiting) {
      timeouts.incrementAndGet();
      if (waiting >= 0) {
        peakWaiting.accumulateAndGet(waiting, Math::max);
      }
    }

    Map<String, Object> toMap() {
      Map<String, Object> m = new LinkedHashMap<>();
      long b = borrows.get();
      long r = releases.get();
      m.put("borrows", b);
      m.put("timeouts", timeouts.get());
      m.put("peakActive", peakActive.get());
      m.put("peakWaiting", peakWaiting.get());
      m.put("maxWaitMs", maxWaitMillis.get());
      m.put("avgWaitMs", b == 0 ? 0 : totalWaitMillis.get() / b);
      m.put("maxHoldMs", maxHoldMillis.get());
      m.put("avgHoldMs", r == 0 ? 0 : totalHoldMillis.get() / r);
      m.put("longHolds", longHolds.get());
      return m;
    }
  }
}
