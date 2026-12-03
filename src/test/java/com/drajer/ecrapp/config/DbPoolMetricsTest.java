package com.drajer.ecrapp.config;

import static org.junit.Assert.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import com.zaxxer.hikari.HikariPoolMXBean;
import com.zaxxer.hikari.metrics.IMetricsTracker;
import com.zaxxer.hikari.metrics.PoolStats;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import org.junit.Before;
import org.junit.Test;

public class DbPoolMetricsTest {

  private DbPoolMetrics metrics;
  private HikariPoolMXBean pool;
  private IMetricsTracker tracker;

  @Before
  public void setUp() {
    metrics = new DbPoolMetrics(0, 60000);
    pool = mock(HikariPoolMXBean.class);
    metrics.bind("test-pool", 11, () -> pool);
    tracker =
        metrics.create(
            "test-pool",
            new PoolStats(1000) {
              @Override
              protected void update() {
                // not used
              }
            });
  }

  @SuppressWarnings("unchecked")
  private Map<String, Object> section(String name) {
    return (Map<String, Object>) metrics.snapshot().get(name);
  }

  @Test
  public void borrowsRecordWaitAndPeaks() {
    when(pool.getActiveConnections()).thenReturn(3, 9, 5);
    when(pool.getThreadsAwaitingConnection()).thenReturn(0, 2, 0);

    tracker.recordConnectionAcquiredNanos(TimeUnit.MILLISECONDS.toNanos(1));
    tracker.recordConnectionAcquiredNanos(TimeUnit.MILLISECONDS.toNanos(40));
    tracker.recordConnectionAcquiredNanos(TimeUnit.MILLISECONDS.toNanos(4));

    Map<String, Object> all = section("sinceStart");
    assertEquals(3L, all.get("borrows"));
    assertEquals(9, all.get("peakActive"));
    assertEquals(2, all.get("peakWaiting"));
    assertEquals(40L, all.get("maxWaitMs"));
    assertEquals(15L, all.get("avgWaitMs"));
  }

  @Test
  public void releasesRecordHoldTimeAndLongHolds() {
    tracker.recordConnectionUsageMillis(20);
    tracker.recordConnectionUsageMillis(100);
    tracker.recordConnectionUsageMillis(90000);

    Map<String, Object> all = section("sinceStart");
    assertEquals(90000L, all.get("maxHoldMs"));
    assertEquals(30040L, all.get("avgHoldMs"));
    assertEquals(1L, all.get("longHolds"));
  }

  @Test
  public void timeoutsAreCounted() {
    when(pool.getThreadsAwaitingConnection()).thenReturn(4);
    tracker.recordConnectionTimeout();

    Map<String, Object> all = section("sinceStart");
    assertEquals(1L, all.get("timeouts"));
    assertEquals(4, all.get("peakWaiting"));
  }

  @Test
  public void windowRollsOverButTotalsKeepCounting() {
    when(pool.getActiveConnections()).thenReturn(2);
    when(pool.getThreadsAwaitingConnection()).thenReturn(0);
    tracker.recordConnectionAcquiredNanos(0);
    tracker.recordConnectionUsageMillis(5);

    metrics.logAndRoll();
    assertEquals(1L, section("lastWindow").get("borrows"));

    tracker.recordConnectionAcquiredNanos(0);
    tracker.recordConnectionAcquiredNanos(0);
    metrics.logAndRoll();

    assertEquals(2L, section("lastWindow").get("borrows"));
    assertEquals(3L, section("sinceStart").get("borrows"));
  }

  @Test
  public void liveStateComesFromThePool() {
    when(pool.getActiveConnections()).thenReturn(7);
    when(pool.getIdleConnections()).thenReturn(2);
    when(pool.getTotalConnections()).thenReturn(9);
    when(pool.getThreadsAwaitingConnection()).thenReturn(1);

    Map<String, Object> now = section("now");
    assertEquals(11, now.get("max"));
    assertEquals(7, now.get("active"));
    assertEquals(2, now.get("idle"));
    assertEquals(9, now.get("total"));
    assertEquals(1, now.get("waiting"));
  }

  @Test
  public void noPoolYetReportsZeros() {
    DbPoolMetrics fresh = new DbPoolMetrics(0, 60000);
    @SuppressWarnings("unchecked")
    Map<String, Object> now = (Map<String, Object>) fresh.snapshot().get("now");
    assertEquals(0, now.get("active"));
    assertEquals(0, now.get("waiting"));
  }
}
