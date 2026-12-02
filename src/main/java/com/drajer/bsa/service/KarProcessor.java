package com.drajer.bsa.service;

import com.drajer.bsa.model.KarProcessingData;
import com.drajer.bsa.scheduler.ScheduledJobData;
import com.github.kagkarlsson.scheduler.task.ExecutionContext;
import com.github.kagkarlsson.scheduler.task.TaskInstance;

/**
 *
 *
 * <h1>KarProcessor</h1>
 *
 * This interface declares methods to apply a (Knowledge Artifact) KAR to notifications received.
 *
 * @author nbashyam
 */
public interface KarProcessor {

  /**
   * The method that applies a KAR to a specific notification context.
   *
   * @param data The complete context required including the KAR to be applied for the notification.
   */
  public void applyKarForNotification(KarProcessingData data);

  public void applyKarForScheduledJob(
      ScheduledJobData data, TaskInstance<ScheduledJobData> inst, ExecutionContext ctx);

  /**
   * Runs a scheduled job like {@link #applyKarForScheduledJob} but without a transaction around the
   * whole job: each database write commits on its own, and no connection is held while the job
   * waits on the EHR, the token endpoint or the report transport. Used when {@code
   * ecr.submission.tracking.enabled=true}, so that the record of a submitted report is never rolled
   * back by a later failure in the job.
   */
  public void applyKarForScheduledJobWithoutJobTransaction(
      ScheduledJobData data, TaskInstance<ScheduledJobData> inst, ExecutionContext ctx);
}
