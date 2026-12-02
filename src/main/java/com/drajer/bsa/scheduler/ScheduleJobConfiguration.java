package com.drajer.bsa.scheduler;

import com.drajer.bsa.service.KarProcessor;
import com.drajer.ecrapp.util.ApplicationUtils;
import com.github.kagkarlsson.scheduler.task.Task;
import com.github.kagkarlsson.scheduler.task.helper.Tasks;
import java.time.Duration;
import org.hibernate.ObjectDeletedException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.slf4j.MDC;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.logging.LogLevel;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 *
 *
 * <h1>ScheduleJobConfiguration</h1>
 *
 * This class will be used to configure the Schedule Job so that it can be scheduled as required.
 *
 * @author nbashyam
 */
@Configuration
public class ScheduleJobConfiguration {

  private final Logger logger = LoggerFactory.getLogger(ScheduleJobConfiguration.class);

  @Autowired KarProcessor karProcessor;

  /**
   * When true, a scheduled job runs without a job-wide transaction and records each eICR submission
   * as it happens (see SubmissionTracker), so a retried job never sends a report again.
   */
  @Value("${ecr.submission.tracking.enabled:false}")
  boolean submissionTrackingEnabled;

  /** Wait before the first retry of a failed job; later retries wait longer (backoff). */
  @Value("${ecr.job.retry.initial-delay-seconds:300}")
  long retryInitialDelaySeconds;

  @Value("${ecr.job.retry.multiplier:2.0}")
  double retryMultiplier;

  @Value("${ecr.job.retry.max-delay-seconds:3600}")
  long retryMaxDelaySeconds;

  @Value("${ecr.job.retry.jitter-percent:20}")
  int retryJitterPercent;

  @Value("${timer.retries:3}")
  private Integer timerRetries;

  /** Define a one-time job which has to be manually scheduled. */
  @Bean
  public Task<ScheduledJobData> sampleOneTimeJob() {
    logger.info("Initializing the One time task");

    return Tasks.oneTime("BsaScheduledJob", ScheduledJobData.class)
        .onFailure(
            new BackoffFailureHandler<>(
                Duration.ofSeconds(retryInitialDelaySeconds),
                retryMultiplier,
                Duration.ofSeconds(retryMaxDelaySeconds),
                retryJitterPercent))
        .execute(
            (inst, ctx) -> {
              try {

                if (inst.getData().getMdcContext() != null) {
                  MDC.setContextMap(inst.getData().getMdcContext());
                }

                logger.info(
                    "Executing Task for {}, Action Id : {}, KarExecutionStateId : {}, xRequestId : {}",
                    inst.getTaskAndInstance(),
                    inst.getData().getActionId(),
                    inst.getData().getKarExecutionStateId(),
                    inst.getData().getxRequestId());

                if (submissionTrackingEnabled) {
                  karProcessor.applyKarForScheduledJobWithoutJobTransaction(
                      inst.getData(), inst, ctx);
                } else {
                  karProcessor.applyKarForScheduledJob(inst.getData(), inst, ctx);
                }

                logger.info(
                    "Successfully Completed Executing Task for {}, Action Id: {}, KarExecutionStateId: {}, xRequestId : {}",
                    inst.getTaskAndInstance(),
                    inst.getData().getActionId(),
                    inst.getData().getKarExecutionStateId(),
                    inst.getData().getxRequestId());

              } catch (ObjectDeletedException deletedException) {

                logger.info(
                    "Error in Executing Task for {}, Action Id : {}, KarExecutionStateId : {}, xRequestId : {}",
                    inst.getTaskAndInstance(),
                    inst.getData().getActionId(),
                    inst.getData().getKarExecutionStateId(),
                    inst.getData().getxRequestId());

              } catch (Exception e) {
                if ((ctx.getExecution().consecutiveFailures + 1) >= timerRetries) {
                  logger.error(
                      "Error in executing Task for {}, Action Id : {}, KarExecutionStateId : {}, xRequestId : {} removing the timer after {} retries",
                      inst.getTaskAndInstance(),
                      inst.getData().getActionId(),
                      inst.getData().getKarExecutionStateId(),
                      inst.getData().getxRequestId(),
                      ctx.getExecution().consecutiveFailures,
                      e);
                } else {
                  String msg =
                      "Error in executing Task for "
                          + inst.getTaskAndInstance()
                          + " Action Id : "
                          + inst.getData().getActionId()
                          + " KarExecutionStateId : "
                          + inst.getData().getKarExecutionStateId()
                          + " xRequestId : "
                          + inst.getData().getxRequestId()
                          + " , retry in 5 minutes";
                  ApplicationUtils.handleException(e, msg, LogLevel.ERROR);
                  throw e;
                }
              } finally {
                logger.info(" Clearing MDC");
                MDC.clear();
              }
            });
  }
}
