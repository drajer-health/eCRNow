package com.drajer.bsa.service;

import com.drajer.bsa.dao.PublicHealthMessagesDao;
import com.drajer.bsa.model.KarProcessingData;
import com.drajer.bsa.model.PublicHealthMessage;
import java.util.Date;
import java.util.List;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.stereotype.Service;

/**
 * Records each eICR submission made by a scheduled job in its PH message, so that a retried job
 * never sends a report that was already sent.
 *
 * <p>The PH message is saved with status {@value #IN_PROGRESS} before the report is sent, changed
 * to {@value #SUBMITTED} as soon as the transport accepts it, and to {@value #SUCCESS} when the job
 * completes. Each save is committed immediately: the scheduled job runs without a job-wide
 * transaction when {@code ecr.submission.tracking.enabled=true} (see {@link
 * KarProcessor#applyKarForScheduledJobWithoutJobTransaction}), so a later failure in the job no
 * longer rolls back the record of a report that has already left eCRNow.
 *
 * <p>The submission is identified by the PH message's initiating action (action type + scheduled
 * job id), which stays the same when db-scheduler retries the job. Before sending, a retried job
 * looks up that record:
 *
 * <ul>
 *   <li>{@value #SUBMITTED} or {@value #SUCCESS}: the report was sent; it is not sent again.
 *   <li>{@value #IN_PROGRESS}: the earlier attempt failed during or right after the send, so it is
 *       not known whether the report arrived. The stored report is sent again unchanged (same
 *       document id and version), never a newly built one.
 *   <li>none: a normal first send.
 * </ul>
 *
 * <p>Off by default; when off, nothing in this class is called and processing is unchanged.
 */
@Service
public class SubmissionTracker {

  private static final Logger logger = LoggerFactory.getLogger(SubmissionTracker.class);

  public static final String IN_PROGRESS = "IN_PROGRESS";
  public static final String SUBMITTED = "SUBMITTED";
  public static final String SUCCESS = "SUCCESS";
  public static final String FAILED = "FAILED";

  /** Statuses of a submission that has been, or may have been, sent. */
  public static final List<String> TRACKED_STATUSES = List.of(IN_PROGRESS, SUBMITTED, SUCCESS);

  /** What the caller does with the report after {@link #beforeSend}. */
  public enum Decision {
    /** Send the report in KarProcessingData (a first send, or the stored report again). */
    SEND,
    /** The report was already sent by an earlier attempt of this job: do not send it. */
    SKIP
  }

  /** Waits between attempts to record SUBMITTED. Replaced in tests. */
  @FunctionalInterface
  interface Sleeper {
    void sleep(long millis) throws InterruptedException;
  }

  private final PublicHealthMessagesDao phDao;
  private final boolean enabled;
  private final int confirmAttempts;
  private final long confirmBackoffMillis;
  private final Sleeper sleeper;

  @Autowired
  public SubmissionTracker(
      PublicHealthMessagesDao phDao,
      @Value("${ecr.submission.tracking.enabled:false}") boolean enabled,
      @Value("${ecr.submission.tracking.confirm-attempts:4}") int confirmAttempts,
      @Value("${ecr.submission.tracking.confirm-backoff-ms:1000}") long confirmBackoffMillis) {
    this(phDao, enabled, confirmAttempts, confirmBackoffMillis, Thread::sleep);
  }

  SubmissionTracker(
      PublicHealthMessagesDao phDao,
      boolean enabled,
      int confirmAttempts,
      long confirmBackoffMillis,
      Sleeper sleeper) {
    this.phDao = phDao;
    this.enabled = enabled;
    this.confirmAttempts = Math.max(1, confirmAttempts);
    this.confirmBackoffMillis = Math.max(0, confirmBackoffMillis);
    this.sleeper = sleeper;
  }

  /** True when submission tracking is turned on. */
  public boolean isEnabled() {
    return enabled;
  }

  /**
   * True when the submissions of this job are tracked: tracking is on and it is a scheduled job.
   */
  public boolean isActive(KarProcessingData kd) {
    return enabled && kd != null && kd.getScheduledJobData() != null;
  }

  /**
   * Called just before the report is sent. Saves the PH message as {@value #IN_PROGRESS} (committed
   * before the send), or, when an earlier attempt of this job already recorded the submission,
   * switches KarProcessingData to that record and its stored report.
   *
   * <p>If the record cannot be saved the exception is thrown and the report is not sent.
   */
  public Decision beforeSend(KarProcessingData kd) {
    PublicHealthMessage current = kd.getPhm();
    if (!isActive(kd) || current == null || StringUtils.isBlank(current.getInitiatingAction())) {
      return Decision.SEND;
    }

    PublicHealthMessage earlier = phDao.getActiveSubmission(current.getInitiatingAction());

    if (earlier == null) {
      current.setSubmissionMessageStatus(IN_PROGRESS);
      kd.setPhm(phDao.saveOrUpdate(current));
      logger.info(
          "Recorded submission IN_PROGRESS before sending: submittedDataId {}, version {}",
          current.getSubmittedDataId(),
          current.getSubmittedVersionNumber());
      return Decision.SEND;
    }

    kd.setPhm(earlier);
    kd.setSubmittedCdaData(earlier.getSubmittedCdaData());

    if (IN_PROGRESS.equals(earlier.getSubmissionMessageStatus())) {
      logger.warn(
          "An earlier attempt of this job may already have sent submittedDataId {} version {};"
              + " sending the same report again unchanged",
          earlier.getSubmittedDataId(),
          earlier.getSubmittedVersionNumber());
      return Decision.SEND;
    }

    logger.info(
        "submittedDataId {} version {} was already sent by an earlier attempt of this job"
            + " (status {}); not sending it again",
        earlier.getSubmittedDataId(),
        earlier.getSubmittedVersionNumber(),
        earlier.getSubmissionMessageStatus());
    return Decision.SKIP;
  }

  /**
   * Called right after the transport accepted the report. Records {@value #SUBMITTED}, retrying a
   * few times if the database is briefly unavailable. If it still cannot be saved, the error is
   * logged and processing continues: the job's final save tries again, and if the job fails, the
   * record stays {@value #IN_PROGRESS} and the retry sends the same report unchanged.
   */
  public void afterSend(KarProcessingData kd) {
    PublicHealthMessage phm = kd.getPhm();
    if (!isActive(kd) || phm == null || phm.getId() == null) {
      return;
    }
    phm.setSubmissionMessageStatus(SUBMITTED);
    phm.setSubmissionTime(new Date());

    for (int attempt = 1; attempt <= confirmAttempts; attempt++) {
      try {
        kd.setPhm(phDao.saveOrUpdate(phm));
        logger.info(
            "Recorded submission SUBMITTED: submittedDataId {}, version {}",
            phm.getSubmittedDataId(),
            phm.getSubmittedVersionNumber());
        return;
      } catch (RuntimeException e) {
        if (attempt == confirmAttempts) {
          logger.error(
              "Report submittedDataId {} version {} was sent but could not be recorded as"
                  + " SUBMITTED after {} attempts; it stays IN_PROGRESS",
              phm.getSubmittedDataId(),
              phm.getSubmittedVersionNumber(),
              confirmAttempts,
              e);
          return;
        }
        long wait = confirmBackoffMillis << (attempt - 1);
        logger.warn(
            "Could not record SUBMITTED for submittedDataId {} (attempt {} of {}); retrying in {}"
                + " ms: {}",
            phm.getSubmittedDataId(),
            attempt,
            confirmAttempts,
            wait,
            e.getMessage());
        try {
          sleeper.sleep(wait);
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          return;
        }
      }
    }
  }

  /**
   * Called when the job completed. For a submission of this job recorded by this class, reads the
   * record again, changes {@value #SUBMITTED} to {@value #SUCCESS} and saves it. Reading it again
   * keeps any Reportability Response data saved meanwhile, which saving the in-memory copy would
   * overwrite.
   *
   * @return true when the PH message was saved here and the caller must not save it again; false
   *     when it is not a tracked submission and the caller saves the PH message as before.
   */
  public boolean completeSubmission(KarProcessingData kd) {
    if (!isTrackedSubmission(kd)) {
      return false;
    }
    PublicHealthMessage stored = phDao.getById(kd.getPhm().getId());
    if (stored == null) {
      return false;
    }
    // SUBMITTED in memory but not stored: the send succeeded and only recording it failed.
    boolean sent =
        SUBMITTED.equals(stored.getSubmissionMessageStatus())
            || SUBMITTED.equals(kd.getPhm().getSubmissionMessageStatus());
    if (sent) {
      if (stored.getSubmissionTime() == null) {
        stored.setSubmissionTime(kd.getPhm().getSubmissionTime());
      }
      stored.setSubmissionMessageStatus(SUCCESS);
      stored = phDao.saveOrUpdate(stored);
      logger.info(
          "Recorded submission SUCCESS: submittedDataId {}, version {}",
          stored.getSubmittedDataId(),
          stored.getSubmittedVersionNumber());
    }
    kd.setPhm(stored);
    return true;
  }

  /**
   * Called when the job failed with an error that is not retried (for example the receiver answered
   * HTTP 400). A tracked submission still {@value #IN_PROGRESS} was not accepted, so it is recorded
   * as FAILED with the reason. A submission already {@value #SUBMITTED} or {@value #SUCCESS} is
   * left as it is.
   */
  public void markRejected(KarProcessingData kd, Throwable failure) {
    if (!isTrackedSubmission(kd)) {
      return;
    }
    try {
      PublicHealthMessage stored = phDao.getById(kd.getPhm().getId());
      if (stored != null && IN_PROGRESS.equals(stored.getSubmissionMessageStatus())) {
        stored.setSubmissionMessageStatus(FAILED);
        stored.setFailureResponseData(
            failure == null ? null : String.valueOf(failure.getMessage()));
        phDao.saveOrUpdate(stored);
        logger.warn(
            "Recorded submission FAILED (not retryable): submittedDataId {}, version {}",
            stored.getSubmittedDataId(),
            stored.getSubmittedVersionNumber());
      }
    } catch (RuntimeException e) {
      logger.error("Could not record the rejected submission as FAILED", e);
    }
  }

  /**
   * True when KarProcessingData holds a submission of this job that this class recorded. Such a
   * record must not be replaced by a new FAILED PH message when the job fails: it may already have
   * been sent, and its version must not be reused.
   */
  public boolean isTrackedSubmission(KarProcessingData kd) {
    if (!isActive(kd)) {
      return false;
    }
    PublicHealthMessage phm = kd.getPhm();
    String jobId = kd.getScheduledJobData().getJobId();
    return phm != null
        && phm.getId() != null
        && phm.getSubmissionMessageStatus() != null
        && TRACKED_STATUSES.contains(phm.getSubmissionMessageStatus())
        && jobId != null
        && StringUtils.endsWith(phm.getInitiatingAction(), jobId);
  }
}
