package com.drajer.bsa.service;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import com.drajer.bsa.dao.PublicHealthMessagesDao;
import com.drajer.bsa.model.BsaTypes;
import com.drajer.bsa.model.KarProcessingData;
import com.drajer.bsa.model.PublicHealthMessage;
import com.drajer.bsa.scheduler.ScheduledJobData;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import org.junit.Before;
import org.junit.Test;

public class SubmissionTrackerTest {

  private static final String JOB_ID = "create-eicr_CREATE_REPORT_exec_job-1";
  private static final String KEY = "create-report" + JOB_ID;

  private PublicHealthMessagesDao phDao;
  private final List<Long> sleeps = new ArrayList<>();

  @Before
  public void setUp() {
    phDao = mock(PublicHealthMessagesDao.class);
    when(phDao.saveOrUpdate(any()))
        .thenAnswer(
            inv -> {
              PublicHealthMessage m = inv.getArgument(0);
              if (m.getId() == null) {
                m.setId(UUID.randomUUID());
              }
              return m;
            });
  }

  private SubmissionTracker tracker(boolean enabled) {
    return new SubmissionTracker(phDao, enabled, 4, 1000, sleeps::add);
  }

  private static KarProcessingData scheduledJob(PublicHealthMessage phm, String payload) {
    KarProcessingData kd = new KarProcessingData();
    kd.setScheduledJobData(
        new ScheduledJobData(
            UUID.randomUUID(),
            "create-eicr",
            BsaTypes.ActionType.CREATE_REPORT,
            Instant.now(),
            JOB_ID,
            "req-1",
            null,
            null));
    kd.setPhm(phm);
    kd.setSubmittedCdaData(payload);
    return kd;
  }

  private static PublicHealthMessage message(UUID id, String status, int version, String docId) {
    PublicHealthMessage m = new PublicHealthMessage();
    m.setId(id);
    m.setInitiatingAction(KEY);
    m.setSubmissionMessageStatus(status);
    m.setSubmittedVersionNumber(version);
    m.setSubmittedDataId(docId);
    m.setSubmittedCdaData("<ClinicalDocument>" + docId + "</ClinicalDocument>");
    return m;
  }

  @Test
  public void disabled_changesNothing() {
    PublicHealthMessage phm = message(null, null, 1, "doc-1");
    KarProcessingData kd = scheduledJob(phm, "payload");
    SubmissionTracker tracker = tracker(false);

    assertEquals(SubmissionTracker.Decision.SEND, tracker.beforeSend(kd));
    tracker.afterSend(kd);
    assertFalse(tracker.completeSubmission(kd));

    verifyNoInteractions(phDao);
    assertEquals(null, phm.getSubmissionMessageStatus());
  }

  @Test
  public void notAScheduledJob_changesNothing() {
    KarProcessingData kd = scheduledJob(message(null, null, 1, "doc-1"), "payload");
    kd.setScheduledJobData(null);

    assertEquals(SubmissionTracker.Decision.SEND, tracker(true).beforeSend(kd));
    verifyNoInteractions(phDao);
  }

  @Test
  public void firstSend_isRecordedInProgressBeforeSending() {
    PublicHealthMessage phm = message(null, null, 3, "doc-1");
    KarProcessingData kd = scheduledJob(phm, "payload");

    assertEquals(SubmissionTracker.Decision.SEND, tracker(true).beforeSend(kd));

    assertEquals(SubmissionTracker.IN_PROGRESS, phm.getSubmissionMessageStatus());
    verify(phDao).saveOrUpdate(phm);
    assertTrue(phm.getId() != null);
  }

  @Test
  public void afterSend_recordsSubmitted() {
    PublicHealthMessage phm = message(UUID.randomUUID(), SubmissionTracker.IN_PROGRESS, 3, "d1");
    KarProcessingData kd = scheduledJob(phm, "payload");

    tracker(true).afterSend(kd);

    assertEquals(SubmissionTracker.SUBMITTED, phm.getSubmissionMessageStatus());
    assertTrue(phm.getSubmissionTime() != null);
    verify(phDao).saveOrUpdate(phm);
  }

  @Test
  public void retryAfterSubmitted_doesNotSendAgain() {
    PublicHealthMessage earlier = message(UUID.randomUUID(), SubmissionTracker.SUBMITTED, 3, "d1");
    when(phDao.getActiveSubmission(KEY)).thenReturn(earlier);
    PublicHealthMessage rebuilt = message(null, null, 4, "d2");
    KarProcessingData kd = scheduledJob(rebuilt, "rebuilt payload");

    assertEquals(SubmissionTracker.Decision.SKIP, tracker(true).beforeSend(kd));

    assertSame(earlier, kd.getPhm());
    verify(phDao, never()).saveOrUpdate(any());
  }

  @Test
  public void retryAfterInProgress_resendsTheSameReport() {
    PublicHealthMessage earlier =
        message(UUID.randomUUID(), SubmissionTracker.IN_PROGRESS, 3, "d1");
    when(phDao.getActiveSubmission(KEY)).thenReturn(earlier);
    KarProcessingData kd = scheduledJob(message(null, null, 4, "d2"), "rebuilt payload");

    assertEquals(SubmissionTracker.Decision.SEND, tracker(true).beforeSend(kd));

    // Same document id, version and payload as the earlier attempt, not the rebuilt report.
    assertSame(earlier, kd.getPhm());
    assertEquals(earlier.getSubmittedCdaData(), kd.getSubmittedCdaData());
    assertEquals(Integer.valueOf(3), kd.getPhm().getSubmittedVersionNumber());
    verify(phDao, never()).saveOrUpdate(any());
  }

  @Test
  public void submittedRecordFailing_isRetriedWithBackoff() {
    PublicHealthMessage phm = message(UUID.randomUUID(), SubmissionTracker.IN_PROGRESS, 3, "d1");
    when(phDao.saveOrUpdate(phm))
        .thenThrow(new IllegalStateException("db down"))
        .thenThrow(new IllegalStateException("db down"))
        .thenReturn(phm);

    tracker(true).afterSend(scheduledJob(phm, "payload"));

    verify(phDao, times(3)).saveOrUpdate(phm);
    assertEquals(List.of(1000L, 2000L), sleeps);
  }

  @Test
  public void submittedRecordFailingEveryTime_doesNotThrow() {
    PublicHealthMessage phm = message(UUID.randomUUID(), SubmissionTracker.IN_PROGRESS, 3, "d1");
    when(phDao.saveOrUpdate(phm)).thenThrow(new IllegalStateException("db down"));

    tracker(true).afterSend(scheduledJob(phm, "payload"));

    verify(phDao, times(4)).saveOrUpdate(phm);
    assertEquals(List.of(1000L, 2000L, 4000L), sleeps);
  }

  @Test
  public void completeSubmission_marksSuccessOnTheStoredRecord() {
    UUID id = UUID.randomUUID();
    PublicHealthMessage inMemory = message(id, SubmissionTracker.SUBMITTED, 3, "d1");
    PublicHealthMessage stored = message(id, SubmissionTracker.SUBMITTED, 3, "d1");
    stored.setResponseDataId("rr-1"); // saved meanwhile by the RR receiver
    when(phDao.getById(id)).thenReturn(stored);
    KarProcessingData kd = scheduledJob(inMemory, "payload");

    assertTrue(tracker(true).completeSubmission(kd));

    assertEquals(SubmissionTracker.SUCCESS, stored.getSubmissionMessageStatus());
    assertEquals("rr-1", stored.getResponseDataId());
    verify(phDao).saveOrUpdate(stored);
    assertSame(stored, kd.getPhm());
  }

  @Test
  public void completeSubmission_sentButNotRecorded_becomesSuccess() {
    UUID id = UUID.randomUUID();
    PublicHealthMessage inMemory = message(id, SubmissionTracker.SUBMITTED, 3, "d1");
    PublicHealthMessage stored = message(id, SubmissionTracker.IN_PROGRESS, 3, "d1");
    when(phDao.getById(id)).thenReturn(stored);

    assertTrue(tracker(true).completeSubmission(scheduledJob(inMemory, "payload")));

    assertEquals(SubmissionTracker.SUCCESS, stored.getSubmissionMessageStatus());
  }

  @Test
  public void untrackedMessage_isSavedByTheCallerAsBefore() {
    KarProcessingData kd = scheduledJob(message(UUID.randomUUID(), null, 3, "d1"), "payload");

    assertFalse(tracker(true).completeSubmission(kd));
    assertFalse(tracker(true).isTrackedSubmission(kd));
  }

  @Test
  public void messageOfAnotherJob_isNotTracked() {
    PublicHealthMessage other = message(UUID.randomUUID(), SubmissionTracker.SUCCESS, 2, "d0");
    other.setInitiatingAction("create-report" + "another-job");

    assertFalse(tracker(true).isTrackedSubmission(scheduledJob(other, "payload")));
  }

  @Test
  public void rejectedInProgressSubmission_isRecordedFailed() {
    UUID id = UUID.randomUUID();
    PublicHealthMessage stored = message(id, SubmissionTracker.IN_PROGRESS, 3, "d1");
    when(phDao.getById(id)).thenReturn(stored);
    KarProcessingData kd = scheduledJob(message(id, SubmissionTracker.IN_PROGRESS, 3, "d1"), "p");

    tracker(true).markRejected(kd, new IllegalStateException("HTTP 400"));

    assertEquals(SubmissionTracker.FAILED, stored.getSubmissionMessageStatus());
    assertEquals("HTTP 400", stored.getFailureResponseData());
  }

  @Test
  public void rejectionAfterSubmitted_keepsSubmitted() {
    UUID id = UUID.randomUUID();
    PublicHealthMessage stored = message(id, SubmissionTracker.SUBMITTED, 3, "d1");
    when(phDao.getById(id)).thenReturn(stored);
    KarProcessingData kd = scheduledJob(message(id, SubmissionTracker.SUBMITTED, 3, "d1"), "p");

    tracker(true).markRejected(kd, new IllegalStateException("HTTP 400"));

    assertEquals(SubmissionTracker.SUBMITTED, stored.getSubmissionMessageStatus());
    verify(phDao, never()).saveOrUpdate(stored);
  }
}
