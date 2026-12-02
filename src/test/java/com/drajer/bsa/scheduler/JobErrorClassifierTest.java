package com.drajer.bsa.scheduler;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import ca.uhn.fhir.rest.server.exceptions.AuthenticationException;
import ca.uhn.fhir.rest.server.exceptions.InternalErrorException;
import com.drajer.bsa.auth.EhrAccessTokenException;
import com.drajer.ecrapp.fhir.utils.RetryableException;
import java.net.SocketTimeoutException;
import java.nio.charset.StandardCharsets;
import java.util.Set;
import org.junit.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.web.client.HttpClientErrorException;
import org.springframework.web.client.HttpServerErrorException;
import org.springframework.web.client.ResourceAccessException;

public class JobErrorClassifierTest {

  private final JobErrorClassifier classifier = new JobErrorClassifier("400,401,403");

  private static HttpClientErrorException client(HttpStatus status) {
    return HttpClientErrorException.create(
        status, status.getReasonPhrase(), new HttpHeaders(), new byte[0], StandardCharsets.UTF_8);
  }

  @Test
  public void badRequestFromReceiver_isNotRetried() {
    RuntimeException wrapped =
        new RuntimeException("RestApi error", client(HttpStatus.BAD_REQUEST));
    assertFalse(classifier.isRetryable(wrapped));
  }

  @Test
  public void unauthorizedFromFhirServer_isNotRetried() {
    assertFalse(classifier.isRetryable(new AuthenticationException("401")));
  }

  @Test
  public void tooManyRequestsAndServerErrors_areRetried() {
    assertTrue(classifier.isRetryable(client(HttpStatus.TOO_MANY_REQUESTS)));
    assertTrue(
        classifier.isRetryable(
            HttpServerErrorException.create(
                HttpStatus.SERVICE_UNAVAILABLE,
                "Unavailable",
                new HttpHeaders(),
                new byte[0],
                StandardCharsets.UTF_8)));
    assertTrue(classifier.isRetryable(new InternalErrorException("500")));
    assertTrue(classifier.isRetryable(new RetryableException("busy", 429, "GET")));
  }

  @Test
  public void errorsWithoutHttpStatus_areRetried() {
    assertTrue(classifier.isRetryable(new EhrAccessTokenException("no token")));
    assertTrue(
        classifier.isRetryable(
            new ResourceAccessException("timeout", new SocketTimeoutException("Read timed out"))));
    assertTrue(classifier.isRetryable(new IllegalStateException("db down")));
    assertNull(JobErrorClassifier.httpStatus(null));
  }

  @Test
  public void statusCodes_areConfigurable() {
    JobErrorClassifier none = new JobErrorClassifier("");
    assertTrue(none.isRetryable(client(HttpStatus.BAD_REQUEST)));
    assertEquals(Set.of(400, 422), JobErrorClassifier.parse(" 400, 422 ,x"));
  }
}
