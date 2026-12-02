package com.drajer.bsa.scheduler;

import ca.uhn.fhir.rest.server.exceptions.BaseServerResponseException;
import com.drajer.ecrapp.fhir.utils.RetryableException;
import java.util.Arrays;
import java.util.Collections;
import java.util.Set;
import java.util.stream.Collectors;
import org.apache.commons.lang3.StringUtils;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.stereotype.Component;
import org.springframework.web.client.HttpStatusCodeException;

/**
 * Decides whether a failed scheduled job is worth retrying.
 *
 * <p>A failure caused by an HTTP response whose status is in {@code
 * ecr.job.non-retryable-status-codes} (default 400, 401, 403) is not retried: the request itself is
 * wrong (for example invalid client credentials or missing permissions) and will fail the same way
 * every time. The job is then marked failed at once instead of being retried. Every other failure
 * (HTTP 429 and 5xx, timeouts, connection and database errors, and any error without an HTTP
 * status) is retried as before.
 */
@Component
public class JobErrorClassifier {

  private final Set<Integer> nonRetryableStatusCodes;

  public JobErrorClassifier(
      @Value("${ecr.job.non-retryable-status-codes:400,401,403}") String nonRetryableStatusCodes) {
    this.nonRetryableStatusCodes = parse(nonRetryableStatusCodes);
  }

  /** True when the job should be retried after this failure. */
  public boolean isRetryable(Throwable failure) {
    Integer status = httpStatus(failure);
    return status == null || !nonRetryableStatusCodes.contains(status);
  }

  /** The HTTP status of the first HTTP error in the cause chain, or null. */
  static Integer httpStatus(Throwable failure) {
    Throwable t = failure;
    for (int depth = 0; t != null && depth < 15; depth++) {
      if (t instanceof HttpStatusCodeException e) {
        return e.getStatusCode().value();
      }
      if (t instanceof BaseServerResponseException e && e.getStatusCode() > 0) {
        return e.getStatusCode();
      }
      if (t instanceof RetryableException e && e.getHttpResponseStatusCode() > 0) {
        return e.getHttpResponseStatusCode();
      }
      if (t.getCause() == t) {
        break;
      }
      t = t.getCause();
    }
    return null;
  }

  static Set<Integer> parse(String codes) {
    if (StringUtils.isBlank(codes)) {
      return Collections.emptySet();
    }
    return Arrays.stream(codes.split(","))
        .map(String::trim)
        .filter(StringUtils::isNumeric)
        .map(Integer::valueOf)
        .collect(Collectors.toUnmodifiableSet());
  }
}
