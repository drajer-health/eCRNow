package com.drajer.bsa.auth;

import org.springframework.http.client.SimpleClientHttpRequestFactory;
import org.springframework.web.client.RestTemplate;

/**
 * HTTP timeouts for calls to EHR token and SMART configuration endpoints.
 *
 * <p>Without timeouts, a token endpoint that stops responding would block the calling thread
 * indefinitely. Because {@link EhrAccessTokenCache} lets only one thread at a time request a token
 * for a FHIR server, that would also block every other job for the same server.
 *
 * <p>The timeouts are set with {@code ecr.ehr.token.connect-timeout-ms} (default 15 s) and {@code
 * ecr.ehr.token.read-timeout-ms} (default 120 s), so token responses that take up to 2 minutes
 * still succeed. Each call ends within connect + read = 135 s, below the default {@code
 * ecr.ehr.token.lock-timeout-seconds} of 140 s. The timeouts are upper limits: the lock is released
 * as soon as the token is returned. If SMART configuration discovery and the token call are both
 * slow, a token request can take longer than the lock timeout; jobs waiting for the lock then fail
 * after the lock timeout instead of blocking. The read timeout applies to each socket read, so a
 * server that keeps sending data very slowly can also take longer.
 */
public final class TokenEndpointHttp {

  public static final int DEFAULT_CONNECT_TIMEOUT_MILLIS = 15_000;
  public static final int DEFAULT_READ_TIMEOUT_MILLIS = 120_000;

  private TokenEndpointHttp() {}

  /** Applies the default token endpoint timeouts to the RestTemplate and returns it. */
  public static RestTemplate withTimeouts(RestTemplate restTemplate) {
    return withTimeouts(restTemplate, DEFAULT_CONNECT_TIMEOUT_MILLIS, DEFAULT_READ_TIMEOUT_MILLIS);
  }

  /**
   * Applies the given token endpoint timeouts to the RestTemplate and returns it. A value of 0 or
   * less uses the default.
   */
  public static RestTemplate withTimeouts(
      RestTemplate restTemplate, int connectTimeoutMillis, int readTimeoutMillis) {
    SimpleClientHttpRequestFactory factory = new SimpleClientHttpRequestFactory();
    factory.setConnectTimeout(effectiveConnectTimeout(connectTimeoutMillis));
    factory.setReadTimeout(effectiveReadTimeout(readTimeoutMillis));
    restTemplate.setRequestFactory(factory);
    return restTemplate;
  }

  /** Returns the configured connect timeout, or the default when it is 0 or less. */
  public static int effectiveConnectTimeout(int connectTimeoutMillis) {
    return connectTimeoutMillis > 0 ? connectTimeoutMillis : DEFAULT_CONNECT_TIMEOUT_MILLIS;
  }

  /** Returns the configured read timeout, or the default when it is 0 or less. */
  public static int effectiveReadTimeout(int readTimeoutMillis) {
    return readTimeoutMillis > 0 ? readTimeoutMillis : DEFAULT_READ_TIMEOUT_MILLIS;
  }
}
