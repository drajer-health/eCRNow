package com.drajer.bsa.auth;

/**
 * Thrown instead of calling a token endpoint while it is in its cooldown after a failed request
 * (see {@link TokenEndpointRetry}). The job fails at once and is retried later by the scheduler.
 */
public class TokenEndpointCooldownException extends RuntimeException {

  private static final long serialVersionUID = 1L;

  public TokenEndpointCooldownException(String message) {
    super(message);
  }
}
