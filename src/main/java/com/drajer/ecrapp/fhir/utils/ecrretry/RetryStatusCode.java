package com.drajer.ecrapp.fhir.utils.ecrretry;

import com.drajer.ecrapp.fhir.utils.FHIRRetryTemplateConfig;
import com.drajer.ecrapp.fhir.utils.RetryableException;
import org.springframework.classify.Classifier;
import org.springframework.retry.RetryPolicy;
import org.springframework.retry.policy.ExceptionClassifierRetryPolicy;
import org.springframework.retry.policy.NeverRetryPolicy;
import org.springframework.retry.policy.SimpleRetryPolicy;
import org.springframework.retry.support.RetryTemplate;
import org.springframework.stereotype.Component;

@Component
public class RetryStatusCode {

  private FHIRRetryTemplateConfig fhirRetryTemplateConfig;
  private SimpleRetryPolicy simpleRetryPolicy;
  private RetryTemplate retryTemplate;
  private RetryAfterBackOffPolicy backOffPolicy;

  public RetryStatusCode(FHIRRetryTemplateConfig fhirRetryTemplateConfig) {
    this.fhirRetryTemplateConfig = fhirRetryTemplateConfig;
  }

  public RetryTemplate configureRetryTemplate() {
    retryTemplate = new RetryTemplate();
    // Waits Retry-After when the EHR sends it, otherwise the configured period with jitter.
    backOffPolicy =
        new RetryAfterBackOffPolicy(
            fhirRetryTemplateConfig.getRetryWaitTimeInMillis(),
            fhirRetryTemplateConfig.getRetryAfterMaxMillis(),
            fhirRetryTemplateConfig.getJitterPercent());
    ExceptionClassifierRetryPolicy policy = new ExceptionClassifierRetryPolicy();
    policy.setExceptionClassifier(configureStatusCodeBasedRetryPolicy());
    retryTemplate.setBackOffPolicy(backOffPolicy);
    retryTemplate.setRetryPolicy(policy);
    return retryTemplate;
  }

  public Classifier<Throwable, RetryPolicy> configureStatusCodeBasedRetryPolicy() {
    simpleRetryPolicy = new SimpleRetryPolicy(fhirRetryTemplateConfig.getMaxRetries());
    return throwable -> {
      if (throwable instanceof RetryableException) {
        return getRetryPolicyForException(throwable);
      }
      return new NeverRetryPolicy();
    };
  }

  public RetryPolicy getRetryPolicyForException(Throwable throwable) {

    int httpStatusCode = ((RetryableException) throwable).getHttpResponseStatusCode();
    String methodName = ((RetryableException) throwable).getMethodName();
    if (fhirRetryTemplateConfig.getHttpMethodTypeMap().containsKey(methodName)) {
      FHIRRetryTemplateConfig.HttpMethodType httpMethodType =
          fhirRetryTemplateConfig.getHttpMethodTypeMap().get(methodName);
      if (httpMethodType.getRetryStatusCodes().contains(httpStatusCode)) {
        simpleRetryPolicy.setMaxAttempts(httpMethodType.getMaxRetries());
        backOffPolicy.setBackOffPeriod(httpMethodType.getRetryWaitTimeInMillis());
        return simpleRetryPolicy;
      }
    }

    if (methodName == null
        && fhirRetryTemplateConfig.getRetryStatusCodes().contains(httpStatusCode)) {
      return simpleRetryPolicy;
    }
    return new NeverRetryPolicy();
  }
}
