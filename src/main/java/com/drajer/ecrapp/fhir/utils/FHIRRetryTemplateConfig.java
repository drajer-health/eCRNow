package com.drajer.ecrapp.fhir.utils;

import java.util.List;
import java.util.Map;
import lombok.Getter;
import lombok.Setter;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

@Component
@ConfigurationProperties(prefix = "ecrfhirretrytemplate")
@Getter
@Setter
public class FHIRRetryTemplateConfig {

  private int maxRetries;
  private long retryWaitTimeInMillis;
  private List<Integer> retryStatusCodes;
  private Map<String, HttpMethodType> httpMethodTypeMap;

  /** Longest wait honoured from a Retry-After header before retrying a FHIR request. */
  private long retryAfterMaxMillis = 10_000;

  /** Random variation of the retry wait, in percent either way, to spread out retries. */
  private int jitterPercent = 20;

  public long getRetryAfterMaxMillis() {
    return retryAfterMaxMillis;
  }

  public void setRetryAfterMaxMillis(long retryAfterMaxMillis) {
    this.retryAfterMaxMillis = retryAfterMaxMillis;
  }

  public int getJitterPercent() {
    return jitterPercent;
  }

  public void setJitterPercent(int jitterPercent) {
    this.jitterPercent = jitterPercent;
  }

  public int getMaxRetries() {
    return (maxRetries > 0 ? maxRetries : 0);
  }

  public long getRetryWaitTimeInMillis() {
    return (retryWaitTimeInMillis > 0 ? retryWaitTimeInMillis : 1000);
  }

  @Getter
  @Setter
  public static class HttpMethodType {
    private int maxRetries;

    private long retryWaitTimeInMillis;
    private List<Integer> retryStatusCodes;

    public int getMaxRetries() {
      return (maxRetries > 0 ? maxRetries : 0);
    }

    public long getRetryWaitTimeInMillis() {
      return (retryWaitTimeInMillis > 0 ? retryWaitTimeInMillis : 1000);
    }

    public List<Integer> getRetryStatusCodes() {
      return retryStatusCodes;
    }

    public void setMaxRetries(int maxRetries) {
      this.maxRetries = maxRetries;
    }

    public void setRetryWaitTimeInMillis(long retryWaitTimeInMillis) {
      this.retryWaitTimeInMillis = retryWaitTimeInMillis;
    }

    public void setRetryStatusCodes(List<Integer> retryStatusCodes) {
      this.retryStatusCodes = retryStatusCodes;
    }
  }

  public List<Integer> getRetryStatusCodes() {
    return retryStatusCodes;
  }

  public void setRetryStatusCodes(List<Integer> retryStatusCodes) {
    this.retryStatusCodes = retryStatusCodes;
  }

  public Map<String, HttpMethodType> getHttpMethodTypeMap() {
    return httpMethodTypeMap;
  }

  public void setHttpMethodTypeMap(Map<String, HttpMethodType> httpMethodTypeMap) {
    this.httpMethodTypeMap = httpMethodTypeMap;
  }

  public void setMaxRetries(int maxRetries) {
    this.maxRetries = maxRetries;
  }

  public void setRetryWaitTimeInMillis(long retryWaitTimeInMillis) {
    this.retryWaitTimeInMillis = retryWaitTimeInMillis;
  }
}
