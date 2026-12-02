package com.drajer.bsa.auth.impl;

import com.drajer.bsa.auth.AuthorizationService;
import com.drajer.bsa.auth.TokenEndpointHttp;
import com.drajer.bsa.auth.TokenEndpointRetry;
import com.drajer.bsa.model.FhirServerDetails;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.jayway.jsonpath.JsonPath;
import io.jsonwebtoken.Jwts;
import io.jsonwebtoken.SignatureAlgorithm;
import jakarta.transaction.Transactional;
import java.io.FileInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.security.Key;
import java.security.KeyStore;
import java.security.KeyStoreException;
import java.security.NoSuchAlgorithmException;
import java.security.UnrecoverableKeyException;
import java.security.cert.CertificateException;
import java.security.cert.X509Certificate;
import java.util.Base64;
import java.util.Date;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import org.apache.commons.codec.digest.DigestUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.tuple.ImmutablePair;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.commons.text.StringEscapeUtils;
import org.json.JSONArray;
import org.json.JSONObject;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.HttpEntity;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.stereotype.Service;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.web.client.RestTemplate;

/**
 *
 *
 * <h1>BackendAuthorizationServiceImpl</h1>
 *
 * This class defines the implementation methods to get authorized with the EHRs.
 *
 * @author kghoreshi
 */
@Service("backendauth")
@Transactional
public class BackendAuthorizationServiceImpl implements AuthorizationService {

  private final Logger logger = LoggerFactory.getLogger(BackendAuthorizationServiceImpl.class);
  private static final String OAUTH_URIS =
      "http://fhir-registry.smarthealthit.org/StructureDefinition/oauth-uris";
  private static final String WELL_KNOWN = ".well-known/smart-configuration";

  @Value("${jwks.keystore.location}")
  String jwksLocation;

  @Value("${jwks.keystore.password}")
  String password;

  @Value("${ecr.ehr.token.connect-timeout-ms:15000}")
  int tokenConnectTimeoutMillis;

  @Value("${ecr.ehr.token.read-timeout-ms:120000}")
  int tokenReadTimeoutMillis;

  /** Retries temporary token endpoint failures; null (no retries) when not created by Spring. */
  @Autowired(required = false)
  TokenEndpointRetry tokenEndpointRetry;

  /**
   * @param url base url of ehr
   * @param fsd knowledge artifact data
   * @return the token response from the auth server
   * @throws KeyStoreException in case of invalid public/private keys
   */
  public JSONObject connectToServer(String url, FhirServerDetails fsd)
      throws KeyStoreException, JsonProcessingException {
    RestTemplate resTemplate =
        TokenEndpointHttp.withTimeouts(
            new RestTemplate(), tokenConnectTimeoutMillis, tokenReadTimeoutMillis);
    String tokenEndpoint;

    ObjectMapper mapper = new ObjectMapper();

    tokenEndpoint = fsd.getTokenUrl();
    if (tokenEndpoint == null || tokenEndpoint.isEmpty()) {
      tokenEndpoint = getTokenEndpoint(url);
    }
    String clientId = fsd.getClientId();
    String scopes = fsd.getScopes();
    String jwt = generateJwt(clientId, tokenEndpoint, fsd);

    HttpHeaders headers = new HttpHeaders();
    headers.setContentType(MediaType.APPLICATION_FORM_URLENCODED);
    headers.set("Accept", MediaType.APPLICATION_JSON_VALUE);

    MultiValueMap<String, String> map = new LinkedMultiValueMap<>();
    if (StringUtils.isNotBlank(scopes)) {
      map.add("scope", scopes);
    }
    map.add("grant_type", "client_credentials");

    map.add("client_assertion_type", "urn:ietf:params:oauth:client-assertion-type:jwt-bearer");
    map.add("client_assertion", jwt);
    HttpEntity<MultiValueMap<String, String>> request = new HttpEntity<>(map, headers);

    HttpHeaders hdrs = request.getHeaders();

    logger.debug(" Header Content Type {} ", hdrs.getContentType());
    logger.debug(" Other Headers {}", hdrs);
    logger.debug(" JWT {}", map.get("client_assertion"));

    logger.info(" Request {}", request);

    final String endpoint = tokenEndpoint;
    ResponseEntity<String> response =
        TokenEndpointRetry.orDisabled(tokenEndpointRetry)
            .execute(endpoint, () -> resTemplate.postForEntity(endpoint, request, String.class));
    logger.info(" Response Body = ", response.getBody());
    String responseObj = (String) Objects.requireNonNull(response.getBody());

    return new JSONObject(responseObj);
  }

  /**
   * @param fsd The processing context which contains information such as patient, encounter
   */
  @Override
  public JSONObject getAuthorizationToken(FhirServerDetails fsd) {
    String baseUrl = fsd.getFhirServerBaseURL();
    try {
      return connectToServer(baseUrl, fsd);
    } catch (Exception e) {
      logger.error(" Message {}", e.getMessage());
      logger.error(
          "Error in Getting the AccessToken for the client: {}",
          StringEscapeUtils.escapeJava(fsd.getFhirServerBaseURL()),
          e);
      return null;
    }
  }

  /**
   * @param url base ehr url
   * @return token endpoint from the server's capability statement
   */
  public String getTokenEndpoint(String url) {
    RestTemplate resTemplate =
        TokenEndpointHttp.withTimeouts(
            new RestTemplate(), tokenConnectTimeoutMillis, tokenReadTimeoutMillis);
    try {
      String wellKnownUrl = String.format("%s/%s", url, WELL_KNOWN);
      ResponseEntity<String> response =
          TokenEndpointRetry.orDisabled(tokenEndpointRetry)
              .execute(wellKnownUrl, () -> resTemplate.getForEntity(wellKnownUrl, String.class));
      JSONArray result = JsonPath.read(response.getBody(), "$.token_endpoint");
      return result.get(0).toString();
    } catch (Exception e1) {
      try {
        String metadataUrl = String.format("%s/metadata", url);
        ResponseEntity<String> response =
            TokenEndpointRetry.orDisabled(tokenEndpointRetry)
                .execute(metadataUrl, () -> resTemplate.getForEntity(metadataUrl, String.class));
        // jsonpath allows filtering through lists with '?', where '@' represents the current
        // element
        JSONArray result =
            JsonPath.read(
                response.getBody(),
                "$.rest[?(@.mode == 'server')].security"
                    + ".extension[?(@.url == '"
                    + OAUTH_URIS
                    + "')]"
                    + ".extension[?(@.url == 'token')].valueUri");
        return result.get(0).toString();
      } catch (Exception e2) {
        logger.error(
            "Error in Getting the TokenEndpoint for the client: {}",
            StringEscapeUtils.escapeJava(url),
            e2);
        throw e1;
      }
    }
  }

  /**
   * @param clientId client id of the app
   * @param aud the token endpoint of the ehr
   * @return a signed JWT
   * @throws KeyStoreException for problems with public/private keys
   */
  public String generateJwt(String clientId, String aud, FhirServerDetails fsd)
      throws KeyStoreException {

    KeyStore ks = KeyStore.getInstance(KeyStore.getDefaultType());
    char[] passwordChar = password.toCharArray();
    try {
      InputStream store = new FileInputStream(jwksLocation);
      ks.load(store, passwordChar);
      // store.close();
      Key key = ks.getKey(fsd.getBackendAuthKeyAlias(), passwordChar);

      X509Certificate cert = (X509Certificate) ks.getCertificate(fsd.getBackendAuthKeyAlias());
      String x5tValue = Base64.getEncoder().encodeToString(DigestUtils.sha1(cert.getEncoded()));

      Pair<String, SignatureAlgorithm> alg = getSignatureAlgorithm(fsd.getBackendAuthAlg());

      if (fsd.getBackendAuthKid() != null && !fsd.getBackendAuthKid().isEmpty()) {
        logger.info(" Kid is not empty ");
        return Jwts.builder()
            .setHeaderParam("typ", "JWT")
            .setHeaderParam("kid", fsd.getBackendAuthKid())
            .setHeaderParam("alg", alg.getKey())
            .setHeaderParam("x5t", x5tValue)
            .setIssuer(clientId)
            .setSubject(clientId)
            .setAudience(aud)
            .setExpiration(
                new Date(
                    System.currentTimeMillis() + TimeUnit.MINUTES.toMillis(5))) // a java.util.Date
            .setId(UUID.randomUUID().toString())
            .signWith(alg.getValue(), key)
            .compact();
      } else {
        logger.info(" Kid is empty ");
        return Jwts.builder()
            .setHeaderParam("typ", "JWT")
            .setHeaderParam("alg", alg.getKey())
            .setHeaderParam("x5t", x5tValue)
            .setIssuer(clientId)
            .setSubject(clientId)
            .setAudience(aud)
            .setExpiration(
                new Date(
                    System.currentTimeMillis() + TimeUnit.MINUTES.toMillis(5))) // a java.util.Date
            .setId(UUID.randomUUID().toString())
            .signWith(alg.getValue(), key)
            .compact();
      }
    } catch (IOException
        | NoSuchAlgorithmException
        | CertificateException
        | UnrecoverableKeyException e) {
      logger.error("Exception Occurred: ", e);
    }
    return null;
  }

  private Pair<String, SignatureAlgorithm> getSignatureAlgorithm(String backendAuthAlg) {

    if (backendAuthAlg.contentEquals("RS256"))
      return new ImmutablePair<>("RS256", SignatureAlgorithm.RS256);
    else if (backendAuthAlg.contentEquals("RS384"))
      return new ImmutablePair<>("RS384", SignatureAlgorithm.RS384);
    else if (backendAuthAlg.contentEquals("ES384"))
      return new ImmutablePair<>("ES384", SignatureAlgorithm.ES384);
    else return new ImmutablePair<>("RS256", SignatureAlgorithm.RS256);
  }
}
