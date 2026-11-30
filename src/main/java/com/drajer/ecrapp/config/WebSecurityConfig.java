package com.drajer.ecrapp.config;

import jakarta.servlet.Filter;
import java.util.ArrayList;
import java.util.List;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.ApplicationContext;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.config.annotation.web.configuration.EnableWebSecurity;
import org.springframework.security.config.annotation.web.configuration.WebSecurityCustomizer;
import org.springframework.security.config.http.SessionCreationPolicy;
import org.springframework.security.web.SecurityFilterChain;
import org.springframework.security.web.authentication.UsernamePasswordAuthenticationFilter;
import org.springframework.web.cors.CorsConfiguration;
import org.springframework.web.cors.CorsConfigurationSource;
import org.springframework.web.cors.UrlBasedCorsConfigurationSource;
import org.springframework.web.filter.CorsFilter;

@EnableWebSecurity
@Configuration
public class WebSecurityConfig {

  private static final Logger logger = LoggerFactory.getLogger(WebSecurityConfig.class);

  @Autowired private ApplicationContext context;

  @Value("${token.validator.class:}")
  private String tokenFilterClassName;

  @Value("#{'${security.whitelist-endpoints}'.split(',')}")
  private List<String> whitelistEndpoints;

  /**
   * Origins allowed to call eCRNow from a browser, comma separated. {@code *} (the default) allows
   * any origin; set trusted origins (for example {@code https://ecrnow-ui.example.org}) to restrict
   * it. Empty allows no cross-origin calls.
   */
  @Value("${ecr.cors.allowed-origins:*}")
  private String corsAllowedOrigins;

  @Value("${ecr.cors.allowed-methods:GET,POST,PUT,DELETE,OPTIONS}")
  private String corsAllowedMethods;

  @Value("${ecr.cors.allowed-headers:*}")
  private String corsAllowedHeaders;

  @Value("${ecr.cors.max-age-seconds:3600}")
  private long corsMaxAgeSeconds;

  /**
   * The single, global CORS policy for every endpoint, for the origins in ecr.cors.allowed-origins.
   * Controllers do not declare {@code @CrossOrigin}.
   */
  @Bean
  public CorsConfigurationSource corsConfigurationSource() {

    List<String> origins = csv(corsAllowedOrigins);
    List<String> methods = csv(corsAllowedMethods);
    List<String> headers = csv(corsAllowedHeaders);

    CorsConfiguration config = new CorsConfiguration();
    config.setAllowedOriginPatterns(origins);
    config.setAllowedMethods(methods);
    config.setAllowedHeaders(headers);
    config.setAllowCredentials(false);
    config.setMaxAge(corsMaxAgeSeconds);

    if (origins.contains("*")) {
      logger.warn(
          "CORS allows any origin (ecr.cors.allowed-origins=*). Set trusted origins to restrict it.");
    } else {
      logger.info(
          "CORS allowed origins: {}",
          origins.isEmpty() ? "none (cross-origin calls blocked)" : origins);
    }

    UrlBasedCorsConfigurationSource source = new UrlBasedCorsConfigurationSource();
    source.registerCorsConfiguration("/**", config);
    return source;
  }

  /**
   * Applies the same policy to the endpoints excluded from Spring Security (security.whitelist-
   * endpoints), which the security filter chain's CORS handling does not see.
   */
  @Bean
  public CorsFilter corsFilter(CorsConfigurationSource corsConfigurationSource) {
    return new CorsFilter(corsConfigurationSource);
  }

  private static List<String> csv(String value) {
    List<String> items = new ArrayList<>();
    if (value != null) {
      for (String item : value.split(",")) {
        if (!item.isBlank()) {
          items.add(item.trim());
        }
      }
    }
    return items;
  }

  @Bean
  public WebSecurityCustomizer webSecurityCustomizer() {
    return web -> web.ignoring().requestMatchers(whitelistEndpoints.toArray(new String[0]));
  }

  @Bean
  @SuppressWarnings(
      "java:S4502") // CSRF disabled intentionally - this is a stateless REST API using token-based
  // authentication, not cookie-based auth
  public SecurityFilterChain configure(HttpSecurity http) throws Exception {

    logger.info("*******************************************************************");
    logger.info("Security Configuration {}", tokenFilterClassName);
    logger.info("*******************************************************************");

    if (tokenFilterClassName != null && !tokenFilterClassName.isBlank()) {

      logger.info("Token Filter class Name is not empty");

      Class<?> classInstance = Class.forName(tokenFilterClassName);

      Filter customFilter =
          (Filter) context.getAutowireCapableBeanFactory().autowire(classInstance, 1, true);

      http.cors(cors -> cors.configurationSource(corsConfigurationSource()))
          .csrf(csrf -> csrf.disable())
          .sessionManagement(
              session -> session.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
          .authorizeHttpRequests(
              authorize ->
                  authorize
                      .requestMatchers(whitelistEndpoints.toArray(new String[0]))
                      .permitAll()
                      .anyRequest()
                      .authenticated())
          .addFilterAfter(customFilter, UsernamePasswordAuthenticationFilter.class);

    } else {

      logger.info("Token Filter class Name is empty");

      http.cors(cors -> cors.configurationSource(corsConfigurationSource()))
          .csrf(csrf -> csrf.disable())
          .sessionManagement(
              session -> session.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
          .authorizeHttpRequests(authorize -> authorize.anyRequest().permitAll());
    }

    return http.build();
  }
}
