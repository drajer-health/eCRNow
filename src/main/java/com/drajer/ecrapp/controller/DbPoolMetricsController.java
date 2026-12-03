package com.drajer.ecrapp.controller;

import com.drajer.ecrapp.config.DbPoolMetrics;
import java.util.Map;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RestController;

/** Returns database connection pool usage for this pod. */
@RestController
public class DbPoolMetricsController {

  @Autowired private DbPoolMetrics dbPoolMetrics;

  @GetMapping(value = "/api/metrics/db-pool", produces = MediaType.APPLICATION_JSON_VALUE)
  public ResponseEntity<Map<String, Object>> getDbPoolMetrics() {
    return ResponseEntity.ok(dbPoolMetrics.snapshot());
  }
}
