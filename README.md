# 1. eCR Now Background
The purpose of the eCR Now FHIR App is to enable EHR companies that have not had electronic case reporting (eCR) capabilites to support  public health reporting for COVID-19. The App will be able to also support full eCR, but implementation will be dependent on public health agency readiness.
For more information on electronic case reporting please refer to the following links.

* [More information on electronic case reporting (eCR)](https://ecr.aimsplatform.org)

* [More background information on ecrNow FHIR App](https://ecr.aimsplatform.org/general/ecr-now-fhir-app)

# 2. App Architecture #
The app is architected as a Java Spring Boot app using Java Spring framework for the application layer, Hibernate and PostgreSQL for the backend technologies and ReactJS for the front end. The app can be instantiated as a micro service and containerized using Docker or other technologies for deployments.

The app components are as described below:

## 2.1 SMART on FHIR Module: ##
This module has the ability to collect patient and encounter context for the eCR reporting via SMART on FHIR Launch currently. Other launch mechanisms to collect the necessary context are being explored with EHR companies. The module authenticates using SMART on FHIR OAuth protocols. Once authenticated and authorized the module interacts with the EHR and queries for data that are needed to determine if a patient report should be generated. This is done by a set of queries called “Trigger Queries”. Once a patient qualifies and an eICR has to be created, the module queries the EHR for the necessary data to create the eICR. The queries used to collect data for creating an eICR are called “Loading Queries”. Currently the app supports FHIR DSTU2 and the queries used are based on the [Argonaut Data Query Implementation Guide Version 1.0.0](https://www.fhir.org/guides/argonaut/r2/). The app also supports FHIR Release 4 and the queries are based on [US Core STU3 Release 3.1.1 based on FHIR R4](
This module has the ability to collect patient and encounter context for the eCR reporting via SMART on FHIR Launch currently. Other launch mechanisms to collect the necessary context are being explored with EHR companies. The module authenticates using SMART on FHIR OAuth protocols specifically SMART on FHIR Backend Services.

## 2.2 ERSD Module: ##
This module ingests the trigger code definitions and timing parameter definitions for eCR reporting . These definitions are published using the Electronic Reporting and Surveillance Distribution (eRSD) transactions and profiles which are outlined and described in the [eCR FHIR IG version 1.0.0](https://hl7.org/fhir/us/ecr/). The ERSD module uses FHIR Release 4 and there are multiple versions of ERSD that have been released currently. The different versions are available at [ERSD files](https://ersd.aimsplatform.org/). The eCRNow App versions and their support for the various versions of the ERSD are as follows:

* ERSDv1 - Supported by all versions of the eCRNow App.
* ERSDv2 - Supported by eCRNow App version 3.1.1 and above.
* ERSDv3 - Supported by eCRNow App version 3.1.6 and above.

## 2.3 ECA Module: ##
The ECA module implements a very primitive light weight Event, Condition, Action model to handle the different events in the eCR reporting workflows. The current workflows handle the following events and actions.
* Matching Trigger Codes
* Creating eICR
* Validating eICR
* Submitting eICR

## 2.4 HL7 CDA Generator Module: ##
The HL7 CDA Generator module is a very simple set of transforms to create a eICR report following the [HL7 CDA® R2 Implementation Guide: Public Health Case Report, Release 2: the Electronic Initial Case Report (eICR), Release 1, STU Release 1.1 - US Realm](https://www.hl7.org/implement/standards/product_brief.cfm?product_id=436). The reason for using the above version is to leverage the existing infrastructure that is being used by the AIMS APHL shared services platform, the CSTE / CDC RCKMS decision support engine and the infrastructure at, and connecting, the public health agencies. The CDA Generator Module also currently suppors [CDA eICR 3.1](https://www.hl7.org/implement/standards/product_brief.cfm?product_id=436) version required by HTI1 regulation. 

## 2.5 Routing Module: ##
The routing module is used to submit/transmit the eICR created to the public health agencies. Currently the Direct Transport is integrated into the app. Future versions will add other modes of submission which may include IHE XDR, HL7 FHIR among others.

## 2.6 Properties
| Properties                                           | Description                                                                                                                                                                                                                                                                                  |
|------------------------------------------------------|----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| ecr.fhir.pagecount.enabled                           | Setting this property to `true` will add `_count` parameter to supported FHIR resource calls. Default value is `true`.                                                                                                                                                                       
| ecr.fhir.pagecount.value                             | This property is used only if `ecr.fhir.pagecount.enabled` is set to `true`. This property defines the number of items retreived per paging call. Default value is `500`.                                                                                                                    
| ecr.fhir.pagecount.resources                         | This property is used only if `ecr.fhir.pagecount.enabled` is set to `true`. List of resources for which `_count` parameter should be added. Resources should be sepearted by pipe character.
| ecr.fhir.query-by-period.enabled                     | Setting this property to `true` will add either `date` or `_lastUpdated` parameter to supported FHIR resource calls. Encounter start date will be used for the query. Default value is `true`. `Example: date=ge2014-09-24, _lastUpdated=ge2014-09-24T00:00:00.000Z`                         
| ecr.fhir.query-by-period.uselastquerytime            | This property is used only if `ecr.fhir.query-by-period.enabled` is `true`.  This will use the last match trigger query date time instead of encounter start date durig the TrigggerQuery.                                                                                                     
| ecr.fhir.query-by-period.date.resources              | This property is used only if `ecr.fhir.query-by-period.enabled` is `true`. List of resources for which `date` parameter should be added. Resources should be sepearted by pipe character.
| ecr.fhir.query-by-period.lastupdated.resources       | This property is used only if `ecr.fhir.query-by-period.enabled` is `true`. List of resources for which `_lastUpdated` parameter should be added. Resources should be sepearted by pipe character.
| ecr.fhir.query-by-encounter.enabled                  | Setting this property to `true` will add `encounter` parameter to supported FHIR resources. Default value is `true`.                                                                                                                                                                         
| ecr.fhir.query-by-encounter.resources                | This property is used only if `ecr.fhir.query-by-encounter.enabled` is `true`. List of resources for which `encounter` parameter should be added. Resources should be sepearted by pipe character.
| ecr.fhir.skip.resources                              | Skips the FHIR calls for resources mentioned. Resources should be seperated by pipe character.                                                                                                                                                                                                   
| ecr.fhir.skip.triggerquery.resources                 | Skips the FHIR calls for resources during Trigger query. Resources should be seperated by pipe character                                                                                                                                                                                         
| ecr.rr.processorphanrr                               | Setting this property to `true`, will enable processing of RRs to EHR which doesn't find match row in eicr table for eicr_doc_id. Default value is `false`.                                                                                                                                  
| ecr.fhir.retry.enabled                               | Setting this property to `true` will allow FHIR calls to retry on failures. Default value is `true`.                                                                                                                                                                                         
| ecrfhirretrytemplate.maxRetries                      | Used when `ecr.fhir.retry.enabled` is `true`. Number of times to retry. Default value is `3`.                                                                                                                                                                                                
| ecrfhirretrytemplate.retryWaitTimeInMillis           | Used when `ecr.fhir.retry.enabled` is `true`. Time interval between retries in millseconds. Default value is `1000` millsec.                                                                                                                                                                 
| ecrfhirretrytemplate.retryStatusCodes                | Used when `ecr.fhir.retry.enabled` is `true`. Httpstatus codes for which to retry, onlyfailure with these codes will be retried.Default values is `408, 429, 502, 503, 504, 500`.                                                                                                            
| ecrfhirretrytemplate.httpMethodTypeMap.              | Above retry properties can be set at different Httpmethod level. `Example: ecrfhirretrytemplate.httpMethodTypeMap.GET.maxRetries=3 ecrfhirretrytemplate.httpMethodTypeMap.GET.retryWaitTimeInMillis=1000 ecrfhirretrytemplate.httpMethodTypeMap.GET.retryStatusCodes=408, 429, 502, 503, 504, 500`
| longencounter.enableSuspend                          | Setting this property to `true` will suspend the long running encounter. Default value is false
| longencounter.suspendThreshold                       | Used when `longencounter.enableSuspend` is `true`. Threshold day to suspend long running encounter. Default value is `45` days
| validate.eicr.cdar11                                 | Allows the validation of a eICR based on CDA Release 1.1 for ECR when set to true. 
| validate.eicr.cdar31                                 | Allows the validation of a eICR based on CDA Release 3.1 for ECR when set to true. 
| validate.eicr.fhir=false                             | Allows the validation of a eICR based on ECR FHIR IG when set to true.  <br/>                                                                                                |
| jdbc.url                                             | JDBC URL to connect to the PostgreSQL database. Adjust host, port, and database name as needed. |
| token.refresh.threshold=20                           | With `ecr.ehr.token.store=memory`, EHR access tokens are cached in memory per HealthcareSetting FHIR server URL. A token is refreshed by one job once half its lifetime has passed (or `ecr.ehr.token.refresh-ahead-seconds` before expiry), while other jobs keep using it; it is no longer used in its last `token.refresh.threshold` seconds (at most half its lifetime). |
| ecr.ehr.token.refresh-ahead-seconds=0                | With `ecr.ehr.token.store=memory`: seconds before expiry at which one job refreshes the EHR token while other jobs keep using the current one. `0` (default) refreshes at half the token's lifetime. For example `60` with a 10-minute token refreshes at 9 minutes. Kept between `token.refresh.threshold` and half the lifetime. |
| ecr.ehr.token.background-refresh-seconds=0           | With `ecr.ehr.token.store=memory`: every N seconds a background thread refreshes cached tokens that reached their refresh point and were used during their lifetime. Jobs then find a fresh token and do not wait for the token endpoint while holding a database connection. `0` (default) turns it off. Only a pod's first token per FHIR server is still requested by a job. |
| ecr.ehr.token.store=database                         | How EHR access tokens are generated, stored and read. See [2.7 EHR Access Token Storage](#27-ehr-access-token-storage). `database` (default): the original implementation; the token is kept on the HealthcareSetting, reused while valid, and a new token is saved with the job's transaction. `memory`: tokens are generated, stored and read only in each instance's in-memory cache, with no token reads or writes on the database; recommended for high throughput and several instances, where concurrent token saves on the same HealthcareSetting row can fail jobs. |
| ecr.fhir.auth.retry-on-401.max-attempts=1            | How many times a FHIR request that gets HTTP 401 is retried with a newly generated EHR token. `0` means no retry, default `1`, maximum `3`. |
| ecr.ehr.token.metrics.enabled=false                  | Turns on EHR token performance metrics in both token modes: how each token call was served (cache hit, waited and reused another thread's token, refreshed, requested, failed), lock wait per thread, token endpoint time and the maximum number of threads waiting at once. Off by default; when off nothing is measured. |
| ecr.ehr.token.metrics.summary-interval-seconds=60    | How often the metrics summary (last interval and since startup) is written to the log. `0` disables the periodic summary. |
| ecr.ehr.token.metrics.log-each-call=false            | Also logs one line per token call that did more than reuse a valid token, with thread name, outcome, lock wait, token endpoint time and total time. |
| ecr.ehr.token.lock-timeout-seconds=140               | Maximum seconds a job waits while another job obtains the EHR access token for the same FHIR server. Keep it at least `ecr.ehr.token.connect-timeout-ms` + `ecr.ehr.token.read-timeout-ms` (135 seconds with the values shown). See [Token Endpoint Timeouts](#token-endpoint-timeouts). |
| ecr.ehr.token.connect-timeout-ms=15000               | Milliseconds allowed to open a connection to the EHR token endpoint and SMART configuration endpoint (15 seconds). |
| ecr.ehr.token.read-timeout-ms=120000                 | Milliseconds to wait for data from the EHR token endpoint and SMART configuration endpoint after the connection is open (120 seconds). If the EHR takes longer to return a token, increase it together with `ecr.ehr.token.lock-timeout-seconds`. |
| ecr.ehr.token.retry.max-attempts=2                   | Number of retries after a temporary token endpoint failure (HTTP 429, 5xx, connection refused or connect timeout). `0` disables retries. See [Retrying Temporary Token Endpoint Failures](#retrying-temporary-token-endpoint-failures). |
| ecr.ehr.token.retry.initial-backoff-ms=500           | Wait before the first retry; it doubles for each further retry, with random jitter. |
| ecr.ehr.token.retry.max-backoff-ms=5000              | Maximum wait between retries. A `Retry-After` value longer than this is not waited for; the request fails and the job is retried later by the scheduler. |
| ecr.ehr.token.retry.status-codes=429,500,502,503,504 | HTTP status codes that are retried. |
| ecr.ehr.token.cooldown-seconds=30                    | After a token request still fails with a temporary error, no further request is made to that token endpoint from the instance for this long (or the `Retry-After` of the response), doubled for each further consecutive failure. Jobs that need a token in the meantime fail at once and are retried later. `0` disables it. |
| ecr.ehr.token.max-cooldown-seconds=300               | Longest cooldown of a token endpoint. |
| ecr.job.non-retryable-status-codes=400,401,403       | A scheduled job that fails because of an HTTP response with one of these statuses is not retried and is marked failed at once. Other failures are retried. |
| ecr.job.retry.initial-delay-seconds=300              | Wait before the first retry of a failed scheduled job. |
| ecr.job.retry.multiplier=2.0                         | Each further retry of a scheduled job waits this many times longer. |
| ecr.job.retry.max-delay-seconds=3600                 | Longest wait between retries of a scheduled job. |
| ecr.job.retry.jitter-percent=20                      | Random variation of the job retry wait, in percent either way. |
| ecrfhirretrytemplate.retryAfterMaxMillis=10000       | Longest `Retry-After` wait honoured when retrying a FHIR request to the EHR. |
| ecrfhirretrytemplate.jitterPercent=20                | Random variation of the FHIR request retry wait, in percent either way. |
| ecr.submission.tracking.enabled=false                | When `true`, every eICR sent by a scheduled job is recorded in its PH message before and after sending (`IN_PROGRESS` → `SUBMITTED` → `SUCCESS`), each change committed at once, so a retried job never sends a report again. Default `false` (unchanged behaviour). See [Submission Tracking](#submission-tracking). |
| hikari.maximum_pool_size                             | Maximum number of database connections per application instance. Set it to `db-scheduler.threads` + 2 to 4. |
| hikari.minimum_idle                                  | Minimum number of idle connections kept in the pool. |
| hikari.connection_timeout                            | Milliseconds a thread waits for a free connection before failing. Recommended `30000` (30 seconds), so an exhausted pool shows up as an error quickly instead of stalling jobs. |
| hikari.idle_timeout                                  | Milliseconds an unused connection can stay idle before it is closed. Must be lower than `hikari.max_lifetime`. |
| hikari.max_lifetime                                  | Maximum lifetime of a connection in milliseconds. Must be higher than `hikari.idle_timeout`, for example `1800000` (30 minutes). |
| hikari.validation_timeout                            | Milliseconds allowed for checking that a connection is still alive. |
| logging.file.name                                    | Path to the log file where application debugging and runtime logs will be stored. |
| ersd.file.location                                   | Specifies the file path for the ERSD (Electronic Reporting and Surveillance Distribution) JSON used by the systemLaunch API in Release 2.0. For Release 3.x, this should be set to an invalid path (e.g., `//dummy.json`) as the configuration is not required. |
| authorization.service.impl.class                     | Implementation class used to obtain tokens for HTTP headers when invoking EHR RESTful endpoints. |
| jwks.keystore.location                               | Path to the **Java KeyStore (JKS)** file that contains the private/public keys used for Backend Services Authorization. Example: `//users//nbashyam//ecrnow//ecrfhir-client//ecr-on-fhir.jks` |
| jwks.keystore.password                               | Password to access the keystore file. Example: `Password123@`                                                                                                                                  
| db-scheduler.enabled=true                            | Enables/disables the DB-based scheduler. |
| db-scheduler.heartbeat-interval=1m                   | Interval at which scheduler heartbeats are sent. |
| db-scheduler.polling-interval=10s                    | How often the scheduler polls for new tasks. |
| db-scheduler.polling-limit                           | Limit for polling tasks (if blank, default is used). |
| db-scheduler.table-name                              | Table name in the database to store scheduled tasks. |
| db-scheduler.immediate-execution-enabled=false       | Whether tasks should execute immediately after scheduling. |
| db-scheduler.scheduler-name=eCRNow-Instance-1        | Name for the scheduler instance (useful for multi-node deployments). |
| db-scheduler.threads=10                              | Number of threads to use for task execution. Each thread uses a database connection, so `hikari.maximum_pool_size` must be raised together with this value. |
| db-scheduler.delay-startup-until-context-ready=false | Whether scheduler startup should wait until application context is fully ready. |
| timer.retries                                        | Number of retry attempts for timers in case of exceptions. |
| direct.tls.version=TLSv1.2                           | TLS version used for secure Direct Protocol communication. |
| scheduled.task.file.path                             | Path to scheduled task migration file. |
| cql.enabled=false                                    | Enable/disable CQL for PlanDefinition evaluation. |
| fhirpath.enabled=true                                | Enable/disable FHIRPath for PlanDefinition evaluation. |
| kar.directory'                                       | Directory containing ERSD and other PlanDefinition resources. |
| bsa.output.directory                                 | Directory to save BSA output files. |
| custom-query.directory                               | Directory where custom query files for PlanDefinitions are placed. |
| save.debug.files=true                                | Whether to save TriggerQuery, LoadingQuery, and eICR files for debugging. |
| enable.throttling=true                               | Enables EHR load control by throttling requests. |
| throttle.recheck.interval=5                          | Interval (in minutes) to recheck throttling conditions. |
| startup.timedelay=10                                 | Delay (in seconds) before accepting `launchPatient` requests. |
| ignore.timers=false                                  | For testing purposes in 3.0 only – ignore timers if set to true. |
| disable.hostname.verifier=true                       | Disables SSL hostname verification (use with caution, only in testing). |
| security.whitelist-endpoints                         | List of endpoints excluded from authentication (whitelisted). |
| ecr.cors.allowed-origins=*                           | Browser origins allowed to call eCRNow across origins, comma separated. `*` (default) allows any origin; to restrict, list trusted origins, e.g. `https://ecrnow-ui.example.org`. One global CORS policy applies to all endpoints; credentials (cookies) are never allowed cross-origin. |
| ecr.cors.allowed-methods=GET,POST,PUT,DELETE,OPTIONS | HTTP methods allowed for cross-origin calls. |
| ecr.cors.allowed-headers=*                           | Request headers allowed for cross-origin calls, comma separated. `*` (default) allows any header. |
| ecr.cors.max-age-seconds=3600                        | How long browsers may cache the CORS preflight response. |
| socket.timeout=60                                    | Socket timeout in seconds. |
| connection.timeout=60                                | Connection timeout in seconds. |
| pool.max.per.route=60                                | Maximum connections per route. |
| pool.max.total=60                                    | Maximum total connections in the pool. |
| connection.request.time.out=60                       | Maximum time to wait for a connection from the pool. |
| rest.template.connection.timeout=10000               | REST template connection timeout in milliseconds. |
| rest.template.read.timeout=10000                     | REST template read timeout in milliseconds. |
| mail.read.retries=3                                  | Maximum retry attempts for failed mail read operations. |
| rr_check_time=300                                    | Used for  set  reportable Response  Check  time |
| mail.imap.batch.size=500                             | Batch size for processing mail messages. |
| mail.smtp.auth                                       | Enables SMTP authentication when connecting to the HISP server for sending Direct messages. Set to `true` to require credentials. |
| mail.smtp.ssl.enable                                 | Enables SSL/TLS for the SMTP connection to the HISP. Set to `true` to encrypt outbound Direct transport. |
| mail.smtp.starttls.enable                            | Enables STARTTLS upgrade on the SMTP connection. Set to `true` to allow upgrading a plain connection to TLS. |
| mail.smtp.ssl.trust                                  | Specifies trusted SMTP SSL hosts. Setting to `*` trusts all hosts; restrict to a specific hostname in production. |
| mail.smtp.ssl.protocols                              | Comma-separated list of SSL/TLS protocol versions allowed for SMTP (e.g. `TLSv1.2`). Leave empty to use JVM defaults. |
| mail.imap.auth                                       | Enables IMAP authentication when connecting to the HISP server for receiving Direct messages. Set to `true` to require credentials. |
| mail.imap.ssl.enable                                 | Enables SSL/TLS for the IMAP connection to the HISP. Set to `true` to encrypt inbound Direct transport. |
| mail.imap.ssl.trust                                  | Specifies trusted IMAP SSL hosts. Setting to `*` trusts all hosts; restrict to a specific hostname in production. |
| mail.imap.connectionpoolsize                         | Number of IMAP connections to maintain in the pool. Default value is `1`. Increase for higher-throughput environments. |
| mail.imap.ssl.protocols                              | Comma-separated list of SSL/TLS protocol versions allowed for IMAP (e.g. `TLSv1.2`). Leave empty to use JVM defaults. |

## 2.7 EHR Access Token Storage

### Overview

Before eCRNow can query an EHR FHIR server, it obtains an access token from the EHR authorization server (SMART Backend Services or the configured authorization method). The property `ecr.ehr.token.store` controls where that token is stored and how it is shared between jobs. Two storage modes are supported. They are independent implementations, and each eCRNow instance runs exactly one of them.

| Mode | Description |
|---|---|
| `database` | The original implementation. The token is stored on the HealthcareSetting record and reused by all jobs and instances while it is valid. A new token is saved within the transaction of the job that requested it. |
| `memory` | The token is held in the memory of each eCRNow instance and refreshed before it expires. Tokens are never read from or written to the database. |

### Default Behaviour

| Condition | Effective mode |
|---|---|
| `ecr.ehr.token.store` not set, or set to `database` (as in the supplied `application.properties`) | `database` |
| `ecr.ehr.token.store=memory` | `memory` |
| Any value other than `database` or `memory` | The application fails to start with a configuration error |

The active mode is written to the application log at startup:

```text
EHR access token storage: ecr.ehr.token.store=database
```

### Comparison

| Characteristic | `database` | `memory` |
|---|---|---|
| Token location | HealthcareSetting record (database) | Memory of each instance |
| Database reads and writes for tokens | Yes, on every token change | None |
| Token shared across instances | Yes | No; each instance holds its own token |
| Token renewal | On demand, by the first job that finds the stored token expired | Ahead of expiry, by one job or a background thread, while other jobs continue with the current token |
| Behaviour after restart or scale-out | Reuses the stored token while it is valid | Requests a new token on the first job of each instance |
| Token requests to the EHR | One or more per token lifetime; concurrent jobs that find the stored token expired can each request a new token | At least one per instance per token lifetime |
| Typical deployment | Single instance, low job volume | High job volume, multiple instances (AKS, Azure Container Apps, AWS ECS) |

### Selecting a Mode

Use `memory` when one or more of the following apply:

- More than one eCRNow instance processes jobs for the same EHR.
- The scheduler runs many concurrent jobs (`db-scheduler.threads`).
- Jobs fail while saving the HealthcareSetting, or with `HikariPool ... Connection is not available, request timed out`. In `database` mode concurrent jobs save tokens to the same HealthcareSetting record, and a job waiting for a token retains its database connection, which can exhaust the connection pool.

Retain `database` when a single instance runs at low volume, or when another system reads the access token from the HealthcareSetting table.

### Operational Considerations for `memory`

- **Token volume at the EHR.** Each instance obtains its own token. With N instances, the EHR issues at least N tokens per token lifetime. Where the EHR enforces a limit on token requests, account for the maximum number of instances.
- **Restarts and scaling.** Tokens are not persisted. A new or restarted instance requests a token on its first job.
- **HealthcareSetting token fields.** The token and expiry columns on the HealthcareSetting record are not updated. Integrations that read these columns must not rely on them.
- **Functional behaviour.** Patient launch, notification processing, FHIR queries, eICR generation and routing are unchanged.

### Recommended Configuration for `memory`

| Property | Recommended value | Purpose |
|---|---|---|
| `ecr.ehr.token.store` | `memory` | Enables in-memory token storage. |
| `ecr.ehr.token.refresh-ahead-seconds` | `60` | Renews the token 60 seconds before expiry while other jobs continue to use the current token. `0` renews at half the token lifetime. |
| `ecr.ehr.token.background-refresh-seconds` | `5` | Interval of the background renewal thread, so jobs do not wait on the token endpoint. `0` disables background renewal. |
| `token.refresh.threshold` | `20` | A token is not issued to a job in its final 20 seconds of validity. |
| `ecr.ehr.token.lock-timeout-seconds` | `140` | Maximum time a job waits while another job obtains a token for the same FHIR server. |
| `ecr.ehr.token.connect-timeout-ms` | `15000` | Time allowed to connect to the EHR token endpoint. Applies to both modes. |
| `ecr.ehr.token.read-timeout-ms` | `120000` | Time allowed to wait for the EHR token endpoint to respond. Applies to both modes. |
| `ecr.fhir.auth.retry-on-401.max-attempts` | `1` | Number of retries, with a newly issued token, for a FHIR request that returns HTTP 401. Applies to both modes; allowed range `0` to `3`. |

`ecr.ehr.token.refresh-ahead-seconds` and `ecr.ehr.token.background-refresh-seconds` apply to `memory` mode only.

### Token Endpoint Timeouts

eCRNow applies connection and read timeouts to every call to the EHR token endpoint and the SMART configuration endpoint (`.well-known/smart-configuration`), so that an unresponsive EHR cannot block jobs indefinitely. These timeouts apply in both modes and are separate from `rest.template.connection.timeout` and `rest.template.read.timeout`, which apply to other REST calls made by eCRNow.

| Property | Value | Purpose |
|---|---|---|
| `ecr.ehr.token.connect-timeout-ms` | `15000` | Time allowed to open a connection. If it expires, the token server is unreachable (down, blocked by a firewall, or an incorrect address). |
| `ecr.ehr.token.read-timeout-ms` | `120000` | Time allowed to wait for the token response once the connection is open. If it expires, the token server accepted the request but did not respond in time. |
| `ecr.ehr.token.lock-timeout-seconds` | `140` | Maximum time other jobs for the same FHIR server wait while one job obtains the token. |

Only one job at a time requests a token for a FHIR server; other jobs for that server wait for it. The lock timeout must therefore be at least as long as one token endpoint call:

```
ecr.ehr.token.lock-timeout-seconds  >=  (connect-timeout-ms + read-timeout-ms) / 1000
```

With these values, one token endpoint call completes or fails within 135 seconds, below the 140-second lock timeout, so token responses that take up to 2 minutes still succeed. Most EHR token endpoints respond within a few seconds; the longer limits only apply when an EHR is slow or unavailable.

These are also the default values used when the properties are not set.

The timeouts are upper limits, not fixed waits. The lock is released as soon as the token is returned: if the token endpoint responds in 30 seconds, the lock is held for 30 seconds, and the jobs that were waiting continue immediately using the same token, without calling the token endpoint again. Subsequent jobs use the cached token without waiting. The read timeout and lock timeout only take effect when the token endpoint does not respond; the job then fails and is retried by the scheduler.

#### When the EHR Takes Longer to Return a Token

If the EHR token endpoint takes longer than 120 seconds to respond, token requests fail with `Read timed out` and jobs for that FHIR server fail. In that case, set longer durations so that eCRNow waits long enough to obtain the token:

1. Increase `ecr.ehr.token.read-timeout-ms` to more than the longest response time observed for that EHR.
2. Increase `ecr.ehr.token.lock-timeout-seconds` so that it remains at least `(connect-timeout-ms + read-timeout-ms) / 1000`. If only the read timeout is increased, other jobs stop waiting before the token is returned and fail with a lock timeout.
3. Restart the instances for the change to take effect.

Example for an EHR whose token endpoint can take up to 3 minutes to respond:

```properties
ecr.ehr.token.connect-timeout-ms=15000
ecr.ehr.token.read-timeout-ms=180000
ecr.ehr.token.lock-timeout-seconds=200
```

To measure how long the EHR takes to return a token, set `ecr.ehr.token.metrics.enabled=true` and `ecr.ehr.token.metrics.log-each-call=true`. Each token request is then logged with `tokenEndpointMs`, the time taken by the token endpoint. Disable `log-each-call` once the measurement is complete.

Notes:

- Do not increase `ecr.ehr.token.connect-timeout-ms` for a slow EHR. A slow server still accepts connections quickly; a connection that cannot be opened within 15 seconds indicates the server is unreachable.
- Longer timeouts tolerate slower EHRs, but when the EHR is unavailable, jobs for that FHIR server take longer to fail. If the token metrics show that an EHR always responds within a few seconds, shorter values (for example `30000` and `45`) can be used so that failures are detected sooner.

### Retrying Temporary Token Endpoint Failures

When a call to the EHR token endpoint or SMART configuration endpoint fails with a temporary error, eCRNow retries it a limited number of times before failing the job.

| Failure | Retried |
|---|---|
| HTTP 429 Too Many Requests, 500, 502, 503, 504 (configurable) | Yes |
| Connection refused, connect timeout | Yes |
| Read timeout | No. The full read timeout has already elapsed. |
| Other HTTP 4xx, for example 400 or 401 for invalid client credentials | No. A retry cannot correct a configuration error. |

| Property | Default | Purpose |
|---|---|---|
| `ecr.ehr.token.retry.max-attempts` | `2` | Number of retries. `0` disables retries. |
| `ecr.ehr.token.retry.initial-backoff-ms` | `500` | Wait before the first retry. |
| `ecr.ehr.token.retry.max-backoff-ms` | `5000` | Maximum wait between retries. |
| `ecr.ehr.token.retry.status-codes` | `429,500,502,503,504` | HTTP status codes that are retried. |

Behaviour:

- **Backoff with jitter.** The wait doubles for each retry (500 ms, 1 s, 2 s, up to `max-backoff-ms`), and a random part of it is varied so that several instances do not retry at the same moment.
- **Retry-After.** If the response includes a `Retry-After` header, eCRNow waits that long instead. If the requested wait is longer than `max-backoff-ms`, the request is not retried; the job fails and is retried later by the scheduler.
- **Within the lock timeout.** Other jobs for the same FHIR server wait while one job obtains the token, so a retry is made only if it can complete within `ecr.ehr.token.lock-timeout-seconds`: the elapsed time, the wait and one more call (`connect-timeout-ms` + `read-timeout-ms`) must fit. With the default timeouts this leaves about 5 seconds for retries, which is sufficient for errors that are returned quickly, such as HTTP 429 and 503.
- **After the retries.** If the token still cannot be obtained, the job fails with a clear error and is retried by the scheduler. In `memory` mode, a job keeps using the current token if it has not yet expired.

Each retry is logged at WARN level with the endpoint, the HTTP status or error, the attempt number and the wait. Access tokens and credentials are not logged.

### Token Endpoint Cooldown

When a token request still fails with a temporary error (HTTP 429, 5xx, connection refused or connect timeout) after its retries, eCRNow makes no further request to that token endpoint from the instance until the cooldown ends. The cooldown is the `Retry-After` of the response when present (up to `ecr.ehr.token.max-cooldown-seconds`), otherwise `ecr.ehr.token.cooldown-seconds`, doubled for each further consecutive failure and varied by 20%. Jobs that need a new token during the cooldown fail at once without calling the EHR and are retried later; in `memory` mode, jobs keep using a token that has not yet expired. The next successful request ends the cooldown. This prevents a rate-limited or failing token endpoint from receiving a request from every waiting job. Set `ecr.ehr.token.cooldown-seconds=0` to disable it.

### Scheduled Job Retries

A scheduled job that fails is retried up to `timer.retries` times.

- **Not retried:** a failure caused by an HTTP response with a status in `ecr.job.non-retryable-status-codes` (default `400,401,403`), for example invalid client credentials or a report rejected by the receiver. The job is marked failed at once with the reason in the log.
- **Retried with backoff:** all other failures (HTTP 429 and 5xx, timeouts, connection and database errors). The first retry waits `ecr.job.retry.initial-delay-seconds` (default 300, as before); each further retry waits `ecr.job.retry.multiplier` times longer, up to `ecr.job.retry.max-delay-seconds`, varied by `ecr.job.retry.jitter-percent` so that jobs that failed together do not all run again at the same moment.

FHIR requests to the EHR are retried as configured under `ecrfhirretrytemplate`; the wait between attempts now honours the `Retry-After` header of the response (up to `ecrfhirretrytemplate.retryAfterMaxMillis`) and is varied by `ecrfhirretrytemplate.jitterPercent`.

### Changing the Mode

Changes to these properties take effect after the instances are restarted. To revert to the original behaviour, set `ecr.ehr.token.store=database` (environment variable `ECR_EHR_TOKEN_STORE=database`) and restart the instances.

### Monitoring Token Behaviour

Set `ecr.ehr.token.metrics.enabled=true` (environment variable `ECR_EHR_TOKEN_METRICS_ENABLED=true`) to log token metrics every `ecr.ehr.token.metrics.summary-interval-seconds`. The summary reports how each token request was served (reused, renewed, newly requested or failed) and how long jobs waited for a token. Use these metrics to confirm the number of token requests reaching the EHR, then disable them when no longer required.

## Submission Tracking

Submission tracking prevents a scheduled job from sending the same eICR twice. Without it, a scheduled job runs in one database transaction; if any step fails after the eICR has been sent (for example an EHR token error, a database lock or a connection failure), the transaction is rolled back, the PH message of the sent report is lost, and the retried job sends a new report with the same version number.

With `ecr.submission.tracking.enabled=true`:

- The scheduled job runs without a job-wide transaction. Each database write commits in its own short transaction, and no database connection is held while the job waits on the EHR, the token endpoint or the report transport. No additional connections are needed.
- The PH message of each eICR is saved with `submission_message_status`:

| Status | Saved when | A retry of the same job |
|---|---|---|
| `IN_PROGRESS` | Just before the report is sent | Sends the stored report again unchanged (same document id and version), because it is not known whether it arrived |
| `SUBMITTED` | As soon as the Direct or REST transport accepts the report | Does not send it again |
| `SUCCESS` | When the job completes | Does not send it again |

- If the PH message cannot be saved as `IN_PROGRESS`, the report is not sent and the job is retried.
- If it cannot be saved as `SUBMITTED`, the save is retried with backoff (`ecr.submission.tracking.confirm-attempts`, default `4`; `ecr.submission.tracking.confirm-backoff-ms`, default `1000`).
- When a job finally fails, a tracked PH message keeps its status and version; no separate `FAILED` message is added.

Before enabling it, create this index. It stops two executions of the same job from recording two submissions:

```sql
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_phm_v2_active_submission
  ON ph_messages_v2 (initiating_action)
  WHERE submission_message_status IN ('IN_PROGRESS', 'SUBMITTED', 'SUCCESS');
```

Changes take effect after the instances are restarted. Set `ecr.submission.tracking.enabled=false` to return to the original behaviour.

## Database Connection Pool Metrics

eCRNow records how the database connection pool is used, so you can see how many connections the scheduled jobs and API calls actually take. Hikari reports every connection borrow, return and timeout, so the numbers are exact. No Actuator or Micrometer is needed.

Every `ecr.db.pool.metrics.log-interval-seconds` (default `60`) each instance logs one line:

```
DB pool [ecrnow-db] now: active=2 idle=4 total=6 max=11 waiting=0 | last 60s: borrows=812 timeouts=0 peakActive=4 peakWaiting=0 maxWaitMs=3 avgWaitMs=0 maxHoldMs=41 avgHoldMs=2 longHolds=0
```

The line is logged at WARN when a thread waited for a connection, a borrow timed out or every connection was in use; otherwise at INFO.

| Field | Meaning |
|---|---|
| `active`, `idle`, `total`, `max`, `waiting` | Pool state at the moment of logging |
| `borrows` | Connections taken from the pool in the interval |
| `timeouts` | Borrows that failed after `hikari.connection_timeout` ("Connection is not available") |
| `peakActive` | Most connections in use at the same time |
| `peakWaiting` | Most threads waiting for a connection at the same time |
| `maxWaitMs`, `avgWaitMs` | Time taken to get a connection |
| `maxHoldMs`, `avgHoldMs` | Time a connection was held before being returned |
| `longHolds` | Connections held longer than `ecr.db.pool.metrics.long-hold-millis` (default `60000`) |

`GET /api/metrics/db-pool` returns the same data for the instance that serves the request: the live state (`now`), the last logged interval (`lastWindow`) and totals since start (`sinceStart`).

How to read it:

- With submission tracking enabled, `maxHoldMs` should stay in milliseconds, because jobs hold a connection only for each short write. Holds in seconds or minutes mean a connection is held across EHR or transport calls.
- `peakActive` close to `max`, `peakWaiting` above `0` or any `timeouts` mean the pool is too small for the load: lower `db-scheduler.threads` or raise `hikari.maximum_pool_size`, keeping pool size × instances below the Postgres `max_connections`.

| Property | Default | Purpose |
|---|---|---|
| `ecr.db.pool.metrics.enabled` | `true` | Records pool metrics |
| `ecr.db.pool.metrics.log-interval-seconds` | `60` | Interval of the log line; `0` disables the line but keeps the endpoint |
| `ecr.db.pool.metrics.long-hold-millis` | `60000` | Hold time counted as a long hold |
| `hikari.pool_name` | `ecrnow-db` | Pool name in the logs |
| `hikari.leak_detection_threshold` | `0` | Logs a stack trace for a connection held longer than this (ms); `0` disables it |

Changes take effect after the instances are restarted.

---
# 3. eCRNow-UI Project and its relationship to eCRNow:
The eCRNow-UI project and application is used to configure the eCRNow App. Although the UI is not mandatory to be used, it is preferrable as it makes it easier to configure the eCRNow App. The eCRNow-UI repository can be found here: https://github.com/drajer-health/eCRNow-UI. The instructions to build, deploy and start the eCRNow-UI is present in the eCRNow-UI project. The eCRNow App Configuration Guide is present in the eCRNow App documents folder which contains the instructions on how to configure the eCRNow App.


# 4. Build and Deploy #

## 4.1 Pre-Requisites: ##
The following technologies should have been installed on your machine where you will build, test and deploy your applications.

* Java 17 or higher
* Pick a specific release from the master branch and install the JDK that you would like to use.
* PostgresSQL Database 10.x or higher.
* NodeJS 12.4.1 or above
* Maven 3.6.x or higher.
* git tool.

## 4.2 Steps to Build and Run the App: ##

1. Clone the repository

```git clone https://github.com/drajer-health/eCRNow.git```

2. Create a PostgresSQL database that you will use for the project.

```$ createdb -h <host> -p <port> -U <user> <database_name>```
  You can also use a tool like pgAdmin that gives a nice user interface to create the database.

3. Configuration Changes:

**Backend:**

File: src/main/resources/application.properties
The database name and password along with an encryption key are passed as command line arguments or environment variables as detailed in Step 5 below. 

*ERSD FILE LOCATION*

Change the ERSD File location to reflect where to find the eRSD file that contains the trigger code definitions.
The ERSD file can be downloaded by registering for an account at : https://ersd.aimsplatform.org
Currently this link only works state-side and if you are out of country, please contact us to figure out how we can get you a copy of it through the right means.


* For Release 2.X of the application, the ERSD v1 Specification Bundle should be used.
* For Release 3.1.1 and above of the eCRNow App using the systemLaunch API, the ERSD v1 Specification Bundle should be used.
* For Release 3.1.1 and above of the eCRNow App using the launchPatient API, the ERSD v2 Specification Bundle should be used.
* For Release 3.1.5 and above of the eCRNow App using the launchPatient API, either ERSD v2 or ERSD v3 Bundles can be used. 

*SCHEMATRON FILE LOCATION*

Change the Schematron File location to reflect where to find the actual eICR Schematron.
* CDA eICR R1.1 : The schematron file can be downloaded from [https://github.com/HL7/CDA-phcaserpt-1.1.1/tree/main/validation](https://github.com/HL7/CDA-phcaserpt-1.1.1/tree/main/validation)
* CDA eICR R3.1 : The schematron file can be downloaded from [https://github.com/HL7/CDA-phcaserpt-1.3.0/tree/main/validation](https://github.com/HL7/CDA-phcaserpt-1.3.0/tree/main/validation)

*SCHEMA FILE LOCATION*

Change the Schematron File location to reflect where to find the actual CDA Schema which has SDTC extensions. The schema has to be downloaded from HL7 as part of the CDA.
The attribute ```xsd.schemas.location``` has to be set to the CDA XSD with SDTC extensions.

Change the logfile location to reflect where you want to log the data.

4. Build the App by running the following maven command.
```
mvn clean install
```

5. Run the App using the following command from the eCRNow project root directory.

```java -Djdbc.username=postgres -Djdbc.password=postgres -Dsecurity.key=test123 -jar ./target/ecr-now.war```

The security.key is something that you can configure in the environment or your container approach and is used for encrypting sensitive information such as clientids, client secrets and direct transport account information in the database.

NOTE: If you are using Windows system to run the application, then use the command formatted like below.
```java "-Djdbc.username=postgres" "-Djdbc.password=postgres" "-Dsecurity.key=test123" -jar .\target\ecr-now.war```
 
# 6.  Running the Application with SSL.

 ## Prerequisites:
Java Version: Ensure that you have the required version of Java installed.

Keystore File: You will need a valid keystore file (.p12 or .jks) for SSL encryption.

#### 6.1  Running the Application with a .p12 Keystore (Self-Signed) using the following command from the eCRNow project root directory.

```java -Djdbc.username=postgres -Djdbc.password=postgres -Dsecurity.key=test123  -Dserver.ssl.enabled=true -Dserver.ssl.key-alias=ecrnow -Dserver.ssl.key-password=Password123@ -Dserver.ssl.key-store=c://ecr-now/ecrnow.p12 -Dserver.ssl.key-store-password=Password123@ -Dserver.ssl.key-store-type=PKCS12 -jar .\target\ecr-now.war```


#### 6.2  Running the Application with a .jks Keystore (Self-Signed) using the following command from the eCRNow project root directory.

```java -Djdbc.username=postgres -Djdbc.password=postgres -Dsecurity.key=test123  -Dserver.ssl.enabled=true -Dserver.ssl.key-alias=ecrnow -Dserver.ssl.key-password=Password123@ -Dserver.ssl.key-store=c://ecr-now/ecrnow.jks -Dserver.ssl.key-store-password=Password123@ -Dserver.ssl.key-store-type=jks -jar .\target\ecr-now.war```


### Properties  Explanation

| **Property Name**             | **Description**                                                                                   | **Default Value** | **Example Value**                                  |
|-------------------------------|---------------------------------------------------------------------------------------------------|-------------------|----------------------------------------------------|
| `java.version`                 | Specifies the Java version required to run the application.                                      | `17`             | `17`                                               |
| `security.key`                 | Encryption key used to protect sensitive data like client IDs, client secrets, and transport info. | `test123`         | `mySecureKey!`                                     |
| `server.ssl.enabled`           | Enables or disables SSL for secure communication.                                                 | `false`           | `true`                                             |
| `server.ssl.key-alias`         | Alias for the key inside the keystore.                                                            | `ecrnow`          | `mykey`                                            |
| `server.ssl.key-password`      | Password for accessing the private key in the keystore.                                          | `Password123@`    | `SecurePass123`                                    |
| `server.ssl.key-store`         | Path to the keystore file containing the SSL certificate.                                        | `N/A`             | `C:\ecr-now\ecrnow.p12` or `C:\ecr-now\ecrnow.jks` |
|                               |                                                                                                   |                   |                                                    |
| `server.ssl.key-store-password`| Password for unlocking the keystore.                                                             | `Password123@`    | ``SecurePass123``                                   |
| `server.ssl.key-store-type`    | Specifies the type of keystore (e.g., JKS or PKCS12).                                            | `PKCS12`          | `JKS`, `PKCS12`                                    |

### Example Paths for Keystore Files:
#### Windows: "C:\\ecr-now\\ecrnow.p12 or  C:\\ecr-now\\ecrnow.jks"

#### Linux/macOS: "/etc/ssl/ecrnow.p12 or "/etc/ssl/ecrnow.jks"

7.**App configuration for EHR server:** 

Once the App is up and running, you can access the App configuration screen by building the eCRNowUI project and then following the instructions in that project for bringing up the UI.

Follow the App Configuration Guide present in documents folder to configure the app before using it for testing.
Only after the app is configured, you will be able to use it for reporting.

7.1 App Launch Mechanisms

The app supports three different launch mechanisms.
1. Regular SMART on FHIR ehr launch with no UI (Headless launch) that can be configured with the SMART on FHIR Backend services authorization.
3. API based launch along with System Account access which can be used to integrate with systems which generate patient/encounter lists throughout the day and can report on these patients/encounters at the end of the day. Once such integration uses the ADT feeds.

## 4.3 eCRNow App Configuration Steps: ##

The following documents can be used to configure the app based on the specific versions used.

* [eCRNow App version 2.X Configuration Guide](https://github.com/drajer-health/eCRNow/blob/master/documents/eCR%20Now%20App%20Configuration%20Guide_v2.docx)

* [eCRNow App version 3.X Configuration Guide](https://github.com/drajer-health/eCRNow/blob/master/documents/eCR%20Now%20App%20Configuration%20Guide_Release3.0.docx)

## 4.4 Database Upgrade Details and Documentation

For  database changes (including new tables, schema updates, and migration execution details), use the following documentation:

* [**Database Migration Guide v4.xx (Production)**](documents/Database_Migration_Guide_v4.xx.md) — Full production migration guide covering pre-migration checklist, phase-by-phase script execution, validation, rollback, and best practices.
* [Client Database Upgrade Instructions v4.xx](documents/Client_Database_Upgrade_Instructions_v4.xx.docx)

Database migration scripts are organized by database engine under:

* PostgreSQL init/migration scripts: [src/main/resources/db-scripts/4.xx_db_migration_scripts/psql_db_scripts/init_schema_and_data](src/main/resources/db-scripts/4.xx_db_migration_scripts/psql_db_scripts/init_schema_and_data)
* PostgreSQL constraints/indexes scripts: [src/main/resources/db-scripts/4.xx_db_migration_scripts/psql_db_scripts/schema_alterations_and_constraints](src/main/resources/db-scripts/4.xx_db_migration_scripts/psql_db_scripts/schema_alterations_and_constraints)
* SQL Server init/migration scripts: [src/main/resources/db-scripts/4.xx_db_migration_scripts/msql_db_scripts/init_schema_and_data](src/main/resources/db-scripts/4.xx_db_migration_scripts/msql_db_scripts/init_schema_and_data)
* SQL Server constraints/indexes scripts: [src/main/resources/db-scripts/4.xx_db_migration_scripts/msql_db_scripts/schema_alterations_and_constraints](src/main/resources/db-scripts/4.xx_db_migration_scripts/msql_db_scripts/schema_alterations_and_constraints)

Run order for database upgrade:

1. Execute scripts from init_schema_and_data.
2. Execute scripts from schema_alterations_and_constraints.

# 5. Production Deployment Considerations:
Organizations implementing in production settings should consider the following:
1. Properly securing the app user interface if it is used within the enterprise and protecting access following the [Security Guidance](https://github.com/drajer-health/eCRNow/blob/master/SecurityConfiguration.md)
2. Implement organization policies around database settings (ports), schemas, encryption.
3. Implement performance improvements using [Off Hour Scheduling](https://github.com/drajer-health/eCRNow/blob/master/OffHourConfiguration.md) and [Custom Query Configuration](https://github.com/drajer-health/eCRNow/blob/master/CustomQueryConfiguration.md).

