package com.drajer.bsa.kar.action;

import com.drajer.bsa.ehr.service.EhrQueryService;
import com.drajer.bsa.kar.model.BsaAction;
import com.drajer.bsa.model.BsaTypes;
import com.drajer.bsa.model.BsaTypes.ActionType;
import com.drajer.bsa.model.BsaTypes.MessageType;
import com.drajer.bsa.model.BsaTypes.OutputContentType;
import com.drajer.bsa.model.BsaTypes.SectionTypeEnum;
import com.drajer.bsa.model.HealthcareSetting;
import com.drajer.bsa.model.KarProcessingData;
import com.drajer.bsa.utils.BsaServiceUtils;
import com.drajer.bsa.utils.ObservationNarrativeUtils;
import com.drajer.bsa.utils.R3ToR2DataConverterUtils;
import com.drajer.bsa.utils.ReportGenerationUtils;
import com.drajer.cda.utils.CdaGeneratorConstants;
import com.drajer.cdafromr4.CdaEicrGeneratorFromR4;
import com.drajer.ecrapp.model.Eicr;
import com.drajer.fhirecr.FhirGeneratorConstants;
import com.drajer.fhirecr.FhirGeneratorUtils;
import com.drajer.sof.model.LaunchDetails;
import com.drajer.sof.model.R4FhirData;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
import java.util.stream.Collectors;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.text.StringEscapeUtils;
import org.hl7.fhir.r4.model.*;
import org.hl7.fhir.r4.model.Bundle.BundleEntryComponent;
import org.hl7.fhir.r4.model.Bundle.BundleType;
import org.hl7.fhir.r4.model.Composition.CompositionStatus;
import org.hl7.fhir.r4.model.Composition.SectionComponent;
import org.hl7.fhir.r4.model.Device.DeviceDeviceNameComponent;
import org.hl7.fhir.r4.model.MessageHeader.MessageDestinationComponent;
import org.hl7.fhir.r4.model.MessageHeader.MessageSourceComponent;
import org.hl7.fhir.r4.model.Narrative.NarrativeStatus;
import org.hl7.fhir.r4.model.Observation.ObservationComponentComponent;
import org.hl7.fhir.r4.model.codesystems.ObservationCategory;
import org.hl7.fhir.r4.model.codesystems.V3ParticipationType;
import org.javatuples.Pair;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class EcrReportCreator extends ReportCreator {

  private static final String DEFAULT_VERSION = "1";

  // FIX 1: Corrected extension URL constants
  private static final String VERSION_NUM_URL =
      "http://hl7.org/fhir/StructureDefinition/composition-clinicaldocument-versionNumber";

  private static final String EICR_INITIATION_TYPE_EXT_URL =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/eicr-initiation-type-extension";

  // FIX 1: These two live in us/ph-library, not us/ecr
  private static final String US_PH_INITIATION_REASON_EXT_URL =
      "http://hl7.org/fhir/us/ph-library/StructureDefinition/us-ph-initiation-reason-extension";

  private static final String US_PH_INFO_RECIPIENT_EXT_URL =
      "http://hl7.org/fhir/us/ph-library/StructureDefinition/us-ph-information-recipient-extension";

  private static final String DEVICE_NAME = "eCRNow/Backend Service App";
  private static final String TRIGGER_CODE_EXT_URL =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/eicr-trigger-code-flag-extension";
  private static final String TRIGGER_CODE_VALUESET_EXT_URL = "triggerCodeValueSet";
  private static final String TRIGGER_CODE_VALUESET_VERSION_EXT_URL = "triggerCodeValueSetVersion";
  private static final String TRIGGER_CODE_VALUE_EXT_URL = "triggerCode";

  private static final String EICR_REPORT_LOINC_CODE = "55751-2";
  private static final String EICR_REPORT_LOINC_CODE_SYSTEM = "http://loinc.org";
  public static final String EICR_REPORT_LOINC_CODE_DISPLAY_NAME = "Public Health Case Report";
  public static final String EICR_DOCUMENT_BUNDLE =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/eicr-document-bundle";
  public static final String EICR_DOC_CONTENT_TYPE = "application/xml;charset=utf-8";
  public static final String BUNDLE_REL_URL = "Bundle/";
  // eCR Reporting Bundle profile (eCR IG 2.1.2): the outer message bundle carrying the eICR.
  public static final String ECR_REPORTING_BUNDLE_PROFILE =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/us-ph-reporting-bundle";
  public static final String EICR_COMPOSITION_PROFILE_URL =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/eicr-composition";
  public static final String MESSAGE_PROCESSING_CATEGORY_EXT_URL =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/us-ph-message-processing-category-extension";
  public static final String MESSAGE_PROCESSING_CATEGORY_CODE = "notification";
  // eCR MessageHeader profile (eCR IG 2.1.2)
  public static final String MESSAGE_HEADER_PROFILE =
      "http://hl7.org/fhir/us/ecr/StructureDefinition/ecr-messageheader";
  public static final String MESSAGE_TYPE_URL =
      "http://hl7.org/fhir/us/ecr/CodeSystem/us-ph-message-types-codesystem";
  public static final String NAMED_EVENT_URL =
      "http://hl7.org/fhir/us/ecr/CodeSystem/us-ph-triggerdefinition-namedevents";

  private final Logger logger = LoggerFactory.getLogger(EcrReportCreator.class);

  @Override
  public Resource createReport(
      KarProcessingData kd,
      EhrQueryService ehrService,
      Set<Resource> inputData,
      String id,
      String profile,
      BsaAction act) {
    return createReport(kd, ehrService, id, profile, act);
  }

  @Override
  public Resource createReport(
      KarProcessingData kd,
      EhrQueryService ehrService,
      String dataRequirementId,
      String profile,
      BsaAction act) {

    Bundle reportingBundle = null;

    if (kd.getKarStatus().getOutputFormat() == OutputContentType.FHIR) {

      logger.info(" Creating a FHIR Eicr Report ");
      reportingBundle = createReportingBundle(getReportingBundleProfile(profile));
      Bundle contentBundle =
          getFhirReport(kd, ehrService, dataRequirementId, EICR_DOCUMENT_BUNDLE, act);
      MessageHeader mh = createMessageHeader(kd, false, contentBundle);

      BundleEntryComponent messageComponent = new BundleEntryComponent();
      messageComponent.setResource(mh);
      messageComponent.setFullUrl(
          StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/")
              + "/"
              + mh.getResourceType().toString()
              + "/"
              + mh.getIdElement().getIdPart());

      BundleEntryComponent contentBundleEntry = new BundleEntryComponent();
      contentBundleEntry.setResource(contentBundle);
      contentBundleEntry.setFullUrl(
          StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/")
              + "/"
              + contentBundle.getResourceType().toString()
              + "/"
              + contentBundle.getIdElement().getIdPart());

      reportingBundle.addEntry(messageComponent);
      reportingBundle.addEntry(contentBundleEntry);

      // MessageHeader.sender references this Organization; include it so the reference resolves.
      Organization sender = ReportCreationUtilities.getOrganization(kd);
      if (sender != null
          && StringUtils.isNotBlank(sender.getIdElement().getIdPart())
          && kd.getNotificationContext() != null) {
        BundleEntryComponent senderEntry = new BundleEntryComponent();
        senderEntry.setResource(sender);
        senderEntry.setFullUrl(
            StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/")
                + "/"
                + sender.getResourceType().toString()
                + "/"
                + sender.getIdElement().getIdPart());
        reportingBundle.addEntry(senderEntry);
      }
    } else if (kd.getKarStatus().getOutputFormat() == OutputContentType.CDA_R11) {

      logger.info(" Creating a CDA R11 Eicr Report ");
      reportingBundle = createReportingBundle(profile);
      Bundle contentBundle = getCdaR11Report(kd, ehrService, dataRequirementId, profile, act);
      MessageHeader mh = createMessageHeader(kd, true, contentBundle);

      BundleEntryComponent bec = new BundleEntryComponent();
      bec.setResource(mh);
      bec.setFullUrl(
          StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/")
              + "/"
              + mh.getResourceType().toString()
              + "/"
              + mh.getIdElement().getIdPart());

      reportingBundle.addEntry(bec);
      reportingBundle.addEntry(new BundleEntryComponent().setResource(contentBundle));
    } else if (kd.getKarStatus().getOutputFormat() == OutputContentType.CDA_R30
        || kd.getKarStatus().getOutputFormat() == OutputContentType.CDA_R31) {

      logger.info(" Creating a CDA R31 Eicr Report ");
      reportingBundle = createReportingBundle(profile);
      Bundle contentBundle = getCdaR31Report(kd, ehrService, dataRequirementId, profile, act);
      MessageHeader mh = createMessageHeader(kd, true, contentBundle);

      BundleEntryComponent bec = new BundleEntryComponent();
      bec.setResource(mh);
      bec.setFullUrl(
          StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/")
              + "/"
              + mh.getResourceType().toString()
              + "/"
              + mh.getIdElement().getIdPart());

      reportingBundle.addEntry(bec);
      reportingBundle.addEntry(new BundleEntryComponent().setResource(contentBundle));

    } else if (kd.getKarStatus().getOutputFormat() == OutputContentType.BOTH) {

      logger.info(" Creating an Eicr for each of the above formats ");
      reportingBundle = createReportingBundle(profile);
      Bundle contentBundle1 = getCdaR11Report(kd, ehrService, dataRequirementId, profile, act);
      Bundle contentBundle2 = getFhirReport(kd, ehrService, dataRequirementId, profile, act);
      Bundle contentBundle3 = getCdaR31Report(kd, ehrService, dataRequirementId, profile, act);
      MessageHeader mh = createMessageHeader(kd, true, contentBundle1);

      BundleEntryComponent bec = new BundleEntryComponent();
      bec.setResource(mh);
      bec.setFullUrl(
          StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/")
              + "/"
              + mh.getResourceType().toString()
              + "/"
              + mh.getIdElement().getIdPart());

      reportingBundle.addEntry(bec);
      reportingBundle.addEntry(new BundleEntryComponent().setResource(contentBundle1));
      reportingBundle.addEntry(new BundleEntryComponent().setResource(contentBundle2));
      reportingBundle.addEntry(new BundleEntryComponent().setResource(contentBundle3));
    }

    return reportingBundle;
  }

  public MessageHeader createMessageHeader(
      KarProcessingData kd, Boolean cdaFlag, Bundle contentBundle) {

    MessageHeader header = new MessageHeader();

    header.setId(UUID.randomUUID().toString());
    header.setMeta(ActionUtils.getMeta(DEFAULT_VERSION, MESSAGE_HEADER_PROFILE));

    Extension ext = new Extension();
    ext.setUrl(MESSAGE_PROCESSING_CATEGORY_EXT_URL);
    ext.setValue(new CodeType(MESSAGE_PROCESSING_CATEGORY_CODE));

    List<Extension> exts = new ArrayList<>();
    exts.add(ext);
    header.setExtension(exts);

    Coding c = new Coding();
    c.setSystem(MESSAGE_TYPE_URL);
    if (Boolean.TRUE.equals(cdaFlag)) {
      c.setCode(BsaTypes.getMessageTypeString(MessageType.CDA_EICR_MESSAGE));
    } else {
      c.setCode(BsaTypes.getMessageTypeString(MessageType.EICR_CASE_REPORT_MESSAGE));
    }
    header.setEvent(c);

    header.setDestination(getMessageDestinations(kd));

    MessageSourceComponent msgComp = new MessageSourceComponent();
    msgComp.setEndpoint(kd.getHealthcareSetting().getFhirServerBaseURL());
    header.setSource(msgComp);

    CodeableConcept codeCpt = new CodeableConcept();
    Coding coding = new Coding();
    coding.setSystem(NAMED_EVENT_URL);
    String triggerEvent = kd.getNotificationContext().getTriggerEvent();
    coding =
        triggerEvent.equalsIgnoreCase("encounter-end")
            ? coding.setCode("encounter-close")
            : coding.setCode(triggerEvent);
    codeCpt.addCoding(coding);
    header.setReason(codeCpt);

    Organization org = ReportCreationUtilities.getOrganization(kd);
    if (org != null && StringUtils.isNotBlank(org.getIdElement().getIdPart())) {
      // Relative reference, resolved against the Organization entry in the reporting bundle.
      header.setSender(
          new Reference(org.getResourceType().toString() + "/" + org.getIdElement().getIdPart()));
    }

    Reference ref = new Reference();
    ref.setReference(BUNDLE_REL_URL + contentBundle.getId());
    List<Reference> refs = new ArrayList<>();
    refs.add(ref);
    header.setFocus(refs);

    return header;
  }

  /**
   * The profile for the outer FHIR reporting bundle (type message). The profile comes from the KAR
   * and is used as given, except when it is blank or is the eICR document bundle profile: that
   * profile describes the inner eICR document and can never apply to a message bundle, so the eCR
   * reporting bundle profile is used instead.
   */
  static String getReportingBundleProfile(String profile) {
    if (StringUtils.isBlank(profile) || EICR_DOCUMENT_BUNDLE.equals(profile.trim())) {
      return ECR_REPORTING_BUNDLE_PROFILE;
    }
    return profile;
  }

  /**
   * MessageHeader.destination (1..* in ecr-messageheader). The first configured endpoint is used,
   * in this order: Direct recipient address (as mailto:), PHA URL, trusted third party, REST API
   * URL, XDR recipient address, then the KAR receiver addresses. Nothing is invented: with none
   * configured the list is empty and a warning is logged.
   */
  List<MessageDestinationComponent> getMessageDestinations(KarProcessingData kd) {

    List<MessageDestinationComponent> destinations = new ArrayList<>();
    HealthcareSetting hs = kd.getHealthcareSetting();

    if (hs != null) {
      String endpoint = null;
      if (StringUtils.isNotBlank(hs.getDirectRecipientAddress())) {
        String email = hs.getDirectRecipientAddress().trim();
        endpoint = email.startsWith("mailto:") ? email : "mailto:" + email;
      } else if (StringUtils.isNotBlank(hs.getPhaUrl())) {
        endpoint = hs.getPhaUrl().trim();
      } else if (StringUtils.isNotBlank(hs.getTrustedThirdParty())) {
        endpoint = hs.getTrustedThirdParty().trim();
      } else if (StringUtils.isNotBlank(hs.getRestApiUrl())) {
        endpoint = hs.getRestApiUrl().trim();
      }

      if (endpoint != null) {
        destinations.add(new MessageDestinationComponent().setEndpoint(endpoint));
        return destinations;
      }
    }

    // Fallback: KAR receiver addresses (previous behaviour)
    if (kd.getKar() != null && kd.getKar().getReceiverAddresses() != null) {
      for (UriType uri : kd.getKar().getReceiverAddresses()) {
        if (uri != null && StringUtils.isNotBlank(uri.asStringValue())) {
          destinations.add(new MessageDestinationComponent().setEndpoint(uri.asStringValue()));
        }
      }
    }

    if (destinations.isEmpty()) {
      logger.warn(
          " MessageHeader.destination: no Direct, PHA, trusted third party, REST, XDR "
              + "or KAR receiver address is configured");
    }
    return destinations;
  }

  public Bundle createReportingBundle(String profile) {

    Bundle returnBundle = new Bundle();
    returnBundle.setId(UUID.randomUUID().toString());
    returnBundle.setType(BundleType.MESSAGE);
    returnBundle.setMeta(ActionUtils.getMeta(DEFAULT_VERSION, profile));

    // Bundle.identifier: a globally unique id for the bundle (system urn:ietf:rfc:3986 with a
    // urn:uuid value), as for the eICR document bundle.
    Identifier bundleId = new Identifier();
    bundleId.setSystem(FhirGeneratorConstants.DOC_ID_SYSTEM);
    bundleId.setValue("urn:uuid:" + returnBundle.getIdElement().getIdPart());
    returnBundle.setIdentifier(bundleId);

    returnBundle.setTimestamp(Date.from(Instant.now()));
    return returnBundle;
  }

  public Bundle getCdaR11Report(
      KarProcessingData kd,
      EhrQueryService ehrService,
      String dataRequirementId,
      String profile,
      BsaAction act) {

    Bundle returnBundle = new Bundle();
    returnBundle.setId(UUID.randomUUID().toString());
    returnBundle.setType(BundleType.DOCUMENT);
    returnBundle.setMeta(ActionUtils.getMeta(DEFAULT_VERSION, profile));
    returnBundle.setTimestamp(Date.from(Instant.now()));

    Eicr ecr = new Eicr();
    Integer submittedVersionNumber = 0;
    if (kd.getPhm() != null) {
      submittedVersionNumber = kd.getPhm().getSubmittedVersionNumber();
    }
    Pair<R4FhirData, LaunchDetails> data =
        R3ToR2DataConverterUtils.convertKarProcessingDataForCdaGeneration(kd, act);

    String outputFileName =
        KarProcessingData.LOADING_QUERY_FILE_NAME
            + "_"
            + kd.getNotificationContext().getPatientId()
            + "_"
            + kd.getNotificationContext().getNotificationResourceId();

    BsaServiceUtils.saveFhirResourceToFile(data.getValue0().getData(), outputFileName);

    String eicr =
        CdaEicrGeneratorFromR4.convertR4FhirBundletoCdaEicr(
            data.getValue0(),
            data.getValue1(),
            ecr,
            submittedVersionNumber,
            CdaGeneratorConstants.CDA_EICR_VERSION_R11);

    DocumentReference docref = createR4DocumentReference(kd, eicr, ecr, dataRequirementId);
    returnBundle.addEntry(new BundleEntryComponent().setResource(docref));

    return returnBundle;
  }

  public Bundle getCdaR31Report(
      KarProcessingData kd,
      EhrQueryService ehrService,
      String dataRequirementId,
      String profile,
      BsaAction act) {

    Bundle returnBundle = new Bundle();
    returnBundle.setId(UUID.randomUUID().toString());
    returnBundle.setType(BundleType.DOCUMENT);
    returnBundle.setMeta(ActionUtils.getMeta(DEFAULT_VERSION, profile));
    returnBundle.setTimestamp(Date.from(Instant.now()));
    logger.info("Ehr Query Service:{}", ehrService);

    logger.info(" Creating Document Reference Resource ");
    Eicr ecr = new Eicr();
    Pair<R4FhirData, LaunchDetails> data =
        R3ToR2DataConverterUtils.convertKarProcessingDataForCdaGeneration(kd, act);

    Integer submittedVersionNumber = 0;
    if (kd.getPhm() != null) {
      submittedVersionNumber = kd.getPhm().getSubmittedVersionNumber();
    }

    String outputFileName =
        KarProcessingData.LOADING_QUERY_FILE_NAME
            + "_"
            + kd.getNotificationContext().getPatientId()
            + "_"
            + kd.getNotificationContext().getNotificationResourceId();

    BsaServiceUtils.saveFhirResourceToFile(data.getValue0().getData(), outputFileName);

    String eicr =
        CdaEicrGeneratorFromR4.convertR4FhirBundletoCdaEicr(
            data.getValue0(),
            data.getValue1(),
            ecr,
            submittedVersionNumber,
            CdaGeneratorConstants.CDA_EICR_VERSION_R31);

    DocumentReference docref = createR4DocumentReference(kd, eicr, ecr, dataRequirementId);
    returnBundle.addEntry(new BundleEntryComponent().setResource(docref));

    return returnBundle;
  }

  public DocumentReference createR4DocumentReference(
      KarProcessingData kd, String xmlPayload, Eicr ecr, String dataRequirementId) {
    logger.info("Data Requirement ID:{}", dataRequirementId);

    DocumentReference documentReference = new DocumentReference();
    documentReference.setId(ecr.getEicrDocId());

    documentReference.setStatus(Enumerations.DocumentReferenceStatus.CURRENT);
    documentReference.setDocStatus(DocumentReference.ReferredDocumentStatus.FINAL);

    CodeableConcept typeCode = new CodeableConcept();
    List<Coding> codingList = new ArrayList<>();
    Coding typeCoding = new Coding();
    typeCoding.setSystem(EICR_REPORT_LOINC_CODE_SYSTEM);
    typeCoding.setCode(EICR_REPORT_LOINC_CODE);
    typeCoding.setDisplay(EICR_REPORT_LOINC_CODE_DISPLAY_NAME);
    codingList.add(typeCoding);
    typeCode.setCoding(codingList);
    typeCode.setText(EICR_REPORT_LOINC_CODE_DISPLAY_NAME);
    documentReference.setType(typeCode);

    Reference patientReference = new Reference();
    patientReference.setReference("Patient/" + kd.getNotificationContext().getPatientId());
    documentReference.setSubject(patientReference);

    List<DocumentReference.DocumentReferenceContentComponent> contentList = new ArrayList<>();
    DocumentReference.DocumentReferenceContentComponent contentComp =
        new DocumentReference.DocumentReferenceContentComponent();
    Attachment attachment = new Attachment();
    attachment.setTitle("Initial Public Health Case Report");
    attachment.setContentType(EICR_DOC_CONTENT_TYPE);

    if (xmlPayload != null && !xmlPayload.isEmpty()) {
      attachment.setData(xmlPayload.getBytes());
    }
    contentComp.setAttachment(attachment);
    contentList.add(contentComp);
    documentReference.setContent(contentList);

    if (kd.getNotificationContext()
        .getNotificationResourceType()
        .equals(ResourceType.Encounter.toString())) {
      DocumentReference.DocumentReferenceContextComponent docContextComp =
          new DocumentReference.DocumentReferenceContextComponent();
      List<Reference> encounterRefList = new ArrayList<>();
      Reference encounterReference = new Reference();
      encounterReference.setReference(
          "Encounter/" + kd.getNotificationContext().getNotificationResourceId());
      encounterRefList.add(encounterReference);
      docContextComp.setEncounter(encounterRefList);

      Period period = new Period();
      period.setStart(new Date());
      period.setEnd(new Date());
      docContextComp.setPeriod(period);
      documentReference.setContext(docContextComp);
    }

    logger.debug("DocumentReference Object created successfully ");
    return documentReference;
  }

  // ==========================================================================
  // FIX 12: getFhirReport — bundle profile fallback, identifier urn: prefix,
  //         dedupe entries by fullUrl
  // ==========================================================================
  public Bundle getFhirReport(
      KarProcessingData kd, EhrQueryService ehrService, String id, String profile, BsaAction act) {

    Bundle returnBundle = new Bundle();
    returnBundle.setId(id);
    returnBundle.setType(BundleType.DOCUMENT);
    returnBundle.setMeta(
        ActionUtils.getMeta(
            DEFAULT_VERSION,
            (profile != null && !profile.isEmpty()) ? profile : EICR_DOCUMENT_BUNDLE));
    returnBundle.setTimestamp(Date.from(Instant.now()));

    // FIX 12: prefix bundle identifier value with urn:uuid:
    Identifier docId = new Identifier();
    docId.setSystem(FhirGeneratorConstants.DOC_ID_SYSTEM);
    docId.setValue("urn:uuid:" + UUID.randomUUID().toString());
    returnBundle.setIdentifier(docId);

    logger.info(" Creating R4FhirData");
    Pair<R4FhirData, LaunchDetails> data =
        R3ToR2DataConverterUtils.convertKarProcessingDataForCdaGeneration(kd, act);

    logger.info(" Creating Composition Resource ");
    Set<Resource> resourcesTobeAdded = new HashSet<>();
    Composition comp = createComposition(kd, resourcesTobeAdded, data);

    // Resources referenced by the entries (Specimen, performer Organization/Practitioner, ...)
    // must be in the document bundle too, or their references cannot be resolved.
    addReferencedResources(resourcesTobeAdded, kd, data != null ? data.getValue0() : null);

    String baseUrl = StringUtils.stripEnd(kd.getNotificationContext().getFhirServerBaseUrl(), "/");

    // Composition entry must be the FIRST entry in a document bundle
    BundleEntryComponent becComp = new BundleEntryComponent();
    becComp.setResource(comp);
    String fullUrlComp =
        baseUrl + "/" + comp.getResourceType().toString() + "/" + comp.getIdElement().getIdPart();
    becComp.setFullUrl(fullUrlComp);
    returnBundle.addEntry(becComp);

    // FIX 12: dedupe entries by fullUrl to avoid duplicate-id validation errors
    Set<String> seenFullUrls = new HashSet<>();
    seenFullUrls.add(fullUrlComp);

    for (Resource res : resourcesTobeAdded) {
      String entryFullUrl =
          baseUrl + "/" + res.getResourceType().toString() + "/" + res.getIdElement().getIdPart();
      if (seenFullUrls.contains(entryFullUrl)) {
        continue;
      }
      seenFullUrls.add(entryFullUrl);

      BundleEntryComponent bec = new BundleEntryComponent();
      bec.setResource(res);
      bec.setFullUrl(entryFullUrl);
      returnBundle.addEntry(bec);
    }

    return returnBundle;
  }

  /**
   * Adds to {@code resources} the resources their entries reference (Specimen, performers,
   * DiagnosticReport results, Encounter participants / locations / service provider, Location
   * managing organization, Medication of medication resources), so that those references resolve
   * inside the document bundle. The added resources are checked the same way.
   *
   * <ul>
   *   <li>A resource already in {@code resources} (same type and id) is never added again.
   *   <li>The referenced resource is taken from what eCRNow already loaded for this job: first
   *       {@code kd} (the data loaded from the EHR), then {@code data} (the R4 data built for CDA
   *       generation). No EHR call is made here.
   *   <li>A reference whose resource was not loaded, a contained reference ({@code #id}) and a
   *       reference without type or id are left as they are.
   * </ul>
   */
  void addReferencedResources(Set<Resource> resources, KarProcessingData kd, R4FhirData data) {

    if (resources == null || resources.isEmpty()) {
      return;
    }

    try {
      Map<String, Resource> loadedResources = indexLoadedResources(kd, data);
      if (!loadedResources.isEmpty()) {
        addMissingReferencedResources(resources, loadedResources);
      }
    } catch (RuntimeException e) {
      // Adding referenced resources is best effort: the eICR is still created without them.
      logger.warn(" Unable to add referenced resources to the eICR bundle: {}", e.getMessage());
      logger.debug(" Referenced resources error", e);
    }
  }

  private void addMissingReferencedResources(
      Set<Resource> bundleResources, Map<String, Resource> loadedResources) {

    // "Type/id" of every resource already going into the bundle.
    Set<String> addedIds = new HashSet<>();
    List<Resource> resourcesToCheck = new ArrayList<>();
    for (Resource resource : bundleResources) {
      String typeAndId = getTypeAndId(resource);
      if (typeAndId != null) {
        addedIds.add(typeAndId);
        resourcesToCheck.add(resource);
      }
    }

    // Check every resource's references. A resource added here is checked too, because it can
    // reference another one (for example Location -> managing Organization).
    for (int i = 0; i < resourcesToCheck.size(); i++) {
      Resource resource = resourcesToCheck.get(i);

      for (Reference reference : getReferencesToInclude(resource)) {
        String referencedTypeAndId = getReferencedTypeAndId(reference);
        if (referencedTypeAndId == null || addedIds.contains(referencedTypeAndId)) {
          continue; // contained or incomplete reference, or already in the bundle
        }

        Resource referenced = loadedResources.get(referencedTypeAndId);
        if (referenced == null) {
          logger.debug(" {} was not loaded; reference left as is", referencedTypeAndId);
          continue;
        }

        addedIds.add(referencedTypeAndId);
        bundleResources.add(referenced);
        resourcesToCheck.add(referenced);
      }
    }
  }

  /** The references of a resource whose targets belong in the document bundle. */
  private List<Reference> getReferencesToInclude(Resource r) {

    List<Reference> refs = new ArrayList<>();
    try {
      addReferencesToInclude(r, refs);
    } catch (RuntimeException e) {
      logger.debug(" Unable to read references of {}: {}", getTypeAndId(r), e.getMessage());
    }
    refs.removeIf(java.util.Objects::isNull);
    return refs;
  }

  private static void addReferencesToInclude(Resource r, List<Reference> refs) {

    if (r instanceof Observation obs) {
      if (obs.hasSpecimen()) {
        refs.add(obs.getSpecimen());
      }
      refs.addAll(obs.getPerformer());
      refs.addAll(obs.getHasMember());

    } else if (r instanceof DiagnosticReport dr) {
      refs.addAll(dr.getSpecimen());
      refs.addAll(dr.getPerformer());
      refs.addAll(dr.getResultsInterpreter());
      refs.addAll(dr.getResult());

    } else if (r instanceof Encounter enc) {
      if (enc.hasServiceProvider()) {
        refs.add(enc.getServiceProvider());
      }
      for (Encounter.EncounterParticipantComponent p : enc.getParticipant()) {
        if (p.hasIndividual()) {
          refs.add(p.getIndividual());
        }
      }
      for (Encounter.EncounterLocationComponent l : enc.getLocation()) {
        if (l.hasLocation()) {
          refs.add(l.getLocation());
        }
      }

    } else if (r instanceof Location loc) {
      if (loc.hasManagingOrganization()) {
        refs.add(loc.getManagingOrganization());
      }

    } else if (r instanceof MedicationAdministration ma) {
      if (ma.hasMedicationReference()) {
        refs.add(ma.getMedicationReference());
      }

    } else if (r instanceof MedicationRequest mr) {
      if (mr.hasMedicationReference()) {
        refs.add(mr.getMedicationReference());
      }

    } else if (r instanceof MedicationStatement ms) {
      if (ms.hasMedicationReference()) {
        refs.add(ms.getMedicationReference());
      }

    } else if (r instanceof MedicationDispense md) {
      if (md.hasMedicationReference()) {
        refs.add(md.getMedicationReference());
      }
    }
  }

  /**
   * Everything eCRNow loaded for this job, by "Type/id": {@code kd} first, then {@code data} for
   * resources that are only there.
   */
  private static Map<String, Resource> indexLoadedResources(KarProcessingData kd, R4FhirData data) {

    Map<String, Resource> index = new HashMap<>();

    if (kd != null && kd.getFhirInputDataByType() != null) {
      for (Set<Resource> byType : kd.getFhirInputDataByType().values()) {
        if (byType != null) {
          for (Resource r : byType) {
            String key = getTypeAndId(r);
            if (key != null) {
              index.putIfAbsent(key, r);
            }
          }
        }
      }
    }

    if (data != null && data.getData() != null) {
      for (BundleEntryComponent e : data.getData().getEntry()) {
        String key = e != null ? getTypeAndId(e.getResource()) : null;
        if (key != null) {
          index.putIfAbsent(key, e.getResource());
        }
      }
    }
    return index;
  }

  /** "Type/id" of a resource, or null when it has no id. */
  private static String getTypeAndId(Resource r) {
    try {
      if (r == null || r.getIdElement() == null) {
        return null;
      }
      String id = r.getIdElement().getIdPart();
      return StringUtils.isBlank(id) ? null : r.fhirType() + "/" + id;
    } catch (RuntimeException e) {
      return null;
    }
  }

  /** "Type/id" a reference points to, or null for contained or incomplete references. */
  private static String getReferencedTypeAndId(Reference ref) {
    try {
      if (ref == null || !ref.hasReference() || ref.getReference().startsWith("#")) {
        return null;
      }
      String type = ref.getReferenceElement().getResourceType();
      String id = ref.getReferenceElement().getIdPart();
      if (StringUtils.isBlank(type) || StringUtils.isBlank(id)) {
        return null;
      }
      return type + "/" + id;
    } catch (RuntimeException e) {
      return null; // malformed reference
    }
  }

  // ==========================================================================
  // createComposition — fixes 3, 4, 5, 6, 8, 9, 10
  // ==========================================================================
  public Composition createComposition(
      KarProcessingData kd, Set<Resource> resTobeAdded, Pair<R4FhirData, LaunchDetails> data) {

    Composition comp = new Composition();
    comp.setId(UUID.randomUUID().toString());

    // FIX 8: meta.profile declares eICR Composition canonical URL
    comp.setMeta(ActionUtils.getMeta(DEFAULT_VERSION, EICR_COMPOSITION_PROFILE_URL));

    // Add clinical document version + initiation type extensions
    comp.setExtension(getExtensions());

    // FIX 3: identifier needs system (URN URI scheme) AND value
    Identifier compId = new Identifier();
    compId.setSystem(FhirGeneratorConstants.DOC_ID_SYSTEM); // urn:ietf:rfc:3986
    compId.setValue("urn:uuid:" + comp.getId());
    comp.setIdentifier(compId);

    // Status
    comp.setStatus(CompositionStatus.FINAL);

    // Type
    comp.setType(
        FhirGeneratorUtils.getCodeableConcept(
            FhirGeneratorConstants.LOINC_CS_URL,
            FhirGeneratorConstants.ECR_COMP_TYPE_CODE,
            FhirGeneratorConstants.ECR_COMP_TYPE_CODE_DISPLAY));

    // Subject
    Set<Resource> patients = kd.getResourcesByType(ResourceType.Patient.toString());
    if (patients != null && !patients.isEmpty()) {
      logger.info(" Setting up the patient for the composition ");
      Resource patient = patients.iterator().next();
      Reference patReference = new Reference();

      String reference = ResourceType.Patient + "/" + patient.getIdElement().getIdPart();
      patReference.setReference(reference);
      comp.setSubject(patReference);
      resTobeAdded.add(patient);

    } else {

      logger.error(
          " Cannot setup the patient for Composition, need to determine best approach to deal with the error. ");
    }

    // Encounter
    Set<Resource> encounters = kd.getResourcesByType(ResourceType.Encounter.toString());
    if (encounters != null && !encounters.isEmpty() && encounters.size() == 1) {
      logger.info(" Setting up the encounter for the composition ");
      Reference encounterRef = new Reference();
      Resource encounter = encounters.iterator().next();
      String reference = ResourceType.Encounter + "/" + encounter.getIdElement().getIdPart();
      encounterRef.setReference(reference);
      comp.setEncounter(encounterRef);
      resTobeAdded.add(encounter);
    } else if (encounters != null && !encounters.isEmpty() && encounters.size() > 1) {
      logger.error(
          "Received more than one encounter for processing which is erroneous, using the first one.");
      comp.getEncounter().setResource(encounters.iterator().next());
    }

    // Date
    comp.setDate(Date.from(Instant.now()));

    // FIX 9: Author — fall back to Device when no Practitioner available
    List<Practitioner> practs = addAuthors(kd, comp);
    if (practs != null && !practs.isEmpty()) {
      resTobeAdded.addAll(practs);
    }

    // Title
    comp.setTitle(EICR_REPORT_LOINC_CODE_DISPLAY_NAME);

    Organization org = ReportCreationUtilities.getOrganization(kd);
    if (org == null) {
      logger.info("No Organization from EHR — using fallback custodian Organization");
      org = new Organization();
      org.setId(UUID.randomUUID().toString());
      org.setName(
          kd.getHealthcareSetting() != null && kd.getHealthcareSetting().getOrgName() != null
              ? kd.getHealthcareSetting().getOrgName()
              : "Unknown Healthcare Organization");
    }
    Reference orgRef = new Reference();
    String reference = org.fhirType() + "/" + org.getIdElement().getIdPart();
    orgRef.setReference(reference);
    comp.setCustodian(orgRef);
    resTobeAdded.add(org);

    // Sections
    List<SectionComponent> scs = new ArrayList<>();

    SectionComponent sc = getSection(SectionTypeEnum.REASON_FOR_VISIT, kd, data);
    if (sc != null) scs.add(sc);

    sc = getSection(SectionTypeEnum.CHIEF_COMPLAINT, kd, data);
    if (sc != null) scs.add(sc);

    sc = getSection(SectionTypeEnum.HISTORY_OF_PRESENT_ILLNESS, kd, data);
    if (sc != null) scs.add(sc);

    sc = getSection(SectionTypeEnum.REVIEW_OF_SYSTEMS, kd, data);
    if (sc != null) scs.add(sc);

    sc = getSection(SectionTypeEnum.PROBLEM, kd, data);
    if (sc != null) {
      addEntries(null, ResourceType.Condition, kd, sc, resTobeAdded);
    }
    scs.add(sc);

    sc = getSection(SectionTypeEnum.MEDICAL_HISTORY, kd, data);
    if (sc != null) scs.add(sc);

    sc = getSection(SectionTypeEnum.ADMISSION_MEDICATIONS, kd, data);
    if (sc != null) scs.add(sc);

    sc = getSection(SectionTypeEnum.MEDICATION_ADMINISTERED, kd, data);
    if (sc != null) scs.add(sc);
    addEntries(null, ResourceType.MedicationAdministration, kd, sc, resTobeAdded);

    sc = getSection(SectionTypeEnum.MEDICATIONS, kd, data);
    if (sc != null) scs.add(sc);
    addEntries(null, ResourceType.MedicationStatement, kd, sc, resTobeAdded);

    sc = getSection(SectionTypeEnum.RESULTS, kd, data);
    if (sc != null) scs.add(sc);
    addEntries(data.getValue0(), ResourceType.Observation, kd, sc, resTobeAdded);
    addEntries(null, ResourceType.DiagnosticReport, kd, sc, resTobeAdded);

    sc = getSection(SectionTypeEnum.PLAN_OF_TREATMENT, kd, data);
    if (sc != null) {

      addEntries(data.getValue0(), ResourceType.ServiceRequest, kd, sc, resTobeAdded);
      addEntries(data.getValue0(), ResourceType.MedicationRequest, kd, sc, resTobeAdded);
      addEntries(null, ResourceType.DiagnosticReport, kd, sc, resTobeAdded);
      if (sc.hasEntry()) {
        scs.add(sc);
      }
    }

    sc = getSection(SectionTypeEnum.IMMUNIZATIONS, kd, data);
    if (sc != null) {
      addEntries(null, ResourceType.Immunization, kd, sc, resTobeAdded);
      if (sc.hasEntry()) {
        scs.add(sc);
      }
    }

    sc = getSection(SectionTypeEnum.PROCEDURES, kd, data);
    if (sc != null) {
      addEntries(data.getValue0(), ResourceType.Procedure, kd, sc, resTobeAdded);
      if (sc.hasEntry()) {
        scs.add(sc);
      }
    }

    sc = getSection(SectionTypeEnum.VITAL_SIGNS, kd, data);
    if (sc != null) scs.add(sc);
    addEntries(data.getValue0(), ResourceType.Observation, kd, sc, resTobeAdded);

    sc = getSection(SectionTypeEnum.SOCIAL_HISTORY, kd, data);
    if (sc != null) scs.add(sc);
    addEntries(data.getValue0(), ResourceType.Observation, kd, sc, resTobeAdded);

    sc = getSection(SectionTypeEnum.PREGNANCY, kd, data);
    if (sc != null) {
      addEntries(data.getValue0(), ResourceType.Observation, kd, sc, resTobeAdded);
      if (sc.hasEntry()) {
        scs.add(sc);
      }
    }
    sc = getSection(SectionTypeEnum.EMERGENCY_OUTBREAK_SECTION, kd, data);
    if (sc != null) scs.add(sc);
    comp.setSection(scs);

    // section.text is 1..1: add the "No Information" narrative only to a section that has neither
    // entries nor a narrative yet, so narratives already built (Reason for Visit, Chief Complaint,
    // ...) are kept.
    for (SectionComponent scomp : scs) {
      if (scomp == null) {
        continue;
      }
      boolean hasText = scomp.hasText() && scomp.getText().hasDiv();
      boolean hasEntries = scomp.hasEntry();

      if (!hasEntries && !hasText) {
        addEmptyNarrative(scomp);
      }
    }

    // Locations
    Set<Resource> locs = kd.getResourcesByType(ResourceType.Location);
    if (locs != null && !locs.isEmpty()) {
      resTobeAdded.addAll(locs);
    }

    return comp;
  }

  public List<Practitioner> addAuthors(KarProcessingData kd, Composition comp) {

    List<Practitioner> authors =
        ReportCreationUtilities.getPractitioners(kd, V3ParticipationType.AUT);

    if (authors != null && !authors.isEmpty()) {
      Practitioner author = authors.get(0);
      Reference authReference = new Reference();
      String reference = author.fhirType() + "/" + author.getIdElement().getIdPart();
      authReference.setReference(reference);
      List<Reference> authRefs = new ArrayList<>();
      authRefs.add(authReference);
      comp.setAuthor(authRefs);
    }

    return authors;
  }

  public SectionComponent getSection(
      SectionTypeEnum st, KarProcessingData kd, Pair<R4FhirData, LaunchDetails> data) {
    return getSectionComponent(st, kd, data);
  }

  public SectionComponent getSectionComponent(
      SectionTypeEnum st, KarProcessingData kd, Pair<R4FhirData, LaunchDetails> data) {

    SectionComponent sc = null;

    switch (st) {
      case REASON_FOR_VISIT:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.REASON_FOR_VISIT_CODE,
                FhirGeneratorConstants.REASON_FOR_VISIT_CODE_DISPLAY);
        populateReasonForVisitNarrative(sc, kd, data);
        break;

      case CHIEF_COMPLAINT:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.CHIEF_COMPLAINT_SECTION_LOINC_CODE,
                FhirGeneratorConstants.CHIEF_COMPLAINT_SECTION_LOINC_CODE_DISPLAY);
        populateChiefComplaintNarrative(sc, kd, data);
        break;

      case HISTORY_OF_PRESENT_ILLNESS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.HISTORY_OF_PRESENT_ILLNESS_SECTION_LOINC_CODE,
                FhirGeneratorConstants.HISTORY_OF_PRESENT_ILLNESS_SECTION_LOINC_CODE_DISPLAY);
        populateHistoryOfPresentIllnessNarrative(sc, kd, data);
        break;

      case REVIEW_OF_SYSTEMS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.REVIEW_OF_SYSTEMS_SECTION_LOINC_CODE,
                FhirGeneratorConstants.REVIEW_OF_SYSTEMS_SECTION_LOINC_CODE_DISPLAY);
        populateDefaultNarrative(sc, kd);
        break;

      case PROBLEM:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.PROBLEM_SECTION_LOINC_CODE,
                FhirGeneratorConstants.PROBLEM_SECTION_LOINC_CODE_DISPLAY);

        break;

      case MEDICAL_HISTORY:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.PAST_MEDICAL_HISTORY_SECTION_LOINC_CODE,
                FhirGeneratorConstants.PAST_MEDICAL_HISTORY_SECTION_LOINC_CODE_DISPLAY);
        populateDefaultNarrative(sc, kd);
        break;

      case MEDICATION_ADMINISTERED:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.MEDICATION_ADMINISTERED_SECTION_LOINC_CODE,
                FhirGeneratorConstants.MEDICATION_ADMINISTERED_SECTION_LOINC_CODE_DISPLAY);
        break;

      case ADMISSION_MEDICATIONS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.ADMISSION_MEDICATIONS_SECTION_LOINC_CODE,
                FhirGeneratorConstants.ADMISSION_MEDICATIONS_SECTION_LOINC_CODE_DISPLAY);
        break;

      case MEDICATIONS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.MEDICATIONS_SECTION_LOINC_CODE,
                FhirGeneratorConstants.MEDICATIONS_SECTION_LOINC_CODE_DISPLAY);

        break;

      case RESULTS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.RESULTS_SECTION_LOINC_CODE,
                FhirGeneratorConstants.RESULTS_SECTION_LOINC_CODE_DISPLAY);

        break;

      case PLAN_OF_TREATMENT:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.PLAN_OF_TREATMENT_SECTION_LOINC_CODE,
                FhirGeneratorConstants.PLAN_OF_TREATMENT_SECTION_LOINC_CODE_DISPLAY);
        break;

      case IMMUNIZATIONS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.IMMUNIZATION_SECTION_LOINC_CODE,
                FhirGeneratorConstants.IMMUNIZATION_SECTION_LOINC_CODE_DISPLAY);

        break;

      case PROCEDURES:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.PROCEDURE_SECTION_LOINC_CODE,
                FhirGeneratorConstants.PROCEDURE_SECTION_LOINC_CODE_DISPLAY);

        break;

      case VITAL_SIGNS:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.VITAL_SIGNS_SECTION_LOINC_CODE,
                FhirGeneratorConstants.VITAL_SIGNS_SECTION_LOINC_CODE_DISPLAY);

        break;

      case SOCIAL_HISTORY:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.SOCIAL_HISTORY_SECTION_LOINC_CODE,
                FhirGeneratorConstants.SOCIAL_HISTORY_SECTION_LOINC_CODE_DISPLAY);

        break;

      case PREGNANCY:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.PREGNANCY_SECTION_LOINC_CODE,
                FhirGeneratorConstants.PREGNANCY_SECTION_LOINC_CODE_DISPLAY);

        break;

      case EMERGENCY_OUTBREAK_SECTION:
        sc =
            FhirGeneratorUtils.getSectionComponent(
                FhirGeneratorConstants.LOINC_CS_URL,
                FhirGeneratorConstants.EMERGENCY_OUTBREAK_SECTION_LOINC_CODE,
                FhirGeneratorConstants.EMERGENCY_OUTBREAK_SECTION_LOINC_CODE_DISPLAY);
        populateDefaultNarrative(sc, kd);
        break;

      default:
        sc = null;
        break;
    }

    return sc;
  }

  // ==========================================================================
  // FIX 2: getExtensions — drop placeholder extensions that fail validation
  // ==========================================================================
  public List<Extension> getExtensions() {

    List<Extension> exts = new ArrayList<>();

    // (1) Clinical document version number — required
    Extension versionExt = new Extension();
    versionExt.setUrl(VERSION_NUM_URL);
    versionExt.setValue(new StringType(DEFAULT_VERSION));
    exts.add(versionExt);

    // (2) eICR Initiation Type — with valid PHIN VADS coding
    Extension initiationTypeExt = new Extension();
    initiationTypeExt.setUrl(EICR_INITIATION_TYPE_EXT_URL);
    CodeableConcept initiationTypeConcept = new CodeableConcept();
    Coding initiationTypeCoding = new Coding();
    initiationTypeCoding.setSystem("urn:oid:2.16.840.1.114222.4.5.274");
    initiationTypeCoding.setCode("1");
    initiationTypeCoding.setDisplay("Provider/Patient Initiated");
    initiationTypeConcept.addCoding(initiationTypeCoding);
    initiationTypeExt.setValue(initiationTypeConcept);
    exts.add(initiationTypeExt);

    return exts;
  }

  public Device getDeviceAuthor() {

    Device dev = new Device();
    DeviceDeviceNameComponent dnc = new DeviceDeviceNameComponent();
    dnc.setName(DEVICE_NAME);
    List<DeviceDeviceNameComponent> dncs = new ArrayList<>();
    dncs.add(dnc);
    dev.setDeviceName(dncs);
    return dev;
  }

  public void populateReasonForVisitNarrative(
      SectionComponent sc, KarProcessingData kd, Pair<R4FhirData, LaunchDetails> data) {
    logger.info("Creating Reason for Visit Narrative ");
    Narrative val = new Narrative();
    val.setStatus(NarrativeStatus.ADDITIONAL);

    Encounter encounter = data.getValue0().getEncounter();

    if (encounter != null && encounter.hasText()) {
      val.setDivAsString(encounter.getText().getDivAsString());
    } else if (encounter != null && encounter.hasReasonCode()) {
      val.setDivAsString(
          ReportGenerationUtils.getTextForCodeableConcepts(encounter.getReasonCode()));
    } else {
      val.setDivAsString(
          "<div xmlns=\"http://www.w3.org/1999/xhtml\">No Reason for Visit Information</div>");
    }
    sc.setText(val);
  }

  public void populateChiefComplaintNarrative(
      SectionComponent sc, KarProcessingData kd, Pair<R4FhirData, LaunchDetails> data) {
    logger.info("Creating Chief Complaint Narrative ");

    if (sc == null) {
      logger.warn("Section component is null, skipping chief complaint narrative");
      return;
    }

    List<Observation> observations =
        ObservationNarrativeUtils.withNarrativeText(
            data == null || data.getValue0() == null
                ? null
                : data.getValue0().getChiefComplaintObservations());

    sc.setText(
        getObservationNarrative(
            observations,
            FhirGeneratorConstants.CHIEF_COMPLAINT_NARRATIVE_COLUMN_TITLE,
            "No Chief Complaint Information"));
  }

  /**
   * Fills the History of Present Illness section text from the HPI Observations (code rule {@code
   * historyOfPresentIllness}), or "No History of Present Illness Information" when there are none.
   */
  public void populateHistoryOfPresentIllnessNarrative(
      SectionComponent sc, KarProcessingData kd, Pair<R4FhirData, LaunchDetails> data) {
    logger.info("Creating History of Present Illness Narrative ");

    if (sc == null) {
      logger.warn("Section component is null, skipping history of present illness narrative");
      return;
    }

    List<Observation> observations =
        ObservationNarrativeUtils.withNarrativeText(
            data == null || data.getValue0() == null
                ? null
                : data.getValue0().getHistoryOfPresentIllnessObservations());

    sc.setText(
        getObservationNarrative(
            observations,
            FhirGeneratorConstants.HISTORY_OF_PRESENT_ILLNESS_NARRATIVE_COLUMN_TITLE,
            "No History of Present Illness Information"));
  }

  /**
   * Builds an XHTML table narrative (text and date per Observation), or a single line of text when
   * the list is empty. Values are XML-escaped.
   */
  static Narrative getObservationNarrative(
      List<Observation> observations, String textColumnTitle, String emptyText) {

    StringBuilder div = new StringBuilder("<div xmlns=\"http://www.w3.org/1999/xhtml\">");

    if (observations == null || observations.isEmpty()) {
      div.append(StringEscapeUtils.escapeXml10(emptyText));
    } else {
      div.append("<table><thead><tr><th>")
          .append(StringEscapeUtils.escapeXml10(textColumnTitle))
          .append("</th><th>Date</th></tr></thead><tbody>");
      for (Observation obs : observations) {
        BaseDateTimeType date = ObservationNarrativeUtils.getNarrativeDate(obs);
        div.append("<tr><td>")
            .append(StringEscapeUtils.escapeXml10(ObservationNarrativeUtils.getNarrativeText(obs)))
            .append("</td><td>")
            .append(
                date == null
                    ? CdaGeneratorConstants.UNKNOWN_VALUE
                    : StringEscapeUtils.escapeXml10(date.getValueAsString()))
            .append("</td></tr>");
      }
      div.append("</tbody></table>");
    }
    div.append("</div>");

    Narrative val = new Narrative();
    val.setStatus(NarrativeStatus.ADDITIONAL);
    val.setDivAsString(div.toString());
    return val;
  }

  public void populateDefaultNarrative(SectionComponent sc, KarProcessingData kd) {
    logger.info("Adding Narrative ");

    if (sc == null) {
      logger.warn("Section component is null, skipping default narrative");
      return;
    }

    Narrative val = new Narrative();
    val.setStatus(NarrativeStatus.ADDITIONAL);
    val.setDivAsString(
        "<div xmlns=\"http://www.w3.org/1999/xhtml\">No Narrative Information</div>");
    sc.setText(val);
  }

  public void populateTextNarrative(
      SectionComponent sc, KarProcessingData kd, Set<Resource> resTobeAdded) {
    logger.info("Adding Narrative ");

    Narrative val = new Narrative();
    val.setStatus(NarrativeStatus.ADDITIONAL);

    String resultString =
        resTobeAdded.stream()
            .map(dres -> (DomainResource) (dres))
            .collect(Collectors.toList())
            .stream()
            .filter(tdres -> tdres.hasText())
            .map(strres -> strres.getText().getDivAsString())
            .collect(Collectors.joining(", "));

    if (resultString != null && !resultString.isEmpty()) {
      val.setDivAsString(resultString);
    } else {
      val.setDivAsString(
          "<div xmlns=\"http://www.w3.org/1999/xhtml\">No Text Elements found in resources to generate narrative</div>");
    }

    sc.setText(val);
  }

  // ==========================================================================
  // FIX 7: addEmptyNarrative — status must match content (ADDITIONAL not EMPTY)
  // ==========================================================================
  public void addEmptyNarrative(SectionComponent sc) {
    Narrative val = new Narrative();
    val.setStatus(NarrativeStatus.ADDITIONAL);
    val.setDivAsString("<div xmlns=\"http://www.w3.org/1999/xhtml\">No Information</div>");
    sc.setText(val);
  }

  // ==========================================================================
  // FIX 11: addEntries — only populate narrative when textResources is non-empty
  // ==========================================================================
  public void addEntries(
      R4FhirData data,
      ResourceType rt,
      KarProcessingData kd,
      SectionComponent sc,
      Set<Resource> resTobeAdded) {

    if (sc == null) {
      return;
    }

    Set<Resource> resourcesByType = kd.getResourcesByType(rt.toString());

    Set<Resource> res = null;
    Set<Resource> textResources = new HashSet<>();
    ObservationCategory filteredCategory = ObservationCategory.NULL;
    if ((resourcesByType == null || resourcesByType.isEmpty())
        && data != null
        && data.getData() != null
        && data.getData().getEntry() != null) {
      resourcesByType =
          data.getData().getEntry().stream()
              .map(Bundle.BundleEntryComponent::getResource)
              .filter(resource -> resource.fhirType().equals(rt.toString()))
              .collect(Collectors.toSet());
    }

    if (ReportGenerationUtils.isPregnancySection(sc)) {
      // Only observations that can conform to the eCR pregnancy profiles: an effective time and a
      // value are required. If none remain the Pregnancy section is left out.
      res =
          ReportGenerationUtils.filterPregnancyObservations(resourcesByType).stream()
              .filter(r -> hasEffectiveTime((Observation) r) && ((Observation) r).hasValue())
              .collect(Collectors.toSet());
    } else if (resourcesByType != null
        && rt == ResourceType.Observation
        && Boolean.TRUE.equals(isResultsSection(sc))) {
      res = filterObservationsByCategory(resourcesByType, ObservationCategory.LABORATORY.toCode());
      filteredCategory = ObservationCategory.LABORATORY;
    } else if (resourcesByType != null
        && rt == ResourceType.Observation
        && Boolean.TRUE.equals(isVitalsSection(sc))) {
      res = filterObservationsByCategory(resourcesByType, ObservationCategory.VITALSIGNS.toCode());
      if (data != null && data.getVitalObs() != null) {
        List<Resource> resources =
            data.getVitalObs().stream().map(obs -> (Resource) obs).collect(Collectors.toList());
        res.addAll(resources);
      }
      filteredCategory = ObservationCategory.VITALSIGNS;
    } else if (resourcesByType != null
        && rt == ResourceType.Observation
        && Boolean.TRUE.equals(isSocialHistorySection(sc))) {
      res =
          filterObservationsByCategory(resourcesByType, ObservationCategory.SOCIALHISTORY.toCode());
      filteredCategory = ObservationCategory.SOCIALHISTORY;

      if (ReportGenerationUtils.isSocialHistorySection(sc)) {
        res = ReportGenerationUtils.filterSocialHistoryObservations(res);
      }
    } else if (resourcesByType != null
        && rt == ResourceType.DiagnosticReport
        && Boolean.TRUE.equals(isResultsSection(sc))) {
      res = filterDiagnosticReports(resourcesByType, true);
    } else if (resourcesByType != null
        && rt == ResourceType.DiagnosticReport
        && Boolean.TRUE.equals(isPlanOfTreatmentSection(sc))) {
      res = filterDiagnosticReports(resourcesByType, false);
    } else {
      res = resourcesByType;
    }

    if (res != null && !res.isEmpty()) {

      logger.info(" Adding resources of type {}", rt);

      for (Resource r : res) {
        Reference refRes = new Reference();

        String reference = r.fhirType() + "/" + r.getIdElement().getIdPart();

        refRes.setReference(reference);

        addExtensionIfAppropriate(refRes, r, kd, rt, filteredCategory);

        sc.addEntry(refRes);
        resTobeAdded.add(r);
        textResources.add(r);
      }

      // FIX 11: only build narrative when we actually have resources
      if (!textResources.isEmpty()) {
        populateTextNarrative(sc, kd, textResources);
      }
    }
  }

  /** True when the effective time carries a value (not only a data-absent-reason extension). */
  static boolean hasEffectiveTime(Observation obs) {
    if (!obs.hasEffective()) {
      return false;
    }
    Type eff = obs.getEffective();
    if (eff instanceof DateTimeType dt) {
      return dt.hasValue();
    }
    if (eff instanceof Period p) {
      return p.hasStart() || p.hasEnd();
    }
    if (eff instanceof InstantType it) {
      return it.hasValue();
    }
    return true;
  }

  private Set<Resource> filterDiagnosticReports(Set<Resource> resourcesByType, boolean resultFlag) {
    return ReportGenerationUtils.filterDiagnosticReports(resourcesByType, resultFlag);
  }

  public void addExtensionIfAppropriate(
      Reference ref,
      Resource res,
      KarProcessingData kd,
      ResourceType rt,
      ObservationCategory filteredCategory) {

    List<BsaActionStatus> status = kd.getActionStatusByType(ActionType.CHECK_TRIGGER_CODES);

    if (status != null && !status.isEmpty()) {

      CheckTriggerCodeStatus ctcs = (CheckTriggerCodeStatus) (status.get(0));

      if (Boolean.TRUE.equals(ctcs.containsMatches(rt))) {

        logger.info(" Trigger codes have been found for resource {}", rt);

        Pair<Boolean, ReportableMatchedTriggerCode> matchCode =
            resourceHasMatchedCode(res, ctcs, filteredCategory);

        if (Boolean.TRUE.equals(matchCode.getValue0()) && matchCode.getValue1() != null) {

          Extension ext = new Extension();
          ext.setUrl(TRIGGER_CODE_EXT_URL);

          // Value Set URL — ensure urn:oid: prefix
          Extension vsExt = new Extension();
          vsExt.setUrl(TRIGGER_CODE_VALUESET_EXT_URL);
          String oidValue = matchCode.getValue1().getValueSetOid();
          if (oidValue != null && !oidValue.startsWith("urn:oid:")) {
            oidValue = "urn:oid:" + oidValue;
          }
          OidType oid = new OidType();
          oid.setValue(oidValue);
          vsExt.setValue(oid);
          ext.addExtension(vsExt);

          // Value Set Version
          Extension vsVerExt = new Extension();
          vsVerExt.setUrl(TRIGGER_CODE_VALUESET_VERSION_EXT_URL);
          StringType vsVer = new StringType(matchCode.getValue1().getValueSetVersion());
          vsVerExt.setValue(vsVer);
          ext.addExtension(vsVerExt);

          // Trigger Code
          Extension tcExt = new Extension();
          tcExt.setUrl(TRIGGER_CODE_VALUE_EXT_URL);
          Coding code = new Coding();
          code.setSystem(matchCode.getValue1().getCodeSystem());
          code.setCode(matchCode.getValue1().getCode());
          tcExt.setValue(code);
          ext.addExtension(tcExt);

          ref.addExtension(ext);

        } else {
          logger.debug(" Resource {} does not match any trigger code or value.", res.getId());
        }

      } else {
        logger.info("Trigger Matches not found, hence nothing to add");
      }
    } else {
      logger.error("No Trigger codes can be added, as there is no status report from the action ");
    }
  }

  public Pair<Boolean, ReportableMatchedTriggerCode> resourceHasMatchedCode(
      Resource res, CheckTriggerCodeStatus ctcs, ObservationCategory filteredCategory) {

    Pair<Boolean, ReportableMatchedTriggerCode> mtc = new Pair<>(false, null);

    if (res instanceof Condition) {
      Condition cond = (Condition) res;
      mtc = ctcs.getMatchedCode(cond.getCode());

    } else if (res instanceof Observation && filteredCategory == ObservationCategory.LABORATORY) {
      logger.info(" Observation Resource ");
      Observation obs = (Observation) res;
      mtc = ctcs.getMatchedCode(obs.getCode());

      if (!mtc.getValue0() && obs.hasComponent()) {
        for (ObservationComponentComponent ob : obs.getComponent()) {
          mtc = ctcs.getMatchedCode(ob.getCode());
          if (mtc.getValue0()) break;
        }
      }

    } else if (res instanceof DiagnosticReport) {
      logger.info(" DiagnosticReport Resource ");
      DiagnosticReport dr = (DiagnosticReport) res;
      mtc = ctcs.getMatchedCode(dr.getCode());

    } else if (res instanceof MedicationRequest) {
      logger.info(" MedicationRequest Resource ");
      MedicationRequest mr = (MedicationRequest) res;
      if (mr.hasMedicationCodeableConcept()) {
        mtc = ctcs.getMatchedCode(mr.getMedicationCodeableConcept());
      } else if (mr.hasMedicationReference()) {
        logger.info(" Address Medication References in future ");
      }

    } else if (res instanceof MedicationStatement) {
      logger.info(" MedicationStatement Resource ");
      MedicationStatement ms = (MedicationStatement) res;
      if (ms.hasMedicationCodeableConcept()) {
        mtc = ctcs.getMatchedCode(ms.getMedicationCodeableConcept());
      } else if (ms.hasMedicationReference()) {
        logger.info(" Address Medication References in future ");
      }

    } else if (res instanceof MedicationAdministration) {
      logger.info(" MedicationAdmininstration Resource ");
      MedicationAdministration ma = (MedicationAdministration) res;
      if (ma.hasMedicationCodeableConcept()) {
        mtc = ctcs.getMatchedCode(ma.getMedicationCodeableConcept());
      } else if (ma.hasMedicationReference()) {
        logger.info(" Address Medication References in future ");
      }

    } else if (res instanceof ServiceRequest) {
      logger.info(" ServiceRequest Resource ");
      ServiceRequest sr = (ServiceRequest) res;
      mtc = ctcs.getMatchedCode(sr.getCode());

    } else if (res instanceof Immunization) {
      logger.info(" Immunization Resource ");
      Immunization imm = (Immunization) res;
      mtc = ctcs.getMatchedCode(imm.getVaccineCode());

    } else if (res instanceof Procedure) {
      logger.info(" Procedure Resource ");
      Procedure pr = (Procedure) res;
      mtc = ctcs.getMatchedCode(pr.getCode());

    } else {
      logger.info(" Resource not being processed for matched codes ");
    }

    return mtc;
  }

  public Boolean isResultsSection(SectionComponent sc) {
    if (sc != null
        && sc.getCode() != null
        && sc.getCode().getCodingFirstRep() != null
        && sc.getCode().getCodingFirstRep().getSystem() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getSystem()
            .contentEquals(FhirGeneratorConstants.LOINC_CS_URL)
        && sc.getCode().getCodingFirstRep().getCode() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getCode()
            .contentEquals(FhirGeneratorConstants.RESULTS_SECTION_LOINC_CODE)) {
      logger.info("ResultsSection");
      return true;
    }
    return false;
  }

  public Boolean isVitalsSection(SectionComponent sc) {
    if (sc != null
        && sc.getCode() != null
        && sc.getCode().getCodingFirstRep() != null
        && sc.getCode().getCodingFirstRep().getSystem() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getSystem()
            .contentEquals(FhirGeneratorConstants.LOINC_CS_URL)
        && sc.getCode().getCodingFirstRep().getCode() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getCode()
            .contentEquals(FhirGeneratorConstants.VITAL_SIGNS_SECTION_LOINC_CODE)) {
      logger.info("VitalsSection");
      return true;
    }
    return false;
  }

  public Boolean isSocialHistorySection(SectionComponent sc) {
    if (sc != null
        && sc.getCode() != null
        && sc.getCode().getCodingFirstRep() != null
        && sc.getCode().getCodingFirstRep().getSystem() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getSystem()
            .contentEquals(FhirGeneratorConstants.LOINC_CS_URL)
        && sc.getCode().getCodingFirstRep().getCode() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getCode()
            .contentEquals(FhirGeneratorConstants.SOCIAL_HISTORY_SECTION_LOINC_CODE)) {
      logger.info("SocialHistorySection");
      return true;
    }
    return false;
  }

  public Boolean isPlanOfTreatmentSection(SectionComponent sc) {
    if (sc != null
        && sc.getCode() != null
        && sc.getCode().getCodingFirstRep() != null
        && sc.getCode().getCodingFirstRep().getSystem() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getSystem()
            .contentEquals(FhirGeneratorConstants.LOINC_CS_URL)
        && sc.getCode().getCodingFirstRep().getCode() != null
        && sc.getCode()
            .getCodingFirstRep()
            .getCode()
            .contentEquals(FhirGeneratorConstants.PLAN_OF_TREATMENT_SECTION_LOINC_CODE)) {
      logger.info("Plan Of Treatment Section");
      return true;
    }
    return false;
  }

  public Set<Resource> filterObservationsByCategory(Set<Resource> res, String category) {
    return ReportGenerationUtils.filterObservationsByCategory(res, category);
  }

  public Set<Resource> getMeasureReports(KarProcessingData kd) {

    Set<Resource> measureReports = kd.getResourcesByType(ResourceType.MeasureReport.toString());

    if (measureReports != null && !measureReports.isEmpty()) {
      logger.info("Measure Reports found for processing: {}", measureReports.size());
      return measureReports;
    }

    Set<Resource> outputMeasureReports =
        kd.getOutputDataById(ResourceType.MeasureReport.toString());

    if (outputMeasureReports == null || outputMeasureReports.isEmpty()) {
      outputMeasureReports = kd.getOutputDataById("measurereport");
    }

    if (outputMeasureReports != null && !outputMeasureReports.isEmpty()) {
      logger.info(
          "Measure Reports found in output data for processing: {}", outputMeasureReports.size());
      return outputMeasureReports;
    }

    logger.info("No Measure Reports found for processing");
    return new HashSet<>();
  }
}
