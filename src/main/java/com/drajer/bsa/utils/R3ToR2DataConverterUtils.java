package com.drajer.bsa.utils;

import com.drajer.bsa.kar.action.BsaActionStatus;
import com.drajer.bsa.kar.action.CheckTriggerCodeStatus;
import com.drajer.bsa.kar.model.BsaAction;
import com.drajer.bsa.model.BsaTypes.ActionType;
import com.drajer.bsa.model.BsaTypes.BsaActionStatusType;
import com.drajer.bsa.model.KarProcessingData;
import com.drajer.bsa.utils.coderules.CodeRule;
import com.drajer.bsa.utils.coderules.CodeRuleRegistry;
import com.drajer.eca.model.EcaUtils;
import com.drajer.eca.model.EventTypes.JobStatus;
import com.drajer.eca.model.MatchTriggerStatus;
import com.drajer.eca.model.PatientExecutionState;
import com.drajer.sof.model.LaunchDetails;
import com.drajer.sof.model.R4FhirData;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.hl7.fhir.r4.model.*;
import org.hl7.fhir.r4.model.Bundle.BundleEntryComponent;
import org.hl7.fhir.r4.model.Encounter.EncounterLocationComponent;
import org.hl7.fhir.r4.model.codesystems.ObservationCategory;
import org.javatuples.Pair;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The class is used to convert from Release3.0 data structures to Release2.0 data structures so
 * that common code such as CDA generation, validation and routing can be reused from Release2.0.
 *
 * @author nbashyam
 */
public class R3ToR2DataConverterUtils {

  private static final Logger logger = LoggerFactory.getLogger(R3ToR2DataConverterUtils.class);

  private R3ToR2DataConverterUtils() {
    super();
  }

  /**
   * The method creates the Release2.0 R4FhirData and LaunchDetails data structures from
   * KarProcessingData.
   *
   * @param kd
   * @return
   */
  public static Pair<R4FhirData, LaunchDetails> convertKarProcessingDataForCdaGeneration(
      KarProcessingData kd, BsaAction act) {

    R4FhirData r4FhirData = new R4FhirData();
    LaunchDetails details = new LaunchDetails();
    Map<String, List<String>> uniqueResourceIdsByType = new HashMap<>();
    Bundle data = new Bundle();

    if (kd != null) {

      logger.debug(" KarProcessingData is not null, to be converted ");
      setPatientStateInLaunchDetails(kd, details);
      logger.info(" Patient State created from KarProcessingData is : {}", details.getStatus());

      details.setEhrServerURL(kd.getNotificationContext().getFhirServerBaseUrl());
      details.setAssigningAuthorityId(kd.getHealthcareSetting().getAssigningAuthorityId());
      details.setLaunchPatientId(kd.getNotificationContext().getPatientId());
      details.setEncounterId(kd.getNotificationContext().getNotificationResourceId());
      details.setProviderUUID(kd.getHealthcareSetting().getDefaultProviderId());
      details.setSetId(details.getLaunchPatientId() + "|" + details.getEncounterId());

      if (kd.getKar() != null) {
        details.setRctcOid(kd.getKar().getRctcOid());
        details.setRctcVersion(kd.getKar().getRctcVersion());
      }

      if (kd.getPhm() != null) {
        details.setVersionNumber(kd.getPhm().getSubmittedVersionNumber() + 1);
      } else {
        details.setVersionNumber(1);
      }

      List<DataRequirement> reqs = act.getInputData();

      for (DataRequirement dr : reqs) {

        Set<Resource> resources = kd.getDataForId(dr.getId(), act.getRelatedDataId(dr.getId()));

        if (resources != null) {

          addResourcesToR4FhirData(
              dr.getId(),
              data,
              r4FhirData,
              details,
              resources,
              dr.getType(),
              uniqueResourceIdsByType);
        }
      }

      addAdministrativeResources(null, data, r4FhirData, details, kd, act, uniqueResourceIdsByType);
      addSecondaryResources(null, data, r4FhirData, details, kd, act, uniqueResourceIdsByType);
      setLocationAndServiceProviderOrganization(kd, r4FhirData);

    } else {

      logger.error(" Cannot convert from R3 to R2 as the KarProcessingData is null ");
    }

    r4FhirData.setData(data);
    return new Pair<>(r4FhirData, details);
  }

  public static void addSecondaryResources(
      String dataId,
      Bundle data,
      R4FhirData r4FhirData,
      LaunchDetails details,
      KarProcessingData kd,
      BsaAction act,
      Map<String, List<String>> r4DataResourceIds) {
    logger.info("BsaAction in addSecondaryResources:{}", act);

    Set<Resource> medications = kd.getResourcesByType(ResourceType.Medication.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        medications,
        ResourceType.Medication.toString(),
        r4DataResourceIds);

    Set<Resource> observations = kd.getResourcesByType(ResourceType.Observation.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        observations,
        ResourceType.Observation.toString(),
        r4DataResourceIds);

    Set<Resource> specimens = kd.getResourcesByType(ResourceType.Specimen.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        specimens,
        ResourceType.Specimen.toString(),
        r4DataResourceIds);

    Set<Resource> medicationRequests =
        kd.getResourcesByType(ResourceType.MedicationRequest.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        medicationRequests,
        ResourceType.MedicationRequest.toString(),
        r4DataResourceIds);

    // PractitionerRoles of ServiceRequest requesters (authorizing provider, #1079).
    Set<Resource> practitionerRoles =
        kd.getResourcesByType(ResourceType.PractitionerRole.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        practitionerRoles,
        ResourceType.PractitionerRole.toString(),
        r4DataResourceIds);

    // ServiceRequests reached through lab results (basedOn) are only needed to look up the
    // authorizing provider. They go into the data bundle, not the ServiceRequest list, so they do
    // not appear in the Plan of Treatment section.
    addToBundleIfAbsent(data, kd.getResourcesByType(ResourceType.ServiceRequest.toString()));
  }

  /** Adds resources to the bundle unless a resource of the same type and id is already there. */
  private static void addToBundleIfAbsent(Bundle data, Set<Resource> resources) {

    if (resources == null || resources.isEmpty()) {
      return;
    }

    for (Resource r : resources) {
      String id = r.getIdElement().getIdPart();
      boolean present =
          data.getEntry().stream()
              .map(BundleEntryComponent::getResource)
              .anyMatch(
                  e ->
                      e != null
                          && e.getResourceType() == r.getResourceType()
                          && id != null
                          && id.equals(e.getIdElement().getIdPart()));
      if (!present) {
        data.addEntry(new BundleEntryComponent().setResource(r));
      }
    }
  }

  public static void addAdministrativeResources(
      String dataId,
      Bundle data,
      R4FhirData r4FhirData,
      LaunchDetails details,
      KarProcessingData kd,
      BsaAction act,
      Map<String, List<String>> uniqueResourceIdsByType) {
    logger.info("BsaAction in addAdministrativeResources:{}", act);

    Set<Resource> practitioners = kd.getResourcesByType(ResourceType.Practitioner.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        practitioners,
        ResourceType.Practitioner.toString(),
        uniqueResourceIdsByType);

    Set<Resource> locations = kd.getResourcesByType(ResourceType.Location.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        locations,
        ResourceType.Location.toString(),
        uniqueResourceIdsByType);

    Set<Resource> orgs = kd.getResourcesByType(ResourceType.Organization.toString());
    addResourcesToR4FhirData(
        dataId,
        data,
        r4FhirData,
        details,
        orgs,
        ResourceType.Organization.toString(),
        uniqueResourceIdsByType);
  }

  public static void addResourcesToR4FhirData(
      String dataId,
      Bundle data,
      R4FhirData r4FhirData,
      LaunchDetails details,
      Set<Resource> resources,
      String type,
      Map<String, List<String>> uniqueResourceIdsByType) {
    logger.info("Data id in addResourcesToR4FhirData:{}", dataId);

    removeDuplicatesAndUpdateData(resources, type, uniqueResourceIdsByType);

    if (resources != null && !resources.isEmpty()) {
      if (type.contentEquals(ResourceType.Patient.toString())) {

        logger.info(" Setting up the patient for R4FhirData ");
        Resource patient = resources.iterator().next();
        r4FhirData.setPatient((Patient) patient);
        details.setLaunchPatientId(patient.getIdElement().getIdPart());
        data.addEntry(new BundleEntryComponent().setResource(patient));
      } else if (type.contentEquals(ResourceType.Encounter.toString())) {

        logger.info(" Setting up the encounter for R4FhirData ");
        Resource encounter = resources.iterator().next();
        r4FhirData.setEncounter((Encounter) encounter);
        details.setEncounterId(encounter.getIdElement().getIdPart());
        data.addEntry(new BundleEntryComponent().setResource(encounter));
      } else if (type.contentEquals(ResourceType.Location.toString())) {

        logger.info(" Setting up the location for R4FhirData ");
        Resource location = resources.iterator().next();
        r4FhirData.setLocation((Location) location);
        data.addEntry(new BundleEntryComponent().setResource(location));

        ArrayList<Location> locList = new ArrayList<>();
        for (Resource r : resources) {
          locList.add((Location) r);
          data.addEntry(new BundleEntryComponent().setResource((Location) r));
        }
        r4FhirData.addLocations(locList);

      } else if (type.contentEquals(ResourceType.Organization.toString())) {

        logger.info(" Setting up the organization for R4FhirData ");
        Resource organization = resources.iterator().next();
        r4FhirData.setOrganization((Organization) organization);

        ArrayList<Organization> orgList = new ArrayList<>();
        for (Resource r : resources) {
          orgList.add((Organization) r);
          data.addEntry(new BundleEntryComponent().setResource((Organization) r));
        }
        r4FhirData.addOrganization(orgList);

      } else if (type.contentEquals(ResourceType.PractitionerRole.toString())) {

        logger.info(" Setting up the PractitionerRole for R4FhirData ");

        ArrayList<PractitionerRole> roles = new ArrayList<>();
        for (Resource r : resources) {
          roles.add((PractitionerRole) r);
          data.addEntry(new BundleEntryComponent().setResource(r));
        }
        r4FhirData.addPractitionerRoles(roles);

      } else if (type.contentEquals(ResourceType.Practitioner.toString())) {

        logger.info(" Setting up the Practitioner for R4FhirData ");

        ArrayList<Practitioner> practitioners = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            practitioners.add((Practitioner) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addPractitionersList(practitioners);
        }
      } else if (type.contentEquals(ResourceType.Condition.toString())) {

        logger.info(" Setting up the Conditions for R4FhirData ");
        ArrayList<Condition> conditionList = new ArrayList<>();
        ArrayList<Condition> encDiagList = new ArrayList<>();
        if (!resources.isEmpty()) {

          List<Condition> pregnancyConditions = new ArrayList<>();
          for (Resource r : resources) {

            Condition c = (Condition) r;
            conditionList.add(c);

            if (c.getCategoryFirstRep() != null
                && c.getCategoryFirstRep().getCodingFirstRep() != null
                && c.getCategoryFirstRep().getCodingFirstRep().getCode() != null
                && c.getCategoryFirstRep()
                    .getCodingFirstRep()
                    .getCode()
                    .contentEquals("encounter-diagnosis")) {
              logger.info(" Adding Encounter Diagnosis ");
              encDiagList.add(c);
            }

            data.addEntry(new BundleEntryComponent().setResource(r));

            if (c.hasCode() && isPregnancyCondition(c.getCode())) {
              logger.info(" Adding Pregnancy Condition ");
              pregnancyConditions.add(c);
            }
          }
          r4FhirData.addPregnancyConditions(pregnancyConditions);
          r4FhirData.addConditions(conditionList);
          r4FhirData.addEncounterDiagnosisConditions(encDiagList);
        }
      } else if (type.contentEquals(ResourceType.Immunization.toString())) {

        logger.info(" Setting up the Immunization for R4FhirData ");
        ArrayList<Immunization> immList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            immList.add((Immunization) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addImmunizations(immList);
        }
      } else if (type.contentEquals(ResourceType.Procedure.toString())) {

        logger.info(" Setting up the Procedure for R4FhirData ");
        ArrayList<Procedure> procList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            procList.add((Procedure) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.setProcedureList(procList);
        }
      } else if (type.contentEquals(ResourceType.MedicationRequest.toString())) {

        logger.info(" Setting up the MedicationRequest for R4FhirData ");
        ArrayList<MedicationRequest> medReqList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            medReqList.add((MedicationRequest) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addMedicationRequests(medReqList);
        }
      } else if (type.contentEquals(ResourceType.MedicationAdministration.toString())) {

        logger.info(" Setting up the MedicationAdministration for R4FhirData ");
        ArrayList<MedicationAdministration> medAdmList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            medAdmList.add((MedicationAdministration) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addMedicationAdministrations(medAdmList);
        }
      } else if (type.contentEquals(ResourceType.MedicationStatement.toString())) {

        logger.info(" Setting up the MedicationStatement for R4FhirData ");
        ArrayList<MedicationStatement> medStatementList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            medStatementList.add((MedicationStatement) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addMedicationStatements(medStatementList);
        }
      } else if (type.contentEquals(ResourceType.Medication.toString())) {

        logger.info(" Setting up the Medication for R4FhirData ");
        ArrayList<Medication> medList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            medList.add((Medication) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addMedicationList(medList);
        }
      } else if (type.contentEquals(ResourceType.ServiceRequest.toString())) {

        logger.info(" Setting up the ServiceRequest for R4FhirData ");
        ArrayList<ServiceRequest> servReqList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            servReqList.add((ServiceRequest) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addServiceRequests(servReqList);
        }
      } else if (type.contentEquals(ResourceType.Observation.toString())) {

        logger.info(" Setting up the LabResults for R4FhirData ");
        Set<Resource> labObs =
            ReportGenerationUtils.filterObservationsByCategory(
                resources, ObservationCategory.LABORATORY.toCode());
        ArrayList<Observation> labObsList = new ArrayList<>();
        if (labObs != null && !labObs.isEmpty()) {

          for (Resource r : labObs) {
            labObsList.add((Observation) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addLabResults(labObsList);
        }

        logger.info(" Setting up the Vital Signs for R4FhirData ");
        Set<Resource> vitalObs =
            ReportGenerationUtils.filterObservationsByCategory(
                resources, ObservationCategory.VITALSIGNS.toCode());
        ArrayList<Observation> vitalObsList = new ArrayList<>();
        if (vitalObs != null && !vitalObs.isEmpty()) {

          for (Resource r : vitalObs) {
            vitalObsList.add((Observation) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.setVitalObs(vitalObsList);
        }

        logger.info(" Setting up the SocialHistory for R4FhirData ");
        Set<Resource> socObs = ReportGenerationUtils.filterSocialHistoryObservations(resources);

        ArrayList<Observation> socObsList = new ArrayList<>();

        if (socObs != null && !socObs.isEmpty()) {

          List<Observation> occObs = new ArrayList<>();
          List<Observation> travelObs = new ArrayList<>();
          List<Observation> pregnancyObs = new ArrayList<>();
          List<Observation> pregnancyStatusObs = new ArrayList<>();
          List<Observation> lmpObs = new ArrayList<>();
          List<Observation> postPartumObs = new ArrayList<>();
          List<Observation> pregnancyOutcomeObs = new ArrayList<>();
          List<Observation> homelessObs = new ArrayList<>();
          List<Observation> disabilityObs = new ArrayList<>();
          List<Observation> vaccineCredObs = new ArrayList<>();
          List<Observation> residencyObs = new ArrayList<>();
          List<Observation> nationalityObs = new ArrayList<>();
          List<Observation> pregnancyIntentionObs = new ArrayList<>();
          List<Observation> chiefComplaintObs = new ArrayList<>();
          List<Observation> historyOfPresentIllnessObs = new ArrayList<>();

          for (Resource r : socObs) {
            Observation sochisObs = (Observation) r;
            socObsList.add(sochisObs);
            data.addEntry(new BundleEntryComponent().setResource(r));

            if (sochisObs.hasCode() && isOccupationObservation(sochisObs.getCode())) {

              logger.info(" Found Occupation History Observation ");
              occObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isTravelObservation(sochisObs.getCode())) {

              logger.info(" Found Travel History Observation ");
              travelObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isPregnancyObservation(sochisObs.getCode())) {

              logger.info(" Found Pregnancy Observation ");
              pregnancyObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isPregnancyStatusObservation(sochisObs.getCode())) {

              logger.info(" Found Pregnancy Status Observation ");
              pregnancyStatusObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isLastMenstrualPeriodObservation(sochisObs.getCode())) {

              logger.info(" Found LMP Observation ");
              lmpObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isPostPartumStatusObservation(sochisObs.getCode())) {

              logger.info(" Found Post Partum Status Observation ");
              postPartumObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isPregnancyOutcomeObservation(sochisObs.getCode())) {

              logger.info(" Found Pregnancy Outcome Observation ");
              pregnancyOutcomeObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isHomelessObservation(sochisObs.getCode())) {

              logger.info(" Found Homeless Observation ");
              homelessObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isDisabilityObservation(sochisObs.getCode())) {

              logger.info(" Found Disability Observation ");
              disabilityObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isVaccineCredObservation(sochisObs.getCode())) {

              logger.info(" Found Vaccine Credential Observation ");
              vaccineCredObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isResidencyObservation(sochisObs.getCode())) {

              logger.info(" Found Residency Info Observation ");
              residencyObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isNationalityObservation(sochisObs.getCode())) {

              logger.info(" Found Nationality Observation ");
              nationalityObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isPregnancyIntentionObservation(sochisObs.getCode())) {
              logger.info(" Found Pregnancy Intention Observation ");
              pregnancyIntentionObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isChiefComplaintObservation(sochisObs.getCode())) {
              logger.info(" Found Chief Complaint Observation ");
              chiefComplaintObs.add(sochisObs);
            }

            if (sochisObs.hasCode() && isHistoryOfPresentIllnessObservation(sochisObs.getCode())) {
              logger.info(" Found History of Present Illness Observation ");
              historyOfPresentIllnessObs.add(sochisObs);
            }
          }

          r4FhirData.addOccupationObs(occObs);
          r4FhirData.addTravelObs(travelObs);
          r4FhirData.addPregnancyObs(pregnancyObs);
          r4FhirData.addPregnancyStatusObs(pregnancyStatusObs);
          r4FhirData.addLmpObs(lmpObs);
          r4FhirData.addPostPartumObs(postPartumObs);
          r4FhirData.addPregnancyOutcomeObs(pregnancyOutcomeObs);
          r4FhirData.addHomelessObs(homelessObs);
          r4FhirData.addDisabilityObs(disabilityObs);
          r4FhirData.addVaccineCredObs(vaccineCredObs);
          r4FhirData.addResidencyObs(residencyObs);
          r4FhirData.addNationalityObs(nationalityObs);
          r4FhirData.addPregnancyIntentionObs(pregnancyIntentionObs);
          r4FhirData.addChiefComplaintObs(chiefComplaintObs);
          r4FhirData.addHistoryOfPresentIllnessObs(historyOfPresentIllnessObs);
        }

      } else if (type.contentEquals(ResourceType.Specimen.toString())) {

        logger.info(" Setting up the Specimen  for R4FhirData ");
        ArrayList<Specimen> specimenList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            specimenList.add((Specimen) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.setSpecimenList(specimenList);
        }
      } else if (type.contentEquals(ResourceType.DiagnosticReport.toString())) {

        logger.info(" Setting up the Diagnostic Report for R4FhirData ");
        ArrayList<DiagnosticReport> diagReportList = new ArrayList<>();
        if (!resources.isEmpty()) {

          for (Resource r : resources) {
            diagReportList.add((DiagnosticReport) r);
            data.addEntry(new BundleEntryComponent().setResource(r));
          }
          r4FhirData.addDiagReports(diagReportList);
        }
      } else {
        logger.error(
            " Unknow Resource Type {} passed for report creation. Data from resource type : {} will not be used",
            type,
            type);
      }
    } else {
      logger.warn(" Cannot add null resources for type {}", type);
    }
  }

  public static void setLocationAndServiceProviderOrganization(
      KarProcessingData kd, R4FhirData r4FhirData) {

    // Get the encounter.
    Encounter enc = kd.getContextEncounter();

    if (enc != null) {

      // Get the Service Provider organization
      if (enc.hasServiceProvider()) {
        Reference orgRef = enc.getServiceProvider();

        Resource orgRes =
            kd.getResourceById(orgRef.getReferenceElement().getIdPart(), ResourceType.Organization);

        if (orgRes != null) {

          logger.info(" Found the organization for id {}", orgRes.getId());
          Organization org = (Organization) orgRes;

          r4FhirData.setOrganization(org);
        } else {
          logger.error(
              " Did not find the service provider in KarProcessingData {}", orgRef.getId());
        }
      } else {
        logger.error(" Service Provider not set in Encounter ");
      }

      // Get the location
      if (enc.hasLocation()) {

        List<EncounterLocationComponent> locComps = enc.getLocation();

        for (EncounterLocationComponent el : locComps) {

          Reference locRef = el.getLocation();
          Resource locRes =
              kd.getResourceById(locRef.getReferenceElement().getIdPart(), ResourceType.Location);

          if (locRes != null) {

            logger.info(" Found the location for id {}", locRes.getId());
            Location loc = (Location) locRes;

            r4FhirData.setLocation(loc);
            break;
          } else {
            logger.error(" Did not find the location in KarProcessingData {}", locRef.getId());
          }
        } // for
      } else {
        logger.error(" Location is not set in Encounter ");
      }

    } else {
      logger.error(" Context Encounter is null ");
    }
  }

  // The codes behind each check below are loaded from code-rules/default-code-rules.json and the
  // optional ecr.code-rules.file override. See CodeRuleRegistry.

  public static Boolean isOccupationObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.OCCUPATION, cd);
  }

  public static Boolean isTravelObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.TRAVEL_HISTORY, cd);
  }

  public static Boolean isPregnancyObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.PREGNANCY_OBSERVATION, cd);
  }

  public static Boolean isPregnancyCondition(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.PREGNANCY_CONDITION, cd);
  }

  public static Boolean isPregnancyStatusObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.PREGNANCY_STATUS, cd);
  }

  public static Boolean isPregnancyIntentionObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.PREGNANCY_INTENTION, cd);
  }

  public static Boolean isLastMenstrualPeriodObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.LAST_MENSTRUAL_PERIOD, cd);
  }

  public static Boolean isPostPartumStatusObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.POSTPARTUM_STATUS, cd);
  }

  public static Boolean isPregnancyOutcomeObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.PREGNANCY_OUTCOME, cd);
  }

  public static Boolean isHomelessObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.HOMELESS, cd);
  }

  public static Boolean isDisabilityObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.DISABILITY, cd);
  }

  public static Boolean isVaccineCredObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.VACCINE_CREDENTIAL, cd);
  }

  public static Boolean isResidencyObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.RESIDENCY, cd);
  }

  public static Boolean isNationalityObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.NATIONALITY, cd);
  }

  public static Boolean isChiefComplaintObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.CHIEF_COMPLAINT, cd);
  }

  public static Boolean isHistoryOfPresentIllnessObservation(CodeableConcept cd) {
    return CodeRuleRegistry.getInstance().matches(CodeRule.HISTORY_OF_PRESENT_ILLNESS, cd);
  }

  /**
   * The method updates the LaunchDetails.status field with the right PatientExecutionState which is
   * setup from KarProcessingData.actionStatus field.
   *
   * @param data
   * @param details
   */
  private static void setPatientStateInLaunchDetails(
      KarProcessingData data, LaunchDetails details) {

    PatientExecutionState state = new PatientExecutionState();

    // Set Trigger codes.
    List<BsaActionStatus> statuses = data.getActionStatusByType(ActionType.CHECK_TRIGGER_CODES);

    for (BsaActionStatus entry : statuses) {

      CheckTriggerCodeStatus ctcs = (CheckTriggerCodeStatus) entry;

      logger.info(" CTCS Matched Codes size");
      MatchTriggerStatus mts = new MatchTriggerStatus();

      mts.setActionId(ctcs.getActionId());
      mts.setJobStatus(getJobStatusForActionStatus(ctcs.getActionStatus()));
      mts.setTriggerMatchStatus(ctcs.getTriggerMatchStatus());
      mts.setMatchedCodes(ctcs.getMatchedCodes());
      state.setMatchTriggerStatus(mts);
    }

    EcaUtils.updateDetailStatus(details, state);
  }

  private static void removeDuplicatesAndUpdateData(
      Set<Resource> resources, String type, Map<String, List<String>> data) {

    if (data == null) {
      data = new HashMap<>();
    }

    if (type.equals(ResourceType.Observation.toString())) {
      logger.debug(" Found Observation ");
    }

    // Get he initial list of Ids
    List<String> dataIds = data.getOrDefault(type, new ArrayList<>());

    if (resources != null && !resources.isEmpty()) {

      resources.removeIf(
          resource -> {
            String resourceId = resource.getIdElement().getIdPart();
            if (dataIds.contains(resourceId)) {
              logger.info(
                  "Removing {} resource with Id {} since they are already added to the R4FhirData object",
                  type,
                  resourceId);
              return true;
            } else {
              dataIds.add(resourceId);
              return false;
            }
          });

      data.put(type, dataIds);
    }
  }

  private static JobStatus getJobStatusForActionStatus(BsaActionStatusType status) {

    if (status == BsaActionStatusType.COMPLETED) return JobStatus.COMPLETED;
    else if (status == BsaActionStatusType.SUSPENDED) return JobStatus.SUSPENDED;
    else if (status == BsaActionStatusType.FAILED) return JobStatus.ABORTED;
    else if (status == BsaActionStatusType.IN_PROGRESS) return JobStatus.IN_PROGRESS;
    else if (status == BsaActionStatusType.NOT_STARTED) return JobStatus.NOT_STARTED;
    else if (status == BsaActionStatusType.SCHEDULED) return JobStatus.SCHEDULED;
    else return JobStatus.ABORTED;
  }
}
