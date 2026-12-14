package com.drajer.sof.model;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.hl7.fhir.r4.model.*;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class R4FhirData extends FhirData {

  private static final Logger logger = LoggerFactory.getLogger(R4FhirData.class);

  private Bundle data;

  private Patient patient;
  private Practitioner practitioner;
  private List<Practitioner> practitionersList;
  private List<PractitionerRole> practitionerRoles;
  private Encounter encounter;
  private Location location;
  private List<Location> locationList;
  private Organization organization;
  private List<Organization> organizationList;
  private List<Condition> conditions;
  private List<Condition> encounterDiagnosisConditions;
  private List<Condition> pregnancyConditions;
  private List<DiagnosticReport> diagReports;
  private List<Observation> diagReportObservations;
  private List<Observation> labResults;
  private List<Observation> labResultValueObservations;
  private List<Observation> vitalObs;
  private List<Observation> travelObs;
  private List<Observation> pregnancyObs;
  private List<Observation> occupationObs;
  private List<Observation> pregnancyStatusObs;
  private List<Observation> lmpObs;
  private List<Observation> postPartumObs;
  private List<Observation> pregnancyOutcomeObs;
  private List<Observation> homelessObs;
  private List<Observation> disabilityObs;
  private List<Observation> vaccineCredObs;
  private List<Observation> residencyObs;
  private List<Observation> nationalityObs;
  private List<Observation> smokingObs;
  private List<Immunization> immunizations;
  private List<MedicationStatement> medicationStatements;
  private List<MedicationRequest> medicationRequests;
  private List<MedicationAdministration> medicationAdministrations;
  private List<MedicationDispense> medicationDispenses;
  private List<Medication> medicationList;
  private List<ServiceRequest> serviceRequests;
  private List<Procedure> procedureList;
  private Address jurisdiction;
  private List<Address> jurisdictions;
  private List<Specimen> specimenList;
  private List<Observation> pregnancyIntentionObservations;
  private List<Observation> chiefComplaintObservations;
  private List<Observation> historyOfPresentIllnessObservations;

  public void prepareJurisdicationData() {

    if (location != null && location.getAddress() != null) {
      logger.info(" Using Location information from the Encounter for Jurisdiction");
      jurisdiction = location.getAddress();
    } else if (organization != null && organization.getAddressFirstRep() != null) {
      logger.info(
          " Using Organization information from Encounter.serviceProvider as Jurisdiction ");
      jurisdiction = organization.getAddressFirstRep();
    } else if (patient != null && patient.getAddress() != null) {
      logger.info(
          " Using Patient address information for Jurisdiction assuming first entry of list.");
      jurisdictions = patient.getAddress();

      jurisdiction = patient.getAddressFirstRep();
    }
  }

  public Boolean hasRequiredDataForEicr() {

    Boolean requiredDataPresent = true;

    // Check Patient and Encounter.
    if (patient == null) {
      logger.warn("Patient is null, cannot generate eICR ");
      requiredDataPresent = false;
    }

    if (encounter == null) {
      logger.warn("Encounter is null, cannot generate eICR ");
      requiredDataPresent = false;
    }

    if (jurisdiction == null) {
      logger.warn("Jurisdiction is null, cannot generate eICR ");
      requiredDataPresent = false;
    }

    return requiredDataPresent;
  }

  public Practitioner getPractitionerById(String id) {

    logger.debug("Id for retrieving practitioner = {}", id);
    for (Practitioner pr : practitionersList) {

      if (pr.getId().contains(id)) return pr;
    }

    return null;
  }

  public PractitionerRole getPractitionerRoleById(String id) {

    logger.debug("Id for retrieving practitioner role = {}", id);
    if (id != null) {
      for (PractitionerRole role : practitionerRoles) {

        if (id.equals(role.getIdElement().getIdPart())) return role;
      }
    }

    return null;
  }

  public R4FhirData() {

    locationList = new ArrayList<>();
    organizationList = new ArrayList<>();
    practitionersList = new ArrayList<>();
    practitionerRoles = new ArrayList<>();
    conditions = new ArrayList<>();
    encounterDiagnosisConditions = new ArrayList<>();
    pregnancyConditions = new ArrayList<>();
    diagReports = new ArrayList<>();
    diagReportObservations = new ArrayList<>();
    labResults = new ArrayList<>();
    labResultValueObservations = new ArrayList<>();
    vitalObs = new ArrayList<>();
    travelObs = new ArrayList<>();
    pregnancyObs = new ArrayList<>();
    occupationObs = new ArrayList<>();
    smokingObs = new ArrayList<>();
    immunizations = new ArrayList<>();
    medicationStatements = new ArrayList<>();
    medicationRequests = new ArrayList<>();
    medicationAdministrations = new ArrayList<>();
    medicationDispenses = new ArrayList<>();
    serviceRequests = new ArrayList<>();
    medicationList = new ArrayList<>();
    procedureList = new ArrayList<>();

    // 3.1 and FHIR Related data.
    pregnancyStatusObs = new ArrayList<>();
    lmpObs = new ArrayList<>();
    postPartumObs = new ArrayList<>();
    pregnancyOutcomeObs = new ArrayList<>();
    homelessObs = new ArrayList<>();
    disabilityObs = new ArrayList<>();
    vaccineCredObs = new ArrayList<>();
    residencyObs = new ArrayList<>();
    nationalityObs = new ArrayList<>();
    jurisdictions = new ArrayList<>();
    specimenList = new ArrayList<>();
    pregnancyIntentionObservations = new ArrayList<>();
    chiefComplaintObservations = new ArrayList<>();
    historyOfPresentIllnessObservations = new ArrayList<>();
  }

  public Bundle getData() {
    return data;
  }

  public void setData(Bundle data) {
    this.data = data;
  }

  public Patient getPatient() {
    return patient;
  }

  public void setPatient(Patient patient) {
    this.patient = patient;
  }

  public Practitioner getPractitioner() {
    return practitioner;
  }

  public void setPractitioner(Practitioner practitioner) {
    this.practitioner = practitioner;
  }

  public List<Practitioner> getPractitionersList() {
    return practitionersList;
  }

  public void setPractitionersList(List<Practitioner> practitionersList) {
    this.practitionersList = practitionersList;
  }

  public void addPractitionersList(List<Practitioner> practitionersList) {
    this.practitionersList.addAll(practitionersList);
  }

  public List<PractitionerRole> getPractitionerRoles() {
    return practitionerRoles;
  }

  public void setPractitionerRoles(List<PractitionerRole> practitionerRoles) {
    this.practitionerRoles = practitionerRoles;
  }

  public void addPractitionerRoles(List<PractitionerRole> practitionerRoles) {
    this.practitionerRoles.addAll(practitionerRoles);
  }

  public Encounter getEncounter() {
    return encounter;
  }

  public void setEncounter(Encounter encounter) {
    this.encounter = encounter;
  }

  public Location getLocation() {
    return location;
  }

  public void setLocation(Location location) {
    this.location = location;
  }

  public List<Location> getLocationList() {
    return locationList;
  }

  public void setLocationList(List<Location> locationList) {
    this.locationList = locationList;
  }

  public void addLocations(List<Location> locationList) {
    this.locationList.addAll(locationList);
  }

  public Organization getOrganization() {
    return organization;
  }

  public void setOrganization(Organization organization) {
    this.organization = organization;
  }

  public List<Organization> getOrganizationList() {
    return organizationList;
  }

  public void setOrganizationList(List<Organization> organizationList) {
    this.organizationList = organizationList;
  }

  public void addOrganization(List<Organization> orgList) {
    this.organizationList.addAll(orgList);
  }

  public List<Condition> getConditions() {
    return conditions;
  }

  public void setConditions(List<Condition> conditions) {
    this.conditions = conditions;
  }

  public void addConditions(List<Condition> conditions) {
    this.conditions.addAll(conditions);
  }

  public List<Condition> getEncounterDiagnosisConditions() {
    return encounterDiagnosisConditions;
  }

  public void setEncounterDiagnosisConditions(List<Condition> encounterDiagnosisConditions) {
    this.encounterDiagnosisConditions = encounterDiagnosisConditions;
  }

  public void addEncounterDiagnosisConditions(List<Condition> encounterDiagnosisConditions) {
    this.encounterDiagnosisConditions.addAll(encounterDiagnosisConditions);
  }

  public List<Condition> getPregnancyConditions() {
    return pregnancyConditions;
  }

  public void setPregnancyConditions(List<Condition> pregnancyConditions) {
    this.pregnancyConditions = pregnancyConditions;
  }

  public void addPregnancyConditions(List<Condition> pregnancyConditions) {
    this.pregnancyConditions.addAll(pregnancyConditions);
  }

  public List<DiagnosticReport> getDiagReports() {
    return diagReports;
  }

  public void setDiagReports(List<DiagnosticReport> diagReports) {
    this.diagReports = diagReports;
  }

  public void addDiagReports(List<DiagnosticReport> diagReports) {
    this.diagReports.addAll(diagReports);
  }

  public List<Observation> getLabResults() {
    return labResults;
  }

  public void setLabResults(List<Observation> labResults) {
    this.labResults = labResults;
  }

  public void addLabResults(List<Observation> labRes) {
    this.labResults.addAll(labRes);
  }

  public List<Observation> getTravelObs() {
    return travelObs;
  }

  public void setTravelObs(List<Observation> travelObs) {
    this.travelObs = travelObs;
  }

  public void addTravelObs(List<Observation> travelObs) {
    this.travelObs.addAll(travelObs);
  }

  public List<Observation> getPregnancyObs() {
    return pregnancyObs;
  }

  public void setPregnancyObs(List<Observation> pregnancyObs) {
    this.pregnancyObs = pregnancyObs;
  }

  public void addPregnancyObs(List<Observation> pregnancyObs) {
    this.pregnancyObs.addAll(pregnancyObs);
  }

  public List<Observation> getOccupationObs() {
    return occupationObs;
  }

  public void setOccupationObs(List<Observation> occupationObs) {
    this.occupationObs = occupationObs;
  }

  public void addOccupationObs(List<Observation> occupationObs) {
    this.occupationObs.addAll(occupationObs);
  }

  public List<Immunization> getImmunizations() {
    return immunizations;
  }

  public void setImmunizations(List<Immunization> immunizations) {
    this.immunizations = immunizations;
  }

  public void addImmunizations(List<Immunization> immunizations) {
    this.immunizations.addAll(immunizations);
  }

  public List<MedicationStatement> getMedicationStatements() {
    return medicationStatements;
  }

  public void setMedicationStatements(List<MedicationStatement> medicationStatements) {
    this.medicationStatements = medicationStatements;
  }

  public void addMedicationStatements(List<MedicationStatement> medicationStatements) {
    this.medicationStatements.addAll(medicationStatements);
  }

  public List<MedicationDispense> getMedicationDispenses() {
    return medicationDispenses;
  }

  public void setMedicationDispenses(List<MedicationDispense> medicationDispenses) {
    this.medicationDispenses = medicationDispenses;
  }

  public List<MedicationRequest> getMedicationRequests() {
    return medicationRequests;
  }

  public void setMedicationRequests(List<MedicationRequest> medicationRequests) {
    this.medicationRequests = medicationRequests;
  }

  public void addMedicationRequests(List<MedicationRequest> medicationRequests) {
    this.medicationRequests.addAll(medicationRequests);
  }

  public List<MedicationAdministration> getMedicationAdministrations() {
    return medicationAdministrations;
  }

  public void setMedicationAdministrations(
      List<MedicationAdministration> medicationAdministrations) {
    this.medicationAdministrations = medicationAdministrations;
  }

  public void addMedicationAdministrations(
      List<MedicationAdministration> medicationAdministrations) {
    this.medicationAdministrations.addAll(medicationAdministrations);
  }

  public List<Medication> getMedicationList() {
    return medicationList;
  }

  public void setMedicationList(List<Medication> medicationList) {
    this.medicationList = medicationList;
  }

  public void addMedicationList(List<Medication> medicationList) {
    this.medicationList.addAll(medicationList);
  }

  public List<ServiceRequest> getServiceRequests() {
    return serviceRequests;
  }

  public void setServiceRequests(List<ServiceRequest> serviceRequests) {
    this.serviceRequests = serviceRequests;
  }

  public void addServiceRequests(List<ServiceRequest> serviceRequests) {
    this.serviceRequests.addAll(serviceRequests);
  }

  public List<Observation> getLabResultValueObservations() {
    return labResultValueObservations;
  }

  public void setLabResultValueObservations(List<Observation> labResultValueObservations) {
    this.labResultValueObservations = labResultValueObservations;
  }

  public List<Procedure> getProcedureList() {
    return procedureList;
  }

  public void setProcedureList(List<Procedure> procedureList) {
    this.procedureList = procedureList;
  }

  public List<Observation> getDiagReportObservations() {
    return diagReportObservations;
  }

  public void setDiagReportObservations(List<Observation> diagReportObservations) {
    this.diagReportObservations = diagReportObservations;
  }

  public List<Observation> getPregnancyStatusObs() {
    return pregnancyStatusObs;
  }

  public void setPregnancyStatusObs(List<Observation> pregnancyStatusObs) {
    this.pregnancyStatusObs = pregnancyStatusObs;
  }

  public void addPregnancyStatusObs(List<Observation> pregnancyStatusObs) {
    this.pregnancyStatusObs.addAll(pregnancyStatusObs);
  }

  public List<Observation> getLmpObs() {
    return lmpObs;
  }

  public void setLmpObs(List<Observation> lmpObs) {
    this.lmpObs = lmpObs;
  }

  public void addLmpObs(List<Observation> lmpObs) {
    this.lmpObs.addAll(lmpObs);
  }

  public List<Observation> getPostPartumObs() {
    return postPartumObs;
  }

  public void setPostPartumObs(List<Observation> postPartumObs) {
    this.postPartumObs = postPartumObs;
  }

  public void addPostPartumObs(List<Observation> postPartumObs) {
    this.postPartumObs.addAll(postPartumObs);
  }

  public List<Observation> getPregnancyOutcomeObs() {
    return pregnancyOutcomeObs;
  }

  public void setPregnancyOutcomeObs(List<Observation> pregnancyOutcomeObs) {
    this.pregnancyOutcomeObs = pregnancyOutcomeObs;
  }

  public void addPregnancyOutcomeObs(List<Observation> pregnancyOutcomeObs) {
    this.pregnancyOutcomeObs.addAll(pregnancyOutcomeObs);
  }

  public List<Observation> getHomelessObs() {
    return homelessObs;
  }

  public void setHomelessObs(List<Observation> homelessObs) {
    this.homelessObs = homelessObs;
  }

  public void addHomelessObs(List<Observation> homelessObs) {
    this.homelessObs.addAll(homelessObs);
  }

  public List<Observation> getDisabilityObs() {
    return disabilityObs;
  }

  public void setDisabilityObs(List<Observation> disabilityObs) {
    this.disabilityObs = disabilityObs;
  }

  public void addDisabilityObs(List<Observation> disabilityObs) {
    this.disabilityObs.addAll(disabilityObs);
  }

  public List<Observation> getVaccineCredObs() {
    return vaccineCredObs;
  }

  public void setVaccineCredObs(List<Observation> vaccineCredObs) {
    this.vaccineCredObs = vaccineCredObs;
  }

  public void addVaccineCredObs(List<Observation> vaccineCredObs) {
    this.vaccineCredObs.addAll(vaccineCredObs);
  }

  public List<Observation> getResidencyObs() {
    return residencyObs;
  }

  public void setResidencyObs(List<Observation> residencyObs) {
    this.residencyObs = residencyObs;
  }

  public void addResidencyObs(List<Observation> residencyObs) {
    this.residencyObs.addAll(residencyObs);
  }

  public List<Observation> getNationalityObs() {
    return nationalityObs;
  }

  public void setNationalityObs(List<Observation> nationalityObs) {
    this.nationalityObs = nationalityObs;
  }

  public void addNationalityObs(List<Observation> nationalityObs) {
    this.nationalityObs.addAll(nationalityObs);
  }

  public Address getJurisdiction() {
    return jurisdiction;
  }

  public void setJurisdiction(Address jurisdiction) {
    this.jurisdiction = jurisdiction;
  }

  public List<Address> getJurisdictions() {
    return jurisdictions;
  }

  public void setJurisdictions(List<Address> jurisdictions) {
    this.jurisdictions = jurisdictions;
  }

  public List<Observation> getVitalObs() {
    return vitalObs;
  }

  public void setVitalObs(List<Observation> vitalObs) {
    this.vitalObs = vitalObs;
  }

  public List<Observation> getSmokingObs() {
    return smokingObs;
  }

  public void setSmokingObs(List<Observation> smokingObs) {
    this.smokingObs = smokingObs;
  }

  public List<Specimen> getSpecimenList() {
    return specimenList;
  }

  public void setSpecimenList(List<Specimen> specimenList) {
    this.specimenList = specimenList;
  }

  public void addSpecimen(List<Specimen> specimens) {
    this.specimenList.addAll(specimens);
  }

  public List<Observation> getPregnancyIntentionObservations() {
    return pregnancyIntentionObservations;
  }

  public void setPregnancyIntentionObservations(List<Observation> pregnancyIntentObservations) {
    this.pregnancyIntentionObservations = pregnancyIntentObservations;
  }

  public void addPregnancyIntentionObs(List<Observation> pregnancyObs) {
    this.pregnancyIntentionObservations.addAll(pregnancyObs);
  }

  public List<Observation> getChiefComplaintObservations() {
    return chiefComplaintObservations;
  }

  public void setChiefComplaintObservations(List<Observation> chiefComplaintObservations) {
    this.chiefComplaintObservations = chiefComplaintObservations;
  }

  public void addChiefComplaintObs(List<Observation> observations) {
    this.chiefComplaintObservations.addAll(observations);
  }

  public List<Observation> getHistoryOfPresentIllnessObservations() {
    return historyOfPresentIllnessObservations;
  }

  public void setHistoryOfPresentIllnessObservations(
      List<Observation> historyOfPresentIllnessObservations) {
    this.historyOfPresentIllnessObservations = historyOfPresentIllnessObservations;
  }

  public void addHistoryOfPresentIllnessObs(List<Observation> observations) {
    this.historyOfPresentIllnessObservations.addAll(observations);
  }

  @Override
  public String toString() {
    return "R4FhirData [data="
        + data
        + ", patient="
        + patient
        + ", practitioner="
        + practitioner
        + ", practitionersList="
        + practitionersList
        + ", encounter="
        + encounter
        + ", location="
        + location
        + ", locationList="
        + locationList
        + ", organization="
        + organization
        + ", conditions="
        + conditions
        + ", encounterDiagnosisConditions="
        + encounterDiagnosisConditions
        + ", pregnancyConditions="
        + pregnancyConditions
        + ", diagReports="
        + diagReports
        + ", diagReportObservations="
        + diagReportObservations
        + ", labResults="
        + labResults
        + ", labResultValueObservations="
        + labResultValueObservations
        + ", travelObs="
        + travelObs
        + ", pregnancyObs="
        + pregnancyObs
        + ", occupationObs="
        + occupationObs
        + ", smokingObs="
        + smokingObs
        + ", immunizations="
        + immunizations
        + ", medicationStatements="
        + medicationStatements
        + ", medicationRequests="
        + medicationRequests
        + ", medicationAdministrations="
        + medicationAdministrations
        + ", medicationDispenses="
        + medicationDispenses
        + ", medicationList="
        + medicationList
        + ", serviceRequests="
        + serviceRequests
        + ", procedureList="
        + procedureList
        + ", jurisdiction="
        + jurisdiction
        + ", jurisdictions="
        + jurisdictions
        + "]";
  }

  public Map<String, Medication> getMedicationMap() {
    Map<String, Medication> medMap = new HashMap<>();
    if (medicationList != null && !medicationList.isEmpty()) {
      for (Medication m : medicationList) {
        medMap.put(m.getIdElement().getIdPart(), m);
      }
    }
    return medMap;
  }

  public Organization getOrganizationForId(String id) {

    if (organizationList != null) {
      for (Organization org : organizationList) {

        if (org.getId().contains(id)) {
          return org;
        }
      }
    }
    return null;
  }

  public Specimen getSpecimenById(String id) {

    logger.debug("Id for retrieving specimen = {}", id);
    if (specimenList != null) {
      for (Specimen sp : specimenList) {
        if (sp.getId().contains(id)) {
          return sp;
        }
      }
    }
    return null;
  }

  public ServiceRequest getServiceRequestById(String id) {

    logger.debug("Id for retrieving specimen = {}", id);
    if (serviceRequests != null) {
      for (ServiceRequest sr : serviceRequests) {
        if (sr.getId().contains(id)) {
          return sr;
        }
      }
    }
    return null;
  }
}
