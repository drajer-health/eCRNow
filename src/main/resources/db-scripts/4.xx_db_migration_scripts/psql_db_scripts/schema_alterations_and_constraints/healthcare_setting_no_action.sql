-- =====================================================================
-- Script: healthcare_setting_no_action.sql
-- Purpose: Add the "No Action" response option to healthcare_setting_v2
--          (eCRNow-UI issue #30).
--          The column is nullable: NULL means the setting was never saved.
--          Safe to run more than once.
-- =====================================================================

ALTER TABLE healthcare_setting_v2
    ADD COLUMN IF NOT EXISTS no_action INTEGER;
