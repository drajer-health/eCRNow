-----------------------------------------------------------------------
-- Script: healthcare_settings_no_action.sql
-- Purpose: Add the "No Action" response option to healthcare_setting_v2
--          (eCRNow-UI issue #30).
--          The column is nullable: NULL means the setting was never saved.
--          Safe to run more than once.
-----------------------------------------------------------------------

IF COL_LENGTH('dbo.healthcare_setting_v2', 'no_action') IS NULL
BEGIN
    ALTER TABLE dbo.[healthcare_setting_v2] ADD no_action INT NULL;
    PRINT 'Column no_action added.';
END
ELSE
    PRINT 'Column no_action already exists.';
