-----------------------------------------------------------------------
-- Script: healthcare_settings_imap_flags.sql
-- Purpose: Add the IMAP Auth Enabled and IMAP SSL Enabled settings to
--          healthcare_setting_v2 (eCRNow-UI issue #28).
--          Both columns are nullable: NULL means the setting was never saved.
--          Safe to run more than once.
-----------------------------------------------------------------------

IF COL_LENGTH('dbo.healthcare_setting_v2', 'imap_auth_enabled') IS NULL
BEGIN
    ALTER TABLE dbo.[healthcare_setting_v2] ADD imap_auth_enabled INT NULL;
    PRINT 'Column imap_auth_enabled added.';
END
ELSE
    PRINT 'Column imap_auth_enabled already exists.';

IF COL_LENGTH('dbo.healthcare_setting_v2', 'imap_ssl_enabled') IS NULL
BEGIN
    ALTER TABLE dbo.[healthcare_setting_v2] ADD imap_ssl_enabled INT NULL;
    PRINT 'Column imap_ssl_enabled added.';
END
ELSE
    PRINT 'Column imap_ssl_enabled already exists.';
