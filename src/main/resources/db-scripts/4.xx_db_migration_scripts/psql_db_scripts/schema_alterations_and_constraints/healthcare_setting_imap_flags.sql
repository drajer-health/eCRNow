-- =====================================================================
-- Script: healthcare_setting_imap_flags.sql
-- Purpose: Add the IMAP Auth Enabled and IMAP SSL Enabled settings to
--          healthcare_setting_v2 (eCRNow-UI issue #28).
--          Both columns are nullable: NULL means the setting was never saved.
--          Safe to run more than once.
-- =====================================================================

ALTER TABLE healthcare_setting_v2
    ADD COLUMN IF NOT EXISTS imap_auth_enabled INTEGER;

ALTER TABLE healthcare_setting_v2
    ADD COLUMN IF NOT EXISTS imap_ssl_enabled INTEGER;
