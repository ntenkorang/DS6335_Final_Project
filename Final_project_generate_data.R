# DS 6335 Final Project: synthetic patient, clinic, and appointment database.
# All records are simulated; no real patient information is used.
# Run this file in RStudio from your project folder.

rm(list=ls())
library(DBI)
library(duckdb)
set.seed(6335)

patients <- data.frame(
  patient_id = 1:450,
  age = sample(18:85, 450, replace = TRUE),
  insurance = sample(c("Private", "Medicaid", "Medicare", "Uninsured"), 450,
                     replace = TRUE, prob = c(.39,.28,.20,.13)),
  distance_km = round(pmax(.5, rgamma(450, shape=2.2, scale=4.2)),1),
  preferred_language = sample(c("English","Spanish"),450,replace=TRUE,
                              prob=c(.64,.36)),
  stringsAsFactors = FALSE
)
patients$insurance[sample(450,18)] <- NA_character_
patients$distance_km[sample(450,32)] <- NA_real_

clinics <- data.frame(
  clinic_id = 1:6,
  clinic_name = c("Mesa","Valley","Sunset","Central","Eastside","Horizon"),
  neighborhood = c("West","South","North","Central","East","Far East"),
  stringsAsFactors = FALSE
)

n <- 2400
pat_id <- sample(1:420,n,replace=TRUE)
clinic_id <- sample(1:5,n,replace=TRUE,prob=c(.22,.17,.20,.25,.16))
lead_days <- sample(0:45,n,replace=TRUE)
visit_type <- sample(c("Primary care","Specialty","Follow-up"),n,replace=TRUE,
                     prob=c(.50,.24,.26))
reminder_sent <- rbinom(n,1,plogis(1.1-.012*lead_days+.12*(clinic_id==4)))
date <- as.Date('2026-01-01') + sample(0:242,n,replace=TRUE)
p_age <- patients$age[pat_id]
p_dist <- patients$distance_km[pat_id]
p_dist[is.na(p_dist)] <- 10
eta <- -1.65 + .026 * lead_days - .43 * reminder_sent + .014 * (p_dist-10) -
       .008 * (p_age-50) + .18 * (clinic_id==5)
p_miss <- plogis(eta)
status <- ifelse(runif(n)<.09,'Cancelled',
                 ifelse(runif(n)<p_miss,'Missed','Completed'))
appointments <- data.frame(
  appointment_id=100001:(100000+n), patient_id=pat_id, clinic_id=clinic_id,
  appointment_date=as.character(date), lead_days=lead_days,
  reminder_sent=reminder_sent,visit_type=visit_type,status=status,
  stringsAsFactors=FALSE
)

# Patients 421:450 have no appointment records. Clinic 6 has no appointments.
file <- 'DS6335_clinic_project.duckdb'
if (file.exists(file)) file.remove(file)
con <- dbConnect(duckdb(), dbdir=file)
dbWriteTable(con,'patients',patients,overwrite=TRUE)
dbWriteTable(con,'clinics',clinics,overwrite=TRUE)
dbWriteTable(con,'appointments',appointments,overwrite=TRUE)
stopifnot(dbGetQuery(con,'SELECT COUNT(*) AS n FROM patients')$n==450,
          dbGetQuery(con,'SELECT COUNT(*) AS n FROM clinics')$n==6,
          dbGetQuery(con,'SELECT COUNT(*) AS n FROM appointments')$n==2400)
dbDisconnect(con,shutdown=TRUE)
cat('Created',file,'with 450 patients, 6 clinics, and 2400 appointments.\n')

#######################################################################################

library(DBI)
library(duckdb)

# Connect to the clinic database
con <- dbConnect(
  duckdb(),
  dbdir = "DS6335_clinic_project.duckdb"
)

#===============================================================================
#SECTION A
#===============================================================================
cat("\nB(a): Table names\n")

print(DBI::dbGetQuery(con, "
  SHOW TABLES;
"))

cat("\nB(a): Table row counts\n")

print(DBI::dbGetQuery(con, "
  SELECT 'patients' AS table_name, COUNT(*) AS n
  FROM patients

  UNION ALL

  SELECT 'clinics', COUNT(*)
  FROM clinics

  UNION ALL

  SELECT 'appointments', COUNT(*)
  FROM appointments;
"))

#===========================================================================
cat("\nB(b): Appointment counts by status\n")

print(DBI::dbGetQuery(con, "
  SELECT status, COUNT(*) AS n
  FROM appointments
  GROUP BY status
  ORDER BY n DESC;
"))
#============================================================================
cat("\nB(c): Missed appointment rates by clinic\n")

print(DBI::dbGetQuery(con, "
  SELECT
    c.clinic_name,
    COUNT(*) AS eligible_appointments,
    SUM(CASE
          WHEN a.status = 'Missed' THEN 1
          ELSE 0
        END) AS number_missed,
    ROUND(
      AVG(CASE
            WHEN a.status = 'Missed' THEN 1.0
            ELSE 0.0
          END), 3
    ) AS missed_rate

  FROM appointments AS a

  INNER JOIN patients AS p
    ON a.patient_id = p.patient_id

  INNER JOIN clinics AS c
    ON a.clinic_id = c.clinic_id

  WHERE a.status IN ('Completed', 'Missed')

  GROUP BY c.clinic_name
  ORDER BY missed_rate DESC;
"))
#===============================================================================
cat("\nB(d): Number of patients without appointments\n")

print(DBI::dbGetQuery(con, "
  SELECT COUNT(*) AS patients_without_appointments
  FROM patients AS p

  LEFT JOIN appointments AS a
    ON p.patient_id = a.patient_id

  WHERE a.appointment_id IS NULL;
"))

cat("\nB(d): IDs of patients without appointments\n")

print(DBI::dbGetQuery(con, "
  SELECT p.patient_id
  FROM patients AS p

  LEFT JOIN appointments AS a
    ON p.patient_id = a.patient_id

  WHERE a.appointment_id IS NULL

  ORDER BY p.patient_id;
"))

#============================================================================
cat("\nB(e): Clinics without appointments - ANTI JOIN\n")

print(DBI::dbGetQuery(con, "
  SELECT c.clinic_id, c.clinic_name
  FROM clinics AS c

  ANTI JOIN appointments AS a
    ON c.clinic_id = a.clinic_id;
"))


#=============================================================================
cat("\nB(e): Equivalent RIGHT JOIN\n")

print(DBI::dbGetQuery(con, "
  SELECT c.clinic_id, c.clinic_name
  FROM appointments AS a

  RIGHT JOIN clinics AS c
    ON a.clinic_id = c.clinic_id

  WHERE a.appointment_id IS NULL;
"))
#==============================================================================

cat("\nB(f): Missed appointment rates by visit type\n")

print(DBI::dbGetQuery(con, "
  SELECT
    visit_type,
    COUNT(*) AS group_size,
    ROUND(
      AVG(CASE
            WHEN status = 'Missed' THEN 1.0
            ELSE 0.0
          END), 3
    ) AS missed_rate

  FROM appointments

  WHERE status IN ('Completed', 'Missed')

  GROUP BY visit_type

  HAVING COUNT(*) >= 100

  ORDER BY missed_rate DESC;
"))


#============================================================================
cat("\nB(g): FULL OUTER JOIN row count\n")

print(DBI::dbGetQuery(con, "
  SELECT COUNT(*) AS total_rows
  FROM clinics AS c

  FULL OUTER JOIN appointments AS a
    ON c.clinic_id = a.clinic_id;
"))

cat("\nB(g): Unmatched clinic records\n")

print(DBI::dbGetQuery(con, "
  SELECT
    c.clinic_id,
    c.clinic_name,
    a.appointment_id

  FROM clinics AS c

  FULL OUTER JOIN appointments AS a
    ON c.clinic_id = a.clinic_id

  WHERE a.appointment_id IS NULL;
"))

#====================================================================================

cat("\nB(h): All clinic and visit type combinations\n")

print(DBI::dbGetQuery(con, "
  SELECT
    c.clinic_id,
    c.clinic_name,
    v.visit_type

  FROM clinics AS c

  CROSS JOIN (
    SELECT DISTINCT visit_type
    FROM appointments
  ) AS v

  ORDER BY c.clinic_id, v.visit_type;
"))


#===============================================================================
cat("\nValidation 1: Uniqueness of identifiers\n")

print(DBI::dbGetQuery(con, "
  SELECT
    'patients' AS table_name,
    COUNT(*) AS total_rows,
    COUNT(DISTINCT patient_id) AS unique_ids
  FROM patients

  UNION ALL

  SELECT
    'clinics',
    COUNT(*),
    COUNT(DISTINCT clinic_id)
  FROM clinics

  UNION ALL

  SELECT
    'appointments',
    COUNT(*),
    COUNT(DISTINCT appointment_id)
  FROM appointments;
"))

#=================================================================================
cat("\nValidation 2: INNER JOIN cardinality\n")

print(DBI::dbGetQuery(con, "
  SELECT
    COUNT(*) AS joined_rows,
    COUNT(DISTINCT a.appointment_id) AS unique_appointments

  FROM appointments AS a

  INNER JOIN patients AS p
    ON a.patient_id = p.patient_id

  INNER JOIN clinics AS c
    ON a.clinic_id = c.clinic_id;
"))

#=================================================================================

cat("\nValidation 3: Eligible appointments and missed rate\n")

print(DBI::dbGetQuery(con, "
  SELECT
    COUNT(*) AS eligible_appointments,

    SUM(CASE
          WHEN status = 'Missed' THEN 1
          ELSE 0
        END) AS number_missed,

    SUM(CASE
          WHEN status = 'Completed' THEN 1
          ELSE 0
        END) AS number_completed,

    ROUND(
      AVG(CASE
            WHEN status = 'Missed' THEN 1.0
            ELSE 0.0
          END), 3
    ) AS overall_missed_rate

  FROM appointments

  WHERE status IN ('Completed', 'Missed');
"))

#===============================================================================
#SECTION C # SECTION C: SQL Editing Commands
#===============================================================================

cat("\nC.1: Create action_log table\n")

DBI::dbExecute(con, "
  CREATE TABLE IF NOT EXISTS action_log (
    log_id INTEGER,
    note VARCHAR DEFAULT 'Pending',
    priority INTEGER DEFAULT 1
  );
")

#===============================================================================
cat("\nC.2: Insert records into action_log\n")

DBI::dbExecute(con, "
  INSERT INTO action_log (log_id, note, priority)
  VALUES
    (1, 'Review Sunset missed appointments', 3),
    (2, 'Investigate follow-up attendance', 2);
")

# Insert a record using both default values
DBI::dbExecute(con, "
  INSERT INTO action_log (log_id)
  VALUES (3);
")

# Print table after insertion
print(DBI::dbGetQuery(con, "
  SELECT *
  FROM action_log
  ORDER BY log_id;
"))

#===============================================================================
cat("\nC.3: Update an existing record\n")

DBI::dbExecute(con, "
  UPDATE action_log
  SET note = 'Review Central missed appointments',
      priority = 3
  WHERE log_id = 3;
")

# Print table after update
print(DBI::dbGetQuery(con, "
  SELECT *
  FROM action_log
  ORDER BY log_id;
"))

#===============================================================================
cat("\nC.4: Delete a record\n")

DBI::dbExecute(con, "
  DELETE FROM action_log
  WHERE log_id = 2;
")

# Print table after deletion
print(DBI::dbGetQuery(con, "
  SELECT *
  FROM action_log
  ORDER BY log_id;
"))
#===============================================================================
cat("\nC.5: Add a new column\n")

DBI::dbExecute(con, "
  ALTER TABLE action_log
  ADD COLUMN completed INTEGER DEFAULT 0;
")

print(DBI::dbGetQuery(con, "
  SELECT *
  FROM action_log
  ORDER BY log_id;
"))

#===============================================================================
cat("\nC.6: Rename a column\n")

DBI::dbExecute(con, "
  ALTER TABLE action_log
  RENAME COLUMN completed TO is_completed;
")

print(DBI::dbGetQuery(con, "
  SELECT *
  FROM action_log
  ORDER BY log_id;
"))
#===============================================================================
cat("\nC.7: Drop a column\n")

DBI::dbExecute(con, "
  ALTER TABLE action_log
  DROP COLUMN is_completed;
")

print(DBI::dbGetQuery(con, "
  SELECT *
  FROM action_log
  ORDER BY log_id;
"))

#===============================================================================

cat("\nC.8: Drop action_log table\n")

DBI::dbExecute(con, "
  DROP TABLE IF EXISTS action_log;
")

# Verify that action_log has been removed
print(DBI::dbGetQuery(con, "
  SHOW TABLES;
"))

#===============================================================================
cat("\nC.9: Verify original table row counts\n")

print(DBI::dbGetQuery(con, "
  SELECT 'patients' AS table_name, COUNT(*) AS n
  FROM patients

  UNION ALL

  SELECT 'clinics', COUNT(*)
  FROM clinics

  UNION ALL

  SELECT 'appointments', COUNT(*)
  FROM appointments;
"))

# Confirm action_log no longer exists
stopifnot(!DBI::dbExistsTable(con, "action_log"))

# Confirm original table row counts
stopifnot(
  DBI::dbGetQuery(con,
                  "SELECT COUNT(*) AS n FROM patients")$n == 450,
  
  DBI::dbGetQuery(con,
                  "SELECT COUNT(*) AS n FROM clinics")$n == 6,
  
  DBI::dbGetQuery(con,
                  "SELECT COUNT(*) AS n FROM appointments")$n == 2400
)

cat("\nSection C validation passed.\n")


#===============================================================================
# Close the database connection
DBI::dbDisconnect(con, shutdown = TRUE)

cat("\nAnalysis completed successfully.\n")

#===============================================================================

cat("\nD: Patient-level missing data\n")

print(DBI::dbGetQuery(con, "
  SELECT
    COUNT(*) AS total_patients,

    SUM(CASE
          WHEN insurance IS NULL THEN 1
          ELSE 0
        END) AS missing_insurance,

    SUM(CASE
          WHEN distance_km IS NULL THEN 1
          ELSE 0
        END) AS missing_distance

  FROM patients;
"))

#===============================================================================

cat("\nD: Appointment-level missing data\n")

print(DBI::dbGetQuery(con, "
  SELECT
    COUNT(*) AS eligible_appointments,

    SUM(CASE
          WHEN p.insurance IS NULL THEN 1
          ELSE 0
        END) AS missing_insurance,

    SUM(CASE
          WHEN p.distance_km IS NULL THEN 1
          ELSE 0
        END) AS missing_distance

  FROM appointments AS a

  INNER JOIN patients AS p
    ON a.patient_id = p.patient_id

  WHERE a.status IN ('Completed', 'Missed');
"))
#===============================================================================
cat("\nD: Patients represented in eligible appointments\n")

print(DBI::dbGetQuery(con, "
  SELECT
    COUNT(DISTINCT patient_id) AS eligible_patients
  FROM appointments
  WHERE status IN ('Completed', 'Missed');
"))
#===============================================================================
