PRAGMA foreign_keys = ON;

-- One row per hospital. Attributes describe the supplied CSV snapshot.
CREATE TABLE hospitals (
    facility_id TEXT PRIMARY KEY NOT NULL,
    facility_name TEXT,
    citytown TEXT,
    state TEXT,
    lat REAL,
    lng REAL,
    address TEXT,
    zip_code TEXT,
    countyparish TEXT,
    telephone_number TEXT,
    hospital_type TEXT,
    hospital_ownership TEXT,
    hospital_overall_rating INTEGER,
    hospital_overall_rating_footnote TEXT,
    emergency_services TEXT
);

-- One row per measure; units must still be interpreted from CMS definitions.
CREATE TABLE measures (
    measure_id TEXT PRIMARY KEY NOT NULL,
    measure_name TEXT,
    measure_direction TEXT
);

-- One row per hospital, measure, and reporting window. No new ID column.
CREATE TABLE hospital_results (
    facility_id TEXT NOT NULL REFERENCES hospitals(facility_id),
    measure_id TEXT NOT NULL REFERENCES measures(measure_id),
    score REAL,
    compared_to_national TEXT,
    denominator REAL,
    lower_estimate REAL,
    higher_estimate REAL,
    footnote TEXT,
    start_date TEXT NOT NULL,
    end_date TEXT NOT NULL,
    score_raw TEXT,
    evidence_available INTEGER CHECK (evidence_available IN (0,1)),
    number_of_patients TEXT,
    number_of_patients_returned TEXT,
    PRIMARY KEY (facility_id, measure_id, start_date, end_date)
);

-- Recreates the original CSV column order without storing another table.
CREATE VIEW waypoint_md AS
SELECT h.facility_id, h.facility_name, h.citytown, h.state, h.lat, h.lng,
       m.measure_id, m.measure_name, r.score, h.address, h.zip_code,
       h.countyparish, h.telephone_number, r.compared_to_national,
       r.denominator, r.lower_estimate, r.higher_estimate, r.footnote,
       r.start_date, r.end_date, r.score_raw, r.evidence_available,
       m.measure_direction, r.number_of_patients, r.number_of_patients_returned,
       h.hospital_type, h.hospital_ownership, h.hospital_overall_rating,
       h.hospital_overall_rating_footnote, h.emergency_services
FROM hospital_results r
JOIN hospitals h ON h.facility_id = r.facility_id
JOIN measures m ON m.measure_id = r.measure_id;
