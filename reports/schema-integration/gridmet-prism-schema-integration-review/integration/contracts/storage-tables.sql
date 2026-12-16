CREATE TABLE "Temperature_definitions" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"definition_note" VARCHAR NOT NULL,
"canonical_variable" VARCHAR NOT NULL,
"product_variable" VARCHAR NOT NULL,
"reference_kind" VARCHAR NOT NULL,
"reference_aggregation" VARCHAR NOT NULL,
"temperature_statistic" VARCHAR NOT NULL,
"normalized_input_unit" VARCHAR NOT NULL,
"difference_unit_ucum" VARCHAR NOT NULL,
"missingness_policy" VARCHAR NOT NULL,
"leap_day_policy" VARCHAR NOT NULL,
"scientific_review_status" VARCHAR NOT NULL,
"requested_sites" VARCHAR NOT NULL,
"target_date" DATE NOT NULL,
"baseline_years" VARCHAR,
"reference_year" BIGINT,
"day_start_utc" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_requests" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"definition" VARCHAR NOT NULL,
"target_date" DATE NOT NULL,
"sites" VARCHAR NOT NULL,
"selected_years" VARCHAR NOT NULL,
"scope" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_observations" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"site_id" VARCHAR NOT NULL,
"lon" DOUBLE NOT NULL,
"lat" DOUBLE NOT NULL,
"date" DATE NOT NULL,
"valid_time_start" TIMESTAMP NOT NULL,
"valid_time_end" TIMESTAMP NOT NULL,
"product_variable" VARCHAR NOT NULL,
"canonical_variable" VARCHAR NOT NULL,
"statistic" VARCHAR NOT NULL,
"unit" VARCHAR NOT NULL,
"value" DOUBLE NOT NULL,
"extraction_method" VARCHAR NOT NULL,
"source_asset" VARCHAR NOT NULL,
"producer_event" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_results" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"definition" VARCHAR NOT NULL,
"request" VARCHAR NOT NULL,
"site_id" VARCHAR NOT NULL,
"target_observation" VARCHAR NOT NULL,
"reference_temperature" DOUBLE NOT NULL,
"reference_count" BIGINT NOT NULL,
"value" DOUBLE NOT NULL,
"difference_unit_ucum" VARCHAR NOT NULL,
"producer_event" VARCHAR NOT NULL,
"output_asset" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_reference_members" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"result" VARCHAR NOT NULL,
"observation" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_events" (
"implementation_sha256" VARCHAR NOT NULL,
"capture_scope" VARCHAR NOT NULL,
"started_utc" TIMESTAMP NOT NULL,
"finished_utc" TIMESTAMP NOT NULL,
"id" VARCHAR NOT NULL PRIMARY KEY,
"run_role" VARCHAR NOT NULL,
"tool_name" VARCHAR NOT NULL,
"tool_version" VARCHAR NOT NULL,
"function_name" VARCHAR,
"run_arguments" VARCHAR,
"container_image_repository" VARCHAR,
"container_image_digest" VARCHAR,
"run_timestamp_utc" TIMESTAMP NOT NULL,
"run_duration_seconds" DOUBLE,
"run_environment" VARCHAR,
"input_asset_ids" VARCHAR,
"input_file_sha256" VARCHAR,
"input_row_count" BIGINT,
"output_file_sha256" VARCHAR,
"output_row_count" BIGINT,
"upstream_runs" VARCHAR,
"status" VARCHAR NOT NULL,
"log_excerpt" VARCHAR,
"materialization_mode" VARCHAR,
"bytes_transferred" BIGINT,
"request_count" BIGINT
);
CREATE TABLE "Temperature_assets" (
"evidence_kind" VARCHAR NOT NULL,
"path_scope" VARCHAR NOT NULL,
"id" VARCHAR NOT NULL PRIMARY KEY,
"product" VARCHAR NOT NULL,
"asset_key" VARCHAR,
"url" VARCHAR,
"local_path" VARCHAR NOT NULL,
"media_type" VARCHAR,
"native_format" VARCHAR,
"size_bytes" BIGINT NOT NULL,
"sha256" VARCHAR NOT NULL,
"source_last_modified" TIMESTAMP,
"download_timestamp_utc" TIMESTAMP,
"valid_time_start" TIMESTAMP,
"valid_time_end" TIMESTAMP,
"reference_time" TIMESTAMP,
"bbox_wkt" VARCHAR,
"srid" BIGINT,
"variables_present" VARCHAR,
"vertical_levels_present" VARCHAR,
"stac_collection_id" VARCHAR,
"stac_item_id" VARCHAR,
"materialization_mode" VARCHAR NOT NULL,
"cache_expires_at" TIMESTAMP,
"value_state" VARCHAR NOT NULL,
"produced_by_run" VARCHAR
);
CREATE TABLE "Temperature_percentile_definitions" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"target_date" DATE NOT NULL,
"sites" VARCHAR NOT NULL,
"product_variable" VARCHAR NOT NULL,
"canonical_variable" VARCHAR NOT NULL,
"statistic" VARCHAR NOT NULL,
"input_unit" VARCHAR NOT NULL,
"baseline_start_year" BIGINT NOT NULL,
"baseline_end_year" BIGINT NOT NULL,
"window_half_width_days" BIGINT NOT NULL,
"probabilities" VARCHAR NOT NULL,
"quantile_method" VARCHAR NOT NULL,
"comparison_operator" VARCHAR NOT NULL,
"reference_distribution" VARCHAR NOT NULL,
"missingness_policy" VARCHAR NOT NULL,
"day_start_utc" VARCHAR NOT NULL,
"leap_day_policy" VARCHAR NOT NULL,
"year_boundary_policy" VARCHAR NOT NULL,
"scientific_review_status" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_percentile_reference_sets" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"definition" VARCHAR NOT NULL,
"site_id" VARCHAR NOT NULL,
"observation_count" BIGINT NOT NULL,
"reference_year_count" BIGINT NOT NULL
);
CREATE TABLE "Temperature_percentile_reference_members" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"reference_set" VARCHAR NOT NULL,
"observation" VARCHAR NOT NULL
);
CREATE TABLE "Temperature_percentile_results" (
"id" VARCHAR NOT NULL PRIMARY KEY,
"definition" VARCHAR NOT NULL,
"reference_set" VARCHAR NOT NULL,
"target_observation" VARCHAR NOT NULL,
"probability" DOUBLE NOT NULL,
"threshold_temperature" DOUBLE NOT NULL,
"threshold_unit" VARCHAR NOT NULL,
"meets_or_exceeds" BOOLEAN NOT NULL,
"producer_event" VARCHAR NOT NULL,
"output_asset" VARCHAR NOT NULL
);
