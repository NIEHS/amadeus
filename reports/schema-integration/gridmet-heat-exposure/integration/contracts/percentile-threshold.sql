-- Applied only to validated reference membership; target-year data is excluded.
-- Parameters are paths bound by the caller, not arbitrary SQL from metadata.
WITH thresholds AS (
 SELECT m.reference_set, o.site_id, 0.90 AS probability,
        quantile_cont(o.value, 0.90) AS threshold_temperature, count(*) AS reference_count
 FROM read_parquet($members) m JOIN read_parquet($observations) o ON o.id=m.observation
 GROUP BY m.reference_set,o.site_id
 UNION ALL
 SELECT m.reference_set, o.site_id, 0.95 AS probability,
        quantile_cont(o.value, 0.95) AS threshold_temperature, count(*) AS reference_count
 FROM read_parquet($members) m JOIN read_parquet($observations) o ON o.id=m.observation
 GROUP BY m.reference_set,o.site_id
)
SELECT q.*,t.id AS target_observation,t.value AS target_temperature,
       t.value >= q.threshold_temperature AS meets_or_exceeds
FROM thresholds q JOIN read_parquet($targets) t ON t.site_id=q.site_id
ORDER BY q.site_id,q.probability;
