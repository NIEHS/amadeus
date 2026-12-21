-- Executed only after membership, completeness, binding and finite-value checks.
SELECT site_id,
 MAX(CASE WHEN role='target' THEN value END) AS target_temperature,
 AVG(CASE WHEN role='reference' THEN value END) AS reference_temperature,
 SUM(CASE WHEN role='reference' THEN 1 ELSE 0 END) AS reference_count,
 MAX(CASE WHEN role='target' THEN value END)-AVG(CASE WHEN role='reference' THEN value END) AS temperature_difference
FROM selected GROUP BY site_id ORDER BY site_id;
