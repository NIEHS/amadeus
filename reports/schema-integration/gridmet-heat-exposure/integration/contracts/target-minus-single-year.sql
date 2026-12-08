-- One reference per site is enforced before this query. MAX selects that one value; no averaging.
SELECT site_id,
 MAX(CASE WHEN role='target' THEN value END) AS target_temperature,
 MAX(CASE WHEN role='reference' THEN value END) AS reference_temperature,
 SUM(CASE WHEN role='reference' THEN 1 ELSE 0 END) AS reference_count,
 MAX(CASE WHEN role='target' THEN value END)-MAX(CASE WHEN role='reference' THEN value END) AS temperature_difference
FROM selected GROUP BY site_id ORDER BY site_id;
