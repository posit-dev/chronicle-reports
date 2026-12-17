-- Connect content hits per month, product_id, app_mode and whether the visitor
-- was signed in. A hit with a missing or empty user_guid is anonymous.
WITH hits AS (
  SELECT
    CAST(date_trunc('month', h."date") AS DATE) AS month,
    COALESCE(NULLIF(h.product_id, ''), '(unspecified)') AS product_id,
    COALESCE(NULLIF(h.app_mode, ''), 'unknown') AS app_mode,
    COALESCE(h.user_guid, '') <> '' AS authenticated,
    h.hits
  FROM connect_hits AS h, usage_window AS w
  WHERE h."date" >= w.first_month
)
SELECT
  hits.month,
  hits.product_id,
  hits.app_mode,
  hits.authenticated,
  CAST(COALESCE(sum(hits.hits), 0) AS DOUBLE) AS hits
FROM hits, usage_window AS w
WHERE hits.month BETWEEN w.first_month AND w.last_month
GROUP BY ALL
ORDER BY ALL
