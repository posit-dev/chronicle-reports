-- Workbench sessions started per month, product_id and IDE (session_type).
WITH sessions AS (
  SELECT
    CAST(date_trunc('month', s."date") AS DATE) AS month,
    COALESCE(NULLIF(s.product_id, ''), '(unspecified)') AS product_id,
    COALESCE(NULLIF(s.session_type, ''), 'unknown') AS session_type,
    s.sessions_started
  FROM workbench_sessions AS s, usage_window AS w
  WHERE s."date" >= w.first_month AND COALESCE(s.user_guid, '') <> ''
)
SELECT
  sessions.month,
  sessions.product_id,
  sessions.session_type,
  CAST(COALESCE(sum(sessions.sessions_started), 0) AS DOUBLE) AS sessions
FROM sessions, usage_window AS w
WHERE sessions.month BETWEEN w.first_month AND w.last_month
GROUP BY ALL
ORDER BY ALL
