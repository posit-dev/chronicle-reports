-- Distinct active users per month, product and product_id: Connect users with
-- an authenticated content hit, and Workbench users who started a session.
WITH users AS (
  SELECT
    'connect' AS product,
    CAST(date_trunc('month', h."date") AS DATE) AS month,
    COALESCE(NULLIF(h.product_id, ''), '(unspecified)') AS product_id,
    h.user_guid
  FROM connect_hits AS h, usage_window AS w
  WHERE h."date" >= w.first_month AND COALESCE(h.user_guid, '') <> ''
  UNION ALL
  SELECT
    'workbench' AS product,
    CAST(date_trunc('month', s."date") AS DATE) AS month,
    COALESCE(NULLIF(s.product_id, ''), '(unspecified)') AS product_id,
    s.user_guid
  FROM workbench_sessions AS s, usage_window AS w
  WHERE s."date" >= w.first_month AND COALESCE(s.user_guid, '') <> ''
)
SELECT
  users.month,
  users.product,
  users.product_id,
  CAST(count(DISTINCT users.user_guid) AS DOUBLE) AS users
FROM users, usage_window AS w
WHERE users.month BETWEEN w.first_month AND w.last_month
GROUP BY users.month, users.product, users.product_id
ORDER BY ALL
