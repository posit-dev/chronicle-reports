-- Connect content deployments per month, product_id and app_mode. Every
-- publish event counts, so a redeploy counts again; unique_content counts each
-- content item once. A content item's app_mode comes from its most recent
-- snapshot in the window, and is "unknown" for content in no snapshot.
WITH published AS (
  SELECT p."timestamp", p.product_id, p.content_guid
  FROM connect_published AS p, usage_window AS w
  WHERE p."timestamp" >= w.first_month
),
latest AS (
  SELECT c.product_id, c.guid, c.app_mode
  FROM connect_contents AS c, usage_window AS w
  WHERE c."timestamp" >= w.first_month
    AND c.guid IN (SELECT content_guid FROM published)
  QUALIFY row_number() OVER (
    PARTITION BY c.product_id, c.guid
    ORDER BY c."timestamp" DESC, c.app_mode
  ) = 1
),
deployments AS (
  SELECT
    CAST(date_trunc('month', p."timestamp") AS DATE) AS month,
    COALESCE(NULLIF(p.product_id, ''), '(unspecified)') AS product_id,
    COALESCE(NULLIF(l.app_mode, ''), 'unknown') AS app_mode,
    p.content_guid
  FROM published AS p
  LEFT JOIN latest AS l
    -- A missing product_id matches a missing one, as in the snapshots
    ON p.product_id IS NOT DISTINCT FROM l.product_id
    AND p.content_guid = l.guid
)
SELECT
  deployments.month,
  deployments.product_id,
  deployments.app_mode,
  CAST(count(*) AS DOUBLE) AS deployments,
  CAST(count(DISTINCT deployments.content_guid) AS DOUBLE) AS unique_content
FROM deployments, usage_window AS w
WHERE deployments.month BETWEEN w.first_month AND w.last_month
GROUP BY deployments.month, deployments.product_id, deployments.app_mode
ORDER BY ALL
