-- Servers running per day, product and product_id, from curated heartbeats.
--
-- Hosts send a heartbeat roughly every 5 minutes. Time is cut into 5-minute
-- UTC windows, numbered floor(epoch / 300), 288 to a day. A host runs in the
-- window of its heartbeat and the next one, so a single late heartbeat does not
-- read as an outage. Rows with an empty or NULL host_name, or a NULL
-- timestamp, are ignored.
--
-- Heartbeats are read from the day before the window, so the first window has
-- its predecessor, through as_of. Each product_id is counted from its first
-- window to the window after its last one; a gap in between reads as 0. Days
-- run from first_month through the day before as_of, and nothing is counted
-- past the latest heartbeat of the product (Connect and Workbench separately),
-- so days the data does not reach yet get no rows. servers_min, servers_max and
-- servers_median are taken over each day's windows in the span.
WITH heartbeats AS (
  SELECT 'connect' AS product, h."date", h."timestamp", h.product_id, h.host_name
  FROM connect_heartbeats AS h
  UNION ALL
  SELECT 'workbench' AS product, h."date", h."timestamp", h.product_id, h.host_name
  FROM workbench_heartbeats AS h
),
beats AS (
  SELECT DISTINCT
    hb.product,
    COALESCE(NULLIF(hb.product_id, ''), '(unspecified)') AS product_id,
    hb.host_name,
    CAST(floor(epoch(hb."timestamp") / 300) AS BIGINT) AS slot
  FROM heartbeats AS hb, usage_window AS w
  WHERE
    hb."date" BETWEEN w.first_month - 1 AND w.as_of
    AND COALESCE(hb.host_name, '') <> ''
    AND hb."timestamp" IS NOT NULL
),
bounds AS (
  SELECT product, product_id, min(slot) AS first_slot, max(slot) AS last_slot
  FROM beats
  GROUP BY product, product_id
),
caps AS (
  -- The first window of first_month, and the last window counted: the end of
  -- the day before as_of or the latest heartbeat of the product
  SELECT
    b.product,
    (w.first_month - DATE '1970-01-01') * 288 AS first_slot,
    least((w.as_of - DATE '1970-01-01') * 288 - 1, max(b.last_slot)) AS last_slot
  FROM bounds AS b, usage_window AS w
  GROUP BY b.product, w.first_month, w.as_of
),
spans AS (
  SELECT
    b.product,
    b.product_id,
    greatest(b.first_slot, c.first_slot) AS start_slot,
    least(b.last_slot + 1, c.last_slot) AS end_slot
  FROM bounds AS b
  INNER JOIN caps AS c ON b.product = c.product
),
running AS (
  SELECT product, product_id, slot, count(*) AS servers
  FROM (
    SELECT product, product_id, host_name, slot FROM beats
    UNION
    SELECT product, product_id, host_name, slot + 1 AS slot FROM beats
  )
  GROUP BY product, product_id, slot
),
series AS (
  SELECT
    spans.product,
    spans.product_id,
    unnest(generate_series(spans.start_slot, spans.end_slot)) AS slot
  FROM spans
  WHERE spans.start_slot <= spans.end_slot
)
SELECT
  DATE '1970-01-01' + CAST(s.slot // 288 AS INTEGER) AS "date",
  s.product,
  s.product_id,
  CAST(min(COALESCE(r.servers, 0)) AS DOUBLE) AS servers_min,
  CAST(max(COALESCE(r.servers, 0)) AS DOUBLE) AS servers_max,
  CAST(median(COALESCE(r.servers, 0)) AS DOUBLE) AS servers_median
FROM series AS s
LEFT JOIN running AS r
  ON s.product = r.product AND s.product_id = r.product_id AND s.slot = r.slot
GROUP BY ALL
ORDER BY ALL
