-- Find active users
SELECT u.id, u.name, COUNT(o.id) AS orders, SUM(o.total) * 1.2 AS gross
FROM users AS u
LEFT JOIN orders o ON o.user_id = u.id AND o.status <> 'cancelled'
WHERE u.created_at >= DATE '2024-01-01'
  AND u.email LIKE '%@example.com'
  AND u.id NOT IN (SELECT user_id FROM bans)
GROUP BY u.id, u.name
HAVING COUNT(o.id) > 5
ORDER BY gross DESC
LIMIT 10;
/* create table */
CREATE TABLE IF NOT EXISTS items (
  id INTEGER PRIMARY KEY,
  label VARCHAR(255) NOT NULL DEFAULT "none",
  price NUMERIC(10, 2)
);
INSERT INTO items (label, price) VALUES ('pen', 1.50), ('book', 12);
UPDATE items SET price = price - 0.5 WHERE id = 1;
