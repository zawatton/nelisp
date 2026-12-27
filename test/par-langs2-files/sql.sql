-- Schema and queries used by the par-langs2 comparison (written for the
-- tests: the GNU Emacs tree ships no SQL sample).
CREATE TABLE author (
    id          INTEGER PRIMARY KEY,
    name        VARCHAR(80) NOT NULL,
    born        DATE DEFAULT NULL
);

CREATE TABLE book (
    id          INTEGER PRIMARY KEY,
    author_id   INTEGER REFERENCES author (id),
    title       TEXT NOT NULL,
    price       NUMERIC(8, 2) CHECK (price > 0)
);

CREATE OR REPLACE VIEW priced AS
SELECT a.name, b.title, b.price
  FROM author a
  JOIN book b ON b.author_id = a.id
 WHERE b.price IS NOT NULL
 ORDER BY a.name, b.price DESC;

/* A stored function
   with a block comment. */
CREATE FUNCTION total_price(who INTEGER) RETURNS NUMERIC AS $$
BEGIN
  IF who IS NULL THEN
    RETURN 0;
  END IF;
  RETURN (SELECT SUM(price) FROM book WHERE author_id = who);
END;
$$ LANGUAGE plpgsql;

INSERT INTO author (id, name) VALUES (1, 'O''Brien'), (2, "quoted");
UPDATE book SET price = price * 1.1 WHERE title LIKE '%lisp%';
DELETE FROM book WHERE id = 3;
