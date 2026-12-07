CREATE TABLE products (
  id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  name varchar(100) NOT NULL,
  price numeric(10, 2) NOT NULL,
  tags text,
  stock int NOT NULL DEFAULT 0,
  created_at timestamptz NOT NULL DEFAULT now(),
  metadata jsonb
);

CREATE TABLE customers (
  id serial PRIMARY KEY,
  email text NOT NULL UNIQUE,
  "type" text NOT NULL DEFAULT 'regular',
  "Display Name" text
);

CREATE TABLE orders (
  id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
  customer_id int NOT NULL REFERENCES customers (id),
  product_id bigint NOT NULL REFERENCES products (id),
  quantity int2 NOT NULL,
  ordered_on date NOT NULL DEFAULT CURRENT_DATE
);

CREATE SCHEMA billing;

CREATE TABLE billing.invoices (
  id bigserial PRIMARY KEY,
  order_id uuid NOT NULL,
  total numeric NOT NULL,
  paid boolean NOT NULL DEFAULT false
);
