# kola-relations

`kola-relations` lets Rust code build typed queries over rows and the IDs that
connect them. A query can filter rows, follow references, and join data from
separate stores. Kola's syntax tree is one use of these primitives.

## How it works

Build a query by composing steps. A filter tests the current row. A projection
follows an ID stored in that row and makes the referenced row the new target.
A join uses the current ID to look up related data.

Run the plan with a store and one or more starting IDs. The query's type tracks
which kind of row it reaches and whether it can return an absent result.

## Example

Suppose each order stores a customer ID, and email addresses live in a
separate table keyed by customer ID. This query starts with orders, keeps the
open ones, and returns their customers with any recorded email address.

```rust
let plan = query::<Order>()
    .filter(|order| order.is_open)
    .project(|order| order.customer)
    .left_join::<Email>();

let tables = (&store, &emails);
for (customer_id, (customer, email)) in plan.iter_rows(&tables, order_ids).flatten() {
    // email is Option<&Email>
}
```

The filter yields no result for a closed order, which `.flatten()` skips.
The left join keeps a customer with no email address and puts `None` in the
email field.
