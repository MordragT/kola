# kola-interner

Store repeated strings or UTF-8 paths once and refer to them by compact, copyable
keys. This lets data structures share and compare names cheaply while keeping
the original text available for output.

## How it works

The interner looks up the incoming value by hash and checks equality against
stored values. If it finds a match, it returns the existing key. Otherwise, it
stores an owned value and uses its position as the new key.

Use `lookup` to check whether a value has been interned, and `get` to recover a
value from its key. Keep the table alongside the keys it issued so those keys
can be interpreted later. Separate tables can assign equal keys to different
values.

## Example

```rust
use kola_interner::{StrInterner, ext::InternerExt};

let mut names = StrInterner::default();
let port = names.intern("port");

assert_eq!(names.intern(String::from("port")), port);
assert_eq!(names.lookup("host"), None);
assert_eq!(names.len(), 1);
assert_eq!(names.get(port), Some("port"));
assert_eq!(names.with(&port).to_string(), "port");
```
