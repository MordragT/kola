# Kola for Zed

Open `.kl` files in Zed with Kola comment shortcuts, bracket pairing, and
four-space indentation. The `kola-ls` language server adds semantic highlighting
and reports syntax errors as you edit.

## Install from source

1. Clone the Kola repository.
2. In Zed, run `zed: install dev extension` from the command palette and select
   `crates/kola-zed-ext` inside the checkout.
3. Open a `.kl` file. Zed should show **Kola** as the language mode.

For Rust toolchain setup, see [Zed's guide to developing extensions](https://zed.dev/docs/extensions/developing-extensions#developing-an-extension-locally).

## Language server

The extension uses the first server it finds in this order.

1. `kola-ls` on the worktree's `PATH`.
2. The executable named by `KOLA_LANGUAGE_SERVER` in the worktree's shell environment.
3. A matching binary asset from the latest stable [Kola release](https://github.com/MordragT/kola/releases), downloaded for your platform.

To use a local build, run `cargo build -p kola-ls` from the workspace root.
Put `target/debug` on the worktree's `PATH`, or set `KOLA_LANGUAGE_SERVER`
to the absolute path of the built executable. If the server does not start,
run `zed: open log` and look for `kola-ls`.

## Try it

Save this as `example.kl` and open it in Zed.

```kola
{ main = let answer = 42 in answer }
```

With `kola-ls` running, the editor can highlight the keywords, variable, and
number. Delete the closing `}` to see a syntax diagnostic before saving.
