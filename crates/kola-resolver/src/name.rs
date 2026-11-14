use kola_tree::node::Vis;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Binding<S> {
    pub sym: S,
    pub vis: Vis,
}

impl<S> Binding<S> {
    pub fn new(vis: Vis, sym: S) -> Self {
        Self { sym, vis }
    }

    pub fn map_sym<T>(self, f: impl FnOnce(S) -> T) -> Binding<T> {
        Binding {
            sym: f(self.sym),
            vis: self.vis,
        }
    }
}
