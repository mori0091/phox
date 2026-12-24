// ===== Kinds =====
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Kind {
    Fun(Box<Kind>, Box<Kind>),   // κ1 -> κ2
    Type,                        // τ
    // Row,                         // ρ
    // Nat,                         // ν
}

impl Kind {
    /// Kind of a declared type constructor with this many type parameters.
    pub(crate) fn for_type_parameters(count: usize) -> Self {
        (0..count).fold(Self::Type, |result, _| {
            Self::Fun(Box::new(Self::Type), Box::new(result))
        })
    }
}
