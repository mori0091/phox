//! Immutable source snapshots and validated byte ranges.
use std::collections::HashMap;
use std::fmt;
use std::num::NonZeroU64;
use std::path::PathBuf;
use std::rc::Rc;
use std::sync::atomic::{AtomicU64, Ordering};

/// Identifies one snapshot within the current process.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct SourceId(NonZeroU64);

static LAST_SOURCE_ID: AtomicU64 = AtomicU64::new(0);

fn allocate_id(counter: &AtomicU64) -> Result<SourceId, SourceIdExhausted> {
    let previous = counter
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |last| {
            last.checked_add(1)
        })
        .map_err(|_| SourceIdExhausted)?;
    Ok(SourceId(NonZeroU64::new(previous + 1).unwrap()))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SourceIdExhausted;

impl fmt::Display for SourceIdExhausted {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("source IDs exhausted")
    }
}

impl std::error::Error for SourceIdExhausted {}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SourceOrigin {
    File(PathBuf),
    Repl { submission: u64 },
    Builtin { name: &'static str },
    Stdin,
    Api,
}

#[derive(Clone, Debug)]
pub struct SourceSnapshot {
    origin: SourceOrigin,
    text: Rc<str>,
}

impl SourceSnapshot {
    pub fn origin(&self) -> &SourceOrigin {
        &self.origin
    }

    pub fn text(&self) -> &str {
        &self.text
    }
}

/// An ordered half-open byte range, relative to a source.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Span {
    start: usize,
    end: usize,
}

impl Span {
    pub fn new(start: usize, end: usize) -> Option<Self> {
        (start <= end).then_some(Self { start, end })
    }

    pub fn start(self) -> usize {
        self.start
    }

    pub fn end(self) -> usize {
        self.end
    }
}

/// A byte range validated against an immutable snapshot at construction.
/// The snapshot may subsequently be removed from a map.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct SourceSpan {
    source: SourceId,
    range: Span,
}

impl SourceSpan {
    pub fn source(self) -> SourceId {
        self.source
    }

    pub fn range(self) -> Span {
        self.range
    }
}

#[derive(Debug, Default)]
pub struct SourceMap {
    snapshots: HashMap<SourceId, SourceSnapshot>,
}

impl SourceMap {
    pub fn register(
        &mut self,
        origin: SourceOrigin,
        text: Rc<str>,
    ) -> Result<SourceId, SourceIdExhausted> {
        let id = allocate_id(&LAST_SOURCE_ID)?;
        self.snapshots.insert(id, SourceSnapshot { origin, text });
        Ok(id)
    }

    pub fn get(&self, id: SourceId) -> Option<&SourceSnapshot> {
        self.snapshots.get(&id)
    }

    pub fn span(&self, id: SourceId, range: Span) -> Option<SourceSpan> {
        self.get(id)?.text().get(range.start..range.end)?;
        Some(SourceSpan { source: id, range })
    }

    pub fn slice(&self, at: SourceSpan) -> Option<&str> {
        self.get(at.source)?
            .text()
            .get(at.range.start..at.range.end)
    }

    pub fn remove(&mut self, id: SourceId) -> Option<SourceSnapshot> {
        self.snapshots.remove(&id)
    }

    #[cfg(test)]
    pub(crate) fn entries(&self) -> impl Iterator<Item = (SourceId, &SourceSnapshot)> {
        self.snapshots.iter().map(|(&id, snapshot)| (id, snapshot))
    }

    pub(crate) fn share_selected(&mut self, other: &Self, id: SourceId) {
        self.snapshots.entry(id).or_insert_with(|| {
            other.get(id).expect("error refers to a registered source").clone()
        });
    }

    pub(crate) fn take_selected(&mut self, ids: impl IntoIterator<Item = SourceId>) -> Self {
        let snapshots = ids
            .into_iter()
            .filter_map(|id| self.remove(id).map(|snapshot| (id, snapshot)))
            .collect();
        Self { snapshots }
    }

    #[cfg(feature = "test-fixtures")]
    pub(crate) fn capture_fixture(&self) -> SourceMapFixture {
        SourceMapFixture(
            self.snapshots
                .iter()
                .map(|(&id, snapshot)| (id, snapshot.origin.clone(), snapshot.text().to_owned()))
                .collect(),
        )
    }
}

/// Detached storage for the process-wide boot fixture. Engine-local Rc
/// handles are reconstructed on the restoring thread.
#[cfg(feature = "test-fixtures")]
pub(crate) struct SourceMapFixture(Vec<(SourceId, SourceOrigin, String)>);

#[cfg(feature = "test-fixtures")]
impl SourceMapFixture {
    pub(crate) fn restore(&self) -> SourceMap {
        let snapshots = self
            .0
            .iter()
            .map(|(id, origin, text)| {
                (
                    *id,
                    SourceSnapshot {
                        origin: origin.clone(),
                        text: Rc::from(text.as_str()),
                    },
                )
            })
            .collect();
        SourceMap { snapshots }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashSet;
    use std::sync::Barrier;
    use std::thread;

    #[test]
    fn registrations_distinguish_versions_duplicates_and_maps() {
        let origin = SourceOrigin::File("example.phox".into());
        let mut first = SourceMap::default();
        let old = first.register(origin.clone(), Rc::from("old")).unwrap();
        let duplicate = first.register(origin.clone(), Rc::from("old")).unwrap();
        let new = first.register(origin.clone(), Rc::from("new")).unwrap();
        let mut second = SourceMap::default();
        let foreign = second.register(origin.clone(), Rc::from("old")).unwrap();

        assert_eq!(HashSet::from([old, duplicate, new, foreign]).len(), 4);
        assert_eq!(first.get(old).unwrap().origin(), &origin);
        assert_eq!(first.get(old).unwrap().text(), "old");
        assert_eq!(first.get(new).unwrap().text(), "new");
        assert!(first.get(foreign).is_none());
        assert!(second.span(old, Span::new(0, 0).unwrap()).is_none());
    }

    #[test]
    fn concurrent_registrations_allocate_distinct_ids() {
        let barrier = Barrier::new(4);
        let ids = thread::scope(|scope| {
            let workers: Vec<_> = (0..4)
                .map(|_| {
                    scope.spawn(|| {
                        let mut map = SourceMap::default();
                        barrier.wait();
                        (0..32)
                            .map(|_| map.register(SourceOrigin::Api, Rc::from("")).unwrap())
                            .collect::<Vec<_>>()
                    })
                })
                .collect();
            workers
                .into_iter()
                .flat_map(|worker| worker.join().unwrap())
                .collect::<HashSet<_>>()
        });
        assert_eq!(ids.len(), 128);
    }

    #[test]
    fn exhausts_ids_without_wrapping() {
        let counter = AtomicU64::new(u64::MAX - 1);
        assert_eq!(allocate_id(&counter).unwrap().0.get(), u64::MAX);
        assert_eq!(allocate_id(&counter), Err(SourceIdExhausted));
        assert_eq!(allocate_id(&counter), Err(SourceIdExhausted));
    }

    #[test]
    fn validates_utf8_ranges_and_empty_intervals() {
        let mut map = SourceMap::default();
        let id = map.register(SourceOrigin::Stdin, Rc::from("a猫b")).unwrap();
        for (start, end, expected) in [(0, 1, "a"), (1, 4, "猫"), (0, 0, ""), (5, 5, "")] {
            let range = Span::new(start, end).unwrap();
            let at = map.span(id, range).unwrap();
            assert_eq!((at.source(), at.range()), (id, range));
            assert_eq!(map.slice(at), Some(expected));
        }
        assert!(Span::new(4, 1).is_none());
        for (start, end) in [(0, 6), (6, 6), (2, 4), (1, 3), (2, 2)] {
            assert!(map.span(id, Span::new(start, end).unwrap()).is_none());
        }
        let empty = map.register(SourceOrigin::Api, Rc::from("")).unwrap();
        let at = map.span(empty, Span::new(0, 0).unwrap()).unwrap();
        assert_eq!(map.slice(at), Some(""));
    }

    #[test]
    fn transfer_moves_only_selected_snapshots_without_copying_text() {
        let mut map = SourceMap::default();
        let origin = SourceOrigin::File("selected.phx".into());
        let body: Rc<str> = Rc::from("selected");
        let id = map.register(origin.clone(), body.clone()).unwrap();
        let keep = map.register(SourceOrigin::Api, Rc::from("keep")).unwrap();
        let at = map.span(id, Span::new(0, 8).unwrap()).unwrap();
        let selected = map.take_selected([id, id]);
        assert!(map.get(id).is_none());
        assert_eq!(map.get(keep).unwrap().text(), "keep");
        let moved = selected.get(id).unwrap();
        assert_eq!(moved.origin(), &origin);
        assert!(Rc::ptr_eq(&moved.text, &body));
        assert_eq!(selected.slice(at), Some("selected"));
        assert!(selected.get(keep).is_none());
    }

    #[test]
    fn removal_invalidates_only_the_removed_snapshot_in_this_map() {
        let mut map = SourceMap::default();
        let removed = map.register(SourceOrigin::Api, Rc::from("old")).unwrap();
        let retained = map.register(SourceOrigin::Api, Rc::from("keep")).unwrap();
        let at = map.span(removed, Span::new(0, 3).unwrap()).unwrap();

        assert_eq!(map.remove(removed).unwrap().text(), "old");
        assert!(map.remove(removed).is_none());
        assert!(map.get(removed).is_none());
        assert!(map.span(removed, at.range()).is_none());
        assert!(map.slice(at).is_none());
        assert_eq!(map.get(retained).unwrap().text(), "keep");
        let next = map.register(SourceOrigin::Api, Rc::from("old")).unwrap();
        assert_ne!(next, removed);
    }
}
