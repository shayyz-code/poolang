//! Runtime values (reference §2, §4.3, §4.4 and §7.1).
//!
//! Every value behaves like a value: a copy never changes when another copy
//! does. Strings, vecs and maps share their storage through [`Rc`] and copy
//! it on write with [`Rc::make_mut`], so a copy is cheap until one side
//! changes. Values cannot form cycles, because a value can only contain
//! values that existed before it.
//!
//! Values can still nest arbitrarily deep, for example a vec built by
//! `v = [v];` in a loop. Dropping, comparing and displaying a value therefore
//! walk it with an explicit stack instead of recursion, so no value can
//! overflow the Rust stack.

use super::display;
use std::collections::{HashMap, HashSet};
use std::fmt;
use std::mem;
use std::rc::Rc;

/// A PooLang value.
///
/// `Clone` is cheap: strings, vecs and maps are reference counted, and
/// changing a shared one copies it first (copy on write).
///
/// [`fmt::Display`] writes the display form of §7.1, which `print` uses:
/// strings print raw at the top level and JSON-quoted inside collections.
/// [`fmt::Debug`] writes the same form with top-level strings quoted too.
///
/// ```
/// use poo::runtime::{OrderedMap, Value};
/// use std::rc::Rc;
///
/// let mut map = OrderedMap::new();
/// map.insert("name".into(), Value::from("Ada"));
/// map.insert("scores".into(), Value::from(vec![Value::Int(1), Value::Float(2.0)]));
/// let value = Value::Map(Rc::new(map));
///
/// assert_eq!(value.to_string(), r#"{"name": "Ada", "scores": [1, 2.0]}"#);
/// assert_eq!(value.type_name(), "map");
/// ```
#[derive(Clone)]
#[non_exhaustive]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    /// A string. It is an `Rc<String>` rather than an `Rc<str>` so that
    /// `s += t` can append in place when `s` holds the only reference.
    Str(Rc<String>),
    Vec(Rc<Vec<Value>>),
    Map(Rc<OrderedMap>),
    Range(RangeValue),
    Func(FuncRef),
}

impl Value {
    /// The type name that `type_of` returns (§7.1): `"null"`, `"bool"`,
    /// `"int"`, `"float"`, `"str"`, `"vec"`, `"map"`, `"range"` or `"poof"`.
    pub const fn type_name(&self) -> &'static str {
        match self {
            Value::Null => "null",
            Value::Bool(_) => "bool",
            Value::Int(_) => "int",
            Value::Float(_) => "float",
            Value::Str(_) => "str",
            Value::Vec(_) => "vec",
            Value::Map(_) => "map",
            Value::Range(_) => "range",
            Value::Func(_) => "poof",
        }
    }

    /// `self == other` under the rules of §4.3.
    ///
    /// The rules apply in order:
    ///
    /// 1. Any value equals `null` only if it is `null` itself, so a function
    ///    can be compared with `null`.
    /// 2. An operand that is a function value, or holds one at any depth, is
    ///    an error, whatever the other elements are.
    /// 3. Operands of different types are an error.
    /// 4. Numbers, booleans and strings compare by value (so `NaN` is not
    ///    equal to itself), vecs element by element, maps by key set and
    ///    values (ignoring key order), and ranges by start, end, step and
    ///    direction. Inside a collection, elements of different types are
    ///    simply unequal: `[1] == [1.0]` is `false`.
    ///
    /// ```
    /// use poo::runtime::{EqualityError, Value};
    ///
    /// let one = Value::Int(1);
    /// assert_eq!(one.equals(&Value::Int(1)), Ok(true));
    /// assert_eq!(one.equals(&Value::Null), Ok(false));
    /// assert_eq!(
    ///     one.equals(&Value::Float(1.0)),
    ///     Err(EqualityError::TypeMismatch { left: "int", right: "float" })
    /// );
    /// let ints = Value::from(vec![Value::Int(1)]);
    /// let floats = Value::from(vec![Value::Float(1.0)]);
    /// assert_eq!(ints.equals(&floats), Ok(false));
    /// ```
    pub fn equals(&self, other: &Value) -> Result<bool, EqualityError> {
        if matches!(self, Value::Null) || matches!(other, Value::Null) {
            return Ok(matches!(self, Value::Null) && matches!(other, Value::Null));
        }
        if self.holds_function() || other.holds_function() {
            return Err(EqualityError::Functions);
        }
        if self.type_name() != other.type_name() {
            return Err(EqualityError::TypeMismatch {
                left: self.type_name(),
                right: other.type_name(),
            });
        }
        if let Some(equal) = scalar_equals(self, other) {
            return Ok(equal);
        }
        // Pairs of collections already expanded. Values can share storage,
        // so without this a vec built by `v = [v, v]` would be walked once
        // per path through it, which is exponential in its depth.
        let mut expanded: HashSet<(*const (), *const ())> = HashSet::new();
        let mut pending: Vec<(&Value, &Value)> = vec![(self, other)];
        while let Some((left, right)) = pending.pop() {
            let equal = match (left, right) {
                (Value::Vec(a), Value::Vec(b)) if a.len() == b.len() => {
                    if expanded.insert((Rc::as_ptr(a).cast(), Rc::as_ptr(b).cast())) {
                        pending.extend(a.iter().zip(b.iter()).rev());
                    }
                    true
                }
                (Value::Map(a), Value::Map(b)) if a.len() == b.len() => {
                    if expanded.insert((Rc::as_ptr(a).cast(), Rc::as_ptr(b).cast())) {
                        let start = pending.len();
                        for (key, value) in a.iter() {
                            match b.get(key) {
                                Some(other) => pending.push((value, other)),
                                None => return Ok(false),
                            }
                        }
                        if let Some(added) = pending.get_mut(start..) {
                            added.reverse();
                        }
                    }
                    true
                }
                (Value::Vec(_) | Value::Map(_), _) | (_, Value::Vec(_) | Value::Map(_)) => false,
                // Ruled out above: neither operand holds a function.
                (Value::Func(_), _) | (_, Value::Func(_)) => return Err(EqualityError::Functions),
                _ => scalar_equals(left, right).unwrap_or(false),
            };
            if !equal {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Whether this value is a function value or holds one at any depth.
    /// Storage that the value shares is walked once, and a scalar is
    /// checked without allocating.
    fn holds_function(&self) -> bool {
        match self {
            Value::Func(_) => return true,
            Value::Vec(_) | Value::Map(_) => {}
            _ => return false,
        }
        let mut seen: HashSet<*const ()> = HashSet::new();
        let mut pending = vec![self];
        while let Some(value) = pending.pop() {
            match value {
                Value::Func(_) => return true,
                Value::Vec(items) if seen.insert(Rc::as_ptr(items).cast()) => {
                    pending.extend(items.iter());
                }
                Value::Map(map) if seen.insert(Rc::as_ptr(map).cast()) => {
                    pending.extend(map.values());
                }
                _ => {}
            }
        }
        false
    }
}

/// `left == right` for two values that are not collections, or `None` if
/// either is a vec or a map. Values of different types are unequal.
fn scalar_equals(left: &Value, right: &Value) -> Option<bool> {
    Some(match (left, right) {
        (Value::Vec(_) | Value::Map(_), _) | (_, Value::Vec(_) | Value::Map(_)) => return None,
        (Value::Null, Value::Null) => true,
        (Value::Bool(a), Value::Bool(b)) => a == b,
        (Value::Int(a), Value::Int(b)) => a == b,
        (Value::Float(a), Value::Float(b)) => a == b,
        (Value::Str(a), Value::Str(b)) => a == b,
        (Value::Range(a), Value::Range(b)) => a == b,
        _ => false,
    })
}

/// Why two values cannot be compared with `==` (§4.3).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum EqualityError {
    /// The operands are non-null values of different types, such as `1` and
    /// `1.0`. The fields are their [`Value::type_name`]s.
    TypeMismatch {
        left: &'static str,
        right: &'static str,
    },
    /// An operand is a function value or holds one, and neither is `null`.
    Functions,
}

/// Drops nested vecs and maps with an explicit stack, so dropping a deeply
/// nested value cannot overflow the Rust stack. Only storage that this value
/// owns alone is taken apart; shared storage just loses one reference.
impl Drop for Value {
    fn drop(&mut self) {
        let mut stack = match self {
            Value::Vec(items) => match Rc::get_mut(items) {
                Some(items) if !items.is_empty() => mem::take(items),
                _ => return,
            },
            Value::Map(map) => match Rc::get_mut(map) {
                Some(map) if !map.is_empty() => map.take_values(),
                _ => return,
            },
            _ => return,
        };
        while let Some(mut value) = stack.pop() {
            match &mut value {
                Value::Vec(items) => {
                    if let Some(items) = Rc::get_mut(items) {
                        stack.append(items);
                    }
                }
                Value::Map(map) => {
                    if let Some(map) = Rc::get_mut(map) {
                        stack.extend(map.take_values());
                    }
                }
                _ => {}
            }
            // `value` is dropped here. Its children were moved to `stack`,
            // so its own `drop` has nothing left to walk.
        }
    }
}

/// The display form of §7.1: what `print` writes.
impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        display::write_value(f, self, false)
    }
}

/// The display form with top-level strings quoted as well, so `"1"` and `1`
/// differ.
impl fmt::Debug for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        display::write_value(f, self, true)
    }
}

impl From<bool> for Value {
    fn from(value: bool) -> Value {
        Value::Bool(value)
    }
}

impl From<i64> for Value {
    fn from(value: i64) -> Value {
        Value::Int(value)
    }
}

impl From<f64> for Value {
    fn from(value: f64) -> Value {
        Value::Float(value)
    }
}

impl From<&str> for Value {
    fn from(value: &str) -> Value {
        Value::Str(Rc::new(value.to_string()))
    }
}

impl From<String> for Value {
    fn from(value: String) -> Value {
        Value::Str(Rc::new(value))
    }
}

impl From<Vec<Value>> for Value {
    fn from(items: Vec<Value>) -> Value {
        Value::Vec(Rc::new(items))
    }
}

impl From<OrderedMap> for Value {
    fn from(map: OrderedMap) -> Value {
        Value::Map(Rc::new(map))
    }
}

impl From<RangeValue> for Value {
    fn from(range: RangeValue) -> Value {
        Value::Range(range)
    }
}

/// A string-keyed map that remembers insertion order (§2).
///
/// Entries live in a vec in insertion order, which is the only order that
/// iteration and display use. A hash index from key to position makes
/// lookups fast; it is never iterated, so its arbitrary order can never
/// reach a script. Replacing the value of an existing key keeps its
/// position, and removing a key keeps the order of the others.
///
/// Removing an entry leaves an empty slot, so a removal takes constant
/// time. The slots are compacted once more than half of them are empty.
///
/// ```
/// use poo::runtime::{OrderedMap, Value};
///
/// let mut map = OrderedMap::new();
/// map.insert("b".into(), Value::Int(1));
/// map.insert("a".into(), Value::Int(2));
/// map.insert("b".into(), Value::Int(3));
/// assert_eq!(map.keys().collect::<Vec<_>>(), ["b", "a"]);
/// assert_eq!(map.remove("b").map(|value| value.to_string()), Some("3".to_string()));
/// assert_eq!(map.keys().collect::<Vec<_>>(), ["a"]);
/// ```
#[derive(Clone, Default)]
pub struct OrderedMap {
    /// The entries in insertion order. `None` is the slot of a removed
    /// entry.
    slots: Vec<Option<(Rc<str>, Value)>>,
    /// The slot of each key. Never iterated. Its length is the number of
    /// entries.
    index: HashMap<Rc<str>, usize>,
}

impl OrderedMap {
    /// An empty map.
    pub fn new() -> OrderedMap {
        OrderedMap::default()
    }

    /// The number of entries.
    pub fn len(&self) -> usize {
        self.index.len()
    }

    /// Whether the map has no entries.
    pub fn is_empty(&self) -> bool {
        self.index.is_empty()
    }

    /// Whether `key` is in the map.
    pub fn contains_key(&self, key: &str) -> bool {
        self.index.contains_key(key)
    }

    /// The value of `key`, if present.
    pub fn get(&self, key: &str) -> Option<&Value> {
        let slot = *self.index.get(key)?;
        self.slots.get(slot)?.as_ref().map(|(_, value)| value)
    }

    /// The value of `key` for changing in place, if present.
    pub fn get_mut(&mut self, key: &str) -> Option<&mut Value> {
        let slot = *self.index.get(key)?;
        self.slots.get_mut(slot)?.as_mut().map(|(_, value)| value)
    }

    /// Sets `key` to `value` and returns the previous value. A new key goes
    /// at the end; an existing key keeps its position.
    pub fn insert(&mut self, key: Rc<str>, value: Value) -> Option<Value> {
        if let Some(slot) = self.get_mut(&key) {
            return Some(mem::replace(slot, value));
        }
        self.index.insert(Rc::clone(&key), self.slots.len());
        self.slots.push(Some((key, value)));
        None
    }

    /// The value of `key` for changing in place, inserting `null` at the
    /// end first if the key is missing. `None` only if the map's index and
    /// slots disagree, which they never do.
    #[expect(dead_code, reason = "the evaluator assigns map keys")]
    pub(crate) fn slot(&mut self, key: &str) -> Option<&mut Value> {
        let slot = match self.index.get(key) {
            Some(&slot) => slot,
            None => {
                let slot = self.slots.len();
                let key: Rc<str> = Rc::from(key);
                self.index.insert(Rc::clone(&key), slot);
                self.slots.push(Some((key, Value::Null)));
                slot
            }
        };
        self.slots.get_mut(slot)?.as_mut().map(|(_, value)| value)
    }

    /// Removes `key` and returns its value. The other entries keep their
    /// order.
    pub fn remove(&mut self, key: &str) -> Option<Value> {
        let slot = self.index.remove(key)?;
        let (_, value) = self.slots.get_mut(slot)?.take()?;
        if self.slots.len() > 2 * self.index.len() {
            self.compact();
        }
        Some(value)
    }

    /// Drops the empty slots and moves every entry to its new slot.
    fn compact(&mut self) {
        self.slots.retain(Option::is_some);
        for (slot, entry) in self.slots.iter().enumerate() {
            if let Some((key, _)) = entry
                && let Some(position) = self.index.get_mut(key)
            {
                *position = slot;
            }
        }
    }

    /// Removes every entry.
    pub fn clear(&mut self) {
        self.slots.clear();
        self.index.clear();
    }

    /// The entries in insertion order.
    pub fn iter(&self) -> impl ExactSizeIterator<Item = (&str, &Value)> + DoubleEndedIterator {
        self.entries().map(|(key, value)| (&**key, value))
    }

    /// The keys in insertion order.
    pub fn keys(&self) -> impl ExactSizeIterator<Item = &str> + DoubleEndedIterator {
        self.entries().map(|(key, _)| &**key)
    }

    /// The values in insertion order.
    pub fn values(&self) -> impl ExactSizeIterator<Item = &Value> + DoubleEndedIterator {
        self.entries().map(|(_, value)| value)
    }

    /// The entries in insertion order, with their keys as shared strings.
    pub(crate) fn entries(&self) -> Entries<'_> {
        Entries {
            slots: self.slots.iter(),
            remaining: self.index.len(),
        }
    }

    /// The slots in insertion order, `None` for a removed entry. A slot's
    /// position stays valid until the map changes.
    #[expect(dead_code, reason = "the evaluator iterates map keys")]
    pub(crate) fn slots(&self) -> &[Option<(Rc<str>, Value)>] {
        &self.slots
    }

    /// Empties the map and returns its values, for [`Value`]'s `drop`.
    fn take_values(&mut self) -> Vec<Value> {
        self.index.clear();
        mem::take(&mut self.slots)
            .into_iter()
            .flatten()
            .map(|(_, value)| value)
            .collect()
    }
}

/// The map's display form, such as `{"a": 1}`.
impl fmt::Debug for OrderedMap {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        display::write_map(f, self)
    }
}

/// The entries of an [`OrderedMap`] in insertion order.
#[derive(Clone)]
pub(crate) struct Entries<'a> {
    slots: std::slice::Iter<'a, Option<(Rc<str>, Value)>>,
    /// The entries not yet returned.
    remaining: usize,
}

impl<'a> Iterator for Entries<'a> {
    type Item = &'a (Rc<str>, Value);

    fn next(&mut self) -> Option<Self::Item> {
        let entry = self.slots.by_ref().find_map(Option::as_ref)?;
        self.remaining = self.remaining.saturating_sub(1);
        Some(entry)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.remaining, Some(self.remaining))
    }
}

impl DoubleEndedIterator for Entries<'_> {
    fn next_back(&mut self) -> Option<Self::Item> {
        let entry = self.slots.by_ref().rev().find_map(Option::as_ref)?;
        self.remaining = self.remaining.saturating_sub(1);
        Some(entry)
    }
}

impl ExactSizeIterator for Entries<'_> {}

/// An integer range (§4.4): `start..end`, optionally with a step and
/// reversed by the range methods.
///
/// A range is half-open: it holds `start`, `start + step`, … while below
/// `end`, and is empty if `start >= end`. A reversed range holds the same
/// integers from the last down to the first.
///
/// ```
/// use poo::runtime::RangeValue;
///
/// let range = RangeValue::new(0, 10);
/// assert_eq!(range.iter().collect::<Vec<_>>(), [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
/// let stepped = range.with_step(4).unwrap().rev();
/// assert_eq!(stepped.iter().collect::<Vec<_>>(), [8, 4, 0]);
/// assert_eq!(stepped.to_string(), "(0..10).step(4).rev()");
/// assert_eq!(range.with_step(0), None);
/// ```
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RangeValue {
    start: i64,
    end: i64,
    /// The distance between elements, at least 1.
    step: i64,
    /// Whether iteration runs from the last element down to the first.
    reversed: bool,
}

impl RangeValue {
    /// `start..end`: step 1, not reversed.
    pub const fn new(start: i64, end: i64) -> RangeValue {
        RangeValue {
            start,
            end,
            step: 1,
            reversed: false,
        }
    }

    /// This range with the distance `step` between its elements, or `None`
    /// if `step` is not positive.
    pub const fn with_step(self, step: i64) -> Option<RangeValue> {
        if step < 1 {
            return None;
        }
        Some(RangeValue { step, ..self })
    }

    /// This range iterated in the other direction. Reversing twice gives
    /// the original range.
    pub const fn rev(self) -> RangeValue {
        RangeValue {
            reversed: !self.reversed,
            ..self
        }
    }

    /// The first bound, which the range includes unless it is empty.
    pub const fn start(&self) -> i64 {
        self.start
    }

    /// The bound that the range stops before.
    pub const fn end(&self) -> i64 {
        self.end
    }

    /// The distance between elements, at least 1.
    pub const fn step(&self) -> i64 {
        self.step
    }

    /// Whether iteration runs from the last element down to the first.
    pub const fn is_reversed(&self) -> bool {
        self.reversed
    }

    /// The number of integers in the range.
    pub fn len(&self) -> u64 {
        let span = i128::from(self.end) - i128::from(self.start);
        if span <= 0 {
            return 0;
        }
        let step = i128::from(self.step.max(1));
        u64::try_from((span + step - 1) / step).unwrap_or(u64::MAX)
    }

    /// Whether the range holds no integers.
    pub fn is_empty(&self) -> bool {
        self.start >= self.end
    }

    /// The integers in iteration order.
    pub fn iter(&self) -> RangeIter {
        let len = self.len();
        let step = i128::from(self.step.max(1));
        let start = i128::from(self.start);
        let last = start + step * i128::from(len.saturating_sub(1));
        RangeIter {
            next: if self.reversed { last } else { start },
            delta: if self.reversed { -step } else { step },
            remaining: len,
        }
    }
}

/// The display form: `0..5`, `(0..10).step(2)`, `(0..5).rev()` or
/// `(0..10).step(2).rev()`.
impl fmt::Display for RangeValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        display::write_range(f, self)
    }
}

/// Iterator over the integers of a [`RangeValue`].
#[derive(Clone, Debug)]
pub struct RangeIter {
    next: i128,
    delta: i128,
    remaining: u64,
}

impl Iterator for RangeIter {
    type Item = i64;

    fn next(&mut self) -> Option<i64> {
        if self.remaining == 0 {
            return None;
        }
        let value = i64::try_from(self.next).ok()?;
        self.remaining -= 1;
        self.next += self.delta;
        Some(value)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = usize::try_from(self.remaining).unwrap_or(usize::MAX);
        (remaining, usize::try_from(self.remaining).ok())
    }
}

/// A function value: a top-level `poof` of the running script (§7). Functions are not closures, so the value
/// is just a reference to the function. It displays as `<poof name>`.
#[derive(Clone)]
pub struct FuncRef {
    name: Rc<str>,
    target: FuncTarget,
}

/// What a [`FuncRef`] calls. Host tools (#135) and the functions of the
/// standard library modules add their own variants.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[expect(dead_code, reason = "the evaluator makes function values")]
pub(crate) enum FuncTarget {
    /// The script's top-level function with this index, in source order.
    User(usize),
}

impl FuncRef {
    #[expect(dead_code, reason = "the evaluator makes function values")]
    pub(crate) fn new(name: Rc<str>, target: FuncTarget) -> FuncRef {
        FuncRef { name, target }
    }

    /// The function's name, such as `add` or `print`.
    pub fn name(&self) -> &str {
        &self.name
    }

    #[expect(dead_code, reason = "the evaluator calls function values")]
    pub(crate) fn target(&self) -> FuncTarget {
        self.target
    }
}

/// `<poof name>`
impl fmt::Debug for FuncRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "<poof {}>", self.name)
    }
}
