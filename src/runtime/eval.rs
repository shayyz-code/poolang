//! The tree-walking evaluator (reference §3–§7 and §10).
//!
//! [`execute`] runs a parsed [`Program`] and returns the script result or
//! the first diagnostic. It assumes the program passed the static checks,
//! but never panics if it did not: what the checker would have rejected
//! becomes a diagnostic here too.
//!
//! # Environments
//!
//! Bindings live on one stack. Each `{ ... }` block opens a scope, which
//! starts at a position in that stack and is dropped at the end of the
//! block. A function call opens a frame: a new set of scopes that holds its
//! parameters and locals. A name is looked up in the current frame, then,
//! inside a function, in the script's top-level scope, and then among the
//! imports, the functions and the prelude. A function never sees its
//! caller's locals, and it can read a top-level binding but not change it.
//!
//! # Places
//!
//! An assignment such as `m["a"][0] += 1` evaluates its index expressions
//! left to right, then the right-hand side, then walks from the binding to
//! the element with [`Rc::make_mut`]. Storage that another value shares is
//! copied on the way, so the change is visible only through this binding.
//!
//! # Recursion
//!
//! The evaluator recurses on the syntax tree and on function calls. The
//! parser bounds the tree's depth, the evaluator checks it again (for trees
//! built by hand), and the call-depth budget bounds the calls, so the
//! engine thread's stack always suffices. Functions on that recursive path
//! keep their stack frames small: they return a boxed diagnostic
//! ([`Outcome`]) and build diagnostics in separate cold functions.

use super::Outcome;
use super::budget::{Budget, Meter};
use super::methods::{self, Method, MethodCall, MethodKind};
use super::modules::Modules;
use super::ops::{self, IndexSite, OpSite, error};
use super::output::OutputSink;
use super::prelude::Prelude;
use super::value::{FuncRef, FuncTarget, OrderedMap, RangeIter, Value};
use crate::diag::{Code, Diagnostic, Span, codes};
use crate::syntax::MAX_NESTING;
use crate::syntax::ast::{
    AssignOp, BinOp, Block, Else, Expr, ExprKind, FnDecl, Ident, MapKey, Place, Program, Stmt,
    StmtKind, Type, UnOp,
};
use std::collections::{HashMap, HashSet};
use std::mem;
use std::rc::Rc;

/// The deepest the evaluator recurses into the tree within one function
/// call. Parsed programs stay well below it; only a tree built by hand can
/// reach it.
pub(crate) const MAX_EVAL_NESTING: u32 = 2 * MAX_NESTING + 16;

/// The longest call, such as `add(a, b)`, that an arity hint shows.
const MAX_SIGNATURE_CHARS: usize = 120;

/// How a statement ended.
pub(crate) enum Flow {
    /// It ran to its end.
    Normal,
    /// `break;` ran inside it.
    Break,
    /// `continue;` ran inside it.
    Continue,
    /// `return` ran inside it, with this value.
    Return(Value),
}

/// Runs `program` and returns the script result: the value of a top-level
/// `return`, or `null`.
pub(crate) fn execute(
    program: &Program,
    sink: &mut dyn OutputSink,
    budget: &Budget,
    modules: &Modules,
) -> Result<Value, Diagnostic> {
    execute_with(program, sink, budget, methods::METHODS, modules)
}

/// [`execute`] with the built-in methods taken from `methods`.
pub(crate) fn execute_with(
    program: &Program,
    sink: &mut dyn OutputSink,
    budget: &Budget,
    methods: &'static [Method],
    modules: &Modules,
) -> Result<Value, Diagnostic> {
    let mut interp = Interp::new(program, sink, budget, methods, modules);
    let flow = interp
        .resolve_uses(program)
        .and_then(|()| interp.exec_stmts(&program.stmts));
    match flow {
        Ok(Flow::Return(value)) => Ok(value),
        Ok(Flow::Normal | Flow::Break | Flow::Continue) => Ok(Value::Null),
        Err(error) => Err(*error),
    }
}

/// A binding in scope.
struct Binding<'p> {
    name: &'p str,
    value: Value,
    mutable: bool,
    origin: Origin<'p>,
}

/// What declared a binding, for the hint when it cannot change.
#[derive(Clone, Copy)]
enum Origin<'p> {
    /// `poo x = ...;`
    Let,
    /// A function parameter of this type.
    Param(&'p Type),
    /// The variable of a `for` loop.
    Loop,
}

/// How a statement changes a binding, for diagnostics.
#[derive(Clone, Copy)]
enum Change<'a> {
    /// `x = ...;` or `x += ...;`
    Assign,
    /// `v[i] = ...;` or `m["k"] += ...;`
    AssignElement,
    /// A call of the mutating method `name` on the binding, or on an
    /// element of it if `element`.
    Method { name: &'a str, element: bool },
}

/// A top-level `poof`.
struct Function<'p> {
    decl: &'p FnDecl,
    /// The function as a value, made once.
    value: FuncRef,
}

/// A binding found by name.
#[derive(Clone, Copy)]
enum Found {
    /// In the current frame, at this position of the binding stack.
    Local(usize),
    /// In the top-level scope, seen from a function.
    TopLevel(usize),
}

/// The evaluator's state for one run.
pub(crate) struct Interp<'p, 's> {
    functions: Vec<Function<'p>>,
    function_names: HashMap<&'p str, usize>,
    /// Every name the script binds with a top-level `poo`, wherever it is.
    top_level_names: HashSet<&'p str>,
    /// Items brought into scope by `use`.
    imports: HashMap<&'p str, Value>,
    /// Modules brought into scope by `use`, such as `json` for
    /// `use std::json;`, with their full paths.
    module_aliases: HashMap<&'p str, Vec<&'p str>>,
    bindings: Vec<Binding<'p>>,
    /// Where each open scope starts in `bindings`.
    scopes: Vec<usize>,
    /// Where each active frame starts in `scopes`. The first frame is the
    /// top level; each later one is a function call.
    frames: Vec<usize>,
    /// Loops open in the current frame.
    loop_depth: u32,
    /// Tree levels open in the current frame.
    nesting: u32,
    meter: Meter,
    sink: &'s mut dyn OutputSink,
    methods: &'static [Method],
    modules: &'s Modules,
    /// The prelude functions as values, made once.
    prelude: [Value; Prelude::ALL.len()],
}

impl<'p, 's> Interp<'p, 's> {
    fn new(
        program: &'p Program,
        sink: &'s mut dyn OutputSink,
        budget: &Budget,
        methods: &'static [Method],
        modules: &'s Modules,
    ) -> Interp<'p, 's> {
        let mut functions = Vec::new();
        let mut function_names = HashMap::new();
        let mut top_level_names = HashSet::new();
        for stmt in &program.stmts {
            match &stmt.kind {
                StmtKind::Fn(decl) => {
                    let index = functions.len();
                    let name = decl.name.name.as_str();
                    function_names.entry(name).or_insert(index);
                    functions.push(Function {
                        decl,
                        value: FuncRef::new(Rc::from(name), FuncTarget::User(index)),
                    });
                }
                StmtKind::Let { name, .. } => {
                    top_level_names.insert(name.name.as_str());
                }
                _ => {}
            }
        }
        Interp {
            functions,
            function_names,
            top_level_names,
            imports: HashMap::new(),
            module_aliases: HashMap::new(),
            bindings: Vec::new(),
            scopes: vec![0],
            frames: vec![0],
            loop_depth: 0,
            nesting: 0,
            meter: Meter::new(budget),
            sink,
            methods,
            modules,
            prelude: Prelude::ALL.map(|prelude| {
                Value::Func(FuncRef::new(
                    Rc::from(prelude.name()),
                    FuncTarget::Prelude(prelude),
                ))
            }),
        }
    }

    /// Resolves every top-level `use` before any statement runs (§9).
    fn resolve_uses(&mut self, program: &'p Program) -> Outcome<()> {
        for stmt in &program.stmts {
            let StmtKind::Use(decl) = &stmt.kind else {
                continue;
            };
            let base: Vec<&'p str> = decl.path.iter().map(|ident| ident.name.as_str()).collect();
            let imported: Vec<(&'p Ident, Vec<&'p str>)> = match &decl.items {
                None => decl
                    .path
                    .last()
                    .map(|last| (last, base.clone()))
                    .into_iter()
                    .collect(),
                Some(items) => items
                    .iter()
                    .map(|item| {
                        let mut path = base.clone();
                        path.push(item.name.as_str());
                        (item, path)
                    })
                    .collect(),
            };
            for (ident, path) in imported {
                if let Some(value) = self.modules.item(&path) {
                    self.imports.insert(ident.name.as_str(), value);
                } else if self.modules.is_module(&path) {
                    self.module_aliases.insert(ident.name.as_str(), path);
                } else {
                    let span = match &decl.items {
                        Some(_) => ident.span,
                        None => path_span(&decl.path).unwrap_or(stmt.span),
                    };
                    return Err(Box::new(self.modules.unknown(&path, span)));
                }
            }
        }
        Ok(())
    }

    // -----------------------------------------------------------------------
    // Scopes and bindings
    // -----------------------------------------------------------------------

    fn in_function(&self) -> bool {
        self.frames.len() > 1
    }

    /// Whether the statement being run is directly in the script, outside
    /// every block and function.
    fn at_top_level(&self) -> bool {
        self.frames.len() == 1 && self.scopes.len() == 1
    }

    fn push_scope(&mut self) {
        self.scopes.push(self.bindings.len());
    }

    fn pop_scope(&mut self) {
        if let Some(start) = self.scopes.pop() {
            self.bindings.truncate(start);
        }
    }

    /// Where the current frame's bindings start.
    fn frame_start(&self) -> usize {
        self.frames
            .last()
            .and_then(|&scope| self.scopes.get(scope))
            .copied()
            .unwrap_or(0)
    }

    /// The end of the top-level scope's bindings: they come first, and the
    /// next scope of any frame starts after them.
    fn top_level_end(&self) -> usize {
        self.scopes
            .get(1)
            .copied()
            .unwrap_or(self.bindings.len())
            .min(self.bindings.len())
    }

    fn find(&self, name: &str) -> Option<Found> {
        let start = self.frame_start();
        let local = self.bindings.get(start..).and_then(|bindings| {
            bindings
                .iter()
                .rposition(|binding| binding.name == name)
                .map(|position| start + position)
        });
        if let Some(position) = local {
            return Some(Found::Local(position));
        }
        if !self.in_function() {
            return None;
        }
        self.bindings
            .get(..self.top_level_end())
            .and_then(|bindings| bindings.iter().rposition(|binding| binding.name == name))
            .map(Found::TopLevel)
    }

    /// The value of `name`: a binding, an import, a function or a prelude
    /// function.
    fn read_name(&self, name: &'p str, span: Span) -> Outcome<Value> {
        if let Some(Found::Local(position) | Found::TopLevel(position)) = self.find(name)
            && let Some(binding) = self.bindings.get(position)
        {
            return Ok(binding.value.clone());
        }
        if self.in_function() && self.top_level_names.contains(name) {
            return Err(uninitialized(name, span));
        }
        if let Some(value) = self.imports.get(name) {
            return Ok(value.clone());
        }
        if let Some(function) = self
            .function_names
            .get(name)
            .and_then(|&index| self.functions.get(index))
        {
            return Ok(Value::Func(function.value.clone()));
        }
        if let Some(value) =
            Prelude::from_name(name).and_then(|prelude| self.prelude_value(prelude))
        {
            return Ok(value.clone());
        }
        Err(undeclared(name, span))
    }

    /// The prelude function `prelude` as a value.
    fn prelude_value(&self, prelude: Prelude) -> Option<&Value> {
        let position = Prelude::ALL.iter().position(|&other| other == prelude)?;
        self.prelude.get(position)
    }

    /// The position of the binding `name` that `change` changes. `span`
    /// is the changed place, such as `v[0]`, or the receiver and method
    /// name, such as `v.push`.
    fn writable(&self, name: &str, change: Change<'_>, span: Span) -> Outcome<usize> {
        match self.find(name) {
            Some(Found::Local(position)) => match self.bindings.get(position) {
                Some(binding) if binding.mutable => Ok(position),
                Some(binding) => Err(not_mut(name, binding.origin, change, span)),
                None => Err(undeclared(name, span)),
            },
            Some(Found::TopLevel(_)) => Err(changes_top_level(name, span)),
            None if self.in_function() && self.top_level_names.contains(name) => {
                Err(changes_top_level(name, span))
            }
            None if self.function_names.contains_key(name)
                || self.imports.contains_key(name)
                || Prelude::from_name(name).is_some() =>
            {
                Err(not_a_binding(name, change, span))
            }
            None => Err(undeclared(name, span)),
        }
    }

    // -----------------------------------------------------------------------
    // Statements
    // -----------------------------------------------------------------------

    pub(crate) fn exec_stmts(&mut self, stmts: &'p [Stmt]) -> Outcome<Flow> {
        for stmt in stmts {
            match self.exec_stmt(stmt)? {
                Flow::Normal => {}
                flow => return Ok(flow),
            }
        }
        Ok(Flow::Normal)
    }

    fn exec_block(&mut self, block: &'p Block) -> Outcome<Flow> {
        self.push_scope();
        let flow = self.exec_stmts(&block.stmts);
        self.pop_scope();
        flow
    }

    fn exec_stmt(&mut self, stmt: &'p Stmt) -> Outcome<Flow> {
        self.meter.step(stmt.span)?;
        self.enter(stmt.span)?;
        let flow = self.exec_stmt_kind(stmt);
        self.nesting = self.nesting.saturating_sub(1);
        flow
    }

    fn exec_stmt_kind(&mut self, stmt: &'p Stmt) -> Outcome<Flow> {
        match &stmt.kind {
            StmtKind::Let {
                name,
                mutable,
                value,
                ..
            } => self.exec_let(name, *mutable, value),
            StmtKind::Assign { target, op, value } => self.assign(target, *op, value, stmt.span),
            StmtKind::Expr(expr) => self.eval(expr).map(|_| Flow::Normal),
            StmtKind::If { .. } => self.exec_if(stmt),
            StmtKind::While { cond, body } => self.exec_while(cond, body),
            StmtKind::For { var, iter, body } => self.exec_for(var, iter, body),
            StmtKind::Break => self.loop_control(Flow::Break, stmt.span),
            StmtKind::Continue => self.loop_control(Flow::Continue, stmt.span),
            StmtKind::Return(value) => self.exec_return(value.as_ref()),
            // Functions are hoisted and `use` is resolved before the run.
            StmtKind::Fn(_) | StmtKind::Use(_) if self.at_top_level() => Ok(Flow::Normal),
            StmtKind::Fn(_) => Err(misplaced("poof", stmt.span)),
            StmtKind::Use(_) => Err(misplaced("use", stmt.span)),
            StmtKind::Block(block) => self.exec_block(block),
        }
    }

    fn exec_let(&mut self, name: &'p Ident, mutable: bool, value: &'p Expr) -> Outcome<Flow> {
        let value = self.eval(value)?;
        self.bindings.push(Binding {
            name: &name.name,
            value,
            mutable,
            origin: Origin::Let,
        });
        Ok(Flow::Normal)
    }

    fn exec_return(&mut self, value: Option<&'p Expr>) -> Outcome<Flow> {
        let value = match value {
            Some(expr) => self.eval(expr)?,
            None => Value::Null,
        };
        Ok(Flow::Return(value))
    }

    fn loop_control(&self, flow: Flow, span: Span) -> Outcome<Flow> {
        if self.loop_depth == 0 {
            return Err(outside_loop(matches!(flow, Flow::Break), span));
        }
        Ok(flow)
    }

    /// An `if` with its `else if` chain, walked as a loop.
    fn exec_if(&mut self, stmt: &'p Stmt) -> Outcome<Flow> {
        let mut current = stmt;
        loop {
            let StmtKind::If {
                cond,
                then_block,
                else_branch,
            } = &current.kind
            else {
                // `Else::If` always holds an `if`; run anything else as is.
                return self.exec_stmt(current);
            };
            if self.condition(cond, "if")? {
                return self.exec_block(then_block);
            }
            match else_branch.as_deref() {
                None => return Ok(Flow::Normal),
                Some(Else::Block(block)) => return self.exec_block(block),
                Some(Else::If(next)) => {
                    self.meter.step(next.span)?;
                    current = next;
                }
            }
        }
    }

    fn exec_while(&mut self, cond: &'p Expr, body: &'p Block) -> Outcome<Flow> {
        self.loop_depth += 1;
        let flow = loop {
            match self.condition(cond, "while") {
                Ok(true) => {}
                Ok(false) => break Ok(Flow::Normal),
                Err(error) => break Err(error),
            }
            match self.exec_block(body) {
                Ok(Flow::Normal | Flow::Continue) => {}
                Ok(Flow::Break) => break Ok(Flow::Normal),
                other => break other,
            }
        };
        self.loop_depth -= 1;
        flow
    }

    fn exec_for(&mut self, var: &'p Ident, iter: &'p Expr, body: &'p Block) -> Outcome<Flow> {
        // The loop walks the value the collection had when it started.
        let mut items = self.for_items(iter)?;
        self.loop_depth += 1;
        let flow = loop {
            let Some(item) = items.next() else {
                break Ok(Flow::Normal);
            };
            if let Err(error) = self.meter.step(var.span) {
                break Err(error);
            }
            // The loop variable is a fresh immutable binding in a scope of
            // its own around the body, so the body may shadow it.
            self.push_scope();
            self.bindings.push(Binding {
                name: &var.name,
                value: item,
                mutable: false,
                origin: Origin::Loop,
            });
            let flow = self.exec_block(body);
            self.pop_scope();
            match flow {
                Ok(Flow::Normal | Flow::Continue) => {}
                Ok(Flow::Break) => break Ok(Flow::Normal),
                other => break other,
            }
        };
        self.loop_depth -= 1;
        flow
    }

    fn for_items(&mut self, iter: &'p Expr) -> Outcome<Items> {
        let iterable = self.eval(iter)?;
        match &iterable {
            Value::Vec(items) => Ok(Items::Vec(Rc::clone(items), 0)),
            Value::Map(map) => Ok(Items::Keys(Rc::clone(map), 0)),
            Value::Range(range) => Ok(Items::Range(range.iter())),
            other => Err(not_iterable(other, iter)),
        }
    }

    /// Evaluates an `if` or `while` condition, which must be a `bool`.
    fn condition(&mut self, cond: &'p Expr, keyword: &str) -> Outcome<bool> {
        match self.eval(cond)? {
            Value::Bool(value) => Ok(value),
            other => Err(condition_not_bool(keyword, &other, cond.span)),
        }
    }

    // -----------------------------------------------------------------------
    // Assignment
    // -----------------------------------------------------------------------

    /// `target op value;`. The target's index expressions run first, left
    /// to right, then the value, then the store.
    fn assign(
        &mut self,
        target: &'p Place,
        op: AssignOp,
        value_expr: &'p Expr,
        span: Span,
    ) -> Outcome<Flow> {
        let root = Root {
            name: &target.root.name,
            span: target.root.span,
        };
        let indices: Vec<&'p Expr> = target.indices.iter().collect();
        let change = if indices.is_empty() {
            Change::Assign
        } else {
            Change::AssignElement
        };
        let position = self.writable(root.name, change, target.span)?;
        let set = op == AssignOp::Set;
        let keys = self.walk_place(position, root, &indices, target.span, set)?;
        let value = self.eval(value_expr)?;
        let slot = self.slot(position, root, &keys, &indices, target.span, true)?;
        match compound_op(op) {
            None => *slot = value,
            // `s += t` appends in place, so a string that only this binding
            // holds grows without being copied.
            Some(BinOp::Add) if matches!((&*slot, &value), (Value::Str(_), Value::Str(_))) => {
                if let (Value::Str(text), Value::Str(tail)) = (slot, &value) {
                    Rc::make_mut(text).push_str(tail);
                }
            }
            Some(op) => {
                let site = OpSite {
                    span,
                    lhs: indices
                        .is_empty()
                        .then(|| ops::hint_name(root.name))
                        .flatten(),
                    rhs: expr_name(value_expr),
                };
                *slot = ops::binary(op, slot, &value, &site)?;
            }
        }
        Ok(Flow::Normal)
    }

    /// Evaluates the index expressions of a place rooted at the binding at
    /// `position`, checking each step as a read would, and returns the
    /// keys. With `set`, the last step only has to be storable.
    fn walk_place(
        &mut self,
        position: usize,
        root: Root<'p>,
        indices: &[&'p Expr],
        place_span: Span,
        set: bool,
    ) -> Outcome<Vec<Value>> {
        let mut keys = Vec::with_capacity(indices.len());
        if indices.is_empty() {
            return Ok(keys);
        }
        let mut current = self
            .bindings
            .get(position)
            .map_or(Value::Null, |binding| binding.value.clone());
        for (step, index) in indices.iter().enumerate() {
            let key = self.eval(index)?;
            let site = place_site(root, step, indices, place_span);
            if set && step + 1 == indices.len() {
                ops::check_store(&current, &key, &site)?;
                current = Value::Null;
            } else {
                current = ops::index(&current, &key, &site)?;
            }
            keys.push(key);
        }
        Ok(keys)
    }

    /// The value at the place `keys` below the binding at `position`, for
    /// changing in place. Shared storage on the way is copied first. With
    /// `insert`, a missing last map key is added with the value `null`.
    fn slot(
        &mut self,
        position: usize,
        root: Root<'p>,
        keys: &[Value],
        indices: &[&'p Expr],
        place_span: Span,
        insert: bool,
    ) -> Outcome<&mut Value> {
        let Some(binding) = self.bindings.get_mut(position) else {
            return Err(undeclared(root.name, root.span));
        };
        let mut slot = &mut binding.value;
        for (step, key) in keys.iter().enumerate() {
            let site = place_site(root, step, indices, place_span);
            let last = step + 1 == keys.len();
            slot = match slot {
                Value::Vec(items) => {
                    let index = ops::vec_position(key, items.len(), &site)?;
                    let len = items.len();
                    match Rc::make_mut(items).get_mut(index) {
                        Some(item) => item,
                        None => return Err(ops::out_of_range(key, len, &site)),
                    }
                }
                Value::Map(map) => {
                    let key = ops::map_key(key, &site)?;
                    let map = Rc::make_mut(map);
                    let found = if insert && last {
                        map.slot(key)
                    } else {
                        map.get_mut(key)
                    };
                    match found {
                        Some(value) => value,
                        None => return Err(ops::missing_key(key, &site)),
                    }
                }
                other => return Err(ops::not_indexable(other, key, &site)),
            };
        }
        Ok(slot)
    }

    // -----------------------------------------------------------------------
    // Expressions
    // -----------------------------------------------------------------------

    pub(crate) fn eval(&mut self, expr: &'p Expr) -> Outcome<Value> {
        self.meter.step(expr.span)?;
        self.enter(expr.span)?;
        let value = self.eval_kind(expr);
        self.nesting = self.nesting.saturating_sub(1);
        value
    }

    /// Opens one level of tree nesting at `span`.
    fn enter(&mut self, span: Span) -> Outcome<()> {
        if self.nesting >= MAX_EVAL_NESTING {
            return Err(too_deep(span));
        }
        self.nesting += 1;
        Ok(())
    }

    fn eval_kind(&mut self, expr: &'p Expr) -> Outcome<Value> {
        match &expr.kind {
            ExprKind::Null => Ok(Value::Null),
            ExprKind::Bool(value) => Ok(Value::Bool(*value)),
            ExprKind::Int(value) => Ok(Value::Int(*value)),
            ExprKind::Float(value) => Ok(Value::Float(*value)),
            ExprKind::Str(text) => Ok(Value::from(text.as_str())),
            ExprKind::Vec(items) => self.eval_args(items).map(Value::from),
            ExprKind::Map(entries) => self.eval_map(entries),
            ExprKind::Ident(name) => self.read_name(name, expr.span),
            ExprKind::Path(segments) => self.eval_path(segments, expr.span),
            ExprKind::Unary { op, expr: operand } => self.eval_unary(*op, operand, expr.span),
            ExprKind::Binary { op, lhs, rhs } => self.eval_binary(*op, lhs, rhs, expr.span),
            ExprKind::Range { start, end } => self.eval_range(start, end, expr.span),
            ExprKind::Call { callee, args } => self.eval_call(callee, args, expr.span),
            ExprKind::Method {
                receiver,
                name,
                args,
            } => self.eval_method(receiver, name, args, expr.span),
            ExprKind::Index { target, index } => self.eval_index(target, index),
            ExprKind::Field { target, name } => self.eval_field(target, name, expr.span),
        }
    }

    /// Evaluates expressions left to right: call arguments or vec elements.
    fn eval_args(&mut self, args: &'p [Expr]) -> Outcome<Vec<Value>> {
        let mut values = Vec::with_capacity(args.len());
        for arg in args {
            values.push(self.eval(arg)?);
        }
        Ok(values)
    }

    fn eval_map(&mut self, entries: &'p [(MapKey, Expr)]) -> Outcome<Value> {
        let mut map = OrderedMap::new();
        for (key, value) in entries {
            let value = self.eval(value)?;
            map.insert(Rc::from(key.name.as_str()), value);
        }
        Ok(Value::from(map))
    }

    fn eval_path(&self, segments: &'p [Ident], span: Span) -> Outcome<Value> {
        let mut path: Vec<&str> = Vec::with_capacity(segments.len());
        let mut names = segments.iter().map(|ident| ident.name.as_str());
        if let Some(first) = names.next() {
            match self.module_aliases.get(first) {
                Some(module) => path.extend(module.iter().copied()),
                None => path.push(first),
            }
        }
        path.extend(names);
        match self.modules.item(&path) {
            Some(value) => Ok(value),
            None => Err(Box::new(self.modules.unknown(&path, span))),
        }
    }

    fn eval_unary(&mut self, op: UnOp, operand: &'p Expr, span: Span) -> Outcome<Value> {
        let value = self.eval(operand)?;
        ops::unary(op, &value, span)
    }

    fn eval_binary(
        &mut self,
        op: BinOp,
        lhs: &'p Expr,
        rhs: &'p Expr,
        span: Span,
    ) -> Outcome<Value> {
        match op {
            BinOp::And | BinOp::Or => {
                let left = self.bool_operand(op, lhs, "left")?;
                // `&&` stops at `false` and `||` at `true`.
                if left == (op == BinOp::Or) {
                    return Ok(Value::Bool(left));
                }
                self.bool_operand(op, rhs, "right").map(Value::Bool)
            }
            BinOp::Coalesce => match self.eval(lhs)? {
                Value::Null => self.eval(rhs),
                value => Ok(value),
            },
            _ => {
                let left = self.eval(lhs)?;
                let right = self.eval(rhs)?;
                let site = OpSite {
                    span,
                    lhs: expr_name(lhs),
                    rhs: expr_name(rhs),
                };
                ops::binary(op, &left, &right, &site)
            }
        }
    }

    /// An operand of `&&` or `||`, which must be a `bool`.
    fn bool_operand(&mut self, op: BinOp, operand: &'p Expr, side: &str) -> Outcome<bool> {
        match self.eval(operand)? {
            Value::Bool(value) => Ok(value),
            other => Err(operand_not_bool(op, side, &other, operand.span)),
        }
    }

    fn eval_range(&mut self, start: &'p Expr, end: &'p Expr, span: Span) -> Outcome<Value> {
        let start = self.eval(start)?;
        let end = self.eval(end)?;
        ops::range(&start, &end, span)
    }

    fn eval_index(&mut self, target: &'p Expr, index: &'p Expr) -> Outcome<Value> {
        let value = self.eval(target)?;
        let key = self.eval(index)?;
        let site = IndexSite {
            target: target.span,
            key: index.span,
            name: expr_name(target),
        };
        ops::index(&value, &key, &site)
    }

    fn eval_field(&mut self, target: &'p Expr, name: &'p Ident, span: Span) -> Outcome<Value> {
        let value = self.eval(target)?;
        Err(field_access(&value, target, name, span))
    }

    // -----------------------------------------------------------------------
    // Calls
    // -----------------------------------------------------------------------

    fn eval_call(&mut self, callee: &'p Expr, args: &'p [Expr], span: Span) -> Outcome<Value> {
        // A call by a function's own name, not through a binding, is a
        // named call: a wrong argument count is then E0308, not E0415.
        let named = match &callee.kind {
            ExprKind::Ident(name) => self.find(name).is_none(),
            _ => false,
        };
        let callee_value = self.eval(callee)?;
        let Value::Func(func) = &callee_value else {
            return Err(not_callable(&callee_value, callee));
        };
        let func = func.clone();
        self.check_arity(&func, args.len(), named, span)?;
        let values = self.eval_args(args)?;
        self.call_checked(&func, values, span)
    }

    /// Calls the function value `func` with `args`, the way a call through
    /// a binding does: a wrong number of arguments is E0415. Built-in
    /// methods that take a function, such as `filter`, call it with this.
    #[cfg_attr(
        not(test),
        expect(
            dead_code,
            reason = "the methods that take a function land with the vec methods"
        )
    )]
    pub(crate) fn call_value(
        &mut self,
        func: &Value,
        args: Vec<Value>,
        span: Span,
    ) -> Outcome<Value> {
        let Value::Func(func) = func else {
            return Err(error(
                codes::NOT_CALLABLE,
                format!("expected a function, not {}", ops::a_type(func)),
                span,
                "pass a function by its name, such as `is_even`".to_string(),
            ));
        };
        self.check_arity(func, args.len(), false, span)?;
        self.call_checked(func, args, span)
    }

    /// Checks that `func` takes `given` arguments: E0308 for a call by the
    /// function's name, E0415 for a call through a value.
    fn check_arity(&self, func: &FuncRef, given: usize, named: bool, span: Span) -> Outcome<()> {
        let expected = match func.target() {
            FuncTarget::User(index) => self
                .functions
                .get(index)
                .map(|function| function.decl.params.len()),
            FuncTarget::Prelude(prelude) => prelude.params().map(<[&str]>::len),
        };
        match expected {
            Some(expected) if expected != given => Err(self.arity_error(func, given, named, span)),
            _ => Ok(()),
        }
    }

    /// [`arity_error`] for `func`, with its parameter names.
    #[cold]
    fn arity_error(
        &self,
        func: &FuncRef,
        given: usize,
        named: bool,
        span: Span,
    ) -> Box<Diagnostic> {
        let params: Vec<&str> = match func.target() {
            FuncTarget::User(index) => self.functions.get(index).map_or(Vec::new(), |function| {
                function
                    .decl
                    .params
                    .iter()
                    .map(|param| param.name.name.as_str())
                    .collect()
            }),
            FuncTarget::Prelude(prelude) => prelude.params().map_or(Vec::new(), <[&str]>::to_vec),
        };
        arity_error(func.name(), &params, given, named, span)
    }

    /// Calls `func` with arguments whose number has been checked.
    fn call_checked(&mut self, func: &FuncRef, args: Vec<Value>, span: Span) -> Outcome<Value> {
        match func.target() {
            FuncTarget::User(index) => self.call_user(index, args, span),
            FuncTarget::Prelude(prelude) => prelude.call(&args, &mut *self.sink, span),
        }
    }

    /// Calls the script's function `index` with `args`.
    fn call_user(&mut self, index: usize, args: Vec<Value>, span: Span) -> Outcome<Value> {
        let Some(function) = self.functions.get(index) else {
            return Err(undeclared("<poof>", span));
        };
        let decl = function.decl;
        self.meter.enter_call(&decl.name.name, span)?;
        self.frames.push(self.scopes.len());
        self.scopes.push(self.bindings.len());
        // Parameters share a scope with the body's statements. Each holds
        // the caller's value, so changing a `mut` parameter copies it first.
        for (param, value) in decl.params.iter().zip(args) {
            self.bindings.push(Binding {
                name: &param.name.name,
                value,
                mutable: param.mutable,
                origin: Origin::Param(&param.ty),
            });
        }
        let loop_depth = mem::take(&mut self.loop_depth);
        let nesting = mem::take(&mut self.nesting);
        let flow = self.exec_stmts(&decl.body.stmts);
        self.loop_depth = loop_depth;
        self.nesting = nesting;
        if let Some(scope) = self.frames.pop() {
            if let Some(&start) = self.scopes.get(scope) {
                self.bindings.truncate(start);
            }
            self.scopes.truncate(scope);
        }
        self.meter.exit_call();
        match flow? {
            Flow::Return(value) => Ok(value),
            Flow::Normal | Flow::Break | Flow::Continue => Ok(Value::Null),
        }
    }

    // -----------------------------------------------------------------------
    // Methods
    // -----------------------------------------------------------------------

    fn eval_method(
        &mut self,
        receiver: &'p Expr,
        name: &'p Ident,
        args: &'p [Expr],
        span: Span,
    ) -> Outcome<Value> {
        // A receiver that is a binding or an element of one is read as a
        // place, so a mutating method can change it without evaluating it
        // twice.
        let place = receiver_place(receiver);
        let (value, keys) = match &place {
            Some(place) => self.read_place(place)?,
            None => (self.eval(receiver)?, Vec::new()),
        };
        let method = self.find_method(&value, receiver, name)?;
        if method.params.len() != args.len() {
            return Err(method_arity(&value, method, args.len(), span));
        }
        let call = MethodCall {
            span,
            arg_spans: args.iter().map(|arg| arg.span).collect(),
        };
        match &method.kind {
            MethodKind::Read(read) => {
                let values = self.eval_args(args)?;
                read(self, &value, values, &call)
            }
            MethodKind::Write(write) => {
                drop(value);
                let Some(place) = place else {
                    return Err(not_a_place(method, receiver.span));
                };
                let change = Change::Method {
                    name: method.name,
                    element: !place.indices.is_empty(),
                };
                let position =
                    self.writable(place.root.name, change, receiver.span.to(name.span))?;
                let values = self.eval_args(args)?;
                let slot = self.slot(
                    position,
                    place.root,
                    &keys,
                    &place.indices,
                    receiver.span,
                    false,
                )?;
                write(slot, values, &call)
            }
        }
    }

    fn find_method(
        &self,
        value: &Value,
        receiver: &Expr,
        name: &Ident,
    ) -> Outcome<&'static Method> {
        if let Some(method) = methods::find(self.methods, value.type_name(), &name.name) {
            return Ok(method);
        }
        if matches!(value, Value::Null) {
            return Err(ops::null_access(
                expr_name(receiver),
                &format!("called with `.{}()`", ops::shown(&name.name)),
                receiver.span,
            ));
        }
        Err(unknown_method(self.methods, value, name))
    }

    /// Evaluates a place receiver like the index chain it is, counting the
    /// same steps, and returns its value and keys.
    fn read_place(&mut self, place: &ReceiverPlace<'p>) -> Outcome<(Value, Vec<Value>)> {
        self.meter.step(place.root.span)?;
        let mut current = self.read_name(place.root.name, place.root.span)?;
        let mut keys = Vec::with_capacity(place.indices.len());
        for (step, (node, index)) in place.nodes.iter().zip(&place.indices).enumerate() {
            self.meter.step(node.span)?;
            let key = self.eval(index)?;
            let site = IndexSite {
                target: place
                    .targets
                    .get(step)
                    .map_or(node.span, |target| target.span),
                key: index.span,
                name: (step == 0)
                    .then(|| ops::hint_name(place.root.name))
                    .flatten(),
            };
            current = ops::index(&current, &key, &site)?;
            keys.push(key);
        }
        Ok((current, keys))
    }
}

/// The items of a `for` loop.
enum Items {
    Vec(Rc<Vec<Value>>, usize),
    Keys(Rc<OrderedMap>, usize),
    Range(RangeIter),
}

impl Iterator for Items {
    type Item = Value;

    fn next(&mut self) -> Option<Value> {
        match self {
            Items::Vec(items, next) => {
                let item = items.get(*next)?.clone();
                *next += 1;
                Some(item)
            }
            Items::Keys(map, next) => loop {
                let slot = map.slots().get(*next)?;
                *next += 1;
                if let Some((key, _)) = slot {
                    break Some(Value::from(&**key));
                }
            },
            Items::Range(range) => range.next().map(Value::Int),
        }
    }
}

/// The binding at the root of a place, such as `m` in `m["a"][0]`.
#[derive(Clone, Copy)]
struct Root<'p> {
    name: &'p str,
    span: Span,
}

/// A method receiver that is a binding or an element of one, such as `v`
/// or `m["a"][0]`.
struct ReceiverPlace<'p> {
    root: Root<'p>,
    /// The index expressions, outermost first.
    indices: Vec<&'p Expr>,
    /// The index nodes, such as `m["a"]` and `m["a"][0]`.
    nodes: Vec<&'p Expr>,
    /// What each index is applied to, such as `m` and `m["a"]`.
    targets: Vec<&'p Expr>,
}

fn receiver_place(expr: &Expr) -> Option<ReceiverPlace<'_>> {
    let mut nodes = Vec::new();
    let mut current = expr;
    while let ExprKind::Index { target, .. } = &current.kind {
        nodes.push(current);
        current = target;
    }
    let ExprKind::Ident(name) = &current.kind else {
        return None;
    };
    nodes.reverse();
    let mut indices = Vec::with_capacity(nodes.len());
    let mut targets = Vec::with_capacity(nodes.len());
    for node in &nodes {
        if let ExprKind::Index { target, index } = &node.kind {
            indices.push(&**index);
            targets.push(&**target);
        }
    }
    Some(ReceiverPlace {
        root: Root {
            name,
            span: current.span,
        },
        indices,
        nodes,
        targets,
    })
}

/// The operator of a compound assignment, such as `+` for `+=`.
fn compound_op(op: AssignOp) -> Option<BinOp> {
    match op {
        AssignOp::Set => None,
        AssignOp::Add => Some(BinOp::Add),
        AssignOp::Sub => Some(BinOp::Sub),
        AssignOp::Mul => Some(BinOp::Mul),
        AssignOp::Div => Some(BinOp::Div),
        AssignOp::Rem => Some(BinOp::Rem),
    }
}

/// The name of `expr` if it is a plain binding short enough to repeat in
/// a diagnostic.
fn expr_name(expr: &Expr) -> Option<&str> {
    match &expr.kind {
        ExprKind::Ident(name) => ops::hint_name(name),
        _ => None,
    }
}

/// Where step `step` of a place indexes, for diagnostics: the target is
/// the part of the place before that index, such as `m["a"]` in
/// `m["a"][0] = 1;`.
fn place_site<'p>(root: Root<'p>, step: usize, indices: &[&Expr], place: Span) -> IndexSite<'p> {
    let target = match step.checked_sub(1).and_then(|last| indices.get(last)) {
        // A place has no parentheses, so its `]` follows the index.
        Some(last) => root.span.to(Span::new(
            last.span.end,
            last.span.end.saturating_add(1).min(place.end),
        )),
        None => root.span,
    };
    IndexSite {
        target,
        key: indices.get(step).map_or(place, |index| index.span),
        name: (step == 0).then(|| ops::hint_name(root.name)).flatten(),
    }
}

/// The span from the first to the last segment of a path.
fn path_span(path: &[Ident]) -> Option<Span> {
    Some(path.first()?.span.to(path.last()?.span))
}

// ---------------------------------------------------------------------------
// Diagnostics
// ---------------------------------------------------------------------------

#[cold]
fn undeclared(name: &str, span: Span) -> Box<Diagnostic> {
    let name = ops::shown(name);
    error(
        codes::UNDECLARED_NAME,
        format!("`{name}` is not declared"),
        span,
        format!("declare it with `poo {name} = ...;` before using it"),
    )
}

#[cold]
fn uninitialized(name: &str, span: Span) -> Box<Diagnostic> {
    let name = ops::shown(name);
    error(
        codes::UNINITIALIZED,
        format!("`{name}` is read before the script initializes it"),
        span,
        format!(
            "call this function only after `poo {name} = ...;` has run, or pass `{name}` as an \
             argument"
        ),
    )
}

/// E0303, or E0304 for a mutating method, for a change to a binding that
/// is not `mut`.
#[cold]
fn not_mut(name: &str, origin: Origin<'_>, change: Change<'_>, span: Span) -> Box<Diagnostic> {
    let shown = ops::shown(name);
    let (reason, hint) = match origin {
        Origin::Let => (
            "it is not declared `mut`",
            format!("declare it as `poo mut {shown} = ...`"),
        ),
        Origin::Param(ty) => (
            "it is not declared `mut`",
            format!(
                "declare the parameter as `mut {shown}: {}`",
                ops::shown(&ty.to_string())
            ),
        ),
        Origin::Loop => (
            "a loop variable cannot be changed",
            format!("copy it into a mutable binding first, such as `poo mut value = {shown}`"),
        ),
    };
    error(
        change_code(change),
        format!("cannot {}: {reason}", action(&shown, change)),
        span,
        hint,
    )
}

/// E0303, or E0304 for a mutating method, for a change to a function.
#[cold]
fn not_a_binding(name: &str, change: Change<'_>, span: Span) -> Box<Diagnostic> {
    error(
        change_code(change),
        format!(
            "cannot {}: it is a function",
            action(&ops::shown(name), change)
        ),
        span,
        "declare a new binding with another name, such as `poo value = ...`".to_string(),
    )
}

/// E0303 for an assignment, E0304 for a mutating method.
fn change_code(change: Change<'_>) -> Code {
    match change {
        Change::Assign | Change::AssignElement => codes::ASSIGN_TO_IMMUTABLE,
        Change::Method { .. } => codes::MUTATE_IMMUTABLE,
    }
}

/// "assign to `x`", "assign to an element of `v`", "call `push` on `v`" or
/// "call `push` on an element of `v`".
fn action(shown: &str, change: Change<'_>) -> String {
    match change {
        Change::Assign => format!("assign to `{shown}`"),
        Change::AssignElement => format!("assign to an element of `{shown}`"),
        Change::Method {
            name,
            element: false,
        } => format!("call `{name}` on `{shown}`"),
        Change::Method { name, .. } => format!("call `{name}` on an element of `{shown}`"),
    }
}

#[cold]
fn changes_top_level(name: &str, span: Span) -> Box<Diagnostic> {
    let name = ops::shown(name);
    error(
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        format!("a function cannot change the top-level binding `{name}`"),
        span,
        "return the new value and assign it at the top level".to_string(),
    )
}

#[cold]
fn misplaced(keyword: &str, span: Span) -> Box<Diagnostic> {
    let hint = if keyword == "use" {
        "put every `use` at the start of the script"
    } else {
        "declare functions at the top level"
    };
    error(
        codes::MISPLACED_DECLARATION,
        format!("`{keyword}` is only allowed at the top level of a script"),
        span,
        hint.to_string(),
    )
}

#[cold]
fn outside_loop(is_break: bool, span: Span) -> Box<Diagnostic> {
    let word = if is_break { "break" } else { "continue" };
    error(
        codes::LOOP_CONTROL_OUTSIDE_LOOP,
        format!("`{word}` outside a loop"),
        span,
        format!("use `{word}` only inside a `while` or `for` body"),
    )
}

#[cold]
fn too_deep(span: Span) -> Box<Diagnostic> {
    error(
        codes::NESTING_TOO_DEEP,
        format!("this code nests more than {MAX_EVAL_NESTING} levels deep"),
        span,
        "split the code into smaller functions".to_string(),
    )
}

#[cold]
fn condition_not_bool(keyword: &str, value: &Value, span: Span) -> Box<Diagnostic> {
    error(
        codes::CONDITION_NOT_BOOL,
        format!(
            "the `{keyword}` condition must be a `bool`, not {}",
            ops::a_type(value)
        ),
        span,
        ops::CONDITION_HINT.to_string(),
    )
}

#[cold]
fn operand_not_bool(op: BinOp, side: &str, value: &Value, span: Span) -> Box<Diagnostic> {
    error(
        codes::CONDITION_NOT_BOOL,
        format!(
            "the {side} operand of `{}` must be a `bool`, not {}",
            op.symbol(),
            ops::a_type(value)
        ),
        span,
        ops::CONDITION_HINT.to_string(),
    )
}

#[cold]
fn not_iterable(value: &Value, iter: &Expr) -> Box<Diagnostic> {
    let name = expr_name(iter).unwrap_or("x");
    let hint = match value {
        Value::Str(_) => format!("iterate over its characters with `{name}.chars()`"),
        Value::Null => format!("check `{name} != null` first, or iterate over `{name} ?? []`"),
        Value::Int(_) => format!("iterate over a range such as `0..{name}`"),
        _ => "iterate over a `vec`, a `map` (its keys) or a range such as `0..n`".to_string(),
    };
    error(
        codes::NOT_ITERABLE,
        format!("cannot iterate over {}", ops::a_type(value)),
        iter.span,
        hint,
    )
}

#[cold]
fn field_access(value: &Value, target: &Expr, name: &Ident, span: Span) -> Box<Diagnostic> {
    let target_name = expr_name(target).unwrap_or("m");
    let field = ops::shown(&name.name);
    let hint = match value {
        Value::Map(_) => format!("maps use `{target_name}[\"{field}\"]`"),
        _ => format!("to call a method, add parentheses: `{target_name}.{field}()`"),
    };
    error(
        codes::FIELD_ACCESS,
        format!(
            "`.{field}` reads a field, but {} has no fields",
            ops::a_type(value)
        ),
        span,
        hint,
    )
}

#[cold]
fn not_callable(value: &Value, callee: &Expr) -> Box<Diagnostic> {
    let what = match expr_name(callee) {
        Some(name) => format!("`{name}`"),
        None => "this value".to_string(),
    };
    let hint = match value {
        Value::Null => "check the value with `!= null` before calling it",
        _ => "only functions can be called; declare one with `poof name(a: T) { ... }`",
    };
    error(
        codes::NOT_CALLABLE,
        format!("{what} is {}, not a function", ops::a_type(value)),
        callee.span,
        hint.to_string(),
    )
}

/// E0308 for a named call or E0415 for a call through a value, with the
/// wrong number of arguments.
#[cold]
fn arity_error(
    name: &str,
    params: &[&str],
    given: usize,
    named: bool,
    span: Span,
) -> Box<Diagnostic> {
    let code = if named {
        codes::WRONG_ARITY
    } else {
        codes::DYNAMIC_ARITY
    };
    let arguments = count(params.len(), "argument");
    let call = format!("{name}({})", params.join(", "));
    let hint = if call.chars().nth(MAX_SIGNATURE_CHARS).is_none() {
        format!("call it as `{call}`")
    } else {
        format!("pass {arguments}")
    };
    error(
        code,
        format!(
            "`{}` takes {arguments} but {given} {} given",
            ops::shown(name),
            if given == 1 { "was" } else { "were" }
        ),
        span,
        hint,
    )
}

#[cold]
fn method_arity(value: &Value, method: &Method, given: usize, span: Span) -> Box<Diagnostic> {
    error(
        codes::INVALID_ARGUMENT,
        format!(
            "`{}.{}` takes {} but {given} {} given",
            value.type_name(),
            method.name,
            count(method.params.len(), "argument"),
            if given == 1 { "was" } else { "were" }
        ),
        span,
        format!(
            "call it as `.{}({})`",
            method.name,
            method.params.join(", ")
        ),
    )
}

#[cold]
fn not_a_place(method: &Method, span: Span) -> Box<Diagnostic> {
    error(
        codes::MUTATE_IMMUTABLE,
        format!(
            "`.{}()` changes its receiver, which must be a `mut` binding or an element of one",
            method.name
        ),
        span,
        "store the value in a binding first: `poo mut v = ...;`".to_string(),
    )
}

#[cold]
fn unknown_method(table: &'static [Method], value: &Value, name: &Ident) -> Box<Diagnostic> {
    let type_name = value.type_name();
    let available = methods::names(table, type_name);
    let hint = if available.is_empty() {
        format!("this engine has no methods on `{type_name}` values")
    } else {
        let listed: Vec<String> = available.iter().map(|name| format!("`{name}`")).collect();
        format!("the `{type_name}` methods are {}", listed.join(", "))
    };
    error(
        codes::UNKNOWN_METHOD,
        format!("`{type_name}` has no method `{}`", ops::shown(&name.name)),
        name.span,
        hint,
    )
}

/// "1 argument", "2 arguments".
fn count(n: usize, noun: &str) -> String {
    if n == 1 {
        format!("1 {noun}")
    } else {
        format!("{n} {noun}s")
    }
}
