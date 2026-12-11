//! The checker's walk over the tree: scopes, declarations, reads, calls and
//! module paths.
//!
//! Functions on the recursive path (`stmt`, `block`, `expr` and `call`) keep
//! their frames small by building diagnostics in separate functions, and
//! every result boxes its diagnostic, as the parser does.

use super::Grants;
use super::modules::{self, Item, ItemKind, Module};
use super::suggest::near_miss;
use crate::diag::{Diagnostic, Span, codes};
use crate::syntax::ast::{
    Block, Else, Expr, ExprKind, FnDecl, Ident, Param, Place, Program, Stmt, StmtKind, Type,
    TypeKind, UseDecl,
};
use crate::syntax::quote;
use std::collections::HashMap;

/// Checker results box the diagnostic, which keeps every `Result` small.
pub(super) type CResult<T = ()> = Result<T, Box<Diagnostic>>;

fn fail<T>(error: Diagnostic) -> CResult<T> {
    Err(Box::new(error))
}

/// Names that §1.6 reserves for types. `null` is a keyword, so the parser
/// already rejects it as a name; it is listed for trees built by hand.
const TYPE_NAMES: [&str; 9] = [
    "int", "float", "bool", "str", "null", "any", "range", "vec", "map",
];

/// The methods that change their receiver (§7.2).
const MUTATING_METHODS: [&str; 6] = ["push", "pop", "insert", "remove", "extend", "clear"];

/// What a name refers to.
#[derive(Debug, Clone, Copy)]
enum Entity<'a> {
    /// A `poo` binding, a parameter or a `for` variable.
    Binding(Binding<'a>),
    /// A top-level `poof`.
    Function(&'a FnDecl),
    /// A prelude function, or a `std` item brought in by `use`.
    Builtin(&'static Item),
    /// A `std` module brought in by `use`, such as `math`.
    Module(&'static Module),
    /// A granted host tool brought in by `use`.
    Tool,
}

#[derive(Debug, Clone, Copy)]
struct Binding<'a> {
    mutable: bool,
    origin: Origin<'a>,
}

/// Where a binding was declared, which decides the hints about it.
#[derive(Debug, Clone, Copy)]
enum Origin<'a> {
    /// `poo name = ...;`
    Let,
    /// A function parameter, with its type.
    Param(&'a Type),
    /// The variable of a `for` loop.
    Loop,
}

/// An entry of the top-level scope.
#[derive(Debug)]
struct TopEntry<'a> {
    entity: Entity<'a>,
    /// The span of the name in its declaration; `None` for the prelude.
    declared: Option<Span>,
    /// Whether top-level code may read it yet. A top-level `poo` becomes
    /// ready once the walk has passed its declaration; every other entry is
    /// ready from the start. Function bodies read every entry.
    ready: bool,
}

/// What a name resolves to at one point of the walk.
enum Lookup<'a> {
    /// A binding of a block, loop or function scope.
    Local(Binding<'a>),
    /// An entry of the top-level scope.
    Top(Entity<'a>),
    /// A top-level `poo` that top-level code reads before the walk has passed
    /// its declaration, whose name is at this span.
    Later(Span),
    /// Nothing in scope.
    Missing,
}

/// What a module path names.
#[derive(Debug, Clone, Copy)]
enum Target {
    Module(&'static Module),
    Item(&'static Module, &'static Item),
    /// A granted host tool.
    Tool,
}

impl Target {
    fn entity<'a>(self) -> Entity<'a> {
        match self {
            Target::Module(module) => Entity::Module(module),
            Target::Item(_, item) => Entity::Builtin(item),
            Target::Tool => Entity::Tool,
        }
    }
}

/// The names a `use` brings into scope, each with what it refers to or why
/// it does not resolve.
type Imports<'a> = Vec<(&'a Ident, CResult<Entity<'a>>)>;

/// What the path before `::{...}` in a `use` names.
#[derive(Debug, Clone)]
enum Prefix {
    /// `use std::{math, json};`
    Std,
    /// `use std::math::{sqrt, PI};`
    Module(&'static Module),
    /// `use tools::{search, fetch};` or `use tools::web::{get};`, with the
    /// path before `::{`.
    Tools(String),
}

/// The parameters of a function whose arguments the checker counts.
#[derive(Debug, Clone, Copy)]
enum Params<'a> {
    User(&'a [Param]),
    Builtin(&'static [&'static str]),
}

impl Params<'_> {
    fn len(self) -> usize {
        match self {
            Params::User(params) => params.len(),
            Params::Builtin(params) => params.len(),
        }
    }

    fn names(self) -> Vec<String> {
        match self {
            Params::User(params) => params.iter().map(|param| param.name.name.clone()).collect(),
            Params::Builtin(params) => params.iter().map(|name| (*name).to_string()).collect(),
        }
    }
}

/// A change to the binding at the root of a place.
#[derive(Debug, Clone, Copy)]
enum Change<'e> {
    /// An assignment to the place, such as `x = 1;` or `v[0] += 1;`.
    Assign(&'e Place),
    /// A call of the mutating method `method` on the binding, or on an
    /// element of it if `element`. `span` runs from the receiver to the
    /// method name.
    Method {
        method: &'e str,
        element: bool,
        span: Span,
    },
}

impl Change<'_> {
    fn span(self) -> Span {
        match self {
            Change::Assign(place) => place.span,
            Change::Method { span, .. } => span,
        }
    }

    /// "assign to `x`", "assign to an element of `v`" or "call `push` on `v`".
    fn action(self, root: &str) -> String {
        let shown = quote(root);
        match self {
            Change::Assign(place) if place.indices.is_empty() => format!("assign to {shown}"),
            Change::Assign(_) => format!("assign to an element of {shown}"),
            Change::Method {
                method,
                element: false,
                ..
            } => format!("call {} on {shown}", quote(method)),
            Change::Method { method, .. } => {
                format!("call {} on an element of {shown}", quote(method))
            }
        }
    }
}

/// How a name that is not declared was used, which decides the hint.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Usage {
    Read,
    /// Read as the callee of a call, such as `len(x)`.
    Call,
    Assign,
}

/// A block, loop or function scope.
struct Scope<'a> {
    bindings: HashMap<&'a str, Binding<'a>>,
    /// The statements of the block that opened the scope, which may declare a
    /// name further down than a read of it.
    stmts: &'a [Stmt],
}

impl<'a> Scope<'a> {
    fn new(stmts: &'a [Stmt]) -> Scope<'a> {
        Scope {
            bindings: HashMap::new(),
            stmts,
        }
    }
}

pub(super) struct Checker<'a> {
    grants: &'a Grants,
    /// The top-level scope.
    top: HashMap<&'a str, TopEntry<'a>>,
    /// The scopes inside the top level or the current function, innermost
    /// last. Inside a function, the first one holds the parameters and the
    /// top level of the body.
    scopes: Vec<Scope<'a>>,
    /// The function whose body is being checked.
    function: Option<&'a FnDecl>,
}

impl<'a> Checker<'a> {
    /// A checker whose top-level scope holds the prelude and every top-level
    /// declaration of `program`.
    pub(super) fn new(program: &'a Program, grants: &'a Grants) -> Checker<'a> {
        let mut checker = Checker {
            grants,
            top: HashMap::new(),
            scopes: Vec::new(),
            function: None,
        };
        for item in &modules::PRELUDE {
            checker.top.insert(
                item.name,
                TopEntry {
                    entity: Entity::Builtin(item),
                    declared: None,
                    ready: true,
                },
            );
        }
        checker.hoist(program);
        checker
    }

    /// Enters the top-level declarations in source order. The first
    /// declaration of a name wins; the walk reports any later one as E0302.
    /// A `use` that does not resolve is skipped, because the walk reports it
    /// before reaching any other statement.
    fn hoist(&mut self, program: &'a Program) {
        for stmt in &program.stmts {
            match &stmt.kind {
                StmtKind::Use(decl) => {
                    let Ok(imports) = self.imports(decl, stmt.span) else {
                        continue;
                    };
                    for (name, entity) in imports {
                        if let Ok(entity) = entity {
                            self.hoist_name(name, entity, true);
                        }
                    }
                }
                StmtKind::Let { name, mutable, .. } => {
                    let binding = Binding {
                        mutable: *mutable,
                        origin: Origin::Let,
                    };
                    self.hoist_name(name, Entity::Binding(binding), false);
                }
                StmtKind::Fn(decl) => self.hoist_name(&decl.name, Entity::Function(decl), true),
                _ => {}
            }
        }
    }

    fn hoist_name(&mut self, name: &'a Ident, entity: Entity<'a>, ready: bool) {
        self.top.entry(&name.name).or_insert(TopEntry {
            entity,
            declared: Some(name.span),
            ready,
        });
    }

    pub(super) fn program(&mut self, program: &'a Program) -> CResult {
        self.stmts(&program.stmts)
    }

    fn at_top_level(&self) -> bool {
        self.function.is_none() && self.scopes.is_empty()
    }

    // -- Statements ----------------------------------------------------------

    fn stmts(&mut self, stmts: &'a [Stmt]) -> CResult {
        for stmt in stmts {
            self.stmt(stmt)?;
        }
        Ok(())
    }

    fn stmt(&mut self, stmt: &'a Stmt) -> CResult {
        match &stmt.kind {
            StmtKind::Use(decl) => self.use_decl(decl, stmt.span),
            StmtKind::Let {
                name,
                mutable,
                ty,
                value,
            } => self.let_stmt(name, *mutable, ty.as_ref(), value),
            StmtKind::Assign { target, value, .. } => self.assign(target, value),
            StmtKind::Expr(expr) => self.expr(expr),
            StmtKind::If {
                cond,
                then_block,
                else_branch,
            } => {
                self.expr(cond)?;
                self.block(then_block)?;
                match else_branch.as_deref() {
                    None => Ok(()),
                    Some(Else::Block(block)) => self.block(block),
                    Some(Else::If(stmt)) => self.stmt(stmt),
                }
            }
            StmtKind::While { cond, body } => {
                self.expr(cond)?;
                self.block(body)
            }
            StmtKind::For { var, iter, body } => self.for_stmt(var, iter, body),
            StmtKind::Break | StmtKind::Continue | StmtKind::Return(None) => Ok(()),
            StmtKind::Return(Some(value)) => self.expr(value),
            StmtKind::Fn(decl) => self.function(decl),
            StmtKind::Block(block) => self.block(block),
        }
    }

    fn block(&mut self, block: &'a Block) -> CResult {
        self.scopes.push(Scope::new(&block.stmts));
        let result = self.stmts(&block.stmts);
        self.scopes.pop();
        result
    }

    fn use_decl(&mut self, decl: &'a UseDecl, span: Span) -> CResult {
        let top_level = self.at_top_level();
        for (name, entity) in self.imports(decl, span)? {
            entity?;
            if top_level {
                self.declare_top(name)?;
            }
        }
        Ok(())
    }

    fn let_stmt(
        &mut self,
        name: &'a Ident,
        mutable: bool,
        ty: Option<&'a Type>,
        value: &'a Expr,
    ) -> CResult {
        not_a_type_name(name, "binding")?;
        let top_level = self.at_top_level();
        if top_level {
            self.declare_top(name)?;
        } else {
            self.declare_local(name)?;
        }
        if let Some(ty) = ty {
            map_keys(ty)?;
        }
        self.expr(value)?;
        let binding = Binding {
            mutable,
            origin: Origin::Let,
        };
        if !top_level {
            self.bind(name, binding);
        } else if let Some(entry) = self.top.get_mut(name.name.as_str()) {
            entry.ready = true;
        }
        Ok(())
    }

    /// Checks the target's binding, then the index expressions, then the
    /// value.
    fn assign(&mut self, target: &'a Place, value: &'a Expr) -> CResult {
        self.changing(&target.root, Change::Assign(target))?;
        for index in &target.indices {
            self.expr(index)?;
        }
        self.expr(value)
    }

    /// The loop variable gets a scope of its own around the body, which is
    /// a block like any other and may shadow it.
    fn for_stmt(&mut self, var: &'a Ident, iter: &'a Expr, body: &'a Block) -> CResult {
        not_a_type_name(var, "loop variable")?;
        self.expr(iter)?;
        let binding = Binding {
            mutable: false,
            origin: Origin::Loop,
        };
        let mut scope = Scope::new(&[]);
        scope.bindings.insert(&var.name, binding);
        self.scopes.push(scope);
        let result = self.block(body);
        self.scopes.pop();
        result
    }

    fn function(&mut self, decl: &'a FnDecl) -> CResult {
        not_a_type_name(&decl.name, "function")?;
        if self.at_top_level() {
            self.declare_top(&decl.name)?;
        }
        let outer_scopes = std::mem::take(&mut self.scopes);
        let outer_function = self.function.replace(decl);
        let result = self.function_body(decl);
        self.scopes = outer_scopes;
        self.function = outer_function;
        result
    }

    /// The parameters and the body share the function's top scope.
    fn function_body(&mut self, decl: &'a FnDecl) -> CResult {
        self.scopes.push(Scope::new(&decl.body.stmts));
        for param in &decl.params {
            not_a_type_name(&param.name, "parameter")?;
            self.declare_local(&param.name)?;
            map_keys(&param.ty)?;
            let binding = Binding {
                mutable: param.mutable,
                origin: Origin::Param(&param.ty),
            };
            self.bind(&param.name, binding);
        }
        if let Some(ret) = &decl.ret {
            map_keys(ret)?;
        }
        self.stmts(&decl.body.stmts)
    }

    // -- Declarations --------------------------------------------------------

    /// E0302 unless `name` is the declaration that the top-level scope holds
    /// for it.
    fn declare_top(&self, name: &Ident) -> CResult {
        match self.top.get(name.name.as_str()) {
            Some(entry) if entry.declared != Some(name.span) => {
                let previous = match entry.declared {
                    None => Previous::Prelude,
                    Some(_) => Previous::Top(entry.entity),
                };
                fail(redeclared(name, previous))
            }
            _ => Ok(()),
        }
    }

    /// E0302 if `name` is already declared in the innermost scope.
    fn declare_local(&self, name: &Ident) -> CResult {
        match self
            .scopes
            .last()
            .and_then(|scope| scope.bindings.get(name.name.as_str()))
        {
            Some(binding) => fail(redeclared(name, Previous::Local(*binding))),
            None => Ok(()),
        }
    }

    fn bind(&mut self, name: &'a Ident, binding: Binding<'a>) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.bindings.insert(&name.name, binding);
        }
    }

    /// Checks that the binding `root` names may change: it must be `mut`,
    /// and a function may not change a top-level binding.
    fn changing(&self, root: &Ident, change: Change<'_>) -> CResult {
        match self.lookup(&root.name) {
            Lookup::Local(binding) if binding.mutable => Ok(()),
            Lookup::Local(binding) => fail(immutable(root, binding, change)),
            Lookup::Top(Entity::Binding(binding)) if let Some(function) = self.function => {
                fail(top_level_change(function, root, binding, change))
            }
            Lookup::Top(Entity::Binding(binding)) if binding.mutable => Ok(()),
            Lookup::Top(Entity::Binding(binding)) => fail(immutable(root, binding, change)),
            // A method call on a function or a module is the runtime's
            // unknown-method error.
            Lookup::Top(entity) => match change {
                Change::Assign(_) => fail(not_a_binding(root, entity, change)),
                Change::Method { .. } => Ok(()),
            },
            Lookup::Later(declared) => fail(declared_later(root, declared)),
            Lookup::Missing => fail(self.undeclared(root, Usage::Assign)),
        }
    }

    // -- Names ---------------------------------------------------------------

    fn lookup(&self, name: &str) -> Lookup<'a> {
        for scope in self.scopes.iter().rev() {
            if let Some(binding) = scope.bindings.get(name) {
                return Lookup::Local(*binding);
            }
        }
        match self.top.get(name) {
            Some(entry) if entry.ready || self.function.is_some() => Lookup::Top(entry.entity),
            Some(entry) => Lookup::Later(entry.declared.unwrap_or(Span::point(0))),
            None => Lookup::Missing,
        }
    }

    /// Checks a name read as a value or called.
    fn read(&self, name: &str, span: Span, usage: Usage) -> CResult {
        match self.lookup(name) {
            Lookup::Local(_) => Ok(()),
            Lookup::Top(Entity::Module(module)) => fail(module_as_value(name, module, span)),
            Lookup::Top(_) => Ok(()),
            Lookup::Later(declared) => fail(declared_later(&ident(name, span), declared)),
            Lookup::Missing => fail(self.undeclared(&ident(name, span), usage)),
        }
    }

    /// Where an open block declares `name` at or after `at`, if one does: a
    /// local read before its declaration, or in its own initializer.
    fn declared_further_down(&self, name: &str, at: Span) -> Option<Span> {
        self.scopes.iter().rev().find_map(|scope| {
            scope.stmts.iter().find_map(|stmt| match &stmt.kind {
                StmtKind::Let { name: declared, .. }
                    if declared.name == name && stmt.span.end > at.start =>
                {
                    Some(declared.span)
                }
                _ => None,
            })
        })
    }

    /// Every name the walk could resolve here, for near-miss hints.
    fn names_in_scope(&self) -> Vec<&'a str> {
        let mut names: Vec<&'a str> = self
            .scopes
            .iter()
            .flat_map(|scope| scope.bindings.keys().copied())
            .collect();
        names.extend(
            self.top
                .iter()
                .filter(|(_, entry)| entry.ready || self.function.is_some())
                .map(|(name, _)| *name),
        );
        names
    }

    /// E0301 for `name`, with the most useful hint.
    fn undeclared(&self, name: &Ident, usage: Usage) -> Diagnostic {
        if let Some(declared) = self.declared_further_down(&name.name, name.span) {
            return declared_later(name, declared);
        }
        let shown = &name.name;
        let declare = quote(&format!("poo {shown} = ..."));
        let hint = if let Some(hint) = slip_hint(shown, usage) {
            hint
        } else if let (Some(module), false) = (modules::std_home(shown), usage == Usage::Assign) {
            let path = format!("std::{}::{shown}", module.name);
            format!(
                "{} is in {}: add {} or write {}",
                quote(shown),
                quote(&format!("std::{}", module.name)),
                quote(&format!("use {path};")),
                quote(&path)
            )
        } else if let Some(near) = near_miss(shown, self.names_in_scope()) {
            match usage {
                Usage::Read | Usage::Call => format!("did you mean {}?", quote(near)),
                Usage::Assign => format!(
                    "did you mean {}? If not, declare it with {declare}",
                    quote(near)
                ),
            }
        } else if self.function.is_some() {
            format!(
                "declare it with {declare}, or pass it in as a parameter: a function sees only \
                 its own parameters and locals and the top level"
            )
        } else {
            format!("declare it with {declare}")
        };
        Diagnostic::new(
            codes::UNDECLARED_NAME,
            format!("{} is not declared", quote(shown)),
        )
        .with_span(name.span)
        .with_hint(hint)
    }

    // -- Expressions ---------------------------------------------------------

    fn exprs(&mut self, exprs: &'a [Expr]) -> CResult {
        for expr in exprs {
            self.expr(expr)?;
        }
        Ok(())
    }

    fn expr(&mut self, expr: &'a Expr) -> CResult {
        match &expr.kind {
            ExprKind::Null
            | ExprKind::Bool(_)
            | ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Str(_) => Ok(()),
            ExprKind::Vec(items) => self.exprs(items),
            ExprKind::Map(entries) => {
                for (_, value) in entries {
                    self.expr(value)?;
                }
                Ok(())
            }
            ExprKind::Ident(name) => self.read(name, expr.span, Usage::Read),
            ExprKind::Path(segments) => self.path_value(segments, expr.span),
            ExprKind::Unary { expr, .. } => self.expr(expr),
            ExprKind::Binary { lhs, rhs, .. } => {
                self.expr(lhs)?;
                self.expr(rhs)
            }
            ExprKind::Range { start, end } => {
                self.expr(start)?;
                self.expr(end)
            }
            ExprKind::Call { callee, args } => self.call(callee, args, expr.span),
            ExprKind::Method {
                receiver,
                name,
                args,
            } => self.method(receiver, name, args),
            ExprKind::Index { target, index } => {
                self.expr(target)?;
                self.expr(index)
            }
            ExprKind::Field { target, .. } => self.expr(target),
        }
    }

    /// Checks a module path read as a value, such as `std::math::PI`.
    fn path_value(&self, segments: &'a [Ident], span: Span) -> CResult {
        match self.resolve_path(segments, span, false)? {
            Target::Module(module) => fail(module_as_value(&path_text(segments), module, span)),
            Target::Item(..) | Target::Tool => Ok(()),
        }
    }

    /// Checks the receiver, then that a mutating method may change it, then
    /// the arguments.
    fn method(&mut self, receiver: &'a Expr, name: &'a Ident, args: &'a [Expr]) -> CResult {
        self.expr(receiver)?;
        if MUTATING_METHODS.contains(&name.name.as_str()) {
            self.mutating_method(receiver, name)?;
        }
        self.exprs(args)
    }

    /// Checks a mutating method call whose receiver is a binding or an
    /// element of one. Any other receiver is a temporary value, which may
    /// change freely.
    fn mutating_method(&self, receiver: &Expr, name: &Ident) -> CResult {
        let mut current = receiver;
        let mut element = false;
        loop {
            match &current.kind {
                ExprKind::Ident(root) => {
                    let change = Change::Method {
                        method: &name.name,
                        element,
                        span: receiver.span.to(name.span),
                    };
                    return self.changing(&ident(root, current.span), change);
                }
                ExprKind::Index { target, .. } => {
                    current = target;
                    element = true;
                }
                _ => return Ok(()),
            }
        }
    }

    /// Checks the callee, then the number of arguments if the callee is a
    /// named function, then the arguments.
    fn call(&mut self, callee: &'a Expr, args: &'a [Expr], span: Span) -> CResult {
        let params = match &callee.kind {
            ExprKind::Ident(name) => {
                self.read(name, callee.span, Usage::Call)?;
                self.params_of(name)
            }
            ExprKind::Path(_) => {
                self.expr(callee)?;
                self.path_params(callee)
            }
            _ => {
                self.expr(callee)?;
                None
            }
        };
        if let Some(params) = params
            && params.len() != args.len()
        {
            return fail(wrong_arity(callee, params, args.len(), span));
        }
        self.exprs(args)
    }

    /// The parameters of the function that `name` calls, if it is a named
    /// function with a fixed number of parameters.
    fn params_of(&self, name: &str) -> Option<Params<'a>> {
        match self.lookup(name) {
            Lookup::Top(Entity::Function(decl)) => Some(Params::User(&decl.params)),
            Lookup::Top(Entity::Builtin(item)) => item.params().map(Params::Builtin),
            _ => None,
        }
    }

    /// The parameters of the `std` function a path names, if it names one.
    fn path_params(&self, callee: &'a Expr) -> Option<Params<'a>> {
        let ExprKind::Path(segments) = &callee.kind else {
            return None;
        };
        match self.resolve_path(segments, callee.span, false) {
            Ok(Target::Item(_, item)) => item.params().map(Params::Builtin),
            _ => None,
        }
    }

    // -- Modules -------------------------------------------------------------

    /// What each name of a `use` refers to, in source order. An error in the
    /// path before `::{...}` fails the whole declaration; an error in one item
    /// is that item's.
    fn imports(&self, decl: &'a UseDecl, span: Span) -> CResult<Imports<'a>> {
        let Some(items) = &decl.items else {
            let Some(name) = decl.path.last() else {
                return Ok(Vec::new());
            };
            let entity = self
                .resolve_path(&decl.path, span, true)
                .map(Target::entity);
            return Ok(vec![(name, entity)]);
        };
        let prefix = self.resolve_prefix(&decl.path, items, span)?;
        Ok(items
            .iter()
            .map(|item| (item, self.resolve_item(&prefix, item)))
            .collect())
    }

    /// What the path before `::{...}` names: `std`, a `std` module, or a
    /// namespace of host tools.
    fn resolve_prefix(&self, path: &'a [Ident], items: &[Ident], span: Span) -> CResult<Prefix> {
        match path {
            [root] if root.name == "std" => return Ok(Prefix::Std),
            [root, ..] if root.name == "tools" => return Ok(Prefix::Tools(path_text(path))),
            _ => {}
        }
        match self.resolve_path(path, span, true)? {
            Target::Module(module) => Ok(Prefix::Module(module)),
            Target::Item(module, item) => {
                let next = items.first().map_or(span, |next| next.span);
                fail(not_a_module(module, item, next))
            }
            // Not reached: a path from `tools` is a `Prefix::Tools`.
            Target::Tool => Ok(Prefix::Tools(path_text(path))),
        }
    }

    /// What an item of `use prefix::{item}` refers to.
    fn resolve_item<'e>(&self, prefix: &Prefix, item: &Ident) -> CResult<Entity<'e>> {
        match prefix {
            Prefix::Std => match modules::std_module(&item.name) {
                Some(module) => Ok(Entity::Module(module)),
                None => fail(unknown_std_module(item)),
            },
            Prefix::Module(module) => match module.item(&item.name) {
                Some(found) => Ok(Entity::Builtin(found)),
                None => fail(unknown_item(module, item)),
            },
            Prefix::Tools(namespace) => {
                self.granted(&format!("{namespace}::{}", item.name), item.span)?;
                Ok(Entity::Tool)
            }
        }
    }

    /// E0601 unless the host has granted the tool at `path`.
    fn granted(&self, path: &str, span: Span) -> CResult {
        if self.grants.is_granted(path) {
            Ok(())
        } else {
            fail(ungranted(path, span))
        }
    }

    /// Resolves a module path such as `std::math::sqrt` or `tools::search`.
    /// In a `use`, the path must start at `std` or `tools`; in an expression
    /// it may also start at a module brought in by `use`, such as
    /// `math::sqrt`. A path from `tools` must name a granted tool.
    fn resolve_path(&self, segments: &'a [Ident], span: Span, in_use: bool) -> CResult<Target> {
        let Some((root, rest)) = segments.split_first() else {
            return fail(
                Diagnostic::new(codes::UNKNOWN_MODULE_ITEM, "empty module path")
                    .with_span(span)
                    .with_hint("write a full path, such as `std::math::sqrt`"),
            );
        };
        if root.name == "tools"
            && let Some(last) = segments.last()
            && segments.len() > 1
        {
            self.granted(&path_text(segments), root.span.to(last.span))?;
            return Ok(Target::Tool);
        }
        let (module, rest) = if root.name == "std" {
            let Some((name, rest)) = rest.split_first() else {
                return fail(std_alone(root));
            };
            match modules::std_module(&name.name) {
                Some(module) => (module, rest),
                None => return fail(unknown_std_module(name)),
            }
        } else if !in_use && let Some(module) = self.imported_module(&root.name) {
            (module, rest)
        } else {
            return fail(self.unknown_root(root, segments, in_use));
        };
        let Some((name, rest)) = rest.split_first() else {
            return Ok(Target::Module(module));
        };
        let Some(item) = module.item(&name.name) else {
            return fail(unknown_item(module, name));
        };
        if let Some(next) = rest.first() {
            return fail(not_a_module(module, item, next.span));
        }
        Ok(Target::Item(module, item))
    }

    /// The `std` module that a `use` brought in as `name`, such as `math`.
    fn imported_module(&self, name: &str) -> Option<&'static Module> {
        match self.top.get(name) {
            Some(TopEntry {
                entity: Entity::Module(module),
                ..
            }) => Some(module),
            _ => None,
        }
    }

    /// E0307 for a path that does not start at `std` or an imported module.
    fn unknown_root(&self, root: &Ident, segments: &[Ident], in_use: bool) -> Diagnostic {
        let shown = &root.name;
        if let Some(provides) = modules::host_module(shown) {
            return host_module(shown, provides, root.span);
        }
        let message = match self.top.get(shown.as_str()) {
            Some(entry) if !matches!(entry.entity, Entity::Module(_)) && !in_use => {
                format!("{} is not a module", quote(shown))
            }
            _ => format!("there is no module {}", quote(shown)),
        };
        let hint = if modules::std_module(shown).is_some() {
            let path = format!("std::{}", path_text(segments));
            if in_use {
                format!(
                    "start the path at `std`: write {}",
                    quote(&format!("use {path};"))
                )
            } else {
                format!(
                    "write {} or add {}",
                    quote(&path),
                    quote(&format!("use std::{shown};"))
                )
            }
        } else {
            let mut roots = vec!["std", "tools"];
            if !in_use {
                roots.extend(self.top.iter().filter_map(|(name, entry)| {
                    matches!(entry.entity, Entity::Module(_)).then_some(*name)
                }));
            }
            match near_miss(shown, roots) {
                Some(near) => format!("did you mean {}?", quote(near)),
                None => "module paths start at `std` or `tools`, such as `std::math::sqrt` or \
                         `tools::search`"
                    .to_string(),
            }
        };
        Diagnostic::new(codes::UNKNOWN_MODULE_ITEM, message)
            .with_span(root.span)
            .with_hint(hint)
    }
}

fn ident(name: &str, span: Span) -> Ident {
    Ident {
        name: name.to_string(),
        span,
    }
}

/// The segments of a path joined with `::`.
fn path_text(segments: &[Ident]) -> String {
    segments
        .iter()
        .map(|segment| segment.name.as_str())
        .collect::<Vec<_>>()
        .join("::")
}

/// The callee of a call as written, such as `add` or `std::math::pow`.
fn callee_text(callee: &Expr) -> String {
    match &callee.kind {
        ExprKind::Ident(name) => name.clone(),
        ExprKind::Path(segments) => path_text(segments),
        _ => "the function".to_string(),
    }
}

/// "no arguments", "1 argument" or "3 arguments".
fn arguments(count: usize) -> String {
    match count {
        0 => "no arguments".to_string(),
        1 => "1 argument".to_string(),
        _ => format!("{count} arguments"),
    }
}

// -- Diagnostics -------------------------------------------------------------

/// What a redeclared name was declared as first.
enum Previous<'a> {
    Prelude,
    Top(Entity<'a>),
    Local(Binding<'a>),
}

/// E0302 for a second declaration of `name` in one scope.
fn redeclared(name: &Ident, previous: Previous<'_>) -> Diagnostic {
    let shown = quote(&name.name);
    let rename = "pick another name".to_string();
    let (message, hint) = match previous {
        Previous::Prelude => (
            format!("{shown} is a prelude function, so it cannot be redeclared at the top level"),
            format!("{rename}; a block or function may shadow it, but the top level may not"),
        ),
        Previous::Top(Entity::Function(_)) => (
            format!("{shown} is already declared as a function"),
            "rename one of them; functions cannot be overloaded".to_string(),
        ),
        Previous::Top(Entity::Builtin(_) | Entity::Module(_) | Entity::Tool) => (
            format!("{shown} is already brought into scope by `use`"),
            format!("{rename}, or remove the duplicate `use`"),
        ),
        Previous::Top(Entity::Binding(binding)) => (
            format!("{shown} is already declared at the top level"),
            reassign_hint(&name.name, binding),
        ),
        Previous::Local(
            binding @ Binding {
                origin: Origin::Param(ty),
                ..
            },
        ) => (
            format!("{shown} is already a parameter of this function"),
            if binding.mutable {
                reassign_hint(&name.name, binding)
            } else {
                format!(
                    "{rename}, or declare the parameter as {} and assign to it",
                    quote(&format!("mut {}: {ty}", name.name))
                )
            },
        ),
        Previous::Local(binding) => (
            format!("{shown} is already declared in this scope"),
            reassign_hint(&name.name, binding),
        ),
    };
    Diagnostic::new(codes::REDECLARED_NAME, message)
        .with_span(name.span)
        .with_hint(hint)
}

/// How to change an existing binding instead of declaring it again.
fn reassign_hint(name: &str, binding: Binding<'_>) -> String {
    if binding.mutable {
        format!(
            "assign to the existing binding with {}, or pick another name",
            quote(&format!("{name} = ..."))
        )
    } else {
        format!(
            "pick another name, or declare the first one as {} and assign to it",
            quote(&format!("poo mut {name}"))
        )
    }
}

/// A hint for an undeclared name that is a predictable slip: a type name
/// used as a value or a conversion, `len(x)`, or a bare `std` or `tools`.
fn slip_hint(name: &str, usage: Usage) -> Option<String> {
    let shown = quote(name);
    if TYPE_NAMES.contains(&name) {
        return Some(match (name, usage) {
            (_, Usage::Assign) => format!("{shown} names a type; pick another name"),
            ("range", _) => "write `0..n` (or `(0..n).step(k)`)".to_string(),
            ("str" | "int" | "float", Usage::Call) => {
                format!("convert explicitly: {}", quote(&format!("x.to_{name}()")))
            }
            _ => format!(
                "{shown} names a type, not a value; compare type names as strings, such as {}",
                quote(&format!("type_of(x) == \"{name}\""))
            ),
        });
    }
    match (name, usage) {
        (_, Usage::Assign) => None,
        ("len", _) => Some("write `x.len()`".to_string()),
        ("std", _) => Some("write a full path, such as `std::math::sqrt`".to_string()),
        ("tools", _) => Some("write a full tool path, such as `tools::search`".to_string()),
        _ => None,
    }
}

/// E0303 or E0304 for a change to a binding that is not `mut`.
fn immutable(root: &Ident, binding: Binding<'_>, change: Change<'_>) -> Diagnostic {
    let code = match change {
        Change::Assign(_) => codes::ASSIGN_TO_IMMUTABLE,
        Change::Method { .. } => codes::MUTATE_IMMUTABLE,
    };
    let name = &root.name;
    let (reason, hint) = match binding.origin {
        Origin::Let => (
            "it is not declared `mut`",
            format!("declare it as {}", quote(&format!("poo mut {name} = ..."))),
        ),
        Origin::Param(ty) => (
            "it is not declared `mut`",
            format!(
                "declare the parameter as {}",
                quote(&format!("mut {name}: {ty}"))
            ),
        ),
        Origin::Loop => (
            "a loop variable cannot be changed",
            format!(
                "copy it into a mutable binding first, such as {}",
                quote(&format!("poo mut value = {name}"))
            ),
        ),
    };
    Diagnostic::new(code, format!("cannot {}: {reason}", change.action(name)))
        .with_span(change.span())
        .with_hint(hint)
}

/// E0303 for an assignment to a function, module or constant.
fn not_a_binding(root: &Ident, entity: Entity<'_>, change: Change<'_>) -> Diagnostic {
    let what = match entity {
        Entity::Builtin(Item {
            kind: ItemKind::Constant,
            ..
        }) => "a constant",
        Entity::Module(_) => "a module",
        Entity::Binding(_) | Entity::Function(_) | Entity::Builtin(_) | Entity::Tool => {
            "a function"
        }
    };
    Diagnostic::new(
        codes::ASSIGN_TO_IMMUTABLE,
        format!("cannot {}: it is {what}", change.action(&root.name)),
    )
    .with_span(change.span())
    .with_hint("declare a new binding with another name, such as `poo value = ...`")
}

/// E0305 for a function body that changes a top-level binding. The fix is
/// an assignment at the top level, which needs the binding to be `mut`.
fn top_level_change(
    function: &FnDecl,
    root: &Ident,
    binding: Binding<'_>,
    change: Change<'_>,
) -> Diagnostic {
    let assignment = quote(&format!("{} = {}(...)", root.name, function.name.name));
    let hint = if binding.mutable {
        format!("return the new value and assign it at the top level, such as {assignment}")
    } else {
        format!(
            "declare it as {}, then return the new value and assign it at the top level, \
             such as {assignment}",
            quote(&format!("poo mut {} = ...", root.name))
        )
    };
    Diagnostic::new(
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        format!(
            "function {} cannot change the top-level binding {}",
            quote(&function.name.name),
            quote(&root.name)
        ),
    )
    .with_span(change.span())
    .with_hint(hint)
}

/// E0301 for a read of a binding before the walk has passed its declaration
/// at `declared`: further down the same block or the top level, or in its own
/// initializer.
fn declared_later(name: &Ident, declared: Span) -> Diagnostic {
    let hint = if name.span.start < declared.start {
        format!(
            "{} is declared further down; move its declaration above this line",
            quote(&name.name)
        )
    } else {
        "a binding is not in scope in its own initializer; compute the value from other names"
            .to_string()
    };
    Diagnostic::new(
        codes::UNDECLARED_NAME,
        format!("{} is not declared yet", quote(&name.name)),
    )
    .with_span(name.span)
    .with_hint(hint)
}

/// E0306 if `name` is a type name.
fn not_a_type_name(name: &Ident, what: &str) -> CResult {
    if !TYPE_NAMES.contains(&name.name.as_str()) {
        return Ok(());
    }
    let shown = quote(&name.name);
    fail(
        Diagnostic::new(
            codes::TYPE_NAME_AS_NAME,
            format!("{shown} names a type, so it cannot be a {what} name"),
        )
        .with_span(name.span)
        .with_hint(format!("{shown} names a type; pick another name")),
    )
}

/// E0309 for the first `map` type in `ty`, in source order, whose key type
/// is not `str`.
fn map_keys(ty: &Type) -> CResult {
    let mut pending = vec![ty];
    while let Some(ty) = pending.pop() {
        match &ty.kind {
            TypeKind::Vec(inner) | TypeKind::Optional(inner) => pending.push(inner),
            TypeKind::Map { key, value } => {
                if key.kind != TypeKind::Str {
                    return fail(
                        Diagnostic::new(
                            codes::NON_STR_MAP_KEY,
                            format!(
                                "map keys must be `str`, but this map type has {} keys",
                                quote(&key.to_string())
                            ),
                        )
                        .with_span(key.span)
                        .with_hint(format!(
                            "write {} and convert each key with `.to_str()`",
                            quote(&format!("map[str, {value}]"))
                        )),
                    );
                }
                pending.push(value);
            }
            TypeKind::Int
            | TypeKind::Float
            | TypeKind::Bool
            | TypeKind::Str
            | TypeKind::Null
            | TypeKind::Any
            | TypeKind::Range => {}
        }
    }
    Ok(())
}

/// E0308 for a call of a named function with the wrong number of arguments.
fn wrong_arity(callee: &Expr, params: Params<'_>, given: usize, span: Span) -> Diagnostic {
    let name = callee_text(callee);
    let shown = quote(&name);
    let expected = arguments(params.len());
    let given = if given == 0 {
        "none".to_string()
    } else {
        given.to_string()
    };
    let signature = format!("{name}({})", params.names().join(", "));
    Diagnostic::new(
        codes::WRONG_ARITY,
        format!("{shown} takes {expected}, but this call passes {given}"),
    )
    .with_span(span)
    .with_hint(format!("call it as {}", quote(&signature)))
}

/// E0307 for a module used where a value is expected.
fn module_as_value(written: &str, module: &Module, span: Span) -> Diagnostic {
    let prefix = written.strip_suffix(module.name).unwrap_or("");
    Diagnostic::new(
        codes::UNKNOWN_MODULE_ITEM,
        format!("{} is a module, not a value", quote(written)),
    )
    .with_span(span)
    .with_hint(format!(
        "use one of its items, such as {}",
        quote(&format!("{prefix}{}", module.example))
    ))
}

/// E0601 for a tool the host has not granted.
fn ungranted(path: &str, span: Span) -> Diagnostic {
    let shown = quote_path(path);
    let flag = quote_path(&format!("--allow {path}"));
    Diagnostic::new(
        codes::UNGRANTED_TOOL,
        format!("the host has not granted {shown}"),
    )
    .with_span(span)
    .with_hint(format!("grant {shown} to the engine (CLI: {flag})"))
}

/// The longest tool path that a message quotes in full, in chars. The grant
/// is the actionable part, so it is cut only if it is very long.
const PATH_CHARS: usize = 200;

/// Quotes a path in full when it is plain text of a bounded length, and
/// through [`quote`] otherwise.
fn quote_path(path: &str) -> String {
    let plain = path
        .chars()
        .all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, '_' | ':' | '-' | ' '));
    if plain && path.len() <= PATH_CHARS {
        format!("`{path}`")
    } else {
        quote(path)
    }
}

/// E0307 for `std` with nothing after it.
fn std_alone(root: &Ident) -> Diagnostic {
    Diagnostic::new(
        codes::UNKNOWN_MODULE_ITEM,
        "`std` is not a value; name one of its modules",
    )
    .with_span(root.span)
    .with_hint("write a full path, such as `std::math::sqrt`")
}

/// E0307 for `std::name` when `std` has no such module.
fn unknown_std_module(name: &Ident) -> Diagnostic {
    let shown = &name.name;
    if let Some(provides) = modules::host_module(shown) {
        return host_module(&format!("std::{shown}"), provides, name.span);
    }
    let path = quote(&format!("std::{shown}"));
    let (message, hint) = if modules::prelude(shown).is_some() {
        (
            format!("there is no {path}: {} is in the prelude", quote(shown)),
            format!(
                "call {} directly; prelude functions need no `use`",
                quote(&format!("{shown}(...)"))
            ),
        )
    } else if let Some(module) = modules::std_home(shown) {
        (
            format!("there is no module {path}"),
            format!(
                "{} is in {}",
                quote(shown),
                quote(&format!("std::{}::{shown}", module.name))
            ),
        )
    } else {
        let names = modules::STD.iter().map(|module| module.name);
        let hint = match near_miss(shown, names) {
            Some(near) => format!("did you mean {}?", quote(&format!("std::{near}"))),
            None => "the `std` modules are `std::math` and `std::json`".to_string(),
        };
        (format!("there is no module {path}"), hint)
    };
    Diagnostic::new(codes::UNKNOWN_MODULE_ITEM, message)
        .with_span(name.span)
        .with_hint(hint)
}

/// E0307 for a module that v0.2 leaves to the host, such as `std::time`.
fn host_module(written: &str, provides: &str, span: Span) -> Diagnostic {
    Diagnostic::new(
        codes::UNKNOWN_MODULE_ITEM,
        format!(
            "there is no module {}: v0.2 has no {provides}",
            quote(written)
        ),
    )
    .with_span(span)
    .with_hint("hosts provide these as tools: call the `tools::` function your host grants")
}

/// E0307 for `module::name` when the module has no such item.
fn unknown_item(module: &Module, name: &Ident) -> Diagnostic {
    let shown = &name.name;
    let path = format!("std::{}", module.name);
    let hint = if let Some(near) = near_miss(shown, module.items.iter().map(|item| item.name)) {
        format!("did you mean {}?", quote(&format!("{path}::{near}")))
    } else if let Some(home) = modules::std_home(shown) {
        format!(
            "{} is in {}",
            quote(shown),
            quote(&format!("std::{}::{shown}", home.name))
        )
    } else if modules::prelude(shown).is_some() {
        format!(
            "{} is in the prelude: call it directly, without `use`",
            quote(shown)
        )
    } else {
        format!("{} has {}", quote(&path), module.item_list())
    };
    Diagnostic::new(
        codes::UNKNOWN_MODULE_ITEM,
        format!("{} has no item {}", quote(&path), quote(shown)),
    )
    .with_span(name.span)
    .with_hint(hint)
}

/// E0307 for a path that goes on after an item, such as
/// `std::math::sqrt::x`. The span is what follows the item.
fn not_a_module(module: &Module, item: &Item, span: Span) -> Diagnostic {
    let path = format!("std::{}::{}", module.name, item.name);
    let what = match item.kind {
        ItemKind::Function(_) | ItemKind::Variadic => "a function",
        ItemKind::Constant => "a constant",
    };
    Diagnostic::new(
        codes::UNKNOWN_MODULE_ITEM,
        format!("{} is {what}, not a module", quote(&path)),
    )
    .with_span(span)
    .with_hint(format!("end the path at {}", quote(item.name)))
}
