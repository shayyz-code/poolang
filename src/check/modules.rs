//! The names that exist before a script declares any: the prelude (§7.1) and
//! the `std` modules (§9), with the parameters of each function so that the
//! checker can count arguments.

/// A prelude function or a `std` item.
#[derive(Debug)]
pub(super) struct Item {
    pub(super) name: &'static str,
    pub(super) kind: ItemKind,
}

#[derive(Debug, Clone, Copy)]
pub(super) enum ItemKind {
    /// A function that takes exactly these parameters.
    Function(&'static [&'static str]),
    /// A function that takes any number of arguments: `print` and `println`.
    Variadic,
    /// A value such as `PI`.
    Constant,
}

impl Item {
    /// The parameter names, if the function takes a fixed number of
    /// arguments.
    pub(super) const fn params(&self) -> Option<&'static [&'static str]> {
        match self.kind {
            ItemKind::Function(params) => Some(params),
            ItemKind::Variadic | ItemKind::Constant => None,
        }
    }
}

/// A `std` module.
#[derive(Debug)]
pub(super) struct Module {
    pub(super) name: &'static str,
    pub(super) items: &'static [Item],
    /// A call that shows how to use the module once it is imported.
    pub(super) example: &'static str,
}

impl Module {
    /// The module's item called `name`.
    pub(super) fn item(&'static self, name: &str) -> Option<&'static Item> {
        self.items.iter().find(|item| item.name == name)
    }

    /// The item names, such as "`abs`, `min`, ... and `INT_MIN`".
    pub(super) fn item_list(&self) -> String {
        let names: Vec<String> = self
            .items
            .iter()
            .map(|item| format!("`{}`", item.name))
            .collect();
        match names.split_last() {
            Some((last, [])) => last.clone(),
            Some((last, rest)) => format!("{} and {last}", rest.join(", ")),
            None => String::new(),
        }
    }
}

const fn function(name: &'static str, params: &'static [&'static str]) -> Item {
    Item {
        name,
        kind: ItemKind::Function(params),
    }
}

const fn constant(name: &'static str) -> Item {
    Item {
        name,
        kind: ItemKind::Constant,
    }
}

/// The functions that are always in scope (§7.1).
pub(super) static PRELUDE: [Item; 4] = [
    Item {
        name: "print",
        kind: ItemKind::Variadic,
    },
    Item {
        name: "println",
        kind: ItemKind::Variadic,
    },
    function("type_of", &["value"]),
    function("fail", &["message"]),
];

/// The `std` modules (§9).
pub(super) static STD: [Module; 2] = [
    Module {
        name: "math",
        items: &[
            function("abs", &["x"]),
            function("min", &["a", "b"]),
            function("max", &["a", "b"]),
            function("pow", &["base", "exponent"]),
            function("sqrt", &["x"]),
            function("floor", &["x"]),
            function("ceil", &["x"]),
            function("round", &["x"]),
            constant("PI"),
            constant("E"),
            constant("INT_MAX"),
            constant("INT_MIN"),
        ],
        example: "math::sqrt(x)",
    },
    Module {
        name: "json",
        items: &[
            function("parse", &["text"]),
            function("stringify", &["value"]),
        ],
        example: "json::parse(text)",
    },
];

/// Modules that scripts commonly expect in `std` but that v0.2 leaves to
/// the host (§9), with what each would provide.
const HOST_MODULES: [(&str, &str); 11] = [
    ("time", "clock"),
    ("rand", "randomness"),
    ("random", "randomness"),
    ("fs", "file access"),
    ("io", "file access"),
    ("net", "network access"),
    ("http", "network access"),
    ("env", "environment access"),
    ("process", "process access"),
    ("os", "operating system access"),
    ("sys", "operating system access"),
];

/// The prelude function called `name`.
pub(super) fn prelude(name: &str) -> Option<&'static Item> {
    PRELUDE.iter().find(|item| item.name == name)
}

/// The `std` module called `name`.
pub(super) fn std_module(name: &str) -> Option<&'static Module> {
    STD.iter().find(|module| module.name == name)
}

/// The `std` module that has an item called `name`, such as `math` for
/// `sqrt`.
pub(super) fn std_home(name: &str) -> Option<&'static Module> {
    STD.iter().find(|module| module.item(name).is_some())
}

/// What a module name that v0.2 leaves to the host would provide, such as
/// "a clock" for `time`.
pub(super) fn host_module(name: &str) -> Option<&'static str> {
    HOST_MODULES
        .iter()
        .find(|(module, _)| *module == name)
        .map(|(_, provides)| *provides)
}
