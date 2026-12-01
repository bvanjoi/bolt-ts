use super::SymbolTable;
use super::symbol::Container;
use super::symbol::{SymbolFlags, SymbolTableLocation};
use super::{BinderState, Symbol, SymbolID, SymbolName, Symbols, errors};

use bolt_ts_ast::{self as ast, keyword};
use bolt_ts_parser::{ParseResultForGraph, ParsedMap};

pub fn set_value_declaration(
    symbol: SymbolID,
    symbols: &mut Symbols,
    node: ast::NodeID,
    p: &ParsedMap<'_>,
) {
    let s = symbols.get_mut(symbol);
    // TODO: ambient declaration
    if s.value_decl.is_none_or(|value_decl| {
        let v = p.node(value_decl);
        let other = p.node(node);
        !v.is_same_kind(&other) && v.is_effective_module_decl()
    }) {
        s.value_decl = Some(node);
    }
}

pub(crate) fn set_value_declaration_in_same_module(
    symbol: SymbolID,
    symbols: &mut Symbols,
    node: ast::NodeID,
    p: &ParseResultForGraph,
) {
    assert_eq!(node.module(), symbol.module());
    let s = symbols.get_mut(symbol);
    // TODO: ambient declaration
    if s.value_decl.is_none_or(|value_decl| {
        let v = p.node(value_decl);
        !v.is_same_kind(&p.node(node)) && v.is_effective_module_decl()
    }) {
        s.value_decl = Some(node);
    }
}

bitflags::bitflags! {
    #[derive(Default)]
    pub(super) struct DeclareSymbolProperty: u8 {
        const IS_REPLACEABLE_BY_METHOD = 1 << 0;
        const IS_COMPUTED_NAME = 1 << 1;
    }
}

impl BinderState<'_, '_, '_> {
    pub(super) fn create_final_res(&mut self, id: ast::NodeID, symbol: SymbolID) {
        let prev = self.final_res.insert(id, symbol);
        assert!(prev.is_none(), "prev: {:#?}", prev.unwrap());
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn declare_symbol(
        &mut self,
        name: Option<SymbolName>,
        location: SymbolTableLocation,
        parent: Option<SymbolID>,
        node: ast::NodeID,
        includes: SymbolFlags,
        excludes: SymbolFlags,
        prop: DeclareSymbolProperty,
    ) -> SymbolID {
        let mut symbol;
        let is_replaceable_by_method =
            prop.contains(DeclareSymbolProperty::IS_REPLACEABLE_BY_METHOD);
        let n = self.p.node(node);
        let is_default_export = n.has_syntactic_modifier(ast::ModifierFlags::DEFAULT);

        let name = if prop.contains(DeclareSymbolProperty::IS_COMPUTED_NAME) {
            debug_assert!(name.is_none_or(|n| n == SymbolName::Computed));
            Some(SymbolName::Computed)
        } else if is_default_export && parent.is_some() {
            // TODO: remove this
            // debug_assert!(name.is_none_or(|n| n == SymbolName::ExportDefault));
            Some(SymbolName::ExportDefault)
        } else {
            // TODO: get_decl_name
            name
        };
        if let Some(name) = name {
            if name.to_string(self.atoms) == "D" {
                dbg!(123);
                dbg!(location);
            }
            let old = self
                .get_symbol_table_by_location(location)
                .and_then(|t| t.0.get(&name))
                .copied();
            if includes.intersects(SymbolFlags::CLASSIFIABLE) {
                // todo!()
            }

            if let Some(old) = old {
                let old_symbol = self.symbols.get(old);
                if is_replaceable_by_method
                    && old_symbol.is_replaceable_by_method.is_none_or(|r| !r)
                {
                    return old;
                }
                symbol = old;

                if old_symbol.flags.intersects(excludes) {
                    if old_symbol.is_replaceable_by_method.is_some_and(|r| r) {
                        todo!()
                    } else if !(includes.intersects(SymbolFlags::VARIABLE)
                        && old_symbol.flags.contains(SymbolFlags::ASSIGNMENT))
                    {
                        let old_decl_id = self.symbols.get(old).opt_decl().unwrap();
                        let old_decl = self.p.node(old_decl_id);

                        if old_symbol.flags.intersects(SymbolFlags::ENUM)
                            || includes.intersects(SymbolFlags::ENUM)
                        {
                            self.push_error(Box::new(errors::EnumDeclarationsCanOnlyMergeWithNamespaceOrOtherEnumDeclarations {
                                    span: self.p.node(node).name().unwrap().span(),
                                }));
                        } else if old_symbol
                            .decls
                            .as_ref()
                            .is_some_and(|decls| !decls.is_empty())
                            && (is_default_export
                                || n.as_export_assign().is_some_and(|n| !n.is_export_equals))
                        {
                            let span = match n {
                                ast::Node::ExportAssign(n) => n.expr.span(),
                                _ => {
                                    if let Some(name) = n.name() {
                                        name.span()
                                    } else {
                                        n.span()
                                    }
                                }
                            };
                            self.push_error(Box::new(
                                errors::AModuleCannotHaveMultipleDefaultExports { span },
                            ));
                        } else {
                            let Some(declaration_name) = self.p.node(node).name() else {
                                unreachable!("missing name: {:#?}", self.p.node(node));
                            };
                            if let ast::DeclarationName::Ident(ident) = declaration_name
                                && ident.name == keyword::IDENT_EMPTY
                            {
                                // TODO: delay error reporting
                            } else if old_symbol
                                .flags
                                .contains(SymbolFlags::BLOCK_SCOPED_VARIABLE)
                            {
                                let error = Box::new(errors::CannotRedeclareBlockScopedVariableX {
                                    span: declaration_name.span(),
                                    name: name.to_string(self.atoms),
                                    original_span: old_decl
                                        .name()
                                        .map(|name| name.span())
                                        .unwrap_or(old_decl.span()),
                                });
                                self.push_error(error);
                            } else {
                                let error = Box::new(errors::DuplicateIdentifier {
                                    span: declaration_name.span(),
                                    name: name.to_string(self.atoms),
                                    original_span: old_decl
                                        .name()
                                        .map(|name| name.span())
                                        .unwrap_or(old_decl.span()),
                                });
                                self.push_error(error);
                            }
                        };
                        symbol = self.create_symbol(name, includes);
                    }
                }
            } else {
                symbol = self.create_symbol(name, includes);
                if let Some(table) = self.get_symbol_table_by_location(location) {
                    let prev = table.0.insert(name, symbol);
                    assert!(prev.is_none());
                } else {
                    let mut table = SymbolTable::new(8);
                    table.0.insert(name, symbol);
                    self.init_symbol_table_by_location(location, table);
                }

                if is_replaceable_by_method {
                    self.symbols.get_mut(symbol).is_replaceable_by_method = Some(true);
                }
            }
        } else {
            todo!("missing symbol")
        }

        self.add_declaration_to_symbol(symbol, node, includes);
        match self.symbols.get(symbol).parent {
            Some(symbol_parent) => debug_assert!(symbol_parent == parent.unwrap()),
            None => self.symbols.get_mut(symbol).parent = parent,
        }
        symbol
    }

    pub(super) fn add_declaration_to_symbol(
        &mut self,
        symbol: SymbolID,
        node: ast::NodeID,
        flags: SymbolFlags,
    ) {
        let s = self.symbols.get_mut(symbol);
        let has_exports = s.exports.is_some();
        let has_members = s.members.is_some();
        s.flags |= flags;
        if let Some(decls) = s.decls.as_mut() {
            debug_assert!(!decls.contains(&node));
            decls.push(node);
        } else {
            let mut decls = thin_vec::ThinVec::with_capacity(4);
            decls.push(node);
            s.decls = Some(decls);
        }

        if s.const_enum_only_module.is_some_and(|y| y)
            && s.flags.intersects(
                SymbolFlags::FUNCTION
                    .union(SymbolFlags::CLASS)
                    .union(SymbolFlags::REGULAR_ENUM),
            )
        {
            s.const_enum_only_module = Some(false);
        }

        if !has_exports
            && flags.intersects(
                SymbolFlags::CLASS
                    .union(SymbolFlags::ENUM)
                    .union(SymbolFlags::MODULE)
                    .union(SymbolFlags::VARIABLE),
            )
        {
            self.symbols.get_mut(symbol).exports = Some(SymbolTable::new(32));
        }
        if !has_members
            && flags.intersects(
                SymbolFlags::CLASS
                    .union(SymbolFlags::INTERFACE)
                    .union(SymbolFlags::TYPE_LITERAL)
                    .union(SymbolFlags::OBJECT_LITERAL),
            )
        {
            self.symbols.get_mut(symbol).members = Some(SymbolTable::new(32));
        }

        if flags.intersects(SymbolFlags::VALUE) {
            self.set_value_declaration(symbol, node);
        }
    }

    pub(super) fn set_value_declaration(&mut self, symbol: SymbolID, node: ast::NodeID) {
        set_value_declaration_in_same_module(symbol, &mut self.symbols, node, self.p);
    }

    pub(super) fn create_symbol(&mut self, name: SymbolName, flags: SymbolFlags) -> SymbolID {
        let s = Symbol::new(name, flags);
        self.symbols.insert(s)
    }

    fn get_symbol_table_by_location(
        &mut self,
        location: SymbolTableLocation,
    ) -> Option<&mut SymbolTable> {
        fn inner<'a>(
            this: &'a mut BinderState,
            container: ast::NodeID,
            is_export: bool,
        ) -> Option<&'a mut SymbolTable> {
            // TODO: use `this.final_res[&container]`.
            let container = this.final_res.get(&container).copied()?;
            let container = this.symbols.get_mut(container);
            if is_export {
                container.exports.as_mut()
            } else {
                container.members.as_mut()
            }
        }
        fn inner_symbol<'a>(
            this: &'a mut BinderState,
            container: SymbolID,
            is_export: bool,
        ) -> Option<&'a mut SymbolTable> {
            let container = this.symbols.get_mut(container);
            if is_export {
                container.exports.as_mut()
            } else {
                container.members.as_mut()
            }
        }
        use super::symbol::SymbolTableLocationKind;
        match location.kind {
            SymbolTableLocationKind::SymbolMember => match location.container {
                Container::Node(node) => inner(self, node, false),
                Container::Symbol(symbol) => inner_symbol(self, symbol, false),
            },
            SymbolTableLocationKind::SymbolExports => match location.container {
                Container::Node(node) => inner(self, node, true),
                Container::Symbol(symbol) => inner_symbol(self, symbol, true),
            },
            SymbolTableLocationKind::ContainerLocals => {
                assert!(
                    self.p.node(location.container.expect_node()).has_locals(),
                    "{:#?}",
                    self.p.node(location.container.expect_node())
                );
                self.locals.get_mut(&location.container.expect_node())
            }
        }
    }

    fn init_symbol_table_by_location(&mut self, location: SymbolTableLocation, table: SymbolTable) {
        fn inner(
            this: &mut BinderState,
            container: ast::NodeID,
            is_export: bool,
            table: SymbolTable,
        ) {
            // TODO: use `this.final_res[&container]`.
            let Some(container) = this.final_res.get(&container).copied() else {
                return;
            };
            let container = this.symbols.get_mut(container);
            let prev = if is_export {
                container.exports.replace(table)
            } else {
                container.members.replace(table)
            };
            assert!(prev.is_none());
        }
        fn inner_symbol(
            this: &mut BinderState,
            container: SymbolID,
            is_export: bool,
            table: SymbolTable,
        ) {
            let container = this.symbols.get_mut(container);
            let prev = if is_export {
                container.exports.replace(table)
            } else {
                container.members.replace(table)
            };
            assert!(prev.is_none());
        }
        use super::symbol::SymbolTableLocationKind;
        match location.kind {
            SymbolTableLocationKind::SymbolMember => match location.container {
                Container::Node(node) => inner(self, node, false, table),
                Container::Symbol(symbol) => inner_symbol(self, symbol, false, table),
            },
            SymbolTableLocationKind::SymbolExports => match location.container {
                Container::Node(node) => inner(self, node, true, table),
                Container::Symbol(symbol) => inner_symbol(self, symbol, true, table),
            },
            SymbolTableLocationKind::ContainerLocals => {
                assert!(self.p.node(location.container.expect_node()).has_locals());
                let prev = self.locals.insert(location.container.expect_node(), table);
                assert!(prev.is_none());
            }
        }
    }
}
