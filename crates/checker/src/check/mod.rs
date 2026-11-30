#![allow(
    dead_code,
    clippy::if_same_then_else,
    clippy::only_used_in_recursion,
    clippy::needless_range_loop
)]

mod assign;
mod check_bin_like;
mod check_call_like;
mod check_class_decl_like;
mod check_deferred;
mod check_expr;
mod check_expr_with_ty_args;
mod check_fn_like_decl;
mod check_fn_like_expr;
mod check_fn_like_symbol;
mod check_instance_expr;
mod check_interface;
mod check_stmt;
mod check_ty;
mod check_ty_refer_ty_or_import;
mod check_type_related_to;
mod check_var_like;
mod create_ty;
mod cycle_check;
mod discriminant;
mod elaborate_error;
mod eval;
mod expect;
mod flow;
mod fn_mapper;
mod get_base_ty;
mod get_cond_ty_info;
mod get_context;
mod get_contextual;
mod get_declared_ty;
mod get_effective_node;
mod get_global;
mod get_iteration_tys;
mod get_mapped_ty_info;
mod get_sig;
mod get_simplified_ty;
mod get_symbol;
mod get_syntactic_semantics;
mod get_this_ty;
mod get_ty;
mod get_type_from_ty_refer_like;
mod get_type_from_var_like;
mod get_variances;
mod get_widened_ty;
mod get_write_ty;
mod index_info;
mod infer;
mod instantiate;
mod instantiation_ty_map;
mod is_context_sensitive;
mod is_deeply_nested_type;
mod is_this_less;
mod is_valid;
mod links;
mod merge;
mod node_check_flags;
mod print;
mod relation;
mod resolve;
mod resolve_structured_member;
mod symbol_info;
mod transient_symbol;
mod type_assignable;
mod type_predicate;
mod unused;
mod unwrap_ty;
mod utils;

use bolt_ts_ast::keyword::is_prim_value_name;
use bolt_ts_ast::pprint_ident;
use bolt_ts_ast::r#trait::VarLike;
use bolt_ts_ast::{self as ast, pprint_elem_access_expr, pprint_prop_access_expr};
use bolt_ts_ast::{FnFlags, keyword};
use bolt_ts_ast_visitor::noop_visit_type_node;
use bolt_ts_atom::{Atom, AtomIntern};
use bolt_ts_binder::{AccessKind, AssignmentKind, ModuleInstanceState, NodeQuery, prop_name};
use bolt_ts_binder::{FlowID, FlowInNodes, FlowNodes};
use bolt_ts_binder::{GlobalSymbols, MergedSymbols, ResolveResult, SymbolTable, Symbols};
use bolt_ts_binder::{Symbol, SymbolFlags, SymbolID, SymbolName};
use bolt_ts_binder::{param_index_in_parameter_list, symbol_name_from_enum_member_name};
use bolt_ts_checker_errors as errors;
use bolt_ts_config::NormalizedTsConfig;
use bolt_ts_early_resolve::resolve_symbol_by_identifier::Resolver;
use bolt_ts_middle::F64Represent;
use bolt_ts_module_graph::{ModuleGraph, ModuleRes};
use bolt_ts_parser::ParsedMap;
use bolt_ts_parser::parse_pseudo_bigint;
use bolt_ts_span::ModuleID;
use bolt_ts_utils::{fx_hashmap_with_capacity, no_hashmap_with_capacity, no_hashset_with_capacity};

use bolt_ts_wf_check::InvalidInitializerInAmbientContextUnderConstOrReadonlyAndNotHasTyInVariableLikeDecl;
use bolt_ts_wf_check::{InvalidInitializerInAmbientContext, IssueExternalExportDeclarations};
use nohash_hasher::IntMap;
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use self::check_expr::IterationUse;
use self::check_type_related_to::NOOP_HEADING_ERROR;
use self::check_type_related_to::RecursionFlags;
use self::create_ty::IntersectionFlags;
use self::cycle_check::ResolutionKey;
use self::flow::FlowCacheKey;
use self::flow::FlowTy;
use self::flow::PropertyInitializerInClassConstructorMap;
use self::fn_mapper::UniqueLiteralMapper;
use self::fn_mapper::{PermissiveMapper, RestrictiveMapper};
use self::fn_mapper::{ReportUnmeasurableMapper, ReportUnreliableMapper};
use self::get_context::{InferenceContextual, TyContextual};
use self::get_contextual::ContextFlags;
use self::get_contextual::DiscriminateContextualTyByObjectLiteral;
pub use self::get_declared_ty::EnumMemberValue;
use self::get_effective_node::SyntheticExpression;
use self::get_iteration_tys::IterationTypeKind;
use self::get_ty::AccessNode;
use self::get_variances::VarianceFlags;
use self::get_widened_ty::WideningContextArena;
use self::infer::InferenceCompare;
use self::infer::InferenceInfo;
use self::infer::InferenceInfosArena;
use self::infer::{InferenceFlags, InferencePriority};
use self::infer::{InferenceId, Inferences};
use self::instantiation_ty_map::InstantiationTyMap;
use self::instantiation_ty_map::SubstitutionKey;
use self::instantiation_ty_map::TyAliasInstantiationMap;
use self::instantiation_ty_map::TyInstantiationMap;
use self::instantiation_ty_map::UnionMap;
use self::instantiation_ty_map::UnionOfUnionTysKey;
use self::instantiation_ty_map::{IndexedAccessTyMap, IntersectionMap, StringMappingTyMap};
use self::instantiation_ty_map::{TyCacheTrait, TyKey};
use self::links::ExhaustiveState;
use self::links::NodeLinks;
use self::links::SymbolLinks;
use self::links::{SigLinks, TyLinks};
pub use self::merge::MergeModuleAugmentationResult;
pub use self::merge::merge_module_augmentation_list_for_global;
use self::node_check_flags::NodeCheckFlags;
use self::relation::EnumRelationMap;
use self::relation::RelationComparisonResult;
use self::relation::RelationKey;
use self::relation::UnionOrIntersectionTyPropertyKey;
use self::transient_symbol::create_transient_symbol;
use self::type_predicate::TyPred;
use self::type_predicate::TyPredKind;
use self::unused::PotentiallyUnusedIdentifiers;
use self::utils::contains_ty;

use super::ty::TyMapper;
use super::ty::typeof_ne_facts;
use super::ty::{self, AccessFlags};
use super::ty::{CheckFlags, IndexFlags, TYPEOF_NE_FACTS};
use super::ty::{ElementFlags, ObjectFlags, Sig, SigFlags, SigID, TyID, TypeFacts, TypeFlags};

bitflags::bitflags! {
    #[derive(Clone, Copy, Debug, PartialEq)]
    pub(super) struct Ternary: u8 {
        const FALSE = 0x0;
        const UNKNOWN = 0x1;
        const MAYBE = 0x3;
        const TRUE = u8::MAX;
    }

    #[derive(Clone, Copy, Debug, PartialEq)]
    pub(super) struct CheckMode: u8 {
        const CONTEXTUAL                = 1 << 0;
        const INFERENTIAL               = 1 << 1;
        const SKIP_CONTEXT_SENSITIVE    = 1 << 2;
        const SKIP_GENERIC_FUNCTIONS    = 1 << 3;
        const IS_FOR_SIGNATURE_HELP     = 1 << 4;
        const REST_BINDING_ELEMENT      = 1 << 5;
        const TYPE_ONLY                 = 1 << 6;
    }

    #[derive(Clone, Copy, Debug, PartialEq)]
    pub(crate) struct DeclarationSpaces: u8 {
        const EXPORT_VALUE      = 1 << 1;
        const EXPORT_TYPE       = 1 << 2;
        const EXPORT_NAMESPACE  = 1 << 3;
    }
}

struct FlowLoopTypesArena<'cx> {
    arena: bolt_ts_arena::la_arena::Arena<Vec<&'cx ty::Ty<'cx>>>,
}

impl<'cx> FlowLoopTypesArena<'cx> {
    fn new() -> Self {
        Self {
            arena: bolt_ts_arena::la_arena::Arena::new(),
        }
    }
    fn alloc(&mut self, value: Vec<&'cx ty::Ty<'cx>>) -> FlowLoopTypesArenaId<'cx> {
        FlowLoopTypesArenaId(self.arena.alloc(value))
    }
    fn get(&self, id: FlowLoopTypesArenaId<'cx>) -> &Vec<&'cx ty::Ty<'cx>> {
        &self.arena[id.0]
    }
    fn get_mut(&mut self, id: FlowLoopTypesArenaId<'cx>) -> &mut Vec<&'cx ty::Ty<'cx>> {
        &mut self.arena[id.0]
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct FlowLoopTypesArenaId<'cx>(bolt_ts_arena::la_arena::Idx<Vec<&'cx ty::Ty<'cx>>>);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct TemplateLiteralTyKey<'cx> {
    texts: &'cx [Atom],
    tys: &'cx [&'cx ty::Ty<'cx>],
}

pub struct TyChecker<'cx> {
    pub atoms: AtomIntern,
    pub diags: Vec<bolt_ts_errors::Diag>,
    pub module_arena: bolt_ts_span::ModuleArena,
    pub config: NormalizedTsConfig,
    potentially_unused_identifiers: PotentiallyUnusedIdentifiers<'cx>,
    emit_standard_class_fields: bool,
    arena: &'cx bolt_ts_arena::bumpalo::Bump,
    tys: Vec<&'cx ty::Ty<'cx>>,
    sigs: Vec<&'cx Sig<'cx>>,

    flow_nodes: Vec<FlowNodes<'cx>>,
    flow_in_nodes: Vec<FlowInNodes>,
    last_flow_node: Option<FlowID>,
    last_flow_reachable: bool,
    // TODO: use `Vec<Vec<bool>>`
    flow_node_reachable: FxHashMap<FlowID, bool>,

    num_lit_tys: nohash_hasher::IntMap<F64Represent, &'cx ty::Ty<'cx>>,
    string_lit_tys: FxHashMap<Atom, &'cx ty::Ty<'cx>>,
    bigint_lit_tys: FxHashMap<(bool, Atom), &'cx ty::Ty<'cx>>,
    union_tys: UnionMap<'cx>,
    union_of_union_tys: FxHashMap<UnionOfUnionTysKey<'cx>, &'cx ty::Ty<'cx>>,
    substitution_tys: FxHashMap<SubstitutionKey, &'cx ty::Ty<'cx>>,
    intersection_tys: IntersectionMap<'cx>,
    indexed_access_tys: IndexedAccessTyMap<'cx>,
    string_mapping_tys: StringMappingTyMap<'cx>,
    type_name: nohash_hasher::IntMap<TyID, std::borrow::Cow<'static, str>>,
    tuple_tys: nohash_hasher::IntMap<u64, &'cx ty::Ty<'cx>>,
    template_literal_tys: FxHashMap<TemplateLiteralTyKey<'cx>, &'cx ty::Ty<'cx>>,

    inferences: Inferences<'cx>,
    inference_contextual: Vec<InferenceContextual<'cx>>,
    inference_infos_arena: InferenceInfosArena<'cx>,
    activity_ty_mapper: Vec<&'cx dyn ty::TyMap<'cx>>,
    instantiation_depth: u32,
    instantiation_count: u32,
    activity_ty_mapper_caches: Vec<nohash_hasher::IntMap<TyKey, &'cx ty::Ty<'cx>>>,
    type_contextual: Vec<TyContextual<'cx>>,
    contextual_binding_patterns: Vec<ast::NodeID>,
    deferred_nodes: Vec<indexmap::IndexSet<ast::NodeID, FxBuildHasher>>,
    deferred_class_nodes_for_property_initializer_check:
        Vec<indexmap::IndexSet<ast::NodeID, FxBuildHasher>>,
    // === links ===
    symbol_links: FxHashMap<SymbolID, SymbolLinks<'cx>>,
    transient_symbol_links: Vec<SymbolLinks<'cx>>,
    node_links: FxHashMap<ast::NodeID, NodeLinks<'cx>>,
    sig_links: nohash_hasher::IntMap<SigID, SigLinks<'cx>>,
    ty_links: nohash_hasher::IntMap<TyID, TyLinks<'cx>>,
    iteration_tys_map: nohash_hasher::IntMap<TyKey, &'cx ty::IterationTys<'cx>>,

    instantiation_ty_map: InstantiationTyMap<'cx>,
    ty_alias_instantiation_map: TyAliasInstantiationMap<'cx>,
    enum_relation: EnumRelationMap,
    is_inference_partially_blocked: bool,

    mark_tys: nohash_hasher::IntSet<TyID>,
    shared_flow_info: Vec<(FlowID, FlowTy<'cx>)>,
    common_ty_links_arena: ty::CommonTyLinksArena<'cx>,
    /// `fresh_ty` and `regular_ty` both literal type,
    /// but `fresh_ty` means it can be widened, while `regular_ty` means not.
    fresh_regular_ty_links_arena: ty::FreshTyLinksArena<'cx>,
    union_ty_links_arena: ty::UnionTyLinksArena<'cx>,
    intersection_ty_links_arena: ty::IntersectionTyLinksArena<'cx>,
    constituent_map_for_union_ty:
        FxHashMap<ty::UnionTyLinksID<'cx>, Option<FxHashMap<&'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>>>>,
    promise_or_awaitable_links_arena: ty::PromiseOrAwaitableTyLinksArena<'cx>,
    union_ty_constituent_map:
        nohash_hasher::IntMap<TyID, FxHashMap<&'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>>>,
    interface_ty_links_arena: ty::InterfaceTyLinksArena<'cx>,
    object_mapped_ty_links_arena: ty::ObjectMappedTyLinksArena<'cx>,
    conditional_links_arena: ty::ConditionalLinksArena<'cx>,
    discriminant_context_ty_by_object_literal_cache:
        FxHashMap<DiscriminateContextualTyByObjectLiteral, &'cx ty::Ty<'cx>>,
    union_or_intersection_property_cache:
        FxHashMap<UnionOrIntersectionTyPropertyKey, Option<SymbolID>>,
    union_or_intersection_property_cache_without_object_function_property_augment:
        FxHashMap<UnionOrIntersectionTyPropertyKey, Option<SymbolID>>,
    property_initializer_in_class_constructor_map: PropertyInitializerInClassConstructorMap,
    widened_tys: IntMap<TyID, &'cx ty::Ty<'cx>>,
    evolving_array_tys: IntMap<TyID, &'cx ty::Ty<'cx>>,
    final_array_ty_of_evolving_array_cache: IntMap<TyID, &'cx ty::Ty<'cx>>,
    widened_context_arena: WideningContextArena<'cx>,
    issue_external_export_declarations: IssueExternalExportDeclarations,
    invalid_initializer_in_ambient_context: InvalidInitializerInAmbientContext,
    invalid_initializer_in_ambient_context_under_const_or_readonly_and_not_has_ty_in_variable_like_decl:
        InvalidInitializerInAmbientContextUnderConstOrReadonlyAndNotHasTyInVariableLikeDecl,
    // === ast ===
    pub p: ParsedMap<'cx>,
    pub mg: ModuleGraph,
    // === global ===
    // === intrinsic types ===
    pub any_ty: &'cx ty::Ty<'cx>,
    pub auto_ty: &'cx ty::Ty<'cx>,
    pub wildcard_ty: &'cx ty::Ty<'cx>,
    pub blocked_string_ty: &'cx ty::Ty<'cx>,
    pub error_ty: &'cx ty::Ty<'cx>,
    pub unknown_ty: &'cx ty::Ty<'cx>,
    pub undefined_ty: &'cx ty::Ty<'cx>,
    pub missing_ty: &'cx ty::Ty<'cx>,
    pub undefined_or_missing_ty: &'cx ty::Ty<'cx>,
    pub undefined_widening_ty: &'cx ty::Ty<'cx>,
    pub never_ty: &'cx ty::Ty<'cx>,
    /// These paths actually will not reach but should not throw error, for example:
    /// ```typescript
    /// function foo(cond: boolean) {
    ///     let x: string | number = 0;
    ///     while (cond) {
    ///         if (typeof x === "string") {
    ///             x = x.slice();
    ///              // ~ the type of `x` is `silent_never_ty` when query the `x` in `typeof x`.
    ///         } else {
    ///             x = "abc";
    ///         }
    ///     }
    /// }
    /// ```
    pub silent_never_ty: &'cx ty::Ty<'cx>,
    pub implicit_never_ty: &'cx ty::Ty<'cx>,
    pub unreachable_never_ty: &'cx ty::Ty<'cx>,
    pub unique_literal_ty: &'cx ty::Ty<'cx>,
    pub void_ty: &'cx ty::Ty<'cx>,
    pub optional_ty: &'cx ty::Ty<'cx>,
    pub null_ty: &'cx ty::Ty<'cx>,
    pub null_widening_ty: &'cx ty::Ty<'cx>,
    pub false_ty: &'cx ty::Ty<'cx>,
    pub regular_false_ty: &'cx ty::Ty<'cx>,
    pub true_ty: &'cx ty::Ty<'cx>,
    pub regular_true_ty: &'cx ty::Ty<'cx>,
    pub number_ty: &'cx ty::Ty<'cx>,
    pub string_ty: &'cx ty::Ty<'cx>,
    pub bigint_ty: &'cx ty::Ty<'cx>,
    pub non_primitive_ty: &'cx ty::Ty<'cx>,
    pub es_symbol_ty: &'cx ty::Ty<'cx>,
    pub non_inferrable_any_ty: &'cx ty::Ty<'cx>,
    pub intrinsic_marker_ty: &'cx ty::Ty<'cx>,

    unique_literal_mapper: &'cx UniqueLiteralMapper,
    permissive_mapper: &'cx PermissiveMapper,
    restrictive_mapper: &'cx RestrictiveMapper,
    report_unreliable_mapper: &'cx ReportUnreliableMapper,
    report_unmeasurable_mapper: &'cx ReportUnmeasurableMapper,
    enable_out_of_band_variance_marker_handler: bool,
    in_variance_computation: bool,
    propagating_variance_flags: Option<RelationComparisonResult>,
    reliability_flags: VarianceFlags,
    // =======================
    error_symbol: SymbolID,
    global_this_symbol: SymbolID,
    arguments_symbol: SymbolID,
    resolving_symbol: SymbolID,
    empty_ty_literal_symbol: SymbolID,
    undefined_symbol: SymbolID,
    unknown_symbol: SymbolID,
    empty_symbols: &'cx SymbolTable,

    enum_number_index_info: std::cell::OnceCell<&'cx ty::IndexInfo<'cx>>,
    any_base_type_index_info: std::cell::OnceCell<&'cx ty::IndexInfo<'cx>>,

    any_sig: std::cell::OnceCell<&'cx Sig<'cx>>,
    unknown_sig: std::cell::OnceCell<&'cx Sig<'cx>>,
    resolving_sig: std::cell::OnceCell<&'cx Sig<'cx>>,
    silent_never_sig: std::cell::OnceCell<&'cx Sig<'cx>>,

    any_array_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    any_fn_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    any_readonly_array_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    array_variances: std::cell::OnceCell<&'cx [VarianceFlags]>,
    auto_array_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    boolean_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    circular_constraint_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    empty_generic_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    empty_object_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    empty_ty_literal_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_object_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_fn_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_callable_fn_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_newable_fn_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_array_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_readonly_array_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_number_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_string_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_boolean_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_regexp_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    global_this_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    marker_super_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    marker_sub_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    marker_other_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    no_constraint_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    no_ty_pred: std::cell::OnceCell<&'cx TyPred<'cx>>,
    number_or_bigint_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    template_constraint_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    /// `${number}`
    numeric_string_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    resolving_default_type: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    string_or_number_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    string_number_symbol_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    typeof_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    unknown_union_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    unknown_empty_object_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    empty_string_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    zero_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    zero_bigint_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,

    deferred_global_typed_property_descriptor_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_template_strings_array_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_import_meta_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_import_meta_expression_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_import_call_optionals_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_import_attributes_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_es_symbol_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_promise_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_promise_like_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_promise_constructor_like_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_async_iterable_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_async_iterator_object_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_async_generator_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_async_iterable_iterator_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_async_iterator_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_async_disposable_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_iterable_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_iterator_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_iterator_object_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_iterable_iterator_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_generator_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_iterator_yield_result_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_iterator_return_result_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_disposable_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_bigint_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_decorator_context_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_method_decorator_context_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_getter_decorator_context_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_setter_decorator_context_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_accessor_decorator_context_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_accessor_decorator_target_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_accessor_decorator_return_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,
    deferred_global_class_field_decorator_context_ty: std::cell::OnceCell<&'cx ty::Ty<'cx>>,

    deferred_global_builtin_iterator_tys: std::cell::OnceCell<ty::Tys<'cx>>,
    deferred_global_builtin_async_iterator_tys: std::cell::OnceCell<ty::Tys<'cx>>,

    deferred_global_extract_symbol: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_omit_symbol: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_awaited_symbol: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_es_symbol_constructor_symbol: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_promise_constructor_symbol: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_non_nullable_type_alias: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_nan_symbol: std::cell::OnceCell<Option<SymbolID>>,
    deferred_global_record_symbol: std::cell::OnceCell<Option<SymbolID>>,

    empty_array: &'cx [u8; 0],
    structure_members_placeholder: &'cx ty::StructuredMembers<'cx>,
    never_intersection_tys: nohash_hasher::IntMap<ty::TyID, bool>,

    any_iteration_tys: std::cell::OnceCell<&'cx ty::IterationTys<'cx>>,
    no_iteration_tys: std::cell::OnceCell<&'cx ty::IterationTys<'cx>>,
    iteration_tys_of_iterable: nohash_hasher::IntMap<ty::TyID, &'cx ty::IterationTys<'cx>>,
    iteration_tys_of_iterator: nohash_hasher::IntMap<ty::TyID, &'cx ty::IterationTys<'cx>>,
    iteration_tys_of_async_iterable: nohash_hasher::IntMap<ty::TyID, &'cx ty::IterationTys<'cx>>,
    iteration_tys_of_async_iterator: nohash_hasher::IntMap<ty::TyID, &'cx ty::IterationTys<'cx>>,
    iteration_tys_of_iterator_result: nohash_hasher::IntMap<ty::TyID, &'cx ty::IterationTys<'cx>>,

    flow_loop_start: u32,
    flow_loop_nodes: Vec<FlowID>,
    flow_loop_keys: Vec<FlowCacheKey>,
    flow_loop_types_arena: FlowLoopTypesArena<'cx>,
    flow_loop_types: Vec<FlowLoopTypesArenaId<'cx>>,
    flow_loop_caches: FxHashMap<FlowID, FxHashMap<FlowCacheKey, &'cx ty::Ty<'cx>>>,
    flow_ty_cache: Option<FxHashMap<ast::NodeID, &'cx ty::Ty<'cx>>>,
    flow_invocation_count: usize,

    // === resolver ===
    pub binder: bolt_ts_binder::Binder,
    global_symbols: GlobalSymbols,
    merged_symbols: MergedSymbols,

    // === cycle check ===
    resolution_start: i32,
    resolution_tys: thin_vec::ThinVec<ResolutionKey>,
    resolution_res: thin_vec::ThinVec<bool>,
    current_node: Option<ast::NodeID>,
    reverse_mapped_source_stack: Vec<&'cx ty::Ty<'cx>>,
    reverse_mapped_target_stack: Vec<&'cx ty::Ty<'cx>>,
    reverse_expanding_flags: RecursionFlags,
    awaited_ty_stack: Vec<&'cx ty::Ty<'cx>>,

    // ==== relation ====
    relations: FxHashMap<RelationKey<'cx>, RelationComparisonResult>,
}

fn cast_empty_array<'cx, T>(empty_array: &[u8; 0]) -> &'cx [T] {
    unsafe { &*(empty_array as *const [u8] as *const [T]) }
}

pub fn node_query<'cx, 'a>(
    module_id: ModuleID,
    p: &'a ParsedMap<'cx>,
    binder: &'a bolt_ts_binder::Binder,
) -> NodeQuery<'cx, 'a> {
    let p = p.get(module_id);
    let parent_map = &binder.get(module_id).parent_map;
    NodeQuery::new(parent_map, p)
}

enum ExpressionOrEntityName<'cx> {
    Expression(&'cx ast::Expr<'cx>),
    EntityName(&'cx ast::EntityName<'cx>),
}
impl ExpressionOrEntityName<'_> {
    fn id(&self) -> ast::NodeID {
        match self {
            ExpressionOrEntityName::Expression(expr) => expr.id(),
            ExpressionOrEntityName::EntityName(entity_name) => entity_name.id(),
        }
    }
}

impl<'cx> TyChecker<'cx> {
    pub fn node_query(&self, module_id: ModuleID) -> NodeQuery<'cx, '_> {
        node_query(module_id, &self.p, &self.binder)
    }

    fn parent(&self, id: ast::NodeID) -> Option<ast::NodeID> {
        self.binder.parent(id)
    }

    fn push_error(&mut self, diag: bolt_ts_errors::BoxedDiag) {
        self.diags.push(bolt_ts_errors::Diag { inner: diag });
    }

    #[allow(clippy::too_many_arguments)]
    pub fn new(
        ty_arena: &'cx bolt_ts_arena::bumpalo::Bump,
        p: ParsedMap<'cx>,
        mg: ModuleGraph,
        atoms: AtomIntern,
        config: NormalizedTsConfig,
        flow_nodes: Vec<FlowNodes<'cx>>,
        flow_in_nodes: Vec<FlowInNodes>,
        module_arena: bolt_ts_span::ModuleArena,
        mut binder: bolt_ts_binder::Binder,
        merged_symbols: MergedSymbols,
        mut global_symbols: GlobalSymbols,
        emit_standard_class_fields: bool,
        mut wf_check_result: Vec<bolt_ts_wf_check::WellFormedCheckResult>,
    ) -> Self {
        let cap = p.module_count() * 1024;
        let mut transient_symbols = Symbols::new_transient(p.module_count());
        let mut transient_symbol_links = Vec::with_capacity(cap);
        let diags = Vec::with_capacity(p.module_count() * 32);
        let empty_array: &'cx [u8; 0] = ty_arena.alloc([]);
        let empty_symbols = ty_arena.alloc(bolt_ts_binder::SymbolTable::new(0));

        let mut tys = Vec::with_capacity(cap);
        let mut common_ty_links_arena = ty::CommonTyLinksArena::with_capacity(cap);
        let mut never_intersection_tys = no_hashmap_with_capacity(1024);

        macro_rules! make_intrinsic_type {
            ( { $( ($name: ident, $atom_id: expr, $ty_flags: expr, $object_flags: expr) ),* $(,)? } ) => {
                $(
                    let $name = {
                        let ty = ty::IntrinsicTy {
                            object_flags: $object_flags | ObjectFlags::COULD_CONTAIN_TYPE_VARIABLES_COMPUTED,
                            name: $atom_id,
                        };
                        let kind = ty::TyKind::Intrinsic(ty_arena.alloc(ty));
                        let ty = TyChecker::make_ty(kind, $ty_flags, &mut tys, &mut common_ty_links_arena, ty_arena);
                        never_intersection_tys.insert(ty.id, false);
                        ty
                    };
                )*
            };
        }
        make_intrinsic_type!({
            (any_ty,                keyword::IDENT_ANY,     TypeFlags::ANY,             ObjectFlags::empty()),
            (auto_ty,               keyword::IDENT_ANY,     TypeFlags::ANY,             ObjectFlags::NON_INFERRABLE_TYPE),
            (wildcard_ty,           keyword::IDENT_ANY,     TypeFlags::ANY,             ObjectFlags::empty()),
            (blocked_string_ty,     keyword::IDENT_ANY,     TypeFlags::ANY,             ObjectFlags::empty()),
            (error_ty,              keyword::IDENT_ERROR,   TypeFlags::ANY,             ObjectFlags::empty()),
            (non_inferrable_any_ty, keyword::IDENT_ANY,     TypeFlags::ANY,             ObjectFlags::CONTAINS_WIDENING_TYPE),
            (intrinsic_marker_ty,   keyword::KW_INTRINSIC,  TypeFlags::ANY,             ObjectFlags::empty()),
            (unknown_ty,            keyword::IDENT_UNKNOWN, TypeFlags::UNKNOWN,         ObjectFlags::empty()),
            (undefined_ty,          keyword::KW_UNDEFINED,  TypeFlags::UNDEFINED,       ObjectFlags::empty()),
            (missing_ty,            keyword::KW_UNDEFINED,  TypeFlags::UNDEFINED,       ObjectFlags::empty()),
            (es_symbol_ty,          keyword::IDENT_SYMBOL,  TypeFlags::ES_SYMBOL,       ObjectFlags::empty()),
            (void_ty,               keyword::KW_VOID,       TypeFlags::VOID,            ObjectFlags::empty()),
            (never_ty,              keyword::IDENT_NEVER,   TypeFlags::NEVER,           ObjectFlags::empty()),
            (optional_ty,           keyword::KW_UNDEFINED,  TypeFlags::UNDEFINED,       ObjectFlags::empty()),
            (null_ty,               keyword::KW_NULL,       TypeFlags::NULL,            ObjectFlags::empty()),
            (false_ty,              keyword::KW_FALSE,      TypeFlags::BOOLEAN_LITERAL, ObjectFlags::empty()),
            (regular_false_ty,      keyword::KW_FALSE,      TypeFlags::BOOLEAN_LITERAL, ObjectFlags::empty()),
            (true_ty,               keyword::KW_TRUE,       TypeFlags::BOOLEAN_LITERAL, ObjectFlags::empty()),
            (regular_true_ty,       keyword::KW_TRUE,       TypeFlags::BOOLEAN_LITERAL, ObjectFlags::empty()),
            (number_ty,             keyword::IDENT_NUMBER,  TypeFlags::NUMBER,          ObjectFlags::empty()),
            (string_ty,             keyword::IDENT_STRING,  TypeFlags::STRING,          ObjectFlags::empty()),
            (bigint_ty,             keyword::IDENT_BIGINT,  TypeFlags::BIG_INT,         ObjectFlags::empty()),
            (non_primitive_ty,      keyword::IDENT_OBJECT,  TypeFlags::NON_PRIMITIVE,   ObjectFlags::empty()),
            (silent_never_ty,       keyword::IDENT_NEVER,   TypeFlags::NEVER,           ObjectFlags::NON_INFERRABLE_TYPE),
            (implicit_never_ty,     keyword::IDENT_NEVER,   TypeFlags::NEVER,           ObjectFlags::empty()),
            (unreachable_never_ty,  keyword::IDENT_NEVER,   TypeFlags::NEVER,           ObjectFlags::NON_INFERRABLE_TYPE),
            (unique_literal_ty,     keyword::IDENT_NEVER,   TypeFlags::NEVER,           ObjectFlags::empty()),
        });

        let undefined_or_missing_ty = if config.compiler_options().exact_optional_property_types() {
            missing_ty
        } else {
            undefined_ty
        };

        let undefined_widening_ty = if config.compiler_options().strict_null_checks() {
            undefined_ty
        } else {
            let ty = ty::IntrinsicTy {
                object_flags: ObjectFlags::CONTAINS_WIDENING_TYPE,
                name: keyword::KW_UNDEFINED,
            };
            let kind = ty::TyKind::Intrinsic(ty_arena.alloc(ty));
            TyChecker::make_ty(
                kind,
                TypeFlags::UNDEFINED,
                &mut tys,
                &mut common_ty_links_arena,
                ty_arena,
            )
        };

        let null_widening_ty = if config.compiler_options().strict_null_checks() {
            null_ty
        } else {
            let ty = ty::IntrinsicTy {
                object_flags: ObjectFlags::CONTAINS_WIDENING_TYPE,
                name: keyword::KW_NULL,
            };
            let kind = ty::TyKind::Intrinsic(ty_arena.alloc(ty));
            TyChecker::make_ty(
                kind,
                TypeFlags::NULL,
                &mut tys,
                &mut common_ty_links_arena,
                ty_arena,
            )
        };

        macro_rules! make_builtin_symbol {
            ( { $( ($symbol_name: ident, $name: expr, $flags: expr, $links: expr, $builtin_id: ident) ),* $(,)? } ) => {
                $(
                    let $symbol_name = {
                        let symbol = Symbol::new($name, $flags.union(SymbolFlags::TRANSIENT));
                        let s = create_transient_symbol(&mut transient_symbols, symbol);
                        assert_eq!(s.index_as_usize(), transient_symbol_links.len());
                        transient_symbol_links.push($links.unwrap_or_default());
                        assert_eq!(s, Symbol::$builtin_id);
                        s
                    };
                )*
            };
        }
        let global_this_symbol_name = SymbolName::Atom(keyword::IDENT_GLOBAL_THIS);
        make_builtin_symbol!({
            (error_symbol,              SymbolName::Atom(keyword::SPECIAL_IDENT_ERROR), SymbolFlags::empty(),       Some(SymbolLinks::default()
                                                                                                                            .with_ty(error_ty)),                        ERR               ),
            (global_this_symbol,        global_this_symbol_name,                        SymbolFlags::MODULE,        Some(SymbolLinks::default()
                                                                                                                            .with_check_flags(CheckFlags::READONLY)),   GLOBAL_THIS       ),
            (arguments_symbol,          SymbolName::Atom(keyword::IDENT_ARGUMENTS),     SymbolFlags::PROPERTY,      Some(SymbolLinks::default()),                       ARGUMENTS         ),
            (resolving_symbol,          SymbolName::Resolving,                          SymbolFlags::empty(),       None,                                               RESOLVING         ),
            (empty_ty_literal_symbol,   SymbolName::Type,                               SymbolFlags::TYPE_LITERAL,  None,                                               EMPTY_TYPE_LITERAL),
            (undefined_symbol,          SymbolName::Atom(keyword::KW_UNDEFINED),        SymbolFlags::PROPERTY,      Some(SymbolLinks::default()
                                                                                                                            .with_ty(undefined_widening_ty)),           UNDEFINED),
            (unknown_symbol,            SymbolName::Atom(keyword::IDENT_UNKNOWN),       SymbolFlags::PROPERTY,       None,                                              UNKNOWN),
        });

        global_symbols
            .0
            .insert(global_this_symbol_name, global_this_symbol);

        let unique_literal_mapper = ty_arena.alloc(UniqueLiteralMapper);
        let restrictive_mapper = ty_arena.alloc(RestrictiveMapper);
        let permissive_mapper = ty_arena.alloc(PermissiveMapper);
        let report_unreliable_mapper = ty_arena.alloc(ReportUnreliableMapper);
        let report_unmeasurable_mapper = ty_arena.alloc(ReportUnmeasurableMapper);

        assert_eq!(binder.bind_results.len(), module_arena.modules().len());
        binder.bind_results.push(ResolveResult {
            symbols: transient_symbols,
            final_res: Default::default(),
            diags: Default::default(),
            locals: Default::default(),
            parent_map: Default::default(),
            local_symbols: Default::default(),
            fallthrough_flow_nodes: Default::default(),
        });

        let structure_members_placeholder = ty_arena.alloc(ty::StructuredMembers {
            members: &empty_symbols.0,
            call_sigs: cast_empty_array(empty_array),
            ctor_sigs: cast_empty_array(empty_array),
            index_infos: cast_empty_array(empty_array),
            props: cast_empty_array(empty_array),
        });

        let issue_external_export_declarations = IssueExternalExportDeclarations::join(
            wf_check_result
                .iter_mut()
                .map(|r| std::mem::take(&mut r.issue_external_export_declarations)),
        );
        let invalid_initializer_in_ambient_context = InvalidInitializerInAmbientContext::join(
            wf_check_result
                .iter_mut()
                .map(|r| std::mem::take(&mut r.invalid_initializer_in_ambient_context)),
        );
        let invalid_initializer_in_ambient_context_under_const_or_readonly_and_not_has_ty_in_variable_like_decl =
            InvalidInitializerInAmbientContextUnderConstOrReadonlyAndNotHasTyInVariableLikeDecl::join(
                wf_check_result.iter_mut().map(|r| {
                    std::mem::take(
                        &mut r.invalid_initializer_in_ambient_context_under_const_or_readonly_and_not_has_ty_in_variable_like_decl,
                    )
                }),
            );

        let mut this = Self {
            potentially_unused_identifiers: PotentiallyUnusedIdentifiers::new(),
            issue_external_export_declarations,
            invalid_initializer_in_ambient_context,
            invalid_initializer_in_ambient_context_under_const_or_readonly_and_not_has_ty_in_variable_like_decl,
            tys,
            sigs: Vec::with_capacity(p.module_count() * 256),
            arena: ty_arena,
            diags,
            module_arena,
            emit_standard_class_fields,

            num_lit_tys: no_hashmap_with_capacity(1024),
            string_lit_tys: fx_hashmap_with_capacity(1024),
            bigint_lit_tys: fx_hashmap_with_capacity(512),
            template_literal_tys: fx_hashmap_with_capacity(32),
            union_tys: UnionMap::new(1024),
            union_of_union_tys: fx_hashmap_with_capacity(1024),
            substitution_tys: fx_hashmap_with_capacity(1024),
            intersection_tys: IntersectionMap::new(1024),
            indexed_access_tys: IndexedAccessTyMap::new(1024),
            string_mapping_tys: StringMappingTyMap::new(1024),
            instantiation_ty_map: InstantiationTyMap::new(1024),
            ty_alias_instantiation_map: TyAliasInstantiationMap::new(1024),
            iteration_tys_map: no_hashmap_with_capacity(1024),
            mark_tys: no_hashset_with_capacity(1024),
            discriminant_context_ty_by_object_literal_cache: fx_hashmap_with_capacity(64),
            union_or_intersection_property_cache: fx_hashmap_with_capacity(64),
            union_or_intersection_property_cache_without_object_function_property_augment:
                fx_hashmap_with_capacity(64),
            property_initializer_in_class_constructor_map:
                PropertyInitializerInClassConstructorMap::new(),
            widened_context_arena: WideningContextArena::new(),
            widened_tys: IntMap::default(),
            evolving_array_tys: IntMap::default(),
            final_array_ty_of_evolving_array_cache: IntMap::default(),
            shared_flow_info: Vec::with_capacity(1024),
            flow_node_reachable: fx_hashmap_with_capacity(flow_nodes.len()),
            flow_nodes,
            flow_in_nodes,
            flow_invocation_count: 0,
            last_flow_node: None,
            last_flow_reachable: false,

            error_symbol,
            global_this_symbol,
            arguments_symbol,
            resolving_symbol,
            empty_ty_literal_symbol,
            undefined_symbol,
            unknown_symbol,

            empty_symbols,
            structure_members_placeholder,

            empty_array,
            any_ty,
            auto_ty,
            wildcard_ty,
            blocked_string_ty,
            error_ty,
            unknown_ty,
            undefined_ty,
            missing_ty,
            undefined_or_missing_ty,
            undefined_widening_ty,
            unreachable_never_ty,
            unique_literal_ty,
            never_ty,
            silent_never_ty,
            implicit_never_ty,
            void_ty,
            optional_ty,
            null_ty,
            null_widening_ty,
            false_ty,
            regular_false_ty,
            true_ty,
            regular_true_ty,
            number_ty,
            string_ty,
            bigint_ty,
            non_primitive_ty,
            es_symbol_ty,
            non_inferrable_any_ty,
            intrinsic_marker_ty,

            unique_literal_mapper,
            restrictive_mapper,
            permissive_mapper,
            report_unreliable_mapper,
            report_unmeasurable_mapper,
            enable_out_of_band_variance_marker_handler: false,
            in_variance_computation: false,
            propagating_variance_flags: None,
            reliability_flags: VarianceFlags::empty(),
            is_inference_partially_blocked: false,
            enum_number_index_info: Default::default(),
            any_base_type_index_info: Default::default(),

            number_or_bigint_ty: Default::default(),
            numeric_string_ty: Default::default(),
            any_fn_ty: Default::default(),
            circular_constraint_ty: Default::default(),
            no_constraint_ty: Default::default(),
            resolving_default_type: Default::default(),
            empty_generic_ty: Default::default(),
            empty_object_ty: Default::default(),
            boolean_ty: Default::default(),
            unknown_union_ty: Default::default(),
            typeof_ty: Default::default(),
            string_or_number_ty: Default::default(),
            string_number_symbol_ty: Default::default(),
            any_array_ty: Default::default(),
            auto_array_ty: Default::default(),
            empty_ty_literal_ty: Default::default(),
            global_number_ty: Default::default(),
            global_string_ty: Default::default(),
            global_boolean_ty: Default::default(),
            global_array_ty: Default::default(),
            global_readonly_array_ty: Default::default(),
            global_regexp_ty: Default::default(),
            global_this_ty: Default::default(),
            any_readonly_array_ty: Default::default(),
            global_fn_ty: Default::default(),
            global_callable_fn_ty: Default::default(),
            global_newable_fn_ty: Default::default(),
            global_object_ty: Default::default(),
            array_variances: Default::default(),
            marker_super_ty: Default::default(),
            marker_sub_ty: Default::default(),
            marker_other_ty: Default::default(),
            template_constraint_ty: Default::default(),

            any_iteration_tys: Default::default(),
            no_iteration_tys: Default::default(),
            iteration_tys_of_iterable: Default::default(),
            iteration_tys_of_iterator: Default::default(),
            iteration_tys_of_async_iterable: Default::default(),
            iteration_tys_of_async_iterator: Default::default(),
            iteration_tys_of_iterator_result: Default::default(),

            empty_string_ty: Default::default(),
            zero_ty: Default::default(),
            zero_bigint_ty: Default::default(),

            unknown_empty_object_ty: Default::default(),

            deferred_global_typed_property_descriptor_ty: Default::default(),
            deferred_global_template_strings_array_ty: Default::default(),
            deferred_global_import_meta_ty: Default::default(),
            deferred_global_import_meta_expression_ty: Default::default(),
            deferred_global_import_call_optionals_ty: Default::default(),
            deferred_global_import_attributes_ty: Default::default(),
            deferred_global_es_symbol_ty: Default::default(),
            deferred_global_promise_ty: Default::default(),
            deferred_global_promise_like_ty: Default::default(),
            deferred_global_promise_constructor_like_ty: Default::default(),
            deferred_global_async_iterable_ty: Default::default(),
            deferred_global_async_iterator_ty: Default::default(),
            deferred_global_async_iterator_object_ty: Default::default(),
            deferred_global_async_disposable_ty: Default::default(),
            deferred_global_async_iterable_iterator_ty: Default::default(),
            deferred_global_async_generator_ty: Default::default(),
            deferred_global_iterable_ty: Default::default(),
            deferred_global_iterator_ty: Default::default(),
            deferred_global_iterator_object_ty: Default::default(),
            deferred_global_iterable_iterator_ty: Default::default(),
            deferred_global_generator_ty: Default::default(),
            deferred_global_iterator_yield_result_ty: Default::default(),
            deferred_global_iterator_return_result_ty: Default::default(),
            deferred_global_disposable_ty: Default::default(),
            deferred_global_bigint_ty: Default::default(),
            deferred_global_class_decorator_context_ty: Default::default(),
            deferred_global_class_method_decorator_context_ty: Default::default(),
            deferred_global_class_getter_decorator_context_ty: Default::default(),
            deferred_global_class_setter_decorator_context_ty: Default::default(),
            deferred_global_class_accessor_decorator_context_ty: Default::default(),
            deferred_global_class_accessor_decorator_target_ty: Default::default(),
            deferred_global_class_accessor_decorator_return_ty: Default::default(),
            deferred_global_class_field_decorator_context_ty: Default::default(),
            deferred_global_builtin_iterator_tys: Default::default(),
            deferred_global_builtin_async_iterator_tys: Default::default(),
            deferred_global_extract_symbol: Default::default(),
            deferred_global_omit_symbol: Default::default(),
            deferred_global_awaited_symbol: Default::default(),
            deferred_global_es_symbol_constructor_symbol: Default::default(),
            deferred_global_promise_constructor_symbol: Default::default(),
            deferred_global_non_nullable_type_alias: Default::default(),
            deferred_global_nan_symbol: Default::default(),
            deferred_global_record_symbol: Default::default(),

            no_ty_pred: Default::default(),

            any_sig: Default::default(),
            unknown_sig: Default::default(),
            resolving_sig: Default::default(),
            silent_never_sig: Default::default(),

            never_intersection_tys,

            type_name: no_hashmap_with_capacity(1024 * 8),

            symbol_links: fx_hashmap_with_capacity(cap),
            node_links: fx_hashmap_with_capacity(cap),
            sig_links: no_hashmap_with_capacity(cap),
            ty_links: no_hashmap_with_capacity(cap),
            tuple_tys: no_hashmap_with_capacity(cap),
            common_ty_links_arena,
            fresh_regular_ty_links_arena: ty::FreshTyLinksArena::with_capacity(cap),
            interface_ty_links_arena: ty::InterfaceTyLinksArena::with_capacity(cap),
            object_mapped_ty_links_arena: ty::ObjectMappedTyLinksArena::with_capacity(cap),
            conditional_links_arena: ty::ConditionalLinksArena::with_capacity(cap),
            union_ty_links_arena: ty::UnionTyLinksArena::with_capacity(cap),
            intersection_ty_links_arena: ty::IntersectionTyLinksArena::with_capacity(cap),
            constituent_map_for_union_ty: fx_hashmap_with_capacity(cap),
            promise_or_awaitable_links_arena: ty::PromiseOrAwaitableTyLinksArena::with_capacity(
                cap,
            ),
            union_ty_constituent_map: no_hashmap_with_capacity(32),
            enum_relation: EnumRelationMap::new(),

            resolution_tys: thin_vec::ThinVec::with_capacity(8),
            resolution_res: thin_vec::ThinVec::with_capacity(8),
            resolution_start: 0,

            flow_loop_start: 0,
            flow_loop_nodes: Vec::new(),
            flow_loop_keys: Vec::new(),
            flow_loop_types: Vec::new(),
            flow_loop_types_arena: FlowLoopTypesArena::new(),
            flow_loop_caches: Default::default(),
            flow_ty_cache: None,

            binder,
            merged_symbols,
            global_symbols,
            inferences: Inferences::new(),
            inference_contextual: Vec::with_capacity(256),
            inference_infos_arena: InferenceInfosArena::default(),
            type_contextual: Vec::with_capacity(256),
            contextual_binding_patterns: Vec::with_capacity(32),
            deferred_nodes: vec![
                indexmap::IndexSet::with_capacity_and_hasher(64, FxBuildHasher);
                p.module_count()
            ],
            deferred_class_nodes_for_property_initializer_check: vec![
                indexmap::IndexSet::with_capacity_and_hasher(16, FxBuildHasher);
                p.module_count()
            ],
            current_node: None,
            transient_symbol_links,
            reverse_mapped_source_stack: Vec::with_capacity(8),
            reverse_mapped_target_stack: Vec::with_capacity(8),
            reverse_expanding_flags: RecursionFlags::empty(),
            activity_ty_mapper: Vec::with_capacity(128),
            activity_ty_mapper_caches: Vec::with_capacity(128),
            instantiation_depth: 0,
            instantiation_count: 0,
            awaited_ty_stack: Vec::with_capacity(8),

            relations: fx_hashmap_with_capacity(128),

            atoms,
            p,
            mg,
            config,
        };

        macro_rules! make_global {
            ( { $( ($name: ident, $make_ty: expr) ),* $(,)? } ) => {
                $(
                    let $name = $make_ty;
                    this.$name.set($name).unwrap();
                )*
            };
        }
        // TODO: lazy or make them const
        make_global!({
            (boolean_ty,                    this.get_union_ty::<false>(&[regular_false_ty, regular_true_ty],                 ty::UnionReduction::Lit, None, None, None, None)),
            (string_or_number_ty,           this.get_union_ty::<false>(&[this.string_ty, this.number_ty],                    ty::UnionReduction::Lit, None, None, None, None)),
            (string_number_symbol_ty,       this.get_union_ty::<false>(&[this.string_ty, this.number_ty, this.es_symbol_ty], ty::UnionReduction::Lit, None, None, None, None)),
            (number_or_bigint_ty,           this.get_union_ty::<false>(&[this.number_ty, this.bigint_ty],                    ty::UnionReduction::Lit, None, None, None, None)),
            (numeric_string_ty,             this.get_template_lit_ty(&[keyword::IDENT_EMPTY, keyword::IDENT_EMPTY], &[number_ty])),
            (global_number_ty,              this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_NUMBER_CLASS))),
            (global_boolean_ty,             this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_BOOLEAN_CLASS))),
            (global_string_ty,              this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_STRING_CLASS))),
            (global_array_ty,               this.get_global_type::<1, true>(SymbolName::Atom(keyword::IDENT_ARRAY_CLASS))),
            (global_regexp_ty,              this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_REGEXP_CLASS))),
            (global_readonly_array_ty,      this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_READONLY_ARRAY_CLASS))),
            (global_this_ty,                this.get_global_type::<1, true>(SymbolName::Atom(keyword::IDENT_THIS_TYPE_CLASS))),
            (global_object_ty,              this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_OBJECT_CLASS))),
            (global_fn_ty,                  this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_FUNCTION_CLASS))),
            (global_callable_fn_ty,         if this.config.compiler_options().strict_bind_call_apply() { this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_CALLABLE_FUNCTION_CLASS)) } else { global_fn_ty }),
            (global_newable_fn_ty,          if this.config.compiler_options().strict_bind_call_apply() { this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_NEWABLE_FUNCTION_CLASS)) } else { global_fn_ty }),
            (any_array_ty,                  this.create_array_ty_worker::<false>(this.any_ty)),
            (typeof_ty,                 {
                                            let tys = TYPEOF_NE_FACTS.iter().map(|(key, _)| this.get_string_literal_type_from_string(*key)).collect::<Vec<_>>();
                                            this.get_union_ty::<false>(&tys, ty::UnionReduction::Lit, None, None, None, None)
                                        }),
            (any_fn_ty,                     this.create_anonymous_ty_with_resolved(None, ObjectFlags::NON_INFERRABLE_TYPE, this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (no_constraint_ty,              this.create_anonymous_ty_with_resolved(None, Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (circular_constraint_ty,        this.create_anonymous_ty_with_resolved(None, Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (resolving_default_type,        this.create_anonymous_ty_with_resolved(None, Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (empty_generic_ty,              this.create_anonymous_ty_with_resolved(None, Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (empty_object_ty,               this.create_anonymous_ty_with_resolved(None, Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (empty_ty_literal_ty,           this.create_anonymous_ty_with_resolved(Some(empty_ty_literal_symbol), Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (unknown_empty_object_ty,       this.create_anonymous_ty_with_resolved(None, Default::default(), this.alloc(Default::default()), Default::default(), Default::default(), Default::default(), None, None)),
            (marker_sub_ty,                 this.create_param_ty::<false>(None)),
            (marker_other_ty,               this.create_param_ty::<false>(None)),
            (marker_super_ty,               this.create_param_ty::<false>(None)),
            (template_constraint_ty,        this.get_union_ty::<false>(&[string_ty, number_ty, boolean_ty, bigint_ty, null_ty, undefined_ty], ty::UnionReduction::Lit, None, None, None, None)),
            (any_iteration_tys,             this.create_iteration_tys(any_ty, any_ty, any_ty)),
            (no_iteration_tys,              this.alloc(ty::IterationTys {yield_ty: error_ty, return_ty: error_ty, next_ty: error_ty})),
            (any_sig,                       this.new_sig(Sig { flags: SigFlags::empty(), params: cast_empty_array(empty_array), min_args_count: 0, ret: None, node_id: None, target: None, mapper: None, id: SigID::dummy(), class_decl: None, composite_sigs: None, composite_kind: None })),
            (unknown_sig,                   this.new_sig(Sig { flags: SigFlags::empty(), params: cast_empty_array(empty_array), min_args_count: 0, ret: None, node_id: None, target: None, mapper: None, id: SigID::dummy(), class_decl: None, composite_sigs: None, composite_kind: None })),
            (resolving_sig,                 this.new_sig(Sig { flags: SigFlags::empty(), params: cast_empty_array(empty_array), min_args_count: 0, ret: None, node_id: None, target: None, mapper: None, id: SigID::dummy(), class_decl: None, composite_sigs: None, composite_kind: None })),
            (silent_never_sig,              this.new_sig(Sig { flags: SigFlags::empty(), params: cast_empty_array(empty_array), min_args_count: 0, ret: None, node_id: None, target: None, mapper: None, id: SigID::dummy(), class_decl: None, composite_sigs: None, composite_kind: None })),
            (array_variances,               this.alloc([VarianceFlags::COVARIANT])),
            (no_ty_pred,                    this.create_ident_ty_pred(keyword::IDENT_EMPTY, 0, any_ty)),
            (enum_number_index_info,        this.alloc(ty::IndexInfo { symbol: Symbol::ERR, key_ty: number_ty, val_ty: string_ty, is_readonly: true, declaration: None })),
            (any_base_type_index_info,      this.alloc(ty::IndexInfo { symbol: Symbol::ERR, key_ty: string_ty, val_ty: any_ty, is_readonly: false, declaration: None })),
            (empty_string_ty,               this.get_string_literal_type::<false>(keyword::IDENT_EMPTY, None)),
            (zero_ty,                       this.get_number_literal_type::<false>(0.0.into(), None)),
            (zero_bigint_ty,                this.get_bigint_literal_type(false, keyword::IDENT_EMPTY)),
            (any_readonly_array_ty,         this.create_ty_from_generic_global_ty(global_readonly_array_ty, this.alloc([this.any_ty])))
        });

        let silent_never_sig_links = SigLinks::default().with_resolved_ret_ty(silent_never_ty);
        let prev = this
            .sig_links
            .insert(silent_never_sig.id, silent_never_sig_links);
        debug_assert!(prev.is_none());

        let unknown_union_ty = if this.config.compiler_options().strict_null_checks() {
            this.get_union_ty::<false>(
                &[this.undefined_ty, this.null_ty, unknown_empty_object_ty],
                ty::UnionReduction::Lit,
                None,
                None,
                None,
                None,
            )
        } else {
            unknown_ty
        };
        this.unknown_union_ty.set(unknown_union_ty).unwrap();

        debug_assert!(this.global_readonly_array_ty().is_readonly_array(&this));

        this.type_name
            .insert(boolean_ty.id, std::borrow::Cow::Borrowed("boolean"));

        let iarguments =
            this.get_global_type::<0, true>(SymbolName::Atom(keyword::IDENT_IARGUMENTS_CLASS));
        this.get_mut_symbol_links(arguments_symbol)
            .set_ty(iarguments);

        let mut auto_array_ty = this.create_array_ty_worker::<false>(this.auto_ty);
        if auto_array_ty == empty_object_ty {
            auto_array_ty = this.create_anonymous_ty_with_resolved(
                None,
                Default::default(),
                this.alloc(Default::default()),
                Default::default(),
                Default::default(),
                Default::default(),
                None,
                None,
            );
        }
        this.auto_array_ty.set(auto_array_ty).unwrap();

        // add_undefined_to_globals_or_error_on_redeclaration

        use indexmap::map::Entry;
        match this
            .global_symbols
            .0
            .entry(SymbolName::Atom(keyword::KW_UNDEFINED))
        {
            Entry::Occupied(occ) => {
                let symbol = *occ.get();
                if let Some(decls) = this.symbol(symbol).decls.clone() {
                    for decl in decls {
                        let n = this.p.node(decl);
                        if !this.node_query(decl.module()).is_type_decl(decl) {
                            let error =
                                errors::DeclarationNameConflictsWithBuiltInGlobalIdentifier {
                                    name: this.atoms.get(keyword::KW_UNDEFINED).to_string(),
                                    span: n.error_span(),
                                };
                            this.push_error(Box::new(error));
                        }
                    }
                }
            }
            Entry::Vacant(vac) => {
                vac.insert(undefined_symbol);
            }
        }

        this.merge_module_augmentation_list_for_non_global();

        this
    }

    pub fn any_sig(&self) -> &'cx Sig<'cx> {
        self.any_sig.get().unwrap()
    }

    pub fn unknown_sig(&self) -> &'cx Sig<'cx> {
        self.unknown_sig.get().unwrap()
    }

    pub fn resolving_sig(&self) -> &'cx Sig<'cx> {
        self.resolving_sig.get().unwrap()
    }

    pub fn silent_never_sig(&self) -> &'cx Sig<'cx> {
        self.silent_never_sig.get().unwrap()
    }

    pub fn any_iteration_tys(&self) -> &'cx ty::IterationTys<'cx> {
        self.any_iteration_tys.get().copied().unwrap()
    }

    pub fn no_iteration_tys(&self) -> &'cx ty::IterationTys<'cx> {
        self.no_iteration_tys.get().copied().unwrap()
    }

    pub fn array_variances(&self) -> &'cx [VarianceFlags] {
        self.array_variances.get().unwrap()
    }

    pub fn check_program(&mut self, program: &'cx ast::Program<'cx>) {
        for stmt in program.stmts() {
            self.check_stmt(stmt);
        }
        let m = program.id().module();
        if self.p.get(m).is_external_or_commonjs_module() {
            self.register_potentially_unused_program(program);
        }
    }

    fn is_applicable_index_ty(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
    ) -> bool {
        self.is_type_assignable_to(source, target)
            || (target == self.string_ty && self.is_type_assignable_to(source, self.number_ty))
            || (target == self.number_ty
                && (source == self.numeric_string_ty()
                    || (source.flags.contains(TypeFlags::STRING_LITERAL)
                        && match source.kind {
                            ty::TyKind::StringLit(t) => self.is_numerical_literal_name(t.val),
                            _ => unreachable!(),
                        })))
    }

    fn is_numerical_literal_name(&self, name: bolt_ts_atom::Atom) -> bool {
        if name == keyword::IDENT_INFINITY
            || name == keyword::IDENT_NAN
            || name == keyword::NUMBER_NEGATIVE_INFINITY
        {
            return true;
        }
        let s = self.atoms.get(name);
        fast_is_js_to_number_and_js_to_string_equal_origin(s)
    }

    fn get_base_constraint_or_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        self.get_base_constraint_of_ty(ty).unwrap_or(ty)
    }

    fn get_base_constraint_of_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> Option<&'cx ty::Ty<'cx>> {
        if ty.flags.intersects(
            TypeFlags::INSTANTIABLE_NON_PRIMITIVE
                .union(TypeFlags::UNION_OR_INTERSECTION)
                .union(TypeFlags::TEMPLATE_LITERAL)
                .union(TypeFlags::STRING_MAPPING),
        ) || ty.kind.is_generic_tuple_type()
        {
            let constraint = self.get_resolved_base_constraint(ty);
            if constraint != self.no_constraint_ty() && constraint != self.circular_constraint_ty()
            {
                Some(constraint)
            } else {
                None
            }
        } else if ty.kind.is_index_ty() {
            Some(self.string_number_symbol_ty())
        } else {
            None
        }
    }

    fn get_apparent_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        let t = if ty.kind.is_instantiable() {
            self.get_base_constraint_of_ty(ty)
                .unwrap_or(self.unknown_ty)
        } else {
            ty
        };
        let flags = t.flags;
        let object_flags = t.get_object_flags();
        if object_flags.contains(ObjectFlags::MAPPED) {
            self.get_apparent_ty_of_mapped_ty(t)
        } else if object_flags.contains(ObjectFlags::REFERENCE) && t != ty {
            self.get_type_with_this_argument::<false>(t, Some(ty))
        } else if flags.contains(TypeFlags::INTERSECTION) {
            self.get_apparent_ty_of_intersection_ty(t, ty)
        } else if flags.intersects(TypeFlags::NUMBER_LIKE) {
            self.global_number_ty()
        } else if flags.intersects(TypeFlags::BIG_INT_LIKE) {
            self.get_global_bigint_ty()
        } else if flags.intersects(TypeFlags::STRING_LIKE) {
            self.global_string_ty()
        } else if flags.intersects(TypeFlags::BOOLEAN_LIKE) {
            self.global_boolean_ty()
        } else if flags.intersects(TypeFlags::ES_SYMBOL_LIKE) {
            self.get_global_es_symbol_ty()
        } else if flags.contains(TypeFlags::NON_PRIMITIVE) {
            self.empty_object_ty()
        } else if flags.contains(TypeFlags::INDEX) {
            self.string_number_symbol_ty()
        } else if flags.contains(TypeFlags::UNKNOWN)
            && !self.config.compiler_options().strict_null_checks()
        {
            self.empty_object_ty()
        } else {
            t
        }
    }

    fn get_apparent_ty_of_intersection_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        this_arg: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        debug_assert!(ty.kind.is_intersection());
        if ty == this_arg {
            let id = ty.kind.expect_intersection().links;
            if let Some(cache) = self.intersection_ty_links_arena[id].get_resolved_apparent_ty() {
                return cache;
            }
            let ret = self.get_type_with_this_argument::<true>(ty, Some(this_arg));
            self.intersection_ty_links_arena[id].set_resolved_apparent_ty(ret);
            ret
        } else {
            // TODO: cache
            self.get_type_with_this_argument::<true>(ty, Some(this_arg))
        }
    }

    fn get_reduced_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if let Some(u) = ty.kind.as_union()
            && u.object_flags.contains(ObjectFlags::CONTAINS_INTERSECTIONS)
        {
            let id = u.union_ty_links;
            if let Some(ret) = self.union_ty_links_arena[id].get_resolved_reduced_ty() {
                return ret;
            }
            // get_reduced_union_ty
            let reduced_tys = self
                .same_map_tys(Some(u.tys), |this, t, _| this.get_reduced_ty(t))
                .unwrap();
            let reduced_ty = if std::ptr::eq(reduced_tys, u.tys) {
                ty
            } else {
                self.get_union_ty::<false>(
                    reduced_tys,
                    ty::UnionReduction::None,
                    None,
                    None,
                    None,
                    None,
                )
            };
            if self.union_ty_links_arena[id]
                .get_resolved_reduced_ty()
                .is_some()
            {
                // TODO: delete?
                self.union_ty_links_arena[id].override_resolved_reduced_ty(reduced_ty);
            } else {
                self.union_ty_links_arena[id].set_resolved_reduced_ty(reduced_ty);
            }
            return reduced_ty;
        } else if ty.flags.contains(TypeFlags::INTERSECTION) {
            if let Some(is_never_intersection_ty) = self.never_intersection_tys.get(&ty.id).copied()
            {
                return if is_never_intersection_ty {
                    self.never_ty
                } else {
                    ty
                };
            }
            let props = self.get_props_of_union_or_intersection(ty);
            let is_never_intersection_ty = props.iter().any(|p| self.is_never_reduced_prop(*p));
            self.never_intersection_tys
                .insert(ty.id, is_never_intersection_ty);
            // TODO: assert(prev.is_none());
            return if is_never_intersection_ty {
                self.never_ty
            } else {
                ty
            };
        }
        ty
    }

    fn is_never_reduced_prop(&mut self, symbol: SymbolID) -> bool {
        self.is_discriminant_with_never_ty(symbol) || self.is_conflicting_private_prop(symbol)
    }

    fn get_reduced_apparent_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        let ty = self.get_reduced_ty(ty);
        let ty = self.get_apparent_ty(ty);
        self.get_reduced_ty(ty)
    }

    fn get_applicable_index_infos(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        prop_name_ty: &'cx ty::Ty<'cx>,
    ) -> Vec<&'cx ty::IndexInfo<'cx>> {
        self.get_index_infos_of_ty(ty)
            .iter()
            .filter_map(|info| {
                if self.is_applicable_index_ty(prop_name_ty, info.key_ty) {
                    Some(*info)
                } else {
                    None
                }
            })
            .collect()
    }

    fn check_index_constraint_for_property(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        prop: SymbolID,
        prop_name_ty: &'cx ty::Ty<'cx>,
        prop_ty: &'cx ty::Ty<'cx>,
    ) {
        let value_decl = self.symbol(prop).value_decl;
        let name = value_decl.and_then(|d| self.node_query(d.module()).get_name_of_declaration(d));
        if let Some(name) = name
            && matches!(name, ast::DeclarationName::PrivateIdent(_))
        {
            return;
        }

        let index_infos = self.get_applicable_index_infos(ty, prop_name_ty);
        let interface_declaration = if ty.get_object_flags().contains(ObjectFlags::INTERFACE) {
            let symbol = ty.symbol().unwrap();
            let symbol = self.symbol(symbol);
            symbol.get_declaration_of_kind(|n| self.p.node(n).is_interface_decl())
        } else {
            None
        };
        let local_prop_declaration = if self.get_parent_of_symbol(prop) == ty.symbol() {
            value_decl
        } else {
            None
        };

        for index_info in index_infos {
            let local_index_declaration = if let Some(n) = index_info.declaration
                && let s = self.final_res(n.id)
                && self.get_parent_of_symbol(s) == ty.symbol()
            {
                Some(n.id)
            } else {
                None
            };
            let error_node = if let Some(local_prop_declaration) = local_prop_declaration {
                Some(local_prop_declaration)
            } else if let Some(local_index_declaration) = local_index_declaration {
                Some(local_index_declaration)
            } else if let Some(interface_declaration) = interface_declaration
                && !self.get_base_tys(ty).iter().any(|base| {
                    let name = self.symbol(prop).name;
                    self.get_prop_of_object_ty(base, name).is_some()
                        && self.get_index_ty_of_ty(base, index_info.key_ty).is_some()
                })
            {
                Some(interface_declaration)
            } else {
                None
            };
            if let Some(error_node) = error_node
                && !self.is_type_assignable_to(prop_ty, index_info.val_ty)
            {
                let prop_decl = self.get_symbol_decl(prop).unwrap();
                let prop_node = self.p.node(prop_decl);
                let prop_name = match prop_node {
                    ast::Node::ClassPropElem(prop) => prop.name,
                    ast::Node::PropSignature(prop) => prop.name,
                    ast::Node::ClassMethodElem(prop) => prop.name,
                    ast::Node::MethodSignature(prop) => prop.name,
                    ast::Node::GetterDecl(prop) => prop.name,
                    _ => unreachable!("{:#?}", prop_node),
                };
                let prop_name = match prop_name.kind {
                    ast::PropNameKind::Ident(ident) => self.atoms.get(ident.name).to_string(),
                    ast::PropNameKind::NumLit(num) => num.val.to_string(),
                    ast::PropNameKind::StringLit { raw, .. } => {
                        format!("\"{}\"", self.atoms.get(raw.val))
                    }
                    ast::PropNameKind::Computed(_) => "[...]".to_string(),
                    ast::PropNameKind::PrivateIdent(_) => todo!(),
                    ast::PropNameKind::BigIntLit(_) => todo!(),
                };
                let error_node = self.p.node(error_node);
                let error_span = if let Some(name) = error_node.name() {
                    name.span()
                } else {
                    error_node.span()
                };
                let error = errors::PropertyAOfTypeBIsNotAssignableToCIndexTypeD {
                    span: error_span,
                    prop: prop_name,
                    ty_b: self.print_ty(prop_ty, None).to_string(),
                    ty_c: self.print_ty(index_info.key_ty, None).to_string(),
                    index_ty_d: self.print_ty(index_info.val_ty, None).to_string(),
                };
                self.push_error(Box::new(error));
            }
        }
    }

    fn get_literal_ty_from_prop_name(
        &mut self,
        prop_name: &ast::PropNameKind<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        match prop_name {
            ast::PropNameKind::Ident(ident) => self.get_string_literal_type_from_string(ident.name),
            ast::PropNameKind::NumLit(num) => {
                let ty = self.get_number_literal_type_from_number(num.val);
                self.get_regular_ty_of_literal_ty(ty)
            }
            ast::PropNameKind::StringLit { key, .. } => {
                self.get_string_literal_type_from_string(*key)
            }
            ast::PropNameKind::Computed(name) => {
                let ty = self.check_computed_property_name(name);
                self.get_regular_ty_of_literal_ty(ty)
            }
            ast::PropNameKind::PrivateIdent(ident) => {
                self.get_string_literal_type_from_string(ident.name)
            }
            ast::PropNameKind::BigIntLit(_) => todo!(),
        }
    }

    pub(super) fn get_declaration_modifier_flags_from_symbol<const IS_WRITE: bool>(
        &self,
        symbol: SymbolID,
    ) -> ast::ModifierFlags {
        let s = self.symbol(symbol);
        fn find_decls<'cx>(
            this: &TyChecker<'cx>,
            decls: &[ast::NodeID],
            f: impl Fn(ast::Node<'cx>) -> bool,
        ) -> Option<ast::NodeID> {
            decls.iter().find(|id| f(this.p.node(**id))).copied()
        }
        if let Some(value_declaration) = s.value_decl {
            let decl = if IS_WRITE
                && let Some(decls) = s.decls.as_ref()
                && let Some(decl) = find_decls(self, decls, |n| n.is_setter_decl())
            {
                decl
            } else if s.flags.contains(SymbolFlags::GET_ACCESSOR)
                && let Some(decls) = s.decls.as_ref()
                && let Some(decl) = find_decls(self, decls, |n| n.is_getter_decl())
            {
                decl
            } else {
                value_declaration
            };
            let flags = self
                .node_query(decl.module())
                .get_combined_modifier_flags(decl);
            return if let Some(p) = s.parent
                && let p = self.symbol(p)
                && p.flags.contains(SymbolFlags::CLASS)
            {
                flags
            } else {
                flags & ast::ModifierFlags::ACCESSIBILITY.complement()
            };
        }
        let check_flags = self.get_check_flags(symbol);
        if check_flags.intersects(CheckFlags::SYNTHETIC) {
            let access_modifier = if check_flags.contains(CheckFlags::CONTAINS_PRIVATE) {
                ast::ModifierFlags::PRIVATE
            } else if check_flags.contains(CheckFlags::CONTAINS_PUBLIC) {
                ast::ModifierFlags::PUBLIC
            } else {
                ast::ModifierFlags::PROTECTED
            };
            let static_modifier = if check_flags.contains(CheckFlags::CONTAINS_STATIC) {
                ast::ModifierFlags::STATIC
            } else {
                ast::ModifierFlags::empty()
            };
            static_modifier | access_modifier
        } else if s.flags.contains(SymbolFlags::PROPERTY) {
            ast::ModifierFlags::PUBLIC.union(ast::ModifierFlags::STATIC)
        } else {
            Default::default()
        }
    }

    fn get_literal_ty_from_prop(
        &mut self,
        prop: SymbolID,
        include: TypeFlags,
        include_non_public: bool,
    ) -> &'cx ty::Ty<'cx> {
        if include_non_public
            || !self
                .get_declaration_modifier_flags_from_symbol::<false>(prop)
                .intersects(ast::ModifierFlags::NON_PUBLIC_ACCESSIBILITY_MODIFIER)
        {
            // TODO: late bound
            let ty = match self.get_symbol_links(prop).get_name_ty() {
                Some(named_ty) => Some(named_ty),
                None => {
                    let symbol_name = self.symbol(prop).name;
                    if symbol_name == SymbolName::ExportDefault {
                        Some(self.get_string_literal_type_from_string(keyword::KW_DEFAULT))
                    } else {
                        self.symbol(prop)
                            .value_decl
                            .and_then(|v_decl| {
                                self.node_query(v_decl.module())
                                    .get_name_of_declaration(v_decl)
                                    .map(|name| {
                                        let kind = match name {
                                            ast::DeclarationName::Ident(ident) => {
                                                ast::PropNameKind::Ident(ident)
                                            }
                                            ast::DeclarationName::PrivateIdent(n) => {
                                                ast::PropNameKind::PrivateIdent(n)
                                            }
                                            ast::DeclarationName::NumLit(lit) => {
                                                ast::PropNameKind::NumLit(lit)
                                            }
                                            ast::DeclarationName::StringLit { raw, key } => {
                                                ast::PropNameKind::StringLit { raw, key }
                                            }
                                            ast::DeclarationName::Computed(n) => {
                                                ast::PropNameKind::Computed(n)
                                            }
                                            ast::DeclarationName::BigIntLit(_) => todo!(),
                                            ast::DeclarationName::ElementAccess(_) => todo!(),
                                        };
                                        ast::PropName { kind }
                                    })
                            })
                            .map(|name| self.get_literal_ty_from_prop_name(&name.kind))
                            .or_else(|| {
                                if let Some(num) = symbol_name.as_numeric() {
                                    let atom = self.atoms.atom(num.to_string().as_str());
                                    Some(self.get_string_literal_type_from_string(atom))
                                } else if let Some(atom) = symbol_name.as_atom() {
                                    Some(self.get_string_literal_type_from_string(atom))
                                } else {
                                    None
                                }
                            })
                    }
                }
            };
            if let Some(ty) = ty
                && ty.flags.intersects(include)
            {
                return ty;
            }
        }
        self.never_ty
    }

    fn check_index_constraints<const IS_STATIC_INDEX: bool>(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        symbol: SymbolID,
    ) {
        let index_infos = self.get_index_infos_of_ty(ty);
        if index_infos.is_empty() {
            return;
        }
        for prop in self.properties_of_object_type(ty) {
            if !(IS_STATIC_INDEX && self.symbol(*prop).flags.contains(SymbolFlags::PROTOTYPE)) {
                let prop_name_ty = self.get_literal_ty_from_prop(
                    *prop,
                    TypeFlags::STRING_OR_NUMBER_LITERAL_OR_UNIQUE,
                    true,
                );
                let prop_ty = self.get_non_missing_type_of_symbol(*prop);
                self.check_index_constraint_for_property(ty, *prop, prop_name_ty, prop_ty);
            }
        }
        if let Some(type_declaration) = self.binder.symbol(symbol).value_decl
            && let Some(members) = match self.p.node(type_declaration) {
                ast::Node::ClassExpr(n) => Some(n.elems),
                ast::Node::ClassDecl(n) => Some(n.elems),
                _ => None,
            }
        {
            for member in members.list {
                if ((!IS_STATIC_INDEX && !member.kind.is_static())
                    || (IS_STATIC_INDEX && member.kind.is_static()))
                    && !self.has_bindable_name(member.id())
                {
                    let ast::PropNameKind::Computed(name) = (match member.kind {
                        ast::ClassElemKind::Prop(n) => n.name.kind,
                        ast::ClassElemKind::Method(n) => n.name.kind,
                        ast::ClassElemKind::Getter(n) => n.name.kind,
                        ast::ClassElemKind::Setter(n) => n.name.kind,
                        _ => unreachable!(),
                    }) else {
                        unreachable!()
                    };
                    let symbol = self.get_symbol_of_declaration(member.id());
                    let property_name_type = self.get_ty_of_expr(name.expr);
                    let property_type = self.get_non_missing_type_of_symbol(symbol);
                    self.check_index_constraint_for_property(
                        ty,
                        symbol,
                        property_name_type,
                        property_type,
                    );
                }
            }
        }
        if index_infos.len() > 1 {
            for check_info in index_infos {
                // check_index_constraint_for_index_signature
                let declaration = check_info.declaration;
                let applicable_index_infos = self.get_applicable_index_infos(ty, check_info.key_ty);
                let interface_declaration =
                    if ty.get_object_flags().contains(ObjectFlags::INTERFACE) {
                        let s = ty.symbol().unwrap();
                        self.symbol(s)
                            .get_declaration_of_kind(|n| self.p.node(n).is_interface_decl())
                    } else {
                        None
                    };
                let local_check_declaration = declaration.and_then(|d| {
                    let s = self.final_res(d.id);
                    let s = self.get_parent_of_symbol(s);
                    if s == ty.symbol() { Some(d) } else { None }
                });
                for info in applicable_index_infos {
                    if std::ptr::eq(check_info, &info) {
                        continue;
                    }
                    let local_index_declaration = info.declaration.and_then(|d| {
                        let s = self.final_res(d.id);
                        let s = self.get_parent_of_symbol(s);
                        if s == ty.symbol() { Some(d) } else { None }
                    });
                    let error_node = local_check_declaration
                        .map(|d| d.id)
                        .or(local_index_declaration.map(|d| d.id))
                        .or(interface_declaration.filter(|_| {
                            !self.get_base_tys(ty).iter().any(|base| {
                                self.get_index_info_of_ty(base, check_info.key_ty).is_some()
                                    && self.get_index_info_of_ty(base, info.key_ty).is_some()
                            })
                        }));
                    if let Some(error_node) = error_node
                        && !self.is_type_assignable_to(check_info.val_ty, info.val_ty)
                    {
                        let error = errors::AIndexTypeBIsNotAssignableToCIndexTypeD {
                            span: self.p.node(error_node).span(),
                            ty1: self.print_ty(check_info.key_ty, None).to_string(),
                            ty2: self.print_ty(check_info.val_ty, None).to_string(),
                            ty3: self.print_ty(info.key_ty, None).to_string(),
                            ty4: self.print_ty(info.val_ty, None).to_string(),
                        };
                        self.push_error(Box::new(error));
                    }
                }
            }
        }
    }

    fn get_containing_fn_or_class_static_block(&self, node: ast::NodeID) -> Option<ast::NodeID> {
        self.node_query(node.module()).find_ancestor(node, |node| {
            self.p
                .node(node)
                .is_fn_like_or_class_static_block_decl()
                .then_some(true)
        })
    }

    fn instantiate_ty_with_single_generic_call_sig(
        &mut self,
        id: ast::NodeID,
        ty: &'cx ty::Ty<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        let Some(check_mode) = check_mode else {
            return ty;
        };
        if !check_mode.intersects(CheckMode::INFERENTIAL.union(CheckMode::SKIP_GENERIC_FUNCTIONS)) {
            return ty;
        }
        let Some((sig, kind)) = self
            .get_single_sig::<true>(ty, ty::SigKind::Call)
            .map(|sig| (sig, ty::SigKind::Call))
            .or_else(|| {
                self.get_single_sig::<true>(ty, ty::SigKind::Constructor)
                    .map(|sig| (sig, ty::SigKind::Constructor))
            })
        else {
            return ty;
        };
        let Some(type_parameters_of_sig) = self.get_sig_links(sig.id).get_ty_params() else {
            return ty;
        };
        let Some(contextual_ty) =
            self.get_apparent_ty_of_contextual_ty(id, Some(ContextFlags::NO_CONSTRAINTS))
        else {
            return ty;
        };
        let Some(contextual_sig) = self.get_single_sig::<false>(contextual_ty, kind) else {
            return ty;
        };
        if self
            .get_sig_links(contextual_sig.id)
            .get_ty_params()
            .is_some()
        {
            return ty;
        }
        if check_mode.intersects(CheckMode::SKIP_GENERIC_FUNCTIONS) {
            self.skip_generic_fn(id, check_mode);
            return self.any_fn_ty();
        }

        let context = self.get_inference_context(id).unwrap();
        let context_inference = context.inference.unwrap();
        let ret_sig = self
            .get_inference_sig(context_inference)
            .map(|sig| self.get_return_type_of_signature(sig))
            .and_then(|ret_ty| self.get_single_call_or_ctor_sig(ret_ty));

        if let Some(ret_sig) = ret_sig
            && self.get_sig_links(ret_sig.id).get_ty_params().is_none()
            && !self
                .inference_infos(context_inference)
                .iter()
                .all(|info| info.has_inference_candidates())
        {
            let unique_type_parameters =
                self.get_unique_type_parameters(context, type_parameters_of_sig);
            let unique_type_parameters = self.alloc(unique_type_parameters);
            let instantiated_sig = self.get_sig_instantiation_without_filling_type_arguments(
                sig,
                Some(unique_type_parameters),
            );
            let inferences = self
                .inference_infos(context_inference)
                .iter()
                .map(|info| InferenceInfo::create(info.type_parameter))
                .collect::<_>();
            let inferences = self.inference_infos_arena.alloc(inferences);
            self.apply_to_parameter_tys(instantiated_sig, contextual_sig, |this, s, t| {
                this.infer_tys::<true>(inferences, s, t, InferencePriority::empty());
            });
            if self
                .inference_infos_arena
                .get(inferences)
                .iter()
                .any(|info| info.has_inference_candidates())
            {
                self.apply_to_ret_ty(instantiated_sig, contextual_sig, |this, s, t| {
                    this.infer_tys::<false>(inferences, s, t, InferencePriority::empty());
                });
                let has_overlapping_inferences = 'has_overlapping_inferences: {
                    let context_inference_infos = self.inference_infos(context_inference);
                    let inferences = self.inference_infos_arena.get(inferences);
                    // has_overlapping_inferences
                    for i in 0..context_inference_infos.len() {
                        if context_inference_infos[i].has_inference_candidates()
                            && inferences[i].has_inference_candidates()
                        {
                            break 'has_overlapping_inferences true;
                        }
                    }
                    false
                };

                if !has_overlapping_inferences {
                    // merge_inferences
                    let mut merge_index = vec![];
                    {
                        let context_inference_infos = self.inference_infos(context_inference);
                        let inferences = self.inference_infos_arena.get(inferences);
                        for i in 0..context_inference_infos.len() {
                            if !context_inference_infos[i].has_inference_candidates()
                                && inferences[i].has_inference_candidates()
                            {
                                merge_index.push(i);
                            }
                        }
                    }
                    debug_assert!(merge_index.is_sorted());
                    let context_inferences = self.inference(context_inference).inferences;
                    while let Some(inference) = self.inference_infos_arena.get_mut(inferences).pop()
                    {
                        if self.inference_infos_arena.get(inferences).len()
                            == *merge_index.last().unwrap()
                        {
                            let i = merge_index.pop().unwrap();
                            let context_inferences =
                                self.inference_infos_arena.get_mut(context_inferences);
                            context_inferences[i] = inference;
                        }
                        if merge_index.is_empty() {
                            break;
                        }
                    }

                    self.inferences
                        .append_inferred_type_parameters(context_inference, unique_type_parameters);
                    return self.get_or_create_ty_from_sig(instantiated_sig);
                }
            }
        }

        let sig =
            self.instantiate_sig_in_context_of(sig, contextual_sig, Some(context_inference), None);
        // let outer_ty_params = self
        //     .inference_contextual
        //     .iter()
        //     .filter_map(|inference| {
        //         inference.inference.map(|inference| {
        //             self.inference_infos(inference)
        //                 .iter()
        //                 .map(|info| info.type_parameter)
        //                 .collect::<Vec<_>>()
        //         })
        //     })
        //     .flatten()
        //     .collect::<Vec<_>>();
        self.get_or_create_ty_from_sig(sig)
    }

    fn get_unique_type_parameters(
        &mut self,
        context: InferenceContextual<'cx>,
        type_parameters: ty::Tys<'cx>,
    ) -> Vec<&'cx ty::Ty<'cx>> {
        let mut result: Vec<&'cx ty::Ty<'cx>> = vec![];
        let mut old_type_parameters: Option<Vec<&'cx ty::Ty<'cx>>> = None;
        let mut new_type_parameters: Option<Vec<&'cx ty::Ty<'cx>>> = None;

        let inference = context.inference.unwrap();

        for ty in type_parameters {
            let tp = ty.kind.expect_param();
            let name = self.symbol(tp.symbol.unwrap()).name;

            let context_inferred_type_parameters =
                self.inference(inference).inferred_type_parameters.as_ref();
            if context_inferred_type_parameters
                .is_some_and(|tys| self.has_type_parameter_by_name(tys, name))
                || self.has_type_parameter_by_name(&result, name)
            {
                // get_unique_type_parameter_name
                let new_name = {
                    let mut index = 1;
                    let name = name.expect_atom();
                    let mut origin_augmented_name = self.atoms.get(name).to_string();
                    loop {
                        let index_str = index.to_string();
                        origin_augmented_name.push_str(&index_str);
                        let augmented_name = self.atoms.atom(&origin_augmented_name);
                        let augmented_name = SymbolName::Atom(augmented_name);
                        if let Some(inferred_type_parameters) =
                            self.inference(inference).inferred_type_parameters.as_ref()
                            && self.has_type_parameter_by_name(
                                inferred_type_parameters,
                                augmented_name,
                            )
                        {
                            index += 1;
                            origin_augmented_name
                                .truncate(origin_augmented_name.len() - index_str.len());
                            continue;
                        } else if self.has_type_parameter_by_name(&result, augmented_name) {
                            index += 1;
                            origin_augmented_name
                                .truncate(origin_augmented_name.len() - index_str.len());
                            continue;
                        }
                        break augmented_name;
                    }
                };
                let symbol = self.create_transient_symbol(
                    new_name,
                    SymbolFlags::TYPE_PARAMETER.union(SymbolFlags::TRANSIENT),
                    SymbolLinks::default(),
                    None,
                    None,
                    None,
                );
                let new_type_parameter = {
                    let ty = ty::ParamTy {
                        symbol: Some(symbol),
                        target: Some(ty),
                        is_this_ty: false,
                    };
                    let parm_ty = self.alloc(ty);
                    self.new_ty(ty::TyKind::Param(parm_ty), TypeFlags::TYPE_PARAMETER)
                };

                match &mut old_type_parameters {
                    Some(tys) => tys.push(ty),
                    None => {
                        old_type_parameters = Some(vec![ty]);
                    }
                }
                match &mut new_type_parameters {
                    Some(tys) => tys.push(new_type_parameter),
                    None => {
                        new_type_parameters = Some(vec![new_type_parameter]);
                    }
                }

                result.push(new_type_parameter);
                // newTypeParameters = append(newTypeParameters, newTypeParameter);
                // result.push(newTypeParameter);
            } else {
                result.push(ty);
            }
        }
        if let Some(new_type_parameters) = new_type_parameters {
            let Some(old_type_parameters) = old_type_parameters else {
                unreachable!()
            };
            let new_type_parameters = self.alloc(new_type_parameters);
            let old_type_parameters = self.alloc(old_type_parameters);
            let mapper = self.create_ty_mapper(old_type_parameters, new_type_parameters);
            for tp in new_type_parameters {
                debug_assert!(tp.kind.as_param().is_some_and(|p| p.target.is_some()));
                let prev = self
                    .ty_links
                    .insert(tp.id, TyLinks::default().with_param_ty_mapper(mapper));
                debug_assert!(prev.is_none());
            }
        }
        result
    }

    fn has_type_parameter_by_name(
        &self,
        type_parameters: &[&'cx ty::Ty<'cx>],
        name: SymbolName,
    ) -> bool {
        for ty in type_parameters {
            let tp = ty.kind.expect_param();
            if self.symbol(tp.symbol.unwrap()).name == name {
                return true;
            }
        }
        false
    }

    fn get_or_create_ty_from_sig(&mut self, sig: &'cx ty::Sig<'cx>) -> &'cx ty::Ty<'cx> {
        if let Some(ty) = self.get_sig_links(sig.id).get_isolated_sig_ty() {
            return ty;
        }
        let is_constructor = sig.node_id.is_none_or(|node_id| {
            use bolt_ts_ast::Node::*;
            matches!(self.p.node(node_id), ClassCtor(_) | CtorSigDecl(_))
        });
        let ty = ty::SingleSigTy {
            symbol: sig.node_id.map(|node_id| self.final_res(node_id)),
        };
        let ty = self.create_single_sig_ty(
            ty,
            ObjectFlags::ANONYMOUS.union(ObjectFlags::SINGLE_SIGNATURE_TYPE),
        );
        let links = TyLinks::default().with_structured_members(self.alloc(ty::StructuredMembers {
            members: self.alloc(Default::default()),
            call_sigs: if !is_constructor {
                self.alloc([sig])
            } else {
                self.empty_array()
            },
            ctor_sigs: if is_constructor {
                self.alloc([sig])
            } else {
                self.empty_array()
            },
            index_infos: self.empty_array(),
            props: self.empty_array(),
        }));
        let prev = self.ty_links.insert(ty.id, links);
        assert!(prev.is_none());
        self.get_mut_sig_links(sig.id).set_isolated_sig_ty(ty);
        ty
    }

    fn get_canonical_sig(&mut self, sig: &'cx ty::Sig<'cx>) -> &'cx ty::Sig<'cx> {
        let Some(ty_params) = self.get_sig_links(sig.id).get_ty_params() else {
            return sig;
        };
        if let Some(canonical_sig_cache) = self.get_sig_links(sig.id).get_canonical_sig() {
            return canonical_sig_cache;
        };
        let ty_args = ty_params
            .iter()
            .map(|ty| {
                let tp = ty.kind.expect_param();
                if let Some(target) = tp.target
                    && self.get_constraint_of_ty_param(target).is_none()
                {
                    return target;
                }
                ty
            })
            .collect::<Vec<_>>();
        let ty_args = self.alloc(ty_args);
        let is_js = sig
            .node_id
            .is_some_and(|n| self.node_query(n.module()).is_in_js_file(n));
        let canonical_sig_cache = self.get_sig_instantiation(sig, Some(ty_args), is_js, None);
        self.get_mut_sig_links(sig.id)
            .set_canonical_sig(canonical_sig_cache);
        canonical_sig_cache
    }

    fn instantiate_sig_in_context_of(
        &mut self,
        sig: &'cx ty::Sig<'cx>,
        contextual_sig: &'cx ty::Sig<'cx>,
        inference_context: Option<InferenceId<'cx>>,
        compare: Option<InferenceCompare<'cx>>,
    ) -> &'cx ty::Sig<'cx> {
        let context = {
            let ty_params = self.get_ty_params_for_mapper(sig);
            self.create_inference_context(ty_params, Some(sig), InferenceFlags::empty(), compare)
        };
        let mut mapper = None;
        if let Some(inference_context) = inference_context {
            if let Some(rest_ty) = contextual_sig.get_effective_rest_ty(self) {
                if rest_ty.kind.is_param() {
                    mapper = Some(self.inference(inference_context).non_fixing_mapper);
                }
            } else {
                mapper = Some(self.inference(inference_context).mapper);
            }
        };
        let source_sig = if let Some(mapper) = mapper {
            self.instantiate_sig::<false>(contextual_sig, mapper)
        } else {
            contextual_sig
        };

        self.apply_to_parameter_tys(source_sig, sig, |this, source, target| {
            let inferences = this.inference(context).inferences;
            let mut infer =
                this.infer_state::<false>(inferences, InferencePriority::empty(), target);
            infer.infer_from_tys(source, target)
        });
        if inference_context.is_none() {
            self.apply_to_ret_ty(contextual_sig, sig, |this, source, target| {
                let inferences = this.inference(context).inferences;
                this.infer_tys::<false>(inferences, source, target, InferencePriority::RETURN_TYPE);
            });
        }

        let ty_args = self.get_inferred_tys(context);
        self.get_sig_instantiation(sig, Some(ty_args), false, None)
    }

    fn skip_generic_fn(&mut self, node: ast::NodeID, check_mode: CheckMode) {
        if check_mode.contains(CheckMode::INFERENTIAL) {
            let context = self.get_inference_context(node).unwrap();
            let inference = context.inference.unwrap();
            self.inferences.config_inference_flags(inference, |flags| {
                *flags |= InferenceFlags::SKIPPED_GENERIC_FUNCTION;
            });
        }
    }

    fn is_in_parameter_initializer_before_containing_fn(&self, mut n: ast::NodeID) -> bool {
        let mut in_binding_initializer = false;
        while let Some(p) = self.parent(n)
            && let parent = self.p.node(p)
            && parent.is_fn_like()
        {
            match parent {
                ast::Node::ParamDecl(p)
                    if (in_binding_initializer || p.init.is_some_and(|init| init.id() == n)) =>
                {
                    return true;
                }
                ast::Node::ArrayBinding(p) if p.init.is_some_and(|init| init.id() == n) => {
                    in_binding_initializer = true;
                }
                ast::Node::ObjectBindingElem(p) if p.init.is_some_and(|init| init.id() == n) => {
                    in_binding_initializer = true;
                }
                _ => {}
            }
            n = p
        }
        false
    }

    fn is_js_constructor(&mut self, node: ast::NodeID) -> bool {
        debug_assert!(self.node_query(node.module()).is_in_js_file(node));
        let n = self.p.node(node);
        match n {
            ast::Node::FnDecl(_) | ast::Node::FnExpr(_) => {
                // TODO: more case
                let symbol = self.get_symbol_of_declaration(node);
                self.symbol(symbol)
                    .members
                    .as_ref()
                    .is_some_and(|m| !m.0.is_empty())
            }
            _ => {
                //TODO: variable
                false
            }
        }
    }

    fn try_get_this_ty_at<const INCLUDE_GLOBAL_THIS: bool>(
        &mut self,
        node: ast::NodeID,
        container_id: Option<ast::NodeID>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let in_js = self.node_query(node.module()).is_in_js_file(node);

        let container_id = container_id.unwrap_or_else(|| {
            self.node_query(node.module())
                .get_this_container(node, false, false)
        });
        let container = self.p.node(container_id);
        if container.is_fn_like() && !self.is_in_parameter_initializer_before_containing_fn(node) {
            // TODO: in_js then "getTypeForThisExpressionFromJSDoc(container)"
            let mut this_ty = self.get_this_ty_of_decl(container_id);

            if this_ty.is_none() {
                // TODO: get_class_name_from_prototype_method
                if in_js && self.is_js_constructor(container_id) {
                    let s = self.final_res(container_id);
                    let s = self.get_merged_symbol(s);
                    let ty = self.get_declared_ty_of_symbol(s);
                    let ty = ty.kind.expect_object_reference();
                    this_ty = ty.target.kind.expect_object_interface().this_ty;
                }

                if this_ty.is_none() {
                    this_ty = self.get_contextual_this_parameter_type(container_id);
                }
            }

            if let Some(this_ty) = this_ty {
                return Some(self.get_flow_ty_of_reference(node, this_ty, None, None, None));
            }
        }

        if let Some(parent) = self.parent(container_id)
            && self.p.node(parent).is_class_like()
        {
            let symbol = self.get_symbol_of_declaration(parent);
            let this_ty = if container.is_static() {
                self.get_type_of_symbol(symbol)
            } else {
                let ty = self
                    .get_declared_ty_of_symbol(symbol)
                    .kind
                    .expect_object_reference();
                let ty = ty.target.kind.expect_object_interface();
                ty.this_ty.unwrap()
            };
            return Some(self.get_flow_ty_of_reference(node, this_ty, None, None, None));
        }

        if container.is_program() {
            let container = self.p.get(node.module());
            if container.commonjs_module_indicator.is_some() {
                todo!()
            } else if container.external_module_indicator.is_some() {
                return Some(self.undefined_ty);
            } else if INCLUDE_GLOBAL_THIS {
                return Some(self.get_type_of_symbol(self.global_this_symbol));
            }
        }
        None
    }

    fn is_for_in_variable_for_numeric_prop_names(&mut self, expr: &'cx ast::Expr<'cx>) -> bool {
        let e = bolt_ts_ast::Expr::skip_parens(expr);

        fn get_for_in_variable_symbol<'cx>(
            this: &mut TyChecker<'cx>,
            node: &'cx ast::ForInStmt<'cx>,
        ) -> Option<SymbolID> {
            match node.init {
                ast::ForInitKind::Var(declarations) => {
                    if let Some(variable) = declarations.first()
                        && matches!(variable.name.kind, ast::BindingKind::Ident(_))
                    {
                        Some(this.get_symbol_of_declaration(variable.id))
                    } else {
                        None
                    }
                }
                ast::ForInitKind::Expr(expr) => {
                    if let ast::ExprKind::Ident(ident) = expr.kind {
                        Some(this.resolve_symbol_by_ident(ident))
                    } else {
                        None
                    }
                }
            }
        }
        if let ast::ExprKind::Ident(ident) = e.kind
            && !is_prim_value_name(ident.name)
        {
            let symbol = self.resolve_symbol_by_ident(ident);
            if self.symbol(symbol).flags.intersects(SymbolFlags::VARIABLE) {
                let mut child = ident.id;
                let mut node = self.parent(child);
                while let Some(id) = node {
                    let n = self.p.node(id);
                    if let Some(for_in_stmt) = n.as_for_in_stmt()
                        && child == for_in_stmt.body.id()
                        && get_for_in_variable_symbol(self, for_in_stmt) == Some(symbol)
                        && let ty = self.get_ty_of_expr(for_in_stmt.expr)
                        && self.get_index_infos_of_ty(ty).len() == 1
                        && self.get_index_info_of_ty(ty, self.number_ty).is_some()
                    {
                        return true;
                    }
                    child = id;
                    node = self.parent(child);
                }
            }
        }
        false
    }

    fn type_has_static_prop(
        &mut self,
        name: bolt_ts_atom::Atom,
        containing_ty: &'cx ty::Ty<'cx>,
    ) -> bool {
        let Some(symbol) = containing_ty.symbol() else {
            return false;
        };
        let ty = self.get_type_of_symbol(symbol);
        let name = SymbolName::Atom(name);
        if let Some(prop) = self.get_prop_of_ty::<false, false>(ty, name)
            && let Some(value_declaration) = self.symbol(prop).value_decl
        {
            self.p.node(value_declaration).is_static()
        } else {
            false
        }
    }

    fn report_non_existent_prop(
        &mut self,
        prop_node: &'cx ast::Ident,
        containing_ty: &'cx ty::Ty<'cx>,
    ) {
        if self
            .get_node_links(prop_node.id)
            .get_non_existent_prop_checked()
            .unwrap_or_default()
        {
            return;
        }
        self.get_mut_node_links(prop_node.id)
            .set_non_existent_prop_checked(true);

        if self.type_has_static_prop(prop_node.name, containing_ty) {
            let missing_prop = pprint_ident(prop_node, &self.atoms);
            let mut error = errors::PropertyXDoesNotExistOnTypeY {
                span: prop_node.span,
                prop: missing_prop,
                ty: self.print_ty(containing_ty, None).to_string(),
                related: vec![],
            };
            error.related.push(errors::PropertyXDoesNotExistOnTypeYHelperKind::DidYourMeanToAccessTheStaticMemberInstead(
                errors::DidYourMeanToAccessTheStaticMemberInstead {
                    span: prop_node.span,
                    class_name: self.print_ty(containing_ty, None).to_string(),
                    prop_name: pprint_ident(prop_node, &self.atoms),
                }),
            );
            self.push_error(Box::new(error));
        } else {
            if let Some(promised_ty) = self.get_promised_ty_of_promise(containing_ty)
                && self
                    .get_prop_of_ty::<false, false>(promised_ty, SymbolName::Atom(prop_node.name))
                    .is_some()
            {
                let error = errors::PropertyXDoesNotExistOnTypeY {
                    span: prop_node.span,
                    prop: pprint_ident(prop_node, &self.atoms),
                    ty: self.print_ty(containing_ty, None).to_string(),
                    related: vec![],
                };
                self.push_error(Box::new(error));
            } else {
                self.elaborate_never_intersection(prop_node, containing_ty);
            }
        }
    }

    fn is_conflicting_private_prop(&mut self, symbol: SymbolID) -> bool {
        self.symbol(symbol).value_decl.is_none()
            && self
                .get_check_flags(symbol)
                .contains(CheckFlags::CONTAINS_PRIVATE)
    }

    fn elaborate_never_intersection(&mut self, prop_node: &'cx ast::Ident, ty: &'cx ty::Ty<'cx>) {
        if ty.flags.contains(TypeFlags::INTERSECTION)
            && let is_never_intersection = self.never_intersection_tys[&ty.id]
            && is_never_intersection
        {
            let props = self.get_props_of_union_or_intersection(ty);
            if let Some(never_prop) = props
                .iter()
                .find(|prop| self.is_discriminant_with_never_ty(**prop))
            {
                let error = errors::TheIntersectionTyWasReducedToNeverBecausePropertyHasConflictingTypesInSomeConstituents {
                    span: prop_node.span,
                    prop: self.atoms.get( self.symbol(*never_prop).name.as_atom().unwrap()).to_string(),
                    ty: self.print_ty(ty, None).to_string(),
                };
                self.push_error(Box::new(error));
                return;
            }
            if let Some(private_prop) = props
                .iter()
                .find(|prop| self.is_conflicting_private_prop(**prop))
            {
                let error = errors::TheIntersectionTyWasReducedToNeverBecausePropertyHasConflictingTypesInSomeConstituents {
                    span: prop_node.span,
                    prop: self.atoms.get( self.symbol(*private_prop).name.as_atom().unwrap()).to_string(),
                    ty: self.print_ty(ty, None).to_string(),
                };
                self.push_error(Box::new(error));
                return;
            }
        }
        let missing_prop = pprint_ident(prop_node, &self.atoms);
        let error = errors::PropertyXDoesNotExistOnTypeY {
            span: prop_node.span,
            prop: missing_prop,
            ty: self.print_ty(ty, None).to_string(),
            related: vec![],
        };
        self.push_error(Box::new(error));
    }

    fn check_property_access_expression_or_qualified_name(
        &mut self,
        node: ast::NodeID,
        left: ExpressionOrEntityName<'cx>,
        left_ty: &'cx ty::Ty<'cx>,
        right: &'cx ast::Ident,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        let nq = self.node_query(node.module());
        let assignment_kind = nq.get_assignment_target_kind(node);
        let apparent_left_ty = {
            let t = if assignment_kind != AssignmentKind::None || nq.is_method_access_for_call(node)
            {
                self.get_widened_ty(left_ty)
            } else {
                left_ty
            };
            self.get_apparent_ty(t)
        };
        let parent_symbol = self.get_node_links(left.id()).get_resolved_symbol();

        let is_any_like =
            self.is_type_any(apparent_left_ty) || apparent_left_ty == self.silent_never_ty;
        // TODO: is_private_identifier

        if is_any_like {
            // TODO: if self.p.node(left).is_ident() && parent_symbol
            return if self.is_error(apparent_left_ty) {
                self.error_ty
            } else {
                apparent_left_ty
            };
        }

        let left_is_super = || match left {
            ExpressionOrEntityName::Expression(left) => {
                matches!(left.kind, ast::ExprKind::Super(_))
            }
            ExpressionOrEntityName::EntityName(_) => false,
        };

        let name = SymbolName::Atom(right.name);
        let skip_object_function_property_augment = self.is_const_enum_object_ty(apparent_left_ty);
        let include_type_only_members = self.p.node(node).is_qualified_name();
        let prop = match (
            skip_object_function_property_augment,
            include_type_only_members,
        ) {
            (true, true) => self.get_prop_of_ty::<true, true>(apparent_left_ty, name),
            (true, false) => self.get_prop_of_ty::<true, false>(apparent_left_ty, name),
            (false, true) => self.get_prop_of_ty::<false, true>(apparent_left_ty, name),
            (false, false) => self.get_prop_of_ty::<false, false>(apparent_left_ty, name),
        };
        let prop_ty = if let Some(prop) = prop {
            self.check_prop_not_used_before_declaration(prop, node, right);
            let is_self_type_access = match left {
                ExpressionOrEntityName::Expression(left) => match left.kind {
                    ast::ExprKind::This(_) => true,
                    _ => {
                        if left.is_entity_name_expr()
                            && let Some(p) = parent_symbol
                            && let Some(first) = left.get_first_identifier()
                        {
                            p == self.resolve_symbol_by_ident(first)
                        } else {
                            false
                        }
                    }
                },
                ExpressionOrEntityName::EntityName(left)
                    if let Some(parent_symbol) = parent_symbol =>
                {
                    let first = left.get_first_identifier();
                    parent_symbol == self.resolve_symbol_by_ident(first)
                }
                _ => false,
            };
            self.mark_property_as_referenced(prop, Some(node), is_self_type_access);
            if self.get_node_links(node).get_resolved_symbol().is_none() {
                self.get_mut_node_links(node).set_resolved_symbol(prop);
            }
            let is_write_access =
                self.node_query(node.module()).access_kind(node) != AccessKind::Read;
            if is_write_access {
                self.check_property_accessibility::<true>(
                    node,
                    left_is_super(),
                    apparent_left_ty,
                    prop,
                    true,
                );
            } else {
                self.check_property_accessibility::<false>(
                    node,
                    left_is_super(),
                    apparent_left_ty,
                    prop,
                    true,
                );
            }

            if self.is_assignment_to_readonly_entity(node, prop, assignment_kind) {
                let error = errors::CannotAssignToXBecauseItIsAReadOnlyProperty {
                    span: right.span,
                    prop: self.atoms.get(right.name).to_string(),
                };
                self.push_error(Box::new(error));
                return self.error_ty;
            }

            // TODO: is_this_property_access_in_constructor
            if self.node_query(node.module()).access_kind(node) == AccessKind::Write {
                self.get_write_type_of_symbol(prop)
            } else {
                self.get_type_of_symbol(prop)
            }
        } else {
            // TODO: !private
            let index_info = if assignment_kind == AssignmentKind::None
                || !self.is_generic_object_ty(left_ty)
                || left_ty.kind.is_this_ty_param()
            {
                self.get_applicable_index_info_for_name(apparent_left_ty, name)
            } else {
                None
            };
            let Some(index_info) = index_info else {
                if left_ty.symbol() == Some(self.global_this_symbol) {
                    // TODO: report error
                    return self.any_ty;
                }
                if name
                    .as_atom()
                    .is_some_and(|atom| atom != keyword::IDENT_EMPTY)
                {
                    let ty = if left_ty.kind.is_this_ty_param() {
                        apparent_left_ty
                    } else {
                        left_ty
                    };
                    self.report_non_existent_prop(right, ty);
                }
                return self.error_ty;
            };
            if index_info.is_readonly && {
                let nq = self.node_query(node.module());
                nq.is_assignment_target(node) || nq.is_delete_target(node)
            } {
                let error = errors::IndexSignatureInTypeXOnlyPermitsReading {
                    span: self.p.node(node).span(),
                    ty: self.print_ty(apparent_left_ty, None).to_string(),
                };
                self.push_error(Box::new(error));
            }

            if self.config.compiler_options().no_unchecked_indexed_access()
                && self
                    .node_query(node.module())
                    .get_assignment_target_kind(node)
                    != AssignmentKind::Definite
            {
                let tys = &[index_info.val_ty, self.missing_ty];
                self.get_union_ty::<false>(tys, ty::UnionReduction::Lit, None, None, None, None)
            } else {
                index_info.val_ty
            }
        };

        self.get_flow_type_of_access_expression(node, prop, prop_ty, Some(right.id), check_mode)
    }

    fn check_prop_not_used_before_declaration(
        &mut self,
        prop: SymbolID,
        node: ast::NodeID,
        right: &'cx ast::Ident,
    ) {
        if self.p.get(node.module()).is_declaration {
            return;
        };
        let Some(value_decl) = self.symbol(prop).value_decl else {
            return;
        };
        let is_prop_declared_in_ancestor_class = |this: &mut Self| -> bool {
            let prop_symbol = this.symbol(prop);
            let Some(parent) = prop_symbol.parent else {
                return false;
            };
            let parent_symbol = this.binder.symbol(parent);
            if !parent_symbol.flags.contains(SymbolFlags::CLASS) {
                return false;
            }
            let name = prop_symbol.name;
            let class_ty = this.get_declared_ty_of_symbol(parent);
            if class_ty.symbol().is_none() {
                return false;
            };
            // get_super_class
            let base_tys = this.get_base_tys(class_ty);
            let Some(base_ty) = base_tys.first() else {
                return false;
            };
            if let Some(super_prop) = this.get_prop_of_ty::<false, false>(base_ty, name)
                && this.symbol(super_prop).value_decl.is_some()
            {
                return true;
            }
            false
        };

        if self
            .node_query(node.module())
            .is_in_prop_initializer_or_class_static_block(node, false)
            && let value_decl_node = self.p.node(value_decl)
            && !(value_decl_node.as_class_prop_elem().is_some_and(|n| {
                n.question.is_some()
                    && n.modifiers
                        .is_none_or(|ms| ms.flags.contains(ast::ModifierFlags::ACCESSOR))
            }))
            && let n = self.p.node(node)
            && !n
                .expr_of_access_expr()
                .is_some_and(|expr| expr.kind.is_access_expr())
            && !self.is_block_scoped_name_declared_before_use(value_decl, right.id, right.span)
            && !(matches!(
                value_decl_node,
                ast::Node::ClassMethodElem(_) | ast::Node::ObjectMethodMember(_)
            ) && self
                .node_query(value_decl.module())
                .get_combined_modifier_flags(value_decl)
                .contains(ast::ModifierFlags::STATIC))
            && (self.config.compiler_options().use_define_for_class_fields()
                || !is_prop_declared_in_ancestor_class(self))
        {
            let error = errors::PropertyXIsUsedBeforeItsInitialization {
                span: right.span,
                name: self.atoms.get(right.name).to_string(),
            };
            self.push_error(Box::new(error));
        } else if self.p.node(value_decl).is_class_decl()
            && !self.p.node(self.parent(node).unwrap()).is_ty_refer_ty()
            && !self
                .node_flags(value_decl)
                .contains(ast::NodeFlags::AMBIENT)
            && !self.is_block_scoped_name_declared_before_use(value_decl, right.id, right.span)
        {
            let error = errors::ClassXUsedBeforeItsDeclaration {
                span: right.span,
                name: self.atoms.get(right.name).to_string(),
            };
            self.push_error(Box::new(error));
        }
    }

    fn check_property_accessibility<const IS_WRITE: bool>(
        &mut self,
        node: ast::NodeID,
        is_super: bool,
        ty: &'cx ty::Ty<'cx>,
        prop: SymbolID,
        report_error: bool,
    ) {
        let error_node = report_error.then_some(node);
        self.check_property_accessibility_at_loc::<IS_WRITE>(node, is_super, ty, prop, error_node);
    }

    fn symbol_hash_non_method_decl(&mut self, symbol: SymbolID) -> bool {
        self.for_each_property(symbol, |this, s| {
            let s = this.symbol(s);
            Some(!s.flags.contains(SymbolFlags::METHOD))
        })
        .unwrap()
    }

    fn for_each_property<T>(
        &mut self,
        prop: SymbolID,
        f: impl FnOnce(&mut Self, SymbolID) -> Option<T> + Copy,
    ) -> Option<T> {
        if self.get_check_flags(prop).intersects(CheckFlags::SYNTHETIC) {
            let containing_ty = self.get_transient_symbol_links(prop).expect_containing_ty();
            let name = self.symbol(prop).name;
            let tys = containing_ty.kind.tys_of_union_or_intersection().unwrap();
            for ty in tys {
                if let Some(p) = self.get_prop_of_ty::<false, false>(ty, name)
                    && let Some(result) = self.for_each_property(p, f)
                {
                    return Some(result);
                }
            }
            None
        } else {
            f(self, prop)
        }
    }

    fn check_property_accessibility_at_loc<const IS_WRITE: bool>(
        &mut self,
        loc: ast::NodeID,
        is_super: bool,
        containing_ty: &'cx ty::Ty<'cx>,
        prop: SymbolID,
        error_node: Option<ast::NodeID>,
    ) -> bool {
        let flags = self.get_declaration_modifier_flags_from_symbol::<IS_WRITE>(prop);
        if is_super {
            if *self.config.compiler_options().target() < bolt_ts_config::Target::ES2015
                && self.symbol_hash_non_method_decl(prop)
            {
                if let Some(error_node) = error_node {
                    let error = errors::OnlyPublicAndProtectedMethodsOfTheBaseClassAreAccessibleViaTheSuperKeyword {
                            span: self.p.node(error_node).span(),
                        };
                    self.push_error(Box::new(error));
                }
                return false;
            }

            if flags.contains(ast::ModifierFlags::ABSTRACT) {
                if let Some(error_node) = error_node {
                    let class = self.get_declaring_class(prop).unwrap();
                    let error = errors::AbstractMethodXInClassYCannotBeAccessedViaSuperExpression {
                        span: self.p.node(error_node).span(),
                        method: self.symbol(prop).name.to_string(&self.atoms),
                        class: self.print_ty(class, None).to_string(),
                    };
                    self.push_error(Box::new(error));
                }
                return false;
            }

            if !flags.contains(ast::ModifierFlags::STATIC)
                && let prop_symbol = self.symbol(prop)
                && let Some(decls) = prop_symbol.decls.as_ref()
                && decls.iter().any(|decl| {
                    self.node_query(decl.module())
                        .is_class_instance_property(*decl)
                })
            {
                if let Some(error_node) = error_node {
                    let error = errors::ClassFieldXDefinedByTheParentClassIsNotAccessibleInTheChildClassViaSuper {
                        span: self.p.node(error_node).span(),
                        field: prop_symbol.name.to_string(&self.atoms),
                    };
                    self.push_error(Box::new(error));
                }
                return false;
            }
        }

        let is_this_initialized_object_binding_expression = |this: &Self| {
            let n = this.p.node(loc);
            match n {
                ast::Node::ObjectShorthandMember(_) | ast::Node::ObjectPropAssignment(_) => {}
                _ => return false,
            };
            let parent = this.parent(loc).unwrap();
            let parent_parent = this.parent(parent).unwrap();
            let ast::Node::AssignExpr(n) = this.p.node(parent_parent) else {
                return false;
            };
            n.op == ast::AssignOp::Eq && matches!(n.right.kind, ast::ExprKind::This(_))
        };

        let is_node_used_during_class_initialization = |this: &Self, node: ast::NodeID| {
            this.node_query(node.module())
                .find_ancestor(node, |n| {
                    let node = this.p.node(n);
                    if node.as_class_ctor().is_some_and(|ctor| ctor.body.is_some())
                        || node.is_class_prop_elem()
                    {
                        Some(true)
                    } else if node.is_class_like() || node.is_fn_decl_like() {
                        Some(false)
                    } else {
                        None
                    }
                })
                .is_some()
        };

        if flags.contains(ast::ModifierFlags::ABSTRACT)
            && self.symbol_hash_non_method_decl(prop)
            && (self.p.node(loc).is_this_property()
                || is_this_initialized_object_binding_expression(self)
                || (self
                    .p
                    .node(self.parent(loc).unwrap())
                    .as_object_pat()
                    .is_some_and(|parent| {
                        let parent_parent = self.parent(parent.id).unwrap();
                        self.p.node(parent_parent).is_this_initialized_declaration()
                    })))
            && let Some(parent_symbol) = self.get_parent_of_symbol(prop)
            && let parent_s = self.symbol(parent_symbol)
            && parent_s.flags.contains(SymbolFlags::CLASS)
            && is_node_used_during_class_initialization(self, loc)
        {
            if let Some(error_node) = error_node {
                let error = errors::AbstractPropertyXInClassYCannotBeAccessedInTheConstructor {
                    span: self.p.node(error_node).span(),
                    property: self.symbol(prop).name.to_string(&self.atoms),
                    class: parent_s.name.to_string(&self.atoms),
                };
                self.push_error(Box::new(error));
            }
            return false;
        }

        if !flags.intersects(ast::ModifierFlags::NON_PUBLIC_ACCESSIBILITY_MODIFIER) {
            return true;
        }

        if flags.contains(ast::ModifierFlags::PRIVATE) {
            let p = self.get_parent_of_symbol(prop).unwrap();
            let declaring_class_declaration = self.get_class_like_decl_of_symbol(p).unwrap();
            return if !self
                .node_query(loc.module())
                .is_node_within_class(loc, declaring_class_declaration)
            {
                if let Some(error_node) = error_node {
                    let class = self.get_declaring_class(prop).unwrap();
                    let class = self.print_ty(class, None).to_string();
                    let prop = self.symbol(prop).name.to_string(&self.atoms);
                    let error = errors::PropertyIsPrivateAndOnlyAccessibleWithinClass {
                        span: self.p.node(error_node).span(),
                        prop,
                        class,
                    };
                    self.push_error(Box::new(error));
                }
                false
            } else {
                true
            };
        }

        if is_super {
            return true;
        }

        let is_class_derived_from_declaring_classes = |this: &mut Self,
                                                       check_class: &'cx ty::Ty<'cx>,
                                                       prop: SymbolID|
         -> Option<&'cx ty::Ty<'cx>> {
            this.for_each_property(prop, |this, p| {
                let flags = this.get_declaration_modifier_flags_from_symbol::<IS_WRITE>(p);
                if flags.contains(ast::ModifierFlags::PROTECTED) {
                    if let Some(base_class) = this.get_declaring_class(p)
                        && !this.has_base_ty(check_class, base_class)
                    {
                        None
                    } else {
                        Some(check_class)
                    }
                } else {
                    None
                }
            })
        };
        let mut class_node = loc;
        let mut enclosing_class = None;
        while let Some(n) = self
            .node_query(loc.module())
            .get_containing_class(class_node)
        {
            debug_assert!(self.p.node(n).is_class_like());
            let s = self.get_symbol_of_declaration(n);
            let t = self.get_declared_ty_of_class_or_interface(s);
            enclosing_class = is_class_derived_from_declaring_classes(self, t, prop);
            if enclosing_class.is_some() {
                break;
            }
            class_node = n;
        }

        if enclosing_class.is_none() {
            // get_enclosing_class_from_this_parameter

            // get_this_parameter_from_node_context
            let this_container = self
                .node_query(loc.module())
                .get_this_container(loc, false, false);
            let this_container_node = self.p.node(this_container);
            let this_type = if this_container_node.is_fn_like()
                && let Some(parameters) = this_container_node.params()
                && let Some(p) = parameters.first()
                && let ast::BindingKind::Ident(name) = p.name.kind
                && name.name == keyword::KW_THIS
            {
                // TODO: is_not_js
                p.ty
            } else {
                None
            };

            let mut this_type = this_type.map(|ty_node| self.get_ty_from_type_node(ty_node));
            if let Some(t) = this_type {
                if t.flags.contains(TypeFlags::TYPE_PARAMETER) {
                    this_type = self.get_constraint_of_ty_param(t);
                }
            } else if this_container_node.is_fn_like() {
                this_type = self.get_contextual_this_parameter_type(this_container);
            }

            if let Some(this_type) = this_type
                && this_type
                    .get_object_flags()
                    .intersects(ObjectFlags::CLASS_OR_INTERFACE.union(ObjectFlags::REFERENCE))
            {
                enclosing_class = if this_type.kind.is_object_interface() {
                    Some(this_type)
                } else if this_type.kind.as_object_reference().is_some() {
                    Some(this_type)
                } else {
                    None
                };
            }

            enclosing_class = enclosing_class
                .and_then(|t| is_class_derived_from_declaring_classes(self, t, prop));
            if enclosing_class.is_none() || flags.contains(ast::ModifierFlags::STATIC) {
                if let Some(error_node) = error_node {
                    let error =
                        errors::PropertyXIsProtectedAndOnlyAccessibleWithinClassYAndItsSubclasses {
                            span: self.p.node(error_node).span(),
                            property: self.symbol(prop).name.to_string(&self.atoms),
                            class: {
                                let ty = self.get_declaring_class(prop).unwrap_or(containing_ty);
                                self.print_ty(ty, None).to_string()
                            },
                        };
                    self.push_error(Box::new(error));
                }
                return false;
            }
        }

        if flags.contains(ast::ModifierFlags::STATIC) {
            return true;
        }

        if containing_ty.flags.contains(TypeFlags::TYPE_PARAMETER) {
            //TODO:
        }

        if let enclosing_class = enclosing_class.unwrap()
            && !self.has_base_ty(containing_ty, enclosing_class)
        {
            if let Some(error_node) = error_node {
                let error =  errors::PropertyXIsProtectedAndOnlyAccessibleThroughAnInstanceOfClassYThisIsAnInstanceOfClassZ {
                    span: self.p.node(error_node).span(),
                    property: self.symbol(prop).name.to_string(&self.atoms),
                    class1: self.print_ty(enclosing_class, None).to_string(),
                    class2: self.print_ty(containing_ty, None).to_string(),
                };
                self.push_error(Box::new(error));
            }

            false
        } else {
            true
        }
    }

    fn check_property_access_expression(
        &mut self,
        node: &'cx ast::PropAccessExpr<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        if self
            .p
            .node_flags(node.id)
            .contains(ast::NodeFlags::OPTIONAL_CHAIN)
        {
            self.check_property_access_chain(node, check_mode)
        } else {
            let left_ty = self.check_non_null_expr(node.expr);
            self.check_property_access_expression_or_qualified_name(
                node.id,
                ExpressionOrEntityName::Expression(node.expr),
                left_ty,
                node.name,
                check_mode,
            )
        }
    }

    fn remove_optional_ty_marker(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if self.config.compiler_options().strict_null_checks() {
            self.remove_ty(ty, self.optional_ty)
        } else {
            ty
        }
    }

    fn get_optional_expression_ty(
        &mut self,
        expr_ty: &'cx ty::Ty<'cx>,
        expr: &'cx ast::Expr<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let expr_id = expr.id();
        let expr_id_module = expr_id.module();
        let nq = self.node_query(expr_id_module);
        if nq.is_expression_of_optional_chain_root(expr_id) {
            self.get_non_nullable_ty(expr_ty)
        } else if nq.is_optional_chain(expr_id) {
            self.remove_optional_ty_marker(expr_ty)
        } else {
            expr_ty
        }
    }

    fn add_optional_ty_marker(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if self.config.compiler_options().strict_null_checks() {
            let tys = &[ty, self.optional_ty];
            self.get_union_ty::<false>(tys, ty::UnionReduction::Lit, None, None, None, None)
        } else {
            ty
        }
    }

    fn propagate_optional_ty_marker(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        node: ast::NodeID,
        was_optional: bool,
    ) -> &'cx ty::Ty<'cx> {
        if was_optional {
            let nq = self.node_query(node.module());
            if nq.is_outermost_optional_chain(node) {
                self.get_optional_ty::<false>(ty)
            } else {
                self.add_optional_ty_marker(ty)
            }
        } else {
            ty
        }
    }

    fn check_property_access_chain(
        &mut self,
        n: &'cx ast::PropAccessExpr<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        let left_ty = self.check_expression::<false>(n.expr, None);
        let non_optional_ty = self.get_optional_expression_ty(left_ty, n.expr);
        let expr_id = n.expr.id();
        let non_null_ty = self.check_non_null_type(non_optional_ty, expr_id);
        let ty = self.check_property_access_expression_or_qualified_name(
            n.id,
            ExpressionOrEntityName::Expression(n.expr),
            non_null_ty,
            n.name,
            check_mode,
        );
        self.propagate_optional_ty_marker(ty, n.id, non_optional_ty != left_ty)
    }

    /// `param.constraint`
    fn param_ty_constraint(&mut self, ty: &'cx ty::Ty<'cx>) -> Option<&'cx ty::Ty<'cx>> {
        let param = ty.kind.expect_param();
        if param.is_this_ty {
            // assert!(param.constraint.is_none());
            Some(self.tys[ty.id.as_usize() + 2])
        } else if ty == self.marker_sub_ty() {
            Some(self.marker_super_ty())
        } else {
            self.get_ty_links(ty.id).get_param_ty_constraint()
        }
    }

    fn param_ty_mapper(&self, ty: &'cx ty::Ty<'cx>) -> Option<&'cx dyn ty::TyMap<'cx>> {
        let param = ty.kind.expect_param();
        param
            .target
            .is_some()
            .then(|| self.expect_ty_links(ty.id).expect_param_ty_mapper())
    }

    fn check_destructing_assignment_for_shorthand<const RIGHT_IS_THIS: bool>(
        &mut self,
        n: &'cx ast::ObjectShorthandMember<'cx>,
        mut source_ty: &'cx ty::Ty<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        if let Some(init) = n.object_assignment_initializer {
            if self.config.compiler_options().strict_null_checks()
                && let init_ty = self.check_expression::<false>(init, None)
                && !self.has_type_facts(init_ty, TypeFacts::IS_UNDEFINED)
            {
                source_ty = self.get_ty_with_facts(source_ty, TypeFacts::NE_UNDEFINED);
            }
            let left_ty = self.check_ident(n.name, check_mode);
            let right_ty = self.check_expression::<false>(init, check_mode);
            self.check_binary_like_expr_for_equal(left_ty, right_ty, n.name.id, init.id());
        }
        // TODO: self.check_reference_assignment(node, source_ty, check_mode);
        source_ty
    }

    fn check_destructing_assignment_for_expression<const RIGHT_IS_THIS: bool>(
        &mut self,
        mut n: &'cx ast::Expr<'cx>,
        mut source_ty: &'cx ty::Ty<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        match n.kind {
            ast::ExprKind::Assign(expr) if expr.op == ast::AssignOp::Eq => {
                self.check_assignment_expression(expr, check_mode);
                n = expr.left;
                if self.config.compiler_options().strict_null_checks() {
                    source_ty = self.get_ty_with_facts(source_ty, TypeFacts::NE_UNDEFINED);
                }
            }
            _ => {}
        };
        match n.kind {
            ast::ExprKind::ObjectLit(n) => {
                self.check_object_literal_assignment::<RIGHT_IS_THIS>(n, source_ty)
            }
            ast::ExprKind::ArrayLit(n) => {
                self.check_array_literal_assignment(n, source_ty, check_mode)
            }
            _ => self.check_reference_assignment(n, source_ty, check_mode),
        }
    }

    fn check_reference_assignment(
        &mut self,
        target: &'cx ast::Expr<'cx>,
        source_ty: &'cx ty::Ty<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        let _target_ty = self.check_expression::<false>(target, check_mode);
        // TODO: self.check_reference_expression(node, |_| todo!(), |_| todo!())
        source_ty
    }

    fn check_object_literal_assignment<const RIGHT_IS_THIS: bool>(
        &mut self,
        n: &'cx ast::ObjectLit<'cx>,
        source_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        if self.config.compiler_options().strict_null_checks() && n.members.is_empty() {
            return self.check_non_null_type(source_ty, n.id);
        }
        for i in 0..n.members.len() {
            self.check_object_literal_destructuring_property_assignment::<true, RIGHT_IS_THIS>(
                n, source_ty, i,
            );
        }
        source_ty
    }

    fn check_object_literal_destructuring_property_assignment<
        const CHECK_ALL_PROPERTY: bool,
        const RIGHT_IS_THIS: bool,
    >(
        &mut self,
        n: &'cx ast::ObjectLit<'cx>,
        object_literal_ty: &'cx ty::Ty<'cx>,
        i: usize,
    ) {
        let member = &n.members[i];
        match member.kind {
            ast::ObjectMemberKind::PropAssignment(n) => {
                let expr_ty = self.get_literal_ty_from_prop_name(&n.name.kind);
                if expr_ty.usable_as_prop_name() {
                    let text = self.get_prop_name_from_ty(expr_ty);
                    if let Some(prop) = self.get_prop_of_ty::<false, false>(object_literal_ty, text)
                    {
                        self.mark_property_as_referenced(prop, Some(n.id), RIGHT_IS_THIS);
                        self.check_property_accessibility::<true>(
                            n.id,
                            false,
                            object_literal_ty,
                            prop,
                            true,
                        );
                    }
                }
                let access_flags = AccessFlags::EXPRESSION_POSITION
                    | if n.init.has_default_value() {
                        AccessFlags::ALLOWING_MISSING
                    } else {
                        AccessFlags::empty()
                    };
                let element_ty = self.get_indexed_access_ty(
                    object_literal_ty,
                    expr_ty,
                    Some(access_flags),
                    Some(&AccessNode::PropNameKind(n.name.kind)),
                    None,
                    None,
                );
                let ty = self
                    .get_flow_type_of_destructing_for_property_assignment_or_shorthand_assignment(
                        n.id, element_ty,
                    );
                self.check_destructing_assignment_for_expression::<RIGHT_IS_THIS>(n.init, ty, None);
            }
            ast::ObjectMemberKind::Shorthand(n) => {
                let expr_ty = self.get_string_literal_type_from_string(n.name.name);
                debug_assert!(expr_ty.usable_as_prop_name());
                let text = self.get_prop_name_from_ty(expr_ty);
                if let Some(prop) = self.get_prop_of_ty::<false, false>(object_literal_ty, text) {
                    self.mark_property_as_referenced(prop, Some(n.id), RIGHT_IS_THIS);
                    self.check_property_accessibility::<true>(
                        n.id,
                        false,
                        object_literal_ty,
                        prop,
                        true,
                    );
                }
                let access_flags = AccessFlags::EXPRESSION_POSITION
                    | if n.object_assignment_initializer.is_some() {
                        AccessFlags::ALLOWING_MISSING
                    } else {
                        AccessFlags::empty()
                    };
                let element_ty = self.get_indexed_access_ty(
                    object_literal_ty,
                    expr_ty,
                    Some(access_flags),
                    Some(&AccessNode::PropNameKind(ast::PropNameKind::Ident(n.name))),
                    None,
                    None,
                );
                let ty = self
                    .get_flow_type_of_destructing_for_property_assignment_or_shorthand_assignment(
                        n.id, element_ty,
                    );
                self.check_destructing_assignment_for_shorthand::<RIGHT_IS_THIS>(n, ty, None);
            }
            _ => {
                // TODO:
            }
        }
    }

    fn get_flow_type_of_destructing_for_property_assignment_or_shorthand_assignment(
        &mut self,
        id: ast::NodeID,
        declared_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        debug_assert!({
            let n = self.p.node(id);
            n.is_object_prop_assignment() || n.is_object_shorthand_member()
        });
        let parent = self.parent(id).unwrap();
        debug_assert!(self.p.node(parent).is_object_lit());
        let parent_parent = self.parent(parent).unwrap();
        match self.p.node(parent_parent) {
            ast::Node::AssignExpr(parent_parent) => {
                if let Some(flow) = self.get_flow_node_of_node(parent_parent.right.id()) {
                    self.get_flow_ty_of_reference(id, declared_ty, None, None, Some(flow))
                } else {
                    declared_ty
                }
            }
            ast::Node::ObjectPropAssignment(_) => {
                self.get_flow_ty_of_reference(id, declared_ty, None, None, None)
            }
            ast::Node::ArrayLit(_) => {
                // TODO:
                declared_ty
            }
            ast::Node::ForOfStmt(_) => {
                // TODO:
                declared_ty
            }
            parent_parent_node => {
                todo!("more case, parent_parent: {parent_parent_node:#?}")
            }
        }
    }

    fn check_array_literal_assignment(
        &mut self,
        array: &'cx ast::ArrayLit<'cx>,
        source_ty: &'cx ty::Ty<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        let possibly_out_of_bounds_ty = self.check_iterated_ty_or_element_ty(
            IterationUse::DESTRUCTURING.union(IterationUse::POSSIBLY_OUT_OF_BOUNDS),
            source_ty,
            self.undefined_ty,
            Some(array.id),
        );
        for (index, _elemm) in array.elems.iter().enumerate() {
            let ty = possibly_out_of_bounds_ty;
            // TODO: spared
            self.check_array_lit_destructuring_elem_assignment(
                array, source_ty, index, ty, check_mode,
            );
        }
        source_ty
    }

    fn check_array_lit_destructuring_elem_assignment(
        &mut self,
        array: &'cx ast::ArrayLit<'cx>,
        source_ty: &'cx ty::Ty<'cx>,
        element_index: usize,
        element_ty: &'cx ty::Ty<'cx>,
        check_mode: Option<CheckMode>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let elem = &array.elems[element_index];
        if !matches!(elem.kind, ast::ExprKind::Omit(_))
            && !matches!(elem.kind, ast::ExprKind::SpreadElement(_))
        {
            let index_ty =
                self.get_number_literal_type::<false>((element_index as f64).into(), None);
            if self.is_array_like_ty(source_ty) {
                // TODO: `has_default_value`
                let access_flags = AccessFlags::EXPRESSION_POSITION
                    | if elem.has_default_value() {
                        AccessFlags::ALLOWING_MISSING
                    } else {
                        AccessFlags::empty()
                    };

                let access_node =
                    SyntheticExpression::new(elem.span(), array.id, false, element_ty, None);
                let element_ty = self
                    .get_indexed_access_type_or_undefined(
                        source_ty,
                        index_ty,
                        Some(access_flags),
                        Some(&AccessNode::SyntheticExpr(access_node)),
                        None,
                        None,
                    )
                    .unwrap_or(self.error_ty);
                let assigned_ty = if elem.has_default_value() {
                    self.get_ty_with_facts(element_ty, TypeFacts::NE_UNDEFINED)
                } else {
                    element_ty
                };
                // TODO: get_flow_type_of_destructing
                let ty = assigned_ty;
                return Some(
                    self.check_destructing_assignment_for_expression::<false>(elem, ty, check_mode),
                );
            }
            return Some(self.check_destructing_assignment_for_expression::<false>(
                elem, element_ty, check_mode,
            ));
        }
        None
    }

    fn check_object_prop_assignment(
        &mut self,
        member: &'cx ast::ObjectPropAssignment<'cx>,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        if let ast::PropNameKind::Computed(n) = member.name.kind {
            self.check_computed_property_name(n);
        }
        self.check_expression_for_mutable_location::<false>(member.init, check_mode)
    }

    fn check_object_method_member(
        &mut self,
        n: &'cx ast::ObjectMethodMember<'cx>,
        check_mode: CheckMode,
    ) -> &'cx ty::Ty<'cx> {
        if let ast::PropNameKind::Computed(n) = n.name.kind {
            self.check_computed_property_name(n);
        }
        // check_fn_like_expr_or_object_literal_method
        self.check_node_deferred(n.id);
        let ty = if let Some(ty) =
            self.try_check_context_free_fn_expr_or_object_literal_method(n.id, Some(check_mode))
        {
            ty
        } else {
            // contextually_check_fn_expr_or_object_literal_method
            let flags = |this: &mut Self| this.get_node_links(n.id).flags();
            if !flags(self).contains(NodeCheckFlags::CONTEXT_CHECKED) {
                let contextual_sig = self.get_contextual_sig(n.id);
                if !flags(self).contains(NodeCheckFlags::CONTEXT_CHECKED) {
                    self.contextually_check_fn_expr_or_object_literal_method_worker(
                        n.id,
                        Some(check_mode),
                        contextual_sig,
                    );
                    self.register_potentially_unused_object_method_member(n);
                    self.check_sig_decl(n.id);
                }
            }
            let symbol = self.get_symbol_of_declaration(n.id);
            self.get_type_of_symbol(symbol)
        };
        self.instantiate_ty_with_single_generic_call_sig(n.id, ty, Some(check_mode))
    }

    fn check_array_literal<const FORCE_TUPLE: bool>(
        &mut self,
        lit: &'cx ast::ArrayLit,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        let mut element_types = Vec::with_capacity(lit.elems.len());
        let mut element_flags = Vec::with_capacity(lit.elems.len());
        self.push_cached_contextual_type(lit.id);
        let contextual_ty = self.get_apparent_ty_of_contextual_ty(lit.id, None);
        let is_const_context = self.is_const_context(lit.id);
        let is_spread_into_call_or_new = {
            let parent = self.parent(lit.id).unwrap();
            let parent = self
                .node_query(lit.id.module())
                .walk_up_paren_expressions(parent);
            if self.p.node(parent).is_spread_element()
                && let Some(parent_parent) = self.parent(parent)
            {
                use ast::Node::*;
                matches!(self.p.node(parent_parent), CallExpr(_) | NewExpr(_))
            } else {
                false
            }
        };
        let in_tuple_context = is_spread_into_call_or_new
            || if let Some(contextual_ty) = contextual_ty {
                self.some_type(contextual_ty, |this, ty| {
                    if this.is_tuple_like(ty) {
                        true
                    } else if this.is_generic_mapped_ty(ty) {
                        let m = ty.kind.expect_object_mapped();
                        this.get_name_ty_from_mapped_ty(m).is_none()
                            && this
                                .get_homomorphic_ty_var(
                                    m.target
                                        .map_or(m, |target| target.kind.expect_object_mapped()),
                                )
                                .is_some()
                    } else {
                        false
                    }
                })
            } else {
                false
            };

        let mut has_omitted_expr = false;
        for elem in lit.elems.iter() {
            if let ast::ExprKind::SpreadElement(e) = elem.kind {
                let spread_ty = self.check_expression::<FORCE_TUPLE>(e.expr, check_mode);
                if self.is_array_like_ty(spread_ty) {
                    element_types.push(spread_ty);
                    element_flags.push(ElementFlags::VARIADIC);
                } else {
                    // TODO: in_destructuring_pattern;
                    let t = self.check_iterated_ty_or_element_ty(
                        IterationUse::SPREAD,
                        spread_ty,
                        self.undefined_ty,
                        Some(e.expr.id()),
                    );
                    element_types.push(t);
                    element_flags.push(ElementFlags::REST);
                }
            } else if let ast::ExprKind::Omit(_) = elem.kind {
                has_omitted_expr = true;
                element_types.push(self.undefined_or_missing_ty);
                element_flags.push(ElementFlags::OPTIONAL);
            } else {
                let ty = self.check_expression_for_mutable_location::<false>(elem, check_mode);
                element_types.push(self.add_optionality::<true>(ty, has_omitted_expr));
                let flags = if has_omitted_expr {
                    ElementFlags::OPTIONAL
                } else {
                    ElementFlags::REQUIRED
                };
                element_flags.push(flags);
                if in_tuple_context
                    && check_mode.is_some_and(|check_mode| {
                        check_mode.contains(CheckMode::INFERENTIAL)
                            && !check_mode.contains(CheckMode::SKIP_CONTEXT_SENSITIVE)
                    })
                    && self.is_context_sensitive(elem.id())
                {
                    let _inferencee = self.get_inference_context(lit.id).unwrap();
                    // TODO: add_intra_expression_inference_site
                }
            }
        }

        self.pop_type_context();

        if FORCE_TUPLE || is_const_context || in_tuple_context {
            let element_types = self.alloc(element_types);
            let element_flags = self.alloc(element_flags);
            let readonly = is_const_context
                && !contextual_ty
                    .is_some_and(|t| self.some_type(t, |this, t| this.is_mutable_array_like_ty(t)));
            let tuple_ty = self.create_tuple_ty(element_types, Some(element_flags), readonly, None);
            self.create_array_literal_ty(tuple_ty)
        } else {
            let ty = if element_types.is_empty() {
                if self.config.compiler_options().strict_null_checks() {
                    self.implicit_never_ty
                } else {
                    self.undefined_widening_ty
                }
            } else {
                let tys = self.alloc(element_types);
                let tys = self
                    .same_map_tys(Some(tys), |this, t, i| {
                        if element_flags[i].contains(ElementFlags::VARIADIC) {
                            this.get_indexed_access_type_or_undefined(
                                t,
                                this.number_ty,
                                None,
                                None,
                                None,
                                None,
                            )
                            .unwrap_or(this.any_ty)
                        } else {
                            t
                        }
                    })
                    .unwrap();
                self.get_union_ty::<false>(tys, ty::UnionReduction::Subtype, None, None, None, None)
            };
            let array_ty = self.create_array_ty_worker::<false>(ty);
            self.create_array_literal_ty(array_ty)
        }
    }

    fn create_array_literal_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if !ty.get_object_flags().contains(ObjectFlags::REFERENCE) {
            ty
        } else if let Some(literal_ty) = self.get_ty_links(ty.id).get_literal_ty() {
            literal_ty
        } else {
            let object_flags = ty.get_object_flags()
                | (ObjectFlags::ARRAY_LITERAL.union(ObjectFlags::CONTAINS_OBJECT_OR_ARRAY_LITERAL));
            // clone_type_reference
            let (target, resolved_ty_args) = if let Some(tuple) = ty.kind.as_object_tuple() {
                (ty, Some(tuple.resolved_ty_args))
            } else {
                let r = ty.kind.expect_object_reference();
                (r.target, self.get_ty_links(ty.id).get_resolved_ty_args())
            };
            let literal_ty =
                self.create_type_reference(target, resolved_ty_args, object_flags, None);
            self.get_mut_ty_links(ty.id).set_literal_ty(literal_ty);
            literal_ty
        }
    }

    fn is_used_in_fn_or_instance_prop(
        &self,
        used_id: ast::NodeID,
        used_span: bolt_ts_span::Span,
        decl: ast::NodeID,
        decl_container: ast::NodeID,
    ) -> bool {
        assert_eq!(used_id.module(), decl.module());
        let nq = self.node_query(used_id.module());

        nq.find_ancestor(used_id, |current_id| {
            let current = self.p.node(current_id);
            if current_id == decl_container {
                return Some(false);
            } else if current.is_fn_like() {
                return Some(nq.get_immediately_invoked_fn_expr(current_id).is_none());
            } else if current.is_class_static_block_decl() {
                return Some(self.p.node(decl).span().lo() < used_span.lo());
            }

            let parent_node = self.p.node(self.parent(current_id)?);
            let prop_decl = parent_node.as_class_prop_elem()?;

            let init_of_prop = prop_decl
                .init
                .map(|init| init.id() == current_id)
                .unwrap_or_default();
            if init_of_prop {
                if parent_node.is_static() {
                    let n = self.p.node(decl);
                    if n.is_class_method_elem() {
                        return Some(true);
                    } else if let Some(prop_decl) = n.as_class_prop_elem()
                        && let Some(usage_class) = self
                            .node_query(used_id.module())
                            .get_containing_class(used_id)
                        && let Some(decl_class) =
                            self.node_query(decl.module()).get_containing_class(decl)
                        && usage_class == decl_class
                    {
                        let prop_name = prop_decl.name;
                        if let ast::PropNameKind::Ident(_) = prop_name.kind {
                            // TODO: is_private_name
                            // let ty = {
                            //     let s = self.get_symbol_of_decl(decl);
                            //     self.get_type_of_symbol(s)
                            // };
                            // let p = self.p.node(self.parent(decl).unwrap());
                            // let elems = match p {
                            //     ast::Node::ClassDecl(c) => c.elems,
                            //     ast::Node::ClassExpr(c) => c.elems,
                            //     _ => unreachable!(),
                            // };
                            // let static_blocks = elems.list.iter().filter_map(|n| {
                            //     if let ast::ClassElemKind::StaticBlockDecl(block) = n.kind {
                            //         Some(block)
                            //     } else {
                            //         None
                            //     }
                            // });
                            // let mut is_prop_initialized_in_static_block = false;
                            // let p_span = p.span();
                            // let current_span = current.span();
                            // for static_block in static_blocks {
                            //     if static_block.span.lo() > p_span.lo()
                            //         && static_block.span.lo() <= current_span.lo()
                            //     {
                            //         // TODO:
                            //     }
                            // }

                            // if is_prop_initialized_in_static_block {
                            //     return Some(true);
                            // }
                        }
                    }
                } else {
                    let n = self.p.node(decl);
                    let is_decl_instance_prop = n.is_class_prop_elem() && !n.is_static();
                    if !is_decl_instance_prop {
                        return Some(true);
                    } else if let Some(usage_class) = self
                        .node_query(used_id.module())
                        .get_containing_class(used_id)
                        && let Some(decl_class) =
                            self.node_query(decl.module()).get_containing_class(decl)
                        && usage_class != decl_class
                    {
                        return Some(true);
                    }
                }
            }
            None
        })
        .is_some()
    }

    fn is_block_scoped_name_declared_before_use(
        &self,
        decl: ast::NodeID,
        used_id: ast::NodeID,
        used_span: bolt_ts_span::Span,
    ) -> bool {
        use ast::Node::*;
        if decl.module() != used_id.module() {
            return true;
        }
        let nq = self.node_query(decl.module());
        if nq.is_in_type_query(used_id) || nq.is_in_ambient_or_type_node(used_id) {
            return true;
        }

        let decl_node = self.p.node(decl);
        let decl_span = decl_node.span();
        let decl_pos = decl_span.lo();
        let decl_container = nq.get_enclosing_blockscope_container(decl);

        if decl_pos < used_span.lo()
            && !(decl_node
                .as_class_prop_elem()
                .is_some_and(|d| d.init().is_none() && d.excl.is_none())
                && self
                    .p
                    .node(self.parent(used_id).unwrap())
                    .is_this_property())
        {
            return match decl_node {
                VarDecl(decl) => !self
                    .node_query(decl.id.module())
                    .is_immediately_used_in_init_or_block_scoped_var(decl, used_id, decl_container),
                ObjectBindingElem(_) => {
                    match nq.find_ancestor(used_id, |id| {
                        self.p.node(id).is_object_binding_elem().then_some(true)
                    }) {
                        Some(error_binding_element) => {
                            decl_node.span().lo() < self.p.node(error_binding_element).span().lo()
                                || {
                                    nq.find_ancestor(error_binding_element, |n| {
                                        matches!(
                                            self.p.node(n),
                                            ObjectBindingElem(_) | ArrayBinding(_)
                                        )
                                        .then_some(true)
                                    }) != nq.find_ancestor(decl, |n| {
                                        matches!(
                                            self.p.node(n),
                                            ObjectBindingElem(_) | ArrayBinding(_)
                                        )
                                        .then_some(true)
                                    })
                                }
                        }
                        None => {
                            let decl = nq
                                .find_ancestor(decl, |n| {
                                    self.p.node(n).is_var_decl().then_some(true)
                                })
                                .unwrap();
                            self.is_block_scoped_name_declared_before_use(decl, used_id, used_span)
                        }
                    }
                }
                ArrayBinding(_) => {
                    match nq.find_ancestor(used_id, |id| {
                        self.p.node(id).is_array_binding().then_some(true)
                    }) {
                        Some(error_binding_element) => {
                            decl_node.span().lo() < self.p.node(error_binding_element).span().lo()
                                || {
                                    nq.find_ancestor(error_binding_element, |n| {
                                        matches!(
                                            self.p.node(n),
                                            ObjectBindingElem(_) | ArrayBinding(_)
                                        )
                                        .then_some(true)
                                    }) != nq.find_ancestor(decl, |n| {
                                        matches!(
                                            self.p.node(n),
                                            ObjectBindingElem(_) | ArrayBinding(_)
                                        )
                                        .then_some(true)
                                    })
                                }
                        }
                        None => {
                            let decl = nq
                                .find_ancestor(decl, |n| {
                                    self.p.node(n).is_var_decl().then_some(true)
                                })
                                .unwrap();
                            self.is_block_scoped_name_declared_before_use(decl, used_id, used_span)
                        }
                    }
                }
                // TODO: class_like
                ClassPropElem(n) => !self
                    .is_property_immediately_referenced_within_declaration::<false>(n.id, used_id),
                _ => true,
            };
        }

        if self.is_used_in_fn_or_instance_prop(used_id, used_span, decl, decl_container) {
            return true;
        }

        false
    }

    fn is_property_immediately_referenced_within_declaration<
        const STOP_AT_ANY_PROPERTY_DECLARATION: bool,
    >(
        &self,
        declaration: ast::NodeID,
        usage: ast::NodeID,
    ) -> bool {
        debug_assert!(usage.module() == declaration.module());
        let d = self.p.node(declaration);
        let u = self.p.node(usage);
        if u.span().hi() > d.span().hi() {
            return false;
        }
        self.node_query(usage.module())
            .find_ancestor(usage, |n| {
                if n == declaration {
                    return Some(false);
                }
                match self.p.node(n) {
                    ast::Node::ArrowFnExpr(_) => Some(true),
                    ast::Node::ClassPropElem(_) => {
                        if STOP_AT_ANY_PROPERTY_DECLARATION
                            && match d {
                                ast::Node::ClassPropElem(_)
                                    if self.parent(declaration) == self.parent(n) =>
                                {
                                    true
                                }
                                ast::Node::ParamDecl(n)
                                    if self
                                        .p
                                        .node(self.parent(declaration).unwrap())
                                        .is_class_ctor()
                                        && n.modifiers.is_some_and(|ms| {
                                            ms.flags.contains(
                                                ast::ModifierFlags::PARAMETER_PROPERTY_MODIFIER,
                                            )
                                        }) =>
                                {
                                    true
                                }
                                _ => unreachable!(),
                            }
                        {
                            Some(false)
                        } else {
                            Some(true)
                        }
                    }
                    ast::Node::BlockStmt(_) => {
                        let parent = self.parent(n).unwrap();
                        if matches!(
                            self.p.node(parent),
                            ast::Node::GetterDecl(_)
                                | ast::Node::ClassMethodElem(_)
                                | ast::Node::ObjectMethodMember(_)
                                | ast::Node::SetterDecl(_)
                        ) {
                            Some(true)
                        } else {
                            None
                        }
                    }
                    _ => None,
                }
            })
            .is_none()
    }

    fn check_resolved_block_scoped_var(&mut self, ident: &'cx ast::Ident, id: SymbolID) {
        debug_assert!(
            self.symbol(id).flags.intersects(
                SymbolFlags::BLOCK_SCOPED_VARIABLE
                    .union(SymbolFlags::CLASS)
                    .union(SymbolFlags::ENUM)
            )
        );
        let s = self.binder.symbol(id);
        let Some(&decl) = s.decls.as_ref().and_then(|decls| {
            decls.iter().find(|&&decl| {
                self.node_query(decl.module())
                    .is_block_or_catch_scoped(decl)
                    || {
                        let n = self.p.node(decl);
                        n.is_class_like() || n.is_enum_decl()
                    }
            })
        }) else {
            unreachable!()
        };

        if !self
            .p
            .node_flags(decl)
            .contains(bolt_ts_ast::NodeFlags::AMBIENT)
            && !self.is_block_scoped_name_declared_before_use(decl, ident.id, ident.span)
        {
            let (decl_span, kind) = match self.p.node(decl) {
                ast::Node::VarDecl(decl) => (decl.span, errors::DeclKind::BlockScopedVariable),
                ast::Node::ClassDecl(class) => (class.name.unwrap().span, errors::DeclKind::Class),
                ast::Node::EnumDecl(decl) => {
                    if s.flags.contains(SymbolFlags::REGULAR_ENUM) {
                        (decl.span, errors::DeclKind::Enum)
                    } else {
                        debug_assert!(s.flags.contains(SymbolFlags::CONST_ENUM));
                        if self.options().isolated_modules() {
                            (decl.span, errors::DeclKind::Enum)
                        } else {
                            return;
                        }
                    }
                }
                ast::Node::ArrayBinding(n) => (n.span, errors::DeclKind::BlockScopedVariable),
                ast::Node::ObjectBindingElem(n) => (n.span, errors::DeclKind::BlockScopedVariable),
                n => unreachable!("node: {n:#?}"),
            };
            let name = self.atoms.get(ident.name).to_string();
            let error = errors::CannotUsedBeforeItsDeclaration {
                span: ident.span,
                kind,
                name: name.to_string(),
                related: [errors::DefinedHere {
                    span: decl_span,
                    kind,
                    name,
                }],
            };
            self.push_error(Box::new(error));
        }
    }

    fn get_narrowed_ty_of_symbol(
        &mut self,
        symbol: SymbolID,
        location: &'cx ast::Ident,
    ) -> &'cx ty::Ty<'cx> {
        let ty = self.get_type_of_symbol(symbol);
        if let Some(declaration) = self.symbol(symbol).value_decl {
            let use_declaration = match self.p.node(declaration) {
                ast::Node::ObjectBindingElem(n) if n.init.is_none() && n.dotdotdot.is_none() => {
                    let parent = self.parent(declaration).unwrap();
                    self.p.node(parent).expect_object_pat().elems.len() >= 2
                }
                ast::Node::ArrayBinding(n) if n.init.is_none() && n.dotdotdot.is_none() => {
                    let parent = self.parent(declaration).unwrap();
                    self.p.node(parent).expect_array_pat().elems.len() >= 2
                }
                _ => false,
            };
            if use_declaration {
                let root_declaration = self
                    .node_query(declaration.module())
                    .get_root_decl(declaration);
                let root_node = self.p.node(root_declaration);
                if ((root_node.is_var_decl()
                    && self
                        .node_query(root_declaration.module())
                        .get_combined_node_flags(root_declaration)
                        .intersects(ast::NodeFlags::CONSTANT))
                    || root_node.is_param_decl())
                    && let flags = self.get_node_links(declaration).flags()
                    && !flags.contains(NodeCheckFlags::IN_CHECK_IDENTIFIER)
                {
                    self.get_mut_node_links(declaration)
                        .override_flags(flags | NodeCheckFlags::IN_CHECK_IDENTIFIER);
                    let parent = self.parent(declaration).unwrap();
                    let parent_ty =
                        self.get_ty_for_binding_element_parent(parent, CheckMode::empty());
                    let parent_ty_constraint = parent_ty.map(|ty| {
                        self.map_ty(
                            ty,
                            |this, ty| Some(this.get_base_constraint_or_ty(ty)),
                            false,
                        )
                        .unwrap()
                    });
                    self.get_mut_node_links(declaration).override_flags(flags);
                    if let Some(parent_ty_constraint) = parent_ty_constraint
                        && parent_ty_constraint.flags.contains(TypeFlags::UNION)
                        && !root_node
                            .as_param_decl()
                            .is_some_and(|n| self.is_some_symbol_assigned(&n.name.kind))
                    {
                        let flow_node = self.get_flow_node_of_node(location.id);
                        let narrow_ty = self.get_flow_ty_of_reference(
                            parent,
                            parent_ty_constraint,
                            Some(parent_ty_constraint),
                            None,
                            flow_node,
                        );
                        if narrow_ty.flags.contains(TypeFlags::NEVER) {
                            return self.never_ty;
                        }
                        return match self.p.node(declaration) {
                            ast::Node::ObjectBindingElem(n) => self
                                .get_object_binding_element_ty_from_parent_ty(
                                    n,
                                    self.p.node(parent).expect_object_pat(),
                                    narrow_ty,
                                ),
                            ast::Node::ArrayBinding(n) => self
                                .get_array_binding_element_ty_from_parent_ty::<true>(
                                    n,
                                    self.p.node(parent).expect_array_pat(),
                                    narrow_ty,
                                ),
                            _ => unreachable!(),
                        };
                    }
                }
            }
        }
        ty
    }

    fn is_past_last_assignment(
        &mut self,
        symbol: SymbolID,
        location: Option<&'cx ast::Ident>,
    ) -> bool {
        let s = self.symbol(symbol);
        let Some(value_declaration) = s.value_decl else {
            return false;
        };
        let Some(parent) =
            self.node_query(value_declaration.module())
                .find_ancestor(value_declaration, |n| {
                    let n = self.p.node(n);
                    if n.is_fn_like() || n.is_program() {
                        Some(true)
                    } else {
                        None
                    }
                })
        else {
            return false;
        };
        let links = self.get_node_links(parent);
        if !links.flags().contains(NodeCheckFlags::ASSIGNMENTS_MARKED) {
            self.get_mut_node_links(parent)
                .config_flags(|flags| flags | NodeCheckFlags::ASSIGNMENTS_MARKED);
            // has_parent_with_assignments_marked
            if let Some(parent_parent) = self.parent(parent)
                && self
                    .node_query(parent_parent.module())
                    .find_ancestor(parent_parent, |n| {
                        let node = self.p.node(n);
                        if (node.is_fn_like() || node.is_program())
                            && self
                                .node_links
                                .get(&n)
                                .and_then(|links| links.get_flags())
                                .is_some_and(|flags| {
                                    flags.contains(NodeCheckFlags::ASSIGNMENTS_MARKED)
                                })
                        {
                            Some(true)
                        } else {
                            None
                        }
                    })
                    .is_none()
            {
                self.mark_node_assignments(parent);
            }
        }

        let s = self.symbol(symbol);
        s.last_assignment_position
            .is_none_or(|last| location.is_some_and(|loc| last.abs() < loc.span.lo() as isize))
    }

    fn mark_node_assignments(&mut self, node: ast::NodeID) {
        struct Visitor<'a, 'cx> {
            c: &'a mut TyChecker<'cx>,
        }
        impl<'a, 'cx> bolt_ts_ast_visitor::Visitor<'cx> for Visitor<'a, 'cx> {
            type Result = ();

            noop_visit_type_node!();

            fn visit_enum_decl(&mut self, _: &'cx bolt_ts_ast::EnumDecl<'cx>) {}

            fn visit_ident(&mut self, node: &'cx bolt_ts_ast::Ident) -> Self::Result {
                let assignment_target = self
                    .c
                    .node_query(node.id.module())
                    .get_assignment_target_kind(node.id);
                if assignment_target != AssignmentKind::None {
                    let symbol = self.c.final_res(node.id);
                    let s = self.c.symbol(symbol);
                    let has_definite_assignment = assignment_target == AssignmentKind::Definite
                        || s.last_assignment_position.is_some_and(|p| p < 0);
                    if self.c.is_parameter_or_mutable_local_variable(s) {
                        if s.last_assignment_position
                            .is_none_or(|p| p.abs() != isize::MAX)
                        {
                            let referencing_function = self
                                .c
                                .node_query(node.id.module())
                                .find_ancestor(node.id, |n| {
                                    let n = self.c.p.node(n);
                                    if n.is_fn_like() || n.is_program() {
                                        Some(true)
                                    } else {
                                        None
                                    }
                                });
                            let declaring_function = s.value_decl.and_then(|id| {
                                self.c.node_query(id.module()).find_ancestor(id, |n| {
                                    let n = self.c.p.node(n);
                                    if n.is_fn_like() || n.is_program() {
                                        Some(true)
                                    } else {
                                        None
                                    }
                                })
                            });
                            let pos = if referencing_function == declaring_function {
                                // extend_assignment_positions
                                let mut pos = node.span.lo();
                                let mut node = Some(node.id);
                                let value_declaration = s.value_decl.unwrap();
                                let value_declaration_pos =
                                    self.c.p.node(value_declaration).span().lo();
                                while let Some(id) = node
                                    && let n = self.c.p.node(id)
                                    && n.span().lo() > value_declaration_pos
                                {
                                    match n {
                                        ast::Node::VarStmt(_) | ast::Node::ExprStmt(_)
                                        | ast::Node::IfStmt(_) | ast::Node::WhileStmt(_)
                                        | ast::Node::ForStmt(_) | ast::Node::ForInStmt(_)
                                        | ast::Node::ForOfStmt(_) | ast::Node::DoWhileStmt(_)
                                        | ast::Node::SwitchStmt(_) | ast::Node::TryStmt(_)
                                        | ast::Node::ClassDecl(_) // TODO: with stmt
                                        => {
                                            pos = n.span().hi();
                                        },
                                        _ => {}
                                    }
                                    node = self.c.parent(id);
                                }
                                pos as isize
                            } else {
                                isize::MAX
                            };
                            self.c.symbol_mut(symbol).last_assignment_position = Some(pos);
                        }
                        if has_definite_assignment
                            && let s = self.c.symbol_mut(symbol)
                            && let Some(last_assignment_position) = s.last_assignment_position
                            && last_assignment_position > 0
                        {
                            s.last_assignment_position = Some(-last_assignment_position);
                        }
                    }
                }
            }

            fn visit_export_named_spec(
                &mut self,
                node: &'cx bolt_ts_ast::ExportNamedSpec<'cx>,
            ) -> Self::Result {
                let p = self.c.parent(node.id).unwrap();
                let p = self.c.parent(p).unwrap();
                let export_declaration = self.c.p.node(p).expect_export_decl();
                let name = node.prop_name;
                // TODO: is_typeonly
                if export_declaration.module_spec().is_none()
                    && let ast::ModuleExportNameKind::Ident(name) = name.kind
                {
                    let symbol = self.c.resolve_ident::<true, true>(name, SymbolFlags::VALUE);
                    if symbol != Symbol::ERR
                        && let s = self.c.symbol(symbol)
                        && self.c.is_parameter_or_mutable_local_variable(s)
                    {
                        let sign = if s.last_assignment_position.is_some_and(|p| p < 0) {
                            -1
                        } else {
                            1
                        };
                        let s = self.c.symbol_mut(symbol);
                        s.last_assignment_position = Some(sign * isize::MAX);
                    }
                }
            }

            fn visit_export_shorthand_spec(
                &mut self,
                node: &'cx bolt_ts_ast::ExportShorthandSpec<'cx>,
            ) -> Self::Result {
                let p = self.c.parent(node.id).unwrap();
                let p = self.c.parent(p).unwrap();
                let export_declaration = self.c.p.node(p).expect_export_decl();
                let name = node.name;
                // TODO: is_typeonly
                if export_declaration.module_spec().is_none() {
                    let symbol = self.c.resolve_ident::<true, true>(name, SymbolFlags::VALUE);
                    if symbol != Symbol::ERR
                        && let s = self.c.symbol(symbol)
                        && self.c.is_parameter_or_mutable_local_variable(s)
                    {
                        let sign = if s.last_assignment_position.is_some_and(|p| p < 0) {
                            -1
                        } else {
                            1
                        };
                        let s = self.c.symbol_mut(symbol);
                        s.last_assignment_position = Some(sign * isize::MAX);
                    }
                }
            }
        }

        let node = self.p.node(node);
        let mut v = Visitor { c: self };
        bolt_ts_ast_visitor::visit_node(&mut v, &node);
    }

    fn is_symbol_assigned_definitely(&mut self, symbol: SymbolID) -> bool {
        let s = self.symbol(symbol);
        match s.last_assignment_position {
            Some(pos) => pos < 0,
            None => {
                self.is_symbol_assigned(symbol) && {
                    let s = self.symbol(symbol);
                    s.last_assignment_position.is_some_and(|pos| pos < 0)
                }
            }
        }
    }

    fn is_symbol_assigned(&mut self, symbol: SymbolID) -> bool {
        !self.is_past_last_assignment(symbol, None)
    }

    fn is_some_symbol_assigned(&mut self, name: &'cx ast::BindingKind<'cx>) -> bool {
        debug_assert!(matches!(
            self.p.node(self.parent(name.id()).unwrap()),
            ast::Node::VarDecl(_) | ast::Node::ParamDecl(_)
        ));
        self.is_some_symbol_assigned_worker(name)
    }

    fn is_some_symbol_assigned_worker(&mut self, name: &'cx ast::BindingKind<'cx>) -> bool {
        let is_ident_assigned = |this: &mut Self, ident: &'cx ast::Ident| {
            let p = this.parent(ident.id).unwrap();
            let s = this.get_symbol_of_declaration(p);
            this.is_symbol_assigned(s)
        };
        match name {
            ast::BindingKind::Ident(ident) => is_ident_assigned(self, ident),
            ast::BindingKind::ObjectPat(n) => n.elems.iter().any(|element| match element.name {
                ast::ObjectBindingName::Shorthand(ident) => is_ident_assigned(self, ident),
                ast::ObjectBindingName::Prop { name, .. } => {
                    self.is_some_symbol_assigned_worker(&name.kind)
                }
            }),
            ast::BindingKind::ArrayPat(n) => n.elems.iter().any(|element| match element.kind {
                ast::ArrayBindingElemKind::Binding(binding) => {
                    self.is_some_symbol_assigned_worker(&binding.name.kind)
                }
                ast::ArrayBindingElemKind::Omit(_) => false,
            }),
        }
    }

    fn get_resolved_symbol(&mut self, ident: &'cx ast::Ident) -> SymbolID {
        if let Some(symbol) = self.get_node_links(ident.id).get_resolved_symbol() {
            return symbol;
        }
        let id = self.resolve_symbol_by_ident(ident);
        let s = self.symbol(id);
        let id = if s.flags.contains(SymbolFlags::ALIAS) {
            let target_flags = self.get_symbol_flags::<false>(id);
            const MEANING: SymbolFlags = SymbolFlags::VALUE.union(SymbolFlags::EXPORT_VALUE);
            if target_flags.intersects(MEANING) {
                id
            } else {
                let error = errors::CannotFindName {
                    span: ident.span,
                    name: self.atoms.get(ident.name).to_string(),
                };
                self.push_error(Box::new(error));
                Symbol::ERR
            }
        } else {
            id
        };
        self.get_mut_node_links(ident.id).set_resolved_symbol(id);
        id
    }

    fn check_ident(
        &mut self,
        ident: &'cx ast::Ident,
        check_mode: Option<CheckMode>,
    ) -> &'cx ty::Ty<'cx> {
        match ident.name {
            keyword::KW_UNDEFINED => return self.undefined_widening_ty,
            keyword::KW_NULL => return self.null_ty,
            _ => (),
        }

        let symbol = self.get_resolved_symbol(ident);

        if symbol == Symbol::ERR {
            return self.error_ty;
        }

        if symbol == self.arguments_symbol {
            return if self
                .node_query(ident.id.module())
                .is_in_prop_initializer_or_class_static_block(ident.id, true)
            {
                self.error_ty
            } else {
                self.get_type_of_symbol(symbol)
            };
        }

        let local_or_export_symbol = self.get_export_symbol_of_value_symbol_if_exported(symbol);
        // TODO: move into name resolution.
        // TODO: dont duplicate check more than once.
        let local_or_export_s = self.symbol(local_or_export_symbol);
        let mut decl = local_or_export_s.value_decl;
        if local_or_export_s.flags.intersects(
            SymbolFlags::BLOCK_SCOPED_VARIABLE
                .union(SymbolFlags::CLASS)
                .union(SymbolFlags::ENUM),
        ) {
            self.check_resolved_block_scoped_var(ident, local_or_export_symbol);
        }

        if let Some(decl) = decl
            && matches!(
                self.p.node(decl),
                ast::Node::ArrayBinding(_) | ast::Node::ObjectBindingElem(_)
            )
            && let Some(p) = self.parent(decl)
            && self.contextual_binding_patterns.contains(&p)
            && self
                .node_query(ident.id.module())
                .find_ancestor(ident.id, |now| if now == p { Some(true) } else { None })
                .is_some()
        {
            debug_assert!(matches!(
                self.p.node(p),
                ast::Node::ArrayPat(_) | ast::Node::ObjectPat(_)
            ));
            return self.non_inferrable_any_ty;
        }

        let ty = self.get_narrowed_ty_of_symbol(local_or_export_symbol, ident);
        let assignment_kind = self
            .node_query(ident.id.module())
            .get_assignment_target_kind(ident.id);

        if assignment_kind != AssignmentKind::None && local_or_export_symbol != Symbol::ERR {
            let flags = self.binder.symbol(local_or_export_symbol).flags;
            if !flags.intersects(SymbolFlags::VARIABLE) {
                let kind = if flags.intersects(SymbolFlags::ENUM) {
                    "an enum"
                } else if flags.contains(SymbolFlags::CLASS) {
                    "a class"
                } else if flags.intersects(SymbolFlags::MODULE) {
                    "a namespace"
                } else if flags.contains(SymbolFlags::FUNCTION) {
                    "a function"
                } else if flags.contains(SymbolFlags::ALIAS) {
                    "an import"
                } else {
                    unreachable!()
                };
                let error = errors::CannotAssignToNameBecauseItIsATy {
                    span: ident.span,
                    name: self.atoms.get(ident.name).to_string(),
                    kind: kind.to_string(),
                };
                self.push_error(Box::new(error));
                return self.error_ty;
            } else if self.is_readonly_symbol(symbol) {
                if flags.intersects(SymbolFlags::VARIABLE) {
                    let error = errors::CannotAssignToXBecauseItIsAConstant {
                        span: ident.span,
                        name: self.atoms.get(ident.name).to_string(),
                    };
                    self.push_error(Box::new(error));
                } else {
                    let error = errors::CannotAssignToXBecauseItIsAReadOnlyProperty {
                        span: ident.span,
                        prop: self.atoms.get(ident.name).to_string(),
                    };
                    self.push_error(Box::new(error));
                }
                return self.error_ty;
            }
        }

        let s = self.symbol(local_or_export_symbol);
        let is_alias = s.flags.contains(SymbolFlags::ALIAS);

        if s.flags.intersects(SymbolFlags::VARIABLE) {
            if assignment_kind == AssignmentKind::Definite {
                return if self
                    .node_query(ident.id.module())
                    .is_in_compound_like_assignment(ident.id)
                {
                    self.get_base_ty_of_literal_ty(ty)
                } else {
                    ty
                };
            }
        } else if is_alias {
            decl = s.get_decl_of_alias_symbol(&self.p)
        } else {
            return ty;
        }

        let Some(decl) = decl else {
            return ty;
        };

        let ty = self.get_narrowable_ty_for_reference(ty, ident.id, check_mode);

        let immediate_decl = decl;

        let decl_container = self
            .node_query(decl.module())
            .get_control_flow_container(decl);
        let mut flow_container = self
            .node_query(ident.id.module())
            .get_control_flow_container(ident.id);
        let is_outer_variable = flow_container != decl_container;

        let is_param = self
            .p
            .node(self.node_query(decl.module()).get_root_decl(decl))
            .is_param_decl();
        // let is_outer_variable = flow_container != decl_container;
        let type_is_auto = ty == self.auto_ty || ty == self.auto_array_ty();
        let is_automatic_ty_is_non_null = type_is_auto
            && self
                .p
                .node(self.parent(ident.id).unwrap())
                .is_non_null_expr();

        loop {
            if flow_container != decl_container
                && (matches!(
                    self.p.node(flow_container),
                    ast::Node::FnExpr(_) | ast::Node::ArrowFnExpr(_)
                ) || self
                    .node_query(flow_container.module())
                    .is_object_lit_or_class_expr_method_or_accessor(flow_container))
                && let s = self.symbol(local_or_export_symbol)
                && ((self.is_constant_variable(s) && ty != self.auto_array_ty())
                    || (self.is_parameter_or_mutable_local_variable(s)
                        && self.is_past_last_assignment(local_or_export_symbol, Some(ident))))
            {
                flow_container = self
                    .node_query(flow_container.module())
                    .get_control_flow_container(flow_container);
            } else {
                break;
            }
        }
        let is_never_initialized = if let Some(v) = self.p.node(immediate_decl).as_var_decl() {
            let parent = self.parent(immediate_decl).unwrap();
            let parent = self.p.node(parent);
            !parent.is_for_in_stmt()
                && !parent.is_for_of_stmt()
                && v.init.is_none()
                && v.excl.is_none()
                && self
                    .node_query(v.id.module())
                    .is_mutable_local_variable_declaration(v)
                && !self.is_symbol_assigned_definitely(symbol)
        } else {
            false
        };
        let is_spread_destructuring_assignment_target = |this: &Self| {
            let Some(parent) = this.parent(ident.id) else {
                return false;
            };
            if !this.p.node(parent).is_spread_assignment() {
                return false;
            }
            this.node_query(ident.id.module())
                .is_assignment_target(ident.id)
        };
        let assume_initialized = is_param
            || is_alias
            || (is_outer_variable && !is_never_initialized)
            || is_spread_destructuring_assignment_target(self)
            || self
                .node_query(ident.id.module())
                .is_same_scoped_binding_element(ident, decl)
            || (ty != self.auto_ty
                && ty != self.auto_array_ty()
                && (!self.config.compiler_options().strict_null_checks()
                    || ty
                        .flags
                        .intersects(TypeFlags::ANY_OR_UNKNOWN.union(TypeFlags::VOID))
                    || self
                        .node_query(ident.id.module())
                        .is_in_type_query(ident.id)
                    || self
                        .node_query(ident.id.module())
                        .is_in_ambient_or_type_node(ident.id)
                    || self
                        .p
                        .node(self.parent(ident.id).unwrap())
                        .is_export_named_spec()))
            || self
                .parent(ident.id)
                .is_some_and(|p| self.p.node(p).is_non_null_expr())
            || self
                .p
                .node(decl)
                .as_var_decl()
                .is_some_and(|n| n.excl.is_some())
            || self.p.node_flags(decl).contains(ast::NodeFlags::AMBIENT);
        let init_ty = if is_automatic_ty_is_non_null {
            self.undefined_ty
        } else if assume_initialized {
            if is_param {
                // remove_optionality_from_declared_type
                if self.config.compiler_options().strict_null_checks()
                    && let declaration_node = self.p.node(decl)
                    && let ast::Node::ParamDecl(n) = declaration_node
                    && n.init.is_some()
                    && self.has_type_facts(ty, TypeFacts::IS_UNDEFINED)
                    && !self.parameter_initializer_contains_undefined(n)
                {
                    self.get_ty_with_facts(ty, TypeFacts::NE_UNDEFINED)
                } else {
                    ty
                }
            } else {
                ty
            }
        } else if type_is_auto {
            self.undefined_ty
        } else {
            self.get_optional_ty::<false>(ty)
        };

        let flow_ty =
            self.get_flow_ty_of_reference(ident.id, ty, Some(init_ty), Some(flow_container), None);
        let flow_ty = if is_automatic_ty_is_non_null {
            self.get_non_nullable_ty(flow_ty)
        } else {
            flow_ty
        };

        if (ty == self.auto_ty || ty == self.auto_array_ty())
            && !self.is_evolving_array_op_target(ident.id)
        {
            if flow_ty == self.auto_ty || flow_ty == self.auto_array_ty() {
                if self.config.compiler_options().no_implicit_any() {
                    let name = self
                        .node_query(decl.module())
                        .get_name_of_declaration(decl)
                        .unwrap();
                    let error = errors::VariableXImplicitlyHasTypeYInSomeLocationsWhereItsTypeCannotBeDetermined {
                        span: name.span(),
                        variable: self.symbol(symbol).name.to_string(&self.atoms),
                        ty: self.print_ty(flow_ty, None).to_string(),
                    };
                    self.push_error(Box::new(error));
                    let error = errors::VariableXImplicitlyHasAnYType {
                        span: ident.span,
                        variable: self.symbol(symbol).name.to_string(&self.atoms),
                        ty: self.print_ty(flow_ty, None).to_string(),
                    };
                    self.push_error(Box::new(error));
                }
                return self.convert_auto_to_any(flow_ty);
            }
        } else if !assume_initialized
            && !ty.contains_undefined_ty()
            && flow_ty.contains_undefined_ty()
        {
            let error = errors::VariableXIsUsedBeforeBeingAssigned {
                span: ident.span,
                name: self.atoms.get(ident.name).to_string(),
            };
            self.push_error(Box::new(error));
            return ty;
        }
        if assignment_kind != AssignmentKind::None {
            self.get_base_ty_of_literal_ty(flow_ty)
        } else {
            flow_ty
        }
    }

    fn parameter_initializer_contains_undefined(&mut self, decl: &'cx ast::ParamDecl<'cx>) -> bool {
        if let Some(cache) = self
            .get_node_links(decl.id)
            .get_parameter_initializer_contains_undefined()
        {
            return cache;
        }
        if !self.push_ty_resolution(ResolutionKey::ParameterInitializerContainsUndefined(
            decl.id,
        )) {
            self.report_circularity_error(self.final_res(decl.id));
            return true;
        }

        let ty = self.check_declaration_initializer(decl, CheckMode::empty(), None);
        let contains_undefined = self.has_type_facts(ty, TypeFacts::IS_UNDEFINED);

        if self.pop_ty_resolution().has_cycle() {
            self.report_circularity_error(self.final_res(decl.id));
            return true;
        }

        self.get_mut_node_links(decl.id)
            .set_parameter_initializer_contains_undefined(contains_undefined);
        contains_undefined
    }

    fn check_non_null_expr(&mut self, expr: &'cx ast::Expr<'cx>) -> &'cx ty::Ty<'cx> {
        let ty = self.check_expression::<false>(expr, None);
        self.check_non_null_type(ty, expr.id())
    }

    fn check_non_null_assertion(&mut self, n: &'cx ast::NonNullExpr<'cx>) -> &'cx ty::Ty<'cx> {
        let flags = self.p.node_flags(n.id);
        if flags.contains(ast::NodeFlags::OPTIONAL_CHAIN) {
            todo!("check non null chain")
        } else {
            let ty = self.check_expression::<false>(n.expr, None);
            self.get_non_nullable_ty(ty)
        }
    }

    fn check_non_null_type(&mut self, ty: &'cx ty::Ty<'cx>, node: ast::NodeID) -> &'cx ty::Ty<'cx> {
        self.check_non_null_ty_with_reporter(
            ty,
            node,
            Self::report_object_possibly_null_or_undefined_error,
        )
    }

    fn check_non_null_ty_with_reporter(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        node: ast::NodeID,
        report: impl FnOnce(&mut Self, ast::NodeID, TypeFacts),
    ) -> &'cx ty::Ty<'cx> {
        if self.config.compiler_options().strict_null_checks()
            && ty.flags.contains(TypeFlags::UNKNOWN)
        {
            let error = errors::ObjectIsOfTypeUnknown {
                span: self.p.node(node).span(),
            };
            self.push_error(Box::new(error));
            return self.error_ty;
        }
        let facts = self.get_type_facts(ty, TypeFacts::IS_UNDEFINED_OR_NULL);
        if facts.intersects(TypeFacts::IS_UNDEFINED_OR_NULL) {
            report(self, node, facts);
            let t = self.get_non_nullable_ty(ty);
            return if t
                .flags
                .intersects(TypeFlags::NULLABLE.union(TypeFlags::NEVER))
            {
                self.error_ty
            } else {
                t
            };
        }
        ty
    }

    fn check_non_null_non_void_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        node: ast::NodeID,
    ) -> &'cx ty::Ty<'cx> {
        let non_null_ty = self.check_non_null_type(ty, node);
        // TODO: report `The value cannot used here`
        non_null_ty
    }

    fn report_object_possibly_null_or_undefined_error(
        &mut self,
        node: ast::NodeID,
        facts: TypeFacts,
    ) {
        let n = self.p.node(node);
        if n.is_null_lit() {
            let error = errors::TheValueCannotBeUsedHere {
                span: n.span(),
                value: "null".to_string(),
            };
            self.push_error(Box::new(error));
            return;
        } else if n
            .as_ident()
            .is_some_and(|ident| ident.name == keyword::KW_UNDEFINED)
        {
            let error = errors::TheValueCannotBeUsedHere {
                span: n.span(),
                value: "undefined".to_string(),
            };
            self.push_error(Box::new(error));
            return;
        }

        let name = match n {
            ast::Node::Ident(ident) => self.atoms.get(ident.name).to_string(),
            ast::Node::SuperExpr(_) => "super".to_string(),
            ast::Node::ThisExpr(_) => "this".to_string(),
            ast::Node::PropAccessExpr(n) => pprint_prop_access_expr(n, &self.atoms),
            ast::Node::EleAccessExpr(n) => pprint_elem_access_expr(n, &self.atoms),
            _ => {
                return;
            }
        };
        let kind = if facts.contains(TypeFacts::IS_UNDEFINED.union(TypeFacts::IS_NULL)) {
            errors::UndefinedOrNull::Both
        } else if facts.intersects(TypeFacts::IS_NULL) {
            errors::UndefinedOrNull::Null
        } else {
            errors::UndefinedOrNull::Undefined
        };
        let error = errors::XIsPossiblyNullOrUndefined {
            span: n.span(),
            name,
            kind,
        };
        self.push_error(Box::new(error));
    }

    fn check_for_disallowed_es_symbol_operation(
        &mut self,
        left: &'cx ast::Expr,
        left_ty: &'cx ty::Ty<'cx>,
        right: &'cx ast::Expr,
        right_ty: &'cx ty::Ty<'cx>,
        token: ast::TokenKind,
    ) -> bool {
        let offending_symbol_op = if self
            .maybe_type_of_kind_considering_base_constraint(left_ty, TypeFlags::ES_SYMBOL_LIKE)
        {
            Some(left)
        } else if self
            .maybe_type_of_kind_considering_base_constraint(right_ty, TypeFlags::ES_SYMBOL_LIKE)
        {
            Some(right)
        } else {
            None
        };
        if let Some(offending_symbol_op) = offending_symbol_op {
            let error = errors::TheXOperatorCannotBeAppliedToTypeSymbol {
                span: offending_symbol_op.span(),
                operator: token.as_str(),
            };
            self.push_error(Box::new(error));
            false
        } else {
            true
        }
    }

    fn maybe_type_of_kind_considering_base_constraint(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        kind: TypeFlags,
    ) -> bool {
        if ty.maybe_type_of_kind(kind) {
            true
        } else {
            let base_constraint = self.get_base_constraint_or_ty(ty);
            base_constraint.maybe_type_of_kind(kind)
        }
    }

    fn check_in_expr(
        &mut self,
        left: &'cx ast::Expr,
        left_ty: &'cx ty::Ty<'cx>,
        right: &'cx ast::Expr,
        right_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        if left_ty == self.silent_never_ty || right_ty == self.silent_never_ty {
            return self.silent_never_ty;
        }
        // TODO: private
        let non_null_left_ty = self.check_non_null_type(left_ty, left.id());
        self.check_type_assignable_to(
            non_null_left_ty,
            self.string_number_symbol_ty(),
            Some(left.id()),
            NOOP_HEADING_ERROR,
        );

        let non_null_right_ty = self.check_non_null_type(right_ty, right.id());
        if !self.check_type_assignable_to(
            non_null_right_ty,
            self.non_primitive_ty,
            Some(right.id()),
            NOOP_HEADING_ERROR,
        ) {
            let right_ty = self.get_widened_literal_ty(right_ty);
            let error = bolt_ts_ecma_rules::TheRightValueOfTheInOperatorMustBeAnObjectButGotTy {
                span: right.span(),
                ty: self.print_ty(right_ty, None).to_string(),
            };
            self.push_error(Box::new(error));
        } else if self.has_empty_object_intersection(non_null_right_ty) {
            let error = errors::TypeXMayRepresentAPrimitiveValueWhichIsNotPermittedAsTheRightOperandOfTheInOperator {
                    span: right.span(),
                    ty: self.print_ty(right_ty, None).to_string(),
                };
            self.push_error(Box::new(error));
        }
        self.boolean_ty()
    }

    fn has_empty_object_intersection(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        self.some_type(ty, |this, t| {
            t == this.unknown_empty_object_ty()
                || (t.flags.contains(TypeFlags::INTERSECTION) && {
                    let base = this.get_base_constraint_or_ty(t);
                    this.is_empty_anonymous_object_ty(base)
                })
        })
    }

    fn check_ty_param(&mut self, ty_param: &'cx ast::TyParam<'cx>) {
        if let Some(constraint) = ty_param.constraint {
            self.check_ty(constraint);
        }
        if let Some(default) = ty_param.default {
            self.check_ty(default);
        }

        let symbol = self.get_symbol_of_declaration(ty_param.id);
        let ty_param = self.get_declared_ty_of_ty_param(symbol);
        self.get_base_constraint_of_ty(ty_param);
    }

    fn check_indexed_access_index_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        n: &'cx ast::IndexedAccessTy<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let Some(indexed_access_ty) = ty.kind.as_indexed_access() else {
            return ty;
        };
        let object_index_ty = self.get_index_ty(indexed_access_ty.object_ty, IndexFlags::empty());
        let has_number_index_info = self
            .get_index_info_of_ty(indexed_access_ty.object_ty, self.number_ty)
            .is_some();
        if self.every_type(indexed_access_ty.index_ty, |this, t| {
            this.is_type_assignable_to(t, object_index_ty)
                || has_number_index_info && this.is_applicable_index_ty(t, this.number_ty)
        }) {
            return ty;
        }

        if self.is_generic_object_ty(indexed_access_ty.object_ty)
            && let Some(name) = self.get_prop_name_from_index(indexed_access_ty.index_ty)
        {
            let t = self.get_apparent_ty(indexed_access_ty.object_ty);
            let mut property_name = None;
            if let Some(u) = t.kind.as_union() {
                for t in u.tys {
                    if let Some(p) = self.get_prop_of_ty::<false, false>(t, name) {
                        property_name = Some(p);
                        break;
                    }
                }
            } else if let Some(p) = self.get_prop_of_ty::<false, false>(t, name) {
                property_name = Some(p);
            };
            if let Some(property_name) = property_name
                && self
                    .get_declaration_modifier_flags_from_symbol::<false>(property_name)
                    .intersects(ast::ModifierFlags::NON_PUBLIC_ACCESSIBILITY_MODIFIER)
            {
                let error = errors::PrivateOrProtectedMemberXCannotBeAccessedOnATypeParameter {
                    span: n.span,
                    member: self.symbol(property_name).name.to_string(&self.atoms),
                };
                self.push_error(Box::new(error));
                return self.error_ty;
            }
        }

        let error = errors::TypeXCannotBeUsedToIndexTypeY {
            span: n.span,
            ty: self.print_ty(indexed_access_ty.index_ty, None).to_string(),
            index_ty: self.print_ty(indexed_access_ty.object_ty, None).to_string(),
        };
        self.push_error(Box::new(error));
        self.error_ty
    }

    fn check_type_parameters(&mut self, type_parameters: Option<ast::TyParams<'cx>>) {
        if let Some(type_parameters) = type_parameters {
            self.check_type_parameters_worker(type_parameters);
        }
    }

    fn check_type_parameters_worker(&mut self, ty_params: ast::TyParams<'cx>) {
        let mut seen_default = false;
        for (i, ty_param) in ty_params.iter().enumerate() {
            self.check_ty_param(ty_param);

            // check_type_parameter_diagnostic
            if let Some(default) = ty_param.default {
                seen_default = true;
                // check_type_parameters_not_referenced
                struct Visitor<'a, 'cx> {
                    c: &'a mut TyChecker<'cx>,
                    index: usize,
                    type_parameters: ast::TyParams<'cx>,
                }
                impl<'a, 'cx> bolt_ts_ast_visitor::Visitor<'cx> for Visitor<'a, 'cx> {
                    type Result = bolt_ts_ast_visitor::ControlFlow;
                    fn visit_refer_ty(
                        &mut self,
                        node: &'cx ast::ReferTy<'cx>,
                    ) -> bolt_ts_ast_visitor::ControlFlow {
                        let ty = self.c.get_ty_from_ty_reference(node);
                        if ty.flags.contains(TypeFlags::TYPE_PARAMETER) {
                            for i in self.index..self.type_parameters.len() {
                                let ty_param = self.type_parameters[i];
                                if ty.symbol().unwrap()
                                    == self.c.get_symbol_of_declaration(ty_param.id)
                                {
                                    let error =
                                        errors::TypeParameterDefaultsCanOnlyReferencePreviouslyDeclaredTypeParameters {
                                            span: node.span,
                                        };
                                    self.c.push_error(Box::new(error));
                                    break;
                                }
                            }
                        }
                        bolt_ts_ast_visitor::ControlFlow::Continue
                    }
                }
                let mut visitor = Visitor {
                    c: self,
                    index: i,
                    type_parameters: ty_params,
                };
                bolt_ts_ast_visitor::visit_ty(&mut visitor, default);
            } else if seen_default {
                // TODO: Required_type_parameters_may_not_follow_optional_type_parameters
            }

            for b_ty_param in ty_params.iter().take(i) {
                if self.get_symbol_of_declaration(b_ty_param.id)
                    == self.get_symbol_of_declaration(ty_param.id)
                {
                    self.push_error(Box::new(errors::DuplicateIdentifier {
                        span: ty_param.name.span,
                        ident: pprint_ident(ty_param.name, &self.atoms),
                    }));
                }
            }
        }
    }

    fn fn_has_implicit_return(&mut self, f: ast::NodeID) -> bool {
        debug_assert!(
            self.p.node(f).is_fn_like(),
            "fn_has_implicit_return: {:#?}",
            self.p.node(f)
        );
        use bolt_ts_binder::FlowInNode::*;
        if let FnLike(n) = self.get_flow_in_node_of_node(f)
            && let Some(n) = n.end_flow_node
        {
            self.is_reachable_flow_node(n)
        } else {
            false
        }
    }

    fn get_yielded_ty_of_yield_expr(
        &mut self,
        n: &'cx ast::YieldExpr<'cx>,
        expr_ty: &'cx ty::Ty<'cx>,
        sent_ty: &'cx ty::Ty<'cx>,
        is_async: bool,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let error_node = || n.expr.map(|expr| expr.id()).unwrap_or(n.id);
        let yield_ty = if n.asterisk.is_some() {
            let mode = if is_async {
                IterationUse::ASYNC_YIELD_STAR
            } else {
                IterationUse::YIELD_STAR
            };
            let error_node = error_node();
            self.check_iterated_ty_or_element_ty(mode, expr_ty, sent_ty, Some(error_node))
        } else {
            expr_ty
        };
        if !is_async {
            Some(yield_ty)
        } else {
            let error_node = error_node();
            self.get_awaited_ty(
                yield_ty,
                Some(error_node),
                Some(|this: &mut TyChecker| {
                    if n.asterisk.is_some() {
                        let error =
                            errors::TypeOfIteratedElementsOfAYieldAsteriskOperandMustEitherBeAValidPromiseOrMustNotContainACallableThenMember {
                                span: n.span,
                            };
                        this.push_error(Box::new(error));
                    } else {
                        let error =
                            errors::TypeOfYieldOperandInAnAsyncGeneratorMustEitherBeAValidPromiseOrMustNotContainACallableThenMember {
                                span: n.span,
                            };
                        this.push_error(Box::new(error));
                    }
                }),
            )
        }
    }

    fn check_and_aggregate_yield_operand_tys(
        &mut self,
        _ff: ast::NodeID,
        body: &'cx ast::BlockStmt<'cx>,
        is_async: bool,
        check_mode: Option<CheckMode>,
    ) -> (Vec<&'cx ty::Ty<'cx>>, Vec<&'cx ty::Ty<'cx>>) {
        let mut yield_tys = vec![];
        let mut next_tys = vec![];

        struct YieldExprVisitor<'a, 'cx> {
            checker: &'a mut TyChecker<'cx>,
            yield_tys: &'a mut Vec<&'cx ty::Ty<'cx>>,
            next_tys: &'a mut Vec<&'cx ty::Ty<'cx>>,
            is_async: bool,
            check_mode: Option<CheckMode>,
        }

        impl<'a, 'cx> bolt_ts_ast_visitor::Visitor<'cx> for YieldExprVisitor<'a, 'cx> {
            type Result = bolt_ts_ast_visitor::ControlFlow;
            fn visit_yield_expr(
                &mut self,
                y: &'cx bolt_ts_ast::YieldExpr,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                // ======
                let mut yield_expr_ty = if let Some(expr) = y.expr {
                    let check_mode = self.check_mode.map(|check_mode| {
                        check_mode & CheckMode::SKIP_GENERIC_FUNCTIONS.complement()
                    });

                    self.checker.check_expression::<false>(expr, check_mode)
                } else {
                    self.checker.undefined_widening_ty
                };
                if y.expr
                    .is_some_and(|expr| self.checker.is_const_context(expr.id()))
                {
                    yield_expr_ty = self.checker.get_regular_ty_of_literal_ty(yield_expr_ty)
                }
                if let Some(ty) = self.checker.get_yielded_ty_of_yield_expr(
                    y,
                    yield_expr_ty,
                    self.checker.any_ty,
                    self.is_async,
                ) && !self.yield_tys.contains(&ty)
                {
                    self.yield_tys.push(ty);
                }
                let next_ty = if y.asterisk.is_some() {
                    let mode = if self.is_async {
                        IterationUse::ASYNC_YIELD_STAR
                    } else {
                        IterationUse::YIELD_STAR
                    };
                    let iteration_tys = self.checker.get_iteration_tys_of_iterable(
                        yield_expr_ty,
                        mode,
                        y.expr.map(|e| e.id()),
                    );
                    iteration_tys.map(|tys| tys.next_ty)
                } else {
                    self.checker.get_contextual_ty(y.id, None)
                };
                if let Some(next_ty) = next_ty
                    && !self.next_tys.contains(&next_ty)
                {
                    self.next_tys.push(next_ty);
                }
                // ======
                let Some(expr) = y.expr else {
                    return bolt_ts_ast_visitor::ControlFlow::Continue;
                };
                self.visit_expr(expr)
            }

            fn visit_enum_decl(
                &mut self,
                _: &'cx ast::EnumDecl<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                bolt_ts_ast_visitor::ControlFlow::Break
            }
            fn visit_interface_decl(
                &mut self,
                _: &'cx ast::InterfaceDecl<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                bolt_ts_ast_visitor::ControlFlow::Break
            }
            fn visit_nested_module_decl(
                &mut self,
                _: &'cx ast::NestedModuleDecl<'cx>,
            ) -> Self::Result {
                bolt_ts_ast_visitor::ControlFlow::Break
            }
            fn visit_block_module_decl(
                &mut self,
                _: &'cx ast::BlockModuleDecl<'cx>,
            ) -> Self::Result {
                bolt_ts_ast_visitor::ControlFlow::Break
            }
            fn visit_type_alias_decl(
                &mut self,
                _: &'cx ast::TypeAliasDecl<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                bolt_ts_ast_visitor::ControlFlow::Break
            }
            // TODO: is_fn_like
            // TODO: exclude type
        }

        let mut visitor = YieldExprVisitor {
            checker: self,
            yield_tys: &mut yield_tys,
            next_tys: &mut next_tys,
            is_async,
            check_mode,
        };

        bolt_ts_ast_visitor::visit_block_stmt(&mut visitor, body);
        (yield_tys, next_tys)
    }

    fn check_and_aggregate_return_expression_tys(
        &mut self,
        f: ast::NodeID,
        body: &'cx ast::BlockStmt<'cx>,
        check_mode: Option<CheckMode>,
    ) -> Option<Vec<&'cx ty::Ty<'cx>>> {
        let fn_flags = self.p.node(f).fn_flags();
        let mut has_ret_with_no_expr = self.fn_has_implicit_return(f);
        let mut has_ret_of_ty_never = false;

        #[allow(clippy::too_many_arguments)]
        fn for_each_return_stmt<'cx, T: Copy + std::fmt::Debug>(
            id: ast::NodeID,
            checker: &mut TyChecker<'cx>,
            f: impl Fn(&mut TyChecker<'cx>, &'cx ast::RetStmt<'cx>) -> T + Copy,
            v: &mut Vec<T>,
            has_ret_with_no_expr: &mut bool,
            has_ret_of_ty_never: &mut bool,
            fn_id: ast::NodeID,
            fn_flags: FnFlags,
        ) {
            let node = checker.p.node(id);
            match node {
                ast::Node::RetStmt(n) => {
                    if let Some(ret_expr) = n.expr {
                        let mut expr = ast::Expr::skip_parens(ret_expr);
                        if fn_flags.contains(FnFlags::ASYNC)
                            && let ast::ExprKind::Await(n) = expr.kind
                        {
                            // TODO: exclude_jsdoc_type_assertion: true
                            expr = ast::Expr::skip_parens(n.expr)
                        }
                        if let ast::ExprKind::Call(call) = expr.kind
                            && let ast::ExprKind::Ident(_nn) = call.expr.kind
                            && let t = checker.check_expression_cached(call.expr, None)
                            && let f_symbol = checker.final_res(fn_id)
                            && t.symbol() == Some(checker.get_merged_symbol(f_symbol))
                            && ({
                                let value_declaration =
                                    checker.symbol(f_symbol).value_decl.unwrap();
                                !checker
                                    .p
                                    .node(value_declaration)
                                    .is_fn_expr_or_arrow_fn_expr()
                            } || checker.is_constant_reference(call.expr.id()))
                        {
                            *has_ret_of_ty_never = true;
                            return;
                        }
                        // TODO: async function and await call;
                        // TODO: const reference
                    } else {
                        *has_ret_with_no_expr = true;
                    }
                    let ty = f(checker, n);
                    v.push(ty)
                }
                ast::Node::BlockStmt(n) => {
                    n.stmts.iter().for_each(|stmt| {
                        for_each_return_stmt(
                            stmt.id(),
                            checker,
                            f,
                            v,
                            has_ret_with_no_expr,
                            has_ret_of_ty_never,
                            fn_id,
                            fn_flags,
                        )
                    });
                }
                ast::Node::IfStmt(n) => {
                    for_each_return_stmt(
                        n.then.id(),
                        checker,
                        f,
                        v,
                        has_ret_with_no_expr,
                        has_ret_of_ty_never,
                        fn_id,
                        fn_flags,
                    );
                    if let Some(else_then) = n.else_then {
                        for_each_return_stmt(
                            else_then.id(),
                            checker,
                            f,
                            v,
                            has_ret_with_no_expr,
                            has_ret_of_ty_never,
                            fn_id,
                            fn_flags,
                        );
                    }
                }
                ast::Node::SwitchStmt(n) => {
                    for case in n.case_block.clauses {
                        let stmts = match case {
                            ast::CaseOrDefaultClause::Case(clause) => clause.stmts,
                            ast::CaseOrDefaultClause::Default(clause) => clause.stmts,
                        };
                        for stmt in stmts {
                            for_each_return_stmt(
                                stmt.id(),
                                checker,
                                f,
                                v,
                                has_ret_with_no_expr,
                                has_ret_of_ty_never,
                                fn_id,
                                fn_flags,
                            );
                        }
                    }
                }
                ast::Node::TryStmt(n) => {
                    for_each_return_stmt(
                        n.try_block.id,
                        checker,
                        f,
                        v,
                        has_ret_with_no_expr,
                        has_ret_of_ty_never,
                        fn_id,
                        fn_flags,
                    );
                    if let Some(catch) = n.catch_clause {
                        for_each_return_stmt(
                            catch.block.id,
                            checker,
                            f,
                            v,
                            has_ret_with_no_expr,
                            has_ret_of_ty_never,
                            fn_id,
                            fn_flags,
                        );
                    }
                    if let Some(finally) = n.finally_block {
                        for_each_return_stmt(
                            finally.id,
                            checker,
                            f,
                            v,
                            has_ret_with_no_expr,
                            has_ret_of_ty_never,
                            fn_id,
                            fn_flags,
                        );
                    }
                }
                _ => {}
            }
        }

        let mut aggregated_tys = Vec::with_capacity(8);
        for_each_return_stmt(
            body.id,
            self,
            |this, ret| {
                let Some(expr) = ret.expr else {
                    return this.undefined_ty;
                };
                let expr = bolt_ts_ast::Expr::skip_parens(expr);
                let check_mode = check_mode
                    .map(|check_mode| check_mode & CheckMode::SKIP_GENERIC_FUNCTIONS.complement());
                this.check_expression_cached(expr, check_mode)
            },
            &mut aggregated_tys,
            &mut has_ret_with_no_expr,
            &mut has_ret_of_ty_never,
            f,
            fn_flags,
        );

        let may_return_never = || {
            let func = self.p.node(f);
            func.is_fn_expr() || func.is_arrow_fn_expr() || func.is_object_method_member()
        };

        if aggregated_tys.is_empty()
            && !has_ret_with_no_expr
            && (has_ret_of_ty_never || may_return_never())
        {
            return None;
        }
        if self.config.compiler_options().strict_null_checks()
            && !aggregated_tys.is_empty()
            && has_ret_with_no_expr
        {
            // TODO: !(isJSConstructor(func) && aggregatedTypes.some(t => t.symbol === func.symbol))
            aggregated_tys.push(self.undefined_ty);
        }
        Some(aggregated_tys)
    }

    fn is_array_or_tuple_ty(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.kind.is_array(self) || ty.is_tuple()
    }

    fn is_array_or_tuple_or_intersection(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.kind
            .as_intersection()
            .map(|i| i.tys.iter().all(|t| self.is_array_or_tuple_ty(t)))
            .unwrap_or_default()
    }

    fn is_known_property(
        &mut self,
        target: &'cx ty::Ty<'cx>,
        name: SymbolName,
        is_comparing_jsx_attributes: bool,
    ) -> bool {
        match target.kind {
            ty::TyKind::Object(_) => {
                if self.get_prop_of_object_ty(target, name).is_some()
                    || self
                        .get_applicable_index_info_for_name(target, name)
                        .is_some()
                    || name.is_late_bound()
                        && self.get_index_info_of_ty(target, self.string_ty).is_some()
                {
                    return true;
                }
            }
            ty::TyKind::Substitution(n) => {
                return self.is_known_property(n.base_ty, name, is_comparing_jsx_attributes);
            }
            ty::TyKind::Union(ty::UnionTy { tys, .. })
            | ty::TyKind::Intersection(ty::IntersectionTy { tys, .. })
                if Self::is_excess_property_check_target(target) =>
            {
                for t in *tys {
                    if self.is_known_property(t, name, is_comparing_jsx_attributes) {
                        return true;
                    }
                }
            }
            _ => {}
        }

        false
    }

    fn ty_has_call_or_ctor_sigs(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        !self
            .get_signatures_of_type(ty, ty::SigKind::Call)
            .is_empty()
            || !self
                .get_signatures_of_type(ty, ty::SigKind::Constructor)
                .is_empty()
    }

    fn has_common_props(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
        is_comparing_jsx_attributes: bool,
    ) -> bool {
        for prop in self.get_props_of_ty(source) {
            let name = self.symbol(*prop).name;
            if self.is_known_property(target, name, is_comparing_jsx_attributes) {
                return true;
            }
        }
        false
    }

    fn is_object_ty_with_inferable_index(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        if let Some(i) = ty.kind.as_intersection() {
            return i
                .tys
                .iter()
                .all(|t| self.is_object_ty_with_inferable_index(t));
        }
        if let Some(symbol) = ty.symbol()
            && let flags = self.symbol(symbol).flags
            && flags.intersects(
                SymbolFlags::OBJECT_LITERAL
                    .union(SymbolFlags::TYPE_LITERAL)
                    .union(SymbolFlags::ENUM)
                    .union(SymbolFlags::VALUE_MODULE),
            )
            && !flags.contains(SymbolFlags::CLASS)
            && !self.ty_has_call_or_ctor_sigs(ty)
        {
            return true;
        }
        let object_flags = ty.get_object_flags();
        object_flags.contains(ObjectFlags::OBJECT_REST_TYPE) || {
            object_flags.contains(ObjectFlags::REVERSE_MAPPED)
                && self.is_object_ty_with_inferable_index(
                    ty.kind.expect_object_reverse_mapped().source,
                )
        }
    }

    pub(crate) fn is_empty_anonymous_object_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.kind.as_object_anonymous().is_some_and(|_| {
            if let Some(symbol) = ty.symbol() {
                let s = self.symbol(symbol);
                s.flags.contains(SymbolFlags::TYPE_LITERAL)
                    && self.get_members_of_symbol(symbol).0.is_empty()
            } else if let Some(ty_link) = self.ty_links.get(&ty.id) {
                if let Some(t) = ty_link.get_structured_members() {
                    ty != self.any_fn_ty()
                        && t.props.is_empty()
                        && t.call_sigs.is_empty()
                        && t.ctor_sigs.is_empty()
                        && t.index_infos.is_empty()
                } else {
                    false
                }
            } else {
                false
            }
        })
    }

    fn is_empty_resolved_ty(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        let Some(m) = self
            .ty_links
            .get(&ty.id)
            .and_then(|l| l.get_structured_members())
        else {
            unreachable!()
        };
        ty != self.any_fn_ty()
            && m.props.is_empty()
            && m.call_sigs.is_empty()
            && m.ctor_sigs.is_empty()
            && m.index_infos.is_empty()
    }

    pub(crate) fn is_empty_object_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        if ty.flags.contains(TypeFlags::OBJECT) {
            !self.is_generic_mapped_ty(ty) && {
                self.resolve_structured_type_members(ty);
                self.is_empty_resolved_ty(ty)
            }
        } else if ty.flags.contains(TypeFlags::NON_PRIMITIVE) {
            true
        } else if let Some(u) = ty.kind.as_union() {
            u.tys.iter().any(|t| self.is_empty_object_ty(t))
        } else if let Some(i) = ty.kind.as_intersection() {
            i.tys.iter().all(|t| self.is_empty_object_ty(t))
        } else {
            false
        }
    }

    fn get_key_prop_name(&mut self, ty: &'cx ty::Ty<'cx>) -> Option<SymbolName> {
        let u = ty.kind.expect_union();
        let tys = u.tys;
        if tys.len() < 10
            || ty.get_object_flags().contains(ObjectFlags::PRIMITIVE_UNION)
            || tys.iter().fold(0, |count, ty| {
                let flags = ty.flags;
                if flags.intersects(TypeFlags::OBJECT.union(TypeFlags::INSTANTIABLE_NON_PRIMITIVE))
                {
                    count + 1
                } else {
                    count
                }
            }) < 10
        {
            return None;
        }

        let get_result = |symbol: SymbolName| -> Option<SymbolName> {
            if symbol
                .as_atom()
                .is_some_and(|atom| atom == keyword::IDENT_EMPTY)
            {
                None
            } else {
                Some(symbol)
            }
        };

        let id = u.union_ty_links;
        if let Some(ret) = self.union_ty_links_arena[id].get_key_prop_name() {
            return get_result(ret);
        }
        let key_prop_name = tys.iter().find_map(|ty| {
            if ty
                .flags
                .intersects(TypeFlags::OBJECT.union(TypeFlags::INSTANTIABLE_NON_PRIMITIVE))
            {
                let props = self.get_props_of_ty(ty);
                props.iter().find_map(|prop| {
                    let ty = self.get_type_of_symbol(*prop);
                    ty.is_unit().then(|| self.symbol(*prop).name)
                })
            } else {
                None
            }
        });
        let map_by_key_prop = key_prop_name.and_then(|name| self.map_tys_by_key_prop(tys, name));
        let key_prop_name = if map_by_key_prop.is_some() {
            key_prop_name.unwrap_or(SymbolName::Atom(keyword::IDENT_EMPTY))
        } else {
            SymbolName::Atom(keyword::IDENT_EMPTY)
        };
        self.union_ty_links_arena[id].set_key_prop_name(key_prop_name);
        let prev = self
            .constituent_map_for_union_ty
            .insert(id, map_by_key_prop);
        debug_assert!(prev.is_none());

        get_result(key_prop_name)
    }

    fn map_tys_by_key_prop(
        &mut self,
        tys: ty::Tys<'cx>,
        name: SymbolName,
    ) -> Option<FxHashMap<&'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>>> {
        let mut map: FxHashMap<&'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>> = fx_hashmap_with_capacity(0);
        let mut count = 0;
        for ty in tys {
            if ty.flags.intersects(
                TypeFlags::OBJECT
                    .union(TypeFlags::INTERSECTION)
                    .union(TypeFlags::INSTANTIABLE_NON_PRIMITIVE),
            ) {
                let discriminant = self.get_ty_of_prop_of_ty(ty, name)?;
                if !discriminant.is_literal_ty() {
                    return None;
                }
                let mut duplicate = false;
                self.for_each_ty(discriminant, |this, t| {
                    let t = this.get_regular_ty_of_literal_ty(t);
                    let existing = map.get(t).copied();
                    match existing {
                        Some(existing) if existing != this.unknown_ty => {
                            map.insert(t, this.unknown_ty);
                            duplicate = true;
                        }
                        None => {
                            map.insert(t, ty);
                        }
                        _ => {}
                    }
                });
                if !duplicate {
                    count += 1;
                }
            }
        }
        if count >= 10 && count * 2 >= tys.len() {
            Some(map)
        } else {
            None
        }
    }

    fn get_ty_of_prop_of_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        name: SymbolName,
    ) -> Option<&'cx ty::Ty<'cx>> {
        self.get_prop_of_ty::<false, false>(ty, name)
            .map(|prop| self.get_type_of_symbol(prop))
    }

    fn get_matching_union_constituent_for_ty(
        &mut self,
        union_ty: &'cx ty::Ty<'cx>,
        ty: &'cx ty::Ty<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        debug_assert!(union_ty.kind.is_union());
        let key_prop_name = self.get_key_prop_name(union_ty);
        let prop_ty = key_prop_name.and_then(|n| self.get_ty_of_prop_of_ty(ty, n));
        prop_ty.and_then(|prop_ty| self.get_constituent_ty_for_key_ty(union_ty, prop_ty))
    }

    fn get_matching_union_constituent_for_object_literal(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        node: &'cx ast::ObjectLit<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        debug_assert!(ty.kind.is_union());
        let key_prop_name = self.get_key_prop_name(ty);
        let prop_node = key_prop_name.and_then(|key_prop_name| {
            node.members.iter().find(|item| {
                let ast::ObjectMemberKind::PropAssignment(n) = item.kind else {
                    return false;
                };
                let s = self.final_res(n.id);
                self.binder.symbol(s).name == key_prop_name
                    && n.init.kind.is_possibly_discriminant_value()
            })
        });
        let prop_ty = prop_node.map(|prop_node| {
            let ast::ObjectMemberKind::PropAssignment(n) = prop_node.kind else {
                unreachable!();
            };
            self.get_context_free_ty_of_expr(n.init)
        });
        prop_ty.and_then(|prop_ty| self.get_constituent_ty_for_key_ty(ty, prop_ty))
    }

    fn get_context_free_ty_of_ident(&mut self, ident: &'cx ast::Ident) -> &'cx ty::Ty<'cx> {
        let id = ident.id;
        if let Some(ty) = self.get_node_links(id).get_context_free_ty() {
            return ty;
        };
        self.push_type_context::<false>(id, Some(self.any_ty));
        let ty = self.check_ident(ident, Some(CheckMode::SKIP_GENERIC_FUNCTIONS));
        self.pop_type_context();
        self.get_mut_node_links(id).set_context_free_ty(ty);
        ty
    }

    fn get_context_free_ty_of_expr(&mut self, expr: &'cx ast::Expr<'cx>) -> &'cx ty::Ty<'cx> {
        let id = expr.id();
        if let Some(ty) = self.get_node_links(id).get_context_free_ty() {
            return ty;
        };
        self.push_type_context::<false>(id, Some(self.any_ty));
        let ty = self.check_expression::<false>(expr, Some(CheckMode::SKIP_GENERIC_FUNCTIONS));
        self.pop_type_context();
        self.get_mut_node_links(id).set_context_free_ty(ty);
        ty
    }

    fn empty_array<T>(&self) -> &'cx [T] {
        cast_empty_array(self.empty_array)
    }

    fn create_ty_mapper(
        &self,
        sources: ty::Tys<'cx>,
        targets: ty::Tys<'cx>,
    ) -> &'cx ty::TyMapper<'cx> {
        debug_assert!(sources.len() >= targets.len(), "{sources:#?} {targets:#?}",);
        let mapper = if sources.len() == 1 {
            let target = targets.first().copied().unwrap_or(self.any_ty);
            ty::TyMapper::make_unary(sources[0], target)
        } else {
            let mapper = self.create_array_ty_mapper(sources, Some(targets));
            ty::TyMapper::Array(mapper)
        };
        self.alloc(mapper)
    }

    fn create_array_ty_mapper(
        &self,
        sources: ty::Tys<'cx>,
        targets: Option<ty::Tys<'cx>>,
    ) -> ty::ArrayTyMapper<'cx> {
        assert!(
            sources.len() >= targets.map(|t| t.len()).unwrap_or_default(),
            "{sources:#?} {targets:#?}",
        );
        let mut mapper = sources
            .iter()
            .enumerate()
            .map(|(idx, &source)| {
                assert!(source.kind.is_param());
                let target = targets
                    .and_then(|tys| tys.get(idx))
                    .copied()
                    .unwrap_or(self.any_ty);
                (source, target)
            })
            .collect::<Vec<_>>();
        mapper.sort_unstable_by_key(|(source, _)| source.id.as_u32());
        let mapper = self.alloc(mapper);
        ty::ArrayTyMapper { mapper }
    }

    fn is_type_any(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.flags.contains(TypeFlags::ANY)
    }

    fn recombine_unknown_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if ty == self.unknown_union_ty() {
            self.unknown_ty
        } else {
            ty
        }
    }

    fn get_ty_facts(&mut self, ty: &'cx ty::Ty<'cx>, mask: TypeFacts) -> TypeFacts {
        let facts = self.get_type_facts_worker(ty, mask);
        facts & mask
    }

    fn remove_nullable_by_intersection(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        target_facts: TypeFacts,
        other_facts: TypeFacts,
        other_includes_facts: TypeFacts,
        other_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let facts = self.get_ty_facts(
            ty,
            TypeFacts::EQ_UNDEFINED
                .union(TypeFacts::EQ_NULL)
                .union(TypeFacts::IS_UNDEFINED.union(TypeFacts::IS_NULL)),
        );
        if !facts.intersects(target_facts) {
            return ty;
        };
        self.map_ty(
            ty,
            |this, t| {
                Some(if this.has_type_facts(t, target_facts) {
                    let b = if !facts.intersects(other_includes_facts)
                        && this.has_type_facts(t, other_facts)
                    {
                        this.get_union_ty::<false>(
                            &[this.empty_object_ty(), other_ty],
                            ty::UnionReduction::Lit,
                            None,
                            None,
                            None,
                            None,
                        )
                    } else {
                        this.empty_object_ty()
                    };
                    this.get_intersection_ty(&[t, b], IntersectionFlags::None, None, None)
                } else {
                    t
                })
            },
            false,
        )
        .unwrap()
    }

    fn get_adjusted_ty_with_facts(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        facts: TypeFacts,
    ) -> &'cx ty::Ty<'cx> {
        let strict_null_checks = self.config.compiler_options().strict_null_checks();
        let ty = self.get_ty_with_facts(
            if strict_null_checks && ty.flags.contains(TypeFlags::UNKNOWN) {
                debug_assert!(self.unknown_union_ty().kind.is_union());
                self.unknown_union_ty()
            } else {
                ty
            },
            facts,
        );
        let reduced = self.recombine_unknown_ty(ty);
        if strict_null_checks {
            if facts == ty::TypeFacts::NE_UNDEFINED {
                return self.remove_nullable_by_intersection(
                    reduced,
                    TypeFacts::EQ_UNDEFINED,
                    TypeFacts::EQ_NULL,
                    TypeFacts::IS_NULL,
                    self.null_ty,
                );
            } else if facts == ty::TypeFacts::NE_NULL {
                return self.remove_nullable_by_intersection(
                    reduced,
                    TypeFacts::EQ_NULL,
                    TypeFacts::EQ_UNDEFINED,
                    TypeFacts::IS_UNDEFINED,
                    self.undefined_ty,
                );
            } else if facts == ty::TypeFacts::NE_UNDEFINED_OR_NULL || facts == ty::TypeFacts::TRUTHY
            {
                return self
                    .map_ty(
                        reduced,
                        |this, t| {
                            if this.has_type_facts(t, TypeFacts::EQ_UNDEFINED_OR_NULL) {
                                Some(this.get_global_non_nullable_ty_instantiation(t))
                            } else {
                                Some(t)
                            }
                        },
                        false,
                    )
                    .unwrap();
            }
        }

        reduced
    }

    fn get_non_nullable_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if self.config.compiler_options().strict_null_checks() {
            self.get_adjusted_ty_with_facts(ty, ty::TypeFacts::NE_UNDEFINED_OR_NULL)
        } else {
            ty
        }
    }

    fn is_ty_or_base_identical_to(&mut self, s: &'cx ty::Ty<'cx>, t: &'cx ty::Ty<'cx>) -> bool {
        if t == self.missing_ty {
            s == t
        } else {
            (t.flags.contains(TypeFlags::STRING) && s.flags.contains(TypeFlags::STRING_LITERAL))
                || (t.flags.contains(TypeFlags::NUMBER)
                    && s.flags.contains(TypeFlags::NUMBER_LITERAL))
                || self.is_type_identical_to(s, t)
        }
    }

    fn is_type_identical_to(&mut self, s: &'cx ty::Ty<'cx>, t: &'cx ty::Ty<'cx>) -> bool {
        self.is_type_related_to(s, t, relation::RelationKind::Identity)
    }

    fn compare_types_identical(&mut self, s: &'cx ty::Ty<'cx>, t: &'cx ty::Ty<'cx>) -> Ternary {
        if self.is_type_identical_to(s, t) {
            Ternary::TRUE
        } else {
            Ternary::FALSE
        }
    }

    fn is_ty_closely_matched_by(s: &'cx ty::Ty<'cx>, t: &'cx ty::Ty<'cx>) -> bool {
        if s.kind.is_object()
            && t.kind.is_object()
            && s.symbol()
                .is_some_and(|s_symbol| Some(s_symbol) == t.symbol())
        {
            true
        } else if let Some(s_alias_symbol) = s.alias_symbol()
            && s.alias_ty_arguments().is_some()
        {
            Some(s_alias_symbol) == t.alias_symbol()
        } else {
            false
        }
    }

    fn each_union_contains(&self, union_tys: &[&'cx ty::Ty<'cx>], ty: &'cx ty::Ty<'cx>) -> bool {
        for t in union_tys {
            let u = t.kind.expect_union();
            if !contains_ty(u.tys, ty) {
                if ty == self.missing_ty {
                    return contains_ty(u.tys, self.undefined_ty);
                } else if ty == self.undefined_ty {
                    return contains_ty(u.tys, self.missing_ty);
                }

                let primitive = if ty.flags.intersects(TypeFlags::STRING_LITERAL) {
                    self.string_ty
                } else if ty.flags.intersects(TypeFlags::NUMBER_LITERAL) {
                    self.number_ty
                } else {
                    return false;
                };
                if !contains_ty(u.tys, primitive) {
                    return false;
                }
            }
        }
        true
    }

    fn convert_auto_to_any(&self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if ty == self.auto_ty {
            self.any_ty
        } else if ty == self.auto_array_ty() {
            self.any_array_ty()
        } else {
            ty
        }
    }

    fn is_matching_reference(&mut self, source: ast::NodeID, target: ast::NodeID) -> bool {
        let t = self.p.node(target);
        match t {
            ast::Node::ParenExpr(t) => return self.is_matching_reference(source, t.expr.id()),
            ast::Node::NonNullExpr(t) => return self.is_matching_reference(source, t.expr.id()),
            ast::Node::AssignExpr(t) => return self.is_matching_reference(source, t.left.id()),
            ast::Node::BinExpr(t) if t.op == ast::BinOpKind::Comma => {
                return self.is_matching_reference(source, t.right.id());
            }
            _ => (),
        };

        let is_same = |this: &mut Self, source: &'cx ast::Ident, target: ast::NodeID| {
            let s = this.resolve_symbol_by_ident(source);
            let s = this.get_export_symbol_of_value_symbol_if_exported(s);
            s == this.get_symbol_of_declaration(target)
        };

        let is_same_by_source_node_id =
            |this: &mut Self, source: ast::NodeID, target: ast::NodeID| {
                let s = this.final_res(source);
                let s = this.get_export_symbol_of_value_symbol_if_exported(s);
                s == this.get_symbol_of_declaration(target)
            };

        let get_access_expression_and_property_name = |this: &mut Self, n: ast::Node<'cx>| match n {
            ast::Node::PropAccessExpr(prop_access) => (
                Some(prop_access.expr.id()),
                Some(SymbolName::Atom(prop_access.name.name)),
            ),
            ast::Node::EleAccessExpr(element_access) => (
                Some(element_access.expr.id()),
                this.try_get_element_access_name(element_access),
            ),
            _ => (None, None),
        };

        match self.p.node(source) {
            ast::Node::Ident(s_ident) => {
                if self
                    .node_query(source.module())
                    .is_this_in_type_query(source)
                {
                    t.is_this_expr()
                } else if let Some(t_ident) = t.as_ident()
                    && !keyword::is_prim_value_name(t_ident.name)
                {
                    self.resolve_symbol_by_ident(s_ident) == self.resolve_symbol_by_ident(t_ident)
                } else if let Some(t_v) = t.as_var_decl() {
                    match t_v.name.kind {
                        ast::BindingKind::Ident(_) => is_same(self, s_ident, t_v.id),
                        ast::BindingKind::ObjectPat(_) | ast::BindingKind::ArrayPat(_) => {
                            unreachable!()
                        }
                    }
                } else if let Some(t) = t.as_object_binding_elem() {
                    is_same(self, s_ident, t.id)
                } else if let Some(t) = t.as_array_binding() {
                    is_same(self, s_ident, t.id)
                } else {
                    false
                }
            }
            ast::Node::ThisExpr(_) => t.is_this_expr(),
            ast::Node::SuperExpr(_) => t.is_super_expr(),
            ast::Node::PropAccessExpr(s_prop_access) => {
                let source_prop_name = SymbolName::Atom(s_prop_access.name.name);
                let (target_access_expr, target_prop_name) =
                    get_access_expression_and_property_name(self, t);
                if let Some(target_prop_name) = target_prop_name {
                    return source_prop_name == target_prop_name
                        && self.is_matching_reference(
                            s_prop_access.expr.id(),
                            target_access_expr.unwrap(),
                        );
                }
                false
            }
            ast::Node::EleAccessExpr(s_element_access) => {
                if let Some(source_prop_name) = self.try_get_element_access_name(s_element_access) {
                    let (target_access_expr, target_prop_name) =
                        get_access_expression_and_property_name(self, t);
                    if let Some(target_prop_name) = target_prop_name {
                        return source_prop_name == target_prop_name
                            && self.is_matching_reference(
                                s_element_access.expr.id(),
                                target_access_expr.unwrap(),
                            );
                    }

                    if let ast::Node::EleAccessExpr(t_element_access) = t
                        && let ast::ExprKind::Ident(s_element_access_arg) =
                            s_element_access.arg.kind
                        && let ast::ExprKind::Ident(t_element_access_arg) =
                            t_element_access.arg.kind
                    {
                        let s_symbol = self.resolve_symbol_by_ident(s_element_access_arg);
                        let t_symbol = self.resolve_symbol_by_ident(t_element_access_arg);
                        if s_symbol == t_symbol
                            && let s_s = self.binder.symbol(s_symbol)
                            && self.is_constant_variable(s_s)
                        {
                            // is_parameter_or_mutable_local_variable(s_) && !self.is_symbol_assign(s_s)
                            return self.is_matching_reference(
                                s_element_access.expr.id(),
                                t_element_access.expr.id(),
                            );
                        }
                    }
                }

                false
            }
            ast::Node::NonNullExpr(n) => self.is_matching_reference(n.expr.id(), target),
            ast::Node::ParenExpr(n) => self.is_matching_reference(n.expr.id(), target),
            // TODO: satisfies
            ast::Node::QualifiedName(n) => match t {
                ast::Node::PropAccessExpr(t) => {
                    n.right.name == t.name.name
                        && self.is_matching_reference(n.left.id(), t.expr.id())
                }
                ast::Node::EleAccessExpr(t) => {
                    self.try_get_element_access_name(t) == Some(SymbolName::Atom(n.right.name))
                        && self.is_matching_reference(n.left.id(), t.expr.id())
                }
                _ => false,
            },
            ast::Node::BinExpr(n) if n.op == ast::BinOpKind::Comma => {
                self.is_matching_reference(n.right.id(), target)
            }
            ast::Node::ObjectBindingElem(n) => {
                // `const {x = 1} = a`
                //         ~
                if let Some(source_prop_name) = self.get_literal_prop_name(&n.name.name()) {
                    let (target_access_expr, target_prop_name) =
                        get_access_expression_and_property_name(self, t);
                    if let Some(target_prop_name) = target_prop_name {
                        return source_prop_name == target_prop_name && {
                            let parent = self.parent(n.id).unwrap();
                            debug_assert!(self.p.node(parent).is_object_pat());
                            let parent_parent = self.parent(parent).unwrap();
                            match self.p.node(parent_parent) {
                                ast::Node::VarDecl(parent_parent_node) => {
                                    let Some(init) = parent_parent_node.init else {
                                        unreachable!()
                                    };
                                    self.is_matching_reference(
                                        init.id(),
                                        target_access_expr.unwrap(),
                                    )
                                }
                                ast::Node::ObjectBindingElem(parent_parent_node) => self
                                    .is_matching_reference(
                                        parent_parent_node.id,
                                        target_access_expr.unwrap(),
                                    ),
                                _ => todo!(),
                            }
                        };
                    }
                }
                false
            }
            ast::Node::ObjectShorthandMember(n) => {
                // `({x = 1} = a)`
                //    ~
                let (target_access_expr, target_prop_name) =
                    get_access_expression_and_property_name(self, t);
                if let Some(target_prop_name) = target_prop_name {
                    let source_prop_name = SymbolName::Atom(n.name.name);
                    return source_prop_name == target_prop_name && {
                        let parent = self.parent(n.id).unwrap();
                        debug_assert!(self.p.node(parent).is_object_lit());
                        let parent_parent = self.parent(parent).unwrap();
                        match self.p.node(parent_parent) {
                            ast::Node::AssignExpr(parent_parent_node) => {
                                debug_assert!(parent_parent_node.op == ast::AssignOp::Eq);
                                self.is_matching_reference(
                                    parent_parent_node.right.id(),
                                    target_access_expr.unwrap(),
                                )
                            }
                            _ => todo!(),
                        }
                    };
                }
                false
            }
            ast::Node::ClassPropElem(n) => {
                // ```
                // class C {
                //    x
                //   ~~~
                //    constructor() { this.x = xxxxx }
                // }
                // ```
                let (target_access_expr, target_property_name) =
                    get_access_expression_and_property_name(self, t);
                if let Some(target_property_name) = target_property_name {
                    let source_property_name = prop_name(n.name);
                    if source_property_name == target_property_name {
                        debug_assert!({
                            use ast::Node::*;
                            let expr = self.p.node(target_access_expr.unwrap());
                            !matches!(
                                expr,
                                ParenExpr(_) | NonNullExpr(_) | AssignExpr(_) | BinExpr(_)
                            )
                        });
                        return true;
                    }
                }
                false
            }
            ast::Node::ObjectPropAssignment(_) => {
                // ({ x: y } = z)
                //    ~~~~
                // TODO:
                false
            }
            ast::Node::ParamDecl(s) => {
                // f((x: number | null) => x !== null);
                //    ~
                debug_assert!(matches!(s.name.kind, ast::BindingKind::Ident(_)));
                if let Some(t_ident) = t.as_ident()
                    && !keyword::is_prim_value_name(t_ident.name)
                {
                    self.final_res(s.id) == self.resolve_symbol_by_ident(t_ident)
                } else if let Some(t_v) = t.as_var_decl() {
                    match t_v.name.kind {
                        ast::BindingKind::Ident(_) => is_same_by_source_node_id(self, s.id, t_v.id),
                        ast::BindingKind::ObjectPat(_) | ast::BindingKind::ArrayPat(_) => {
                            unreachable!()
                        }
                    }
                } else if let Some(t) = t.as_object_binding_elem() {
                    is_same_by_source_node_id(self, s.id, t.id)
                } else if let Some(t) = t.as_array_binding() {
                    is_same_by_source_node_id(self, s.id, t.id)
                } else {
                    false
                }
            }
            _ => false,
        }
    }

    #[inline(always)]
    fn no_ty_pred(&self) -> &'cx TyPred<'cx> {
        self.no_ty_pred.get().unwrap()
    }

    fn is_ty_derived_from(&mut self, source: &'cx ty::Ty<'cx>, target: &'cx ty::Ty<'cx>) -> bool {
        if let Some(u) = source.kind.as_union() {
            u.tys.iter().all(|t| self.is_ty_derived_from(t, target))
        } else if let Some(u) = target.kind.as_union() {
            u.tys.iter().any(|t| self.is_ty_derived_from(source, t))
        } else if let Some(i) = source.kind.as_intersection() {
            i.tys.iter().any(|t| self.is_ty_derived_from(t, target))
        } else if source.kind.is_instantiable_non_primitive() {
            let source = self
                .get_base_constraint_of_ty(source)
                .unwrap_or(self.unknown_ty);
            self.is_ty_derived_from(source, target)
        } else if self.is_empty_anonymous_object_ty(target) {
            source
                .flags
                .intersects(TypeFlags::OBJECT.union(TypeFlags::NON_PRIMITIVE))
        } else if target == self.global_object_ty() {
            source
                .flags
                .intersects(TypeFlags::OBJECT.union(TypeFlags::NON_PRIMITIVE))
                && !self.is_empty_anonymous_object_ty(source)
        } else if target == self.global_fn_ty() {
            source.flags.intersects(TypeFlags::OBJECT) && self.is_fn_object_ty(source)
        } else {
            self.has_base_ty(
                source,
                if let Some(r) = target.kind.as_object_reference() {
                    if r.target.kind.is_object_interface() {
                        target
                    } else {
                        r.target
                    }
                } else {
                    target
                },
            ) || (target.kind.is_array(self)
                && !target.is_readonly_array(self)
                && self.is_ty_derived_from(source, self.global_readonly_array_ty()))
        }
    }

    fn is_fn_object_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        if ty.get_object_flags().contains(ObjectFlags::EVOLVING_ARRAY) {
            return false;
        };
        self.resolve_structured_type_members(ty);
        let members = self.ty_links[&ty.id].get_structured_members().unwrap();
        !members.call_sigs.is_empty() || !members.ctor_sigs.is_empty()
    }

    fn is_ty_sub_type_of(&mut self, source: &'cx ty::Ty<'cx>, target: &'cx ty::Ty<'cx>) -> bool {
        self.is_type_related_to(source, target, relation::RelationKind::Subtype)
    }

    fn is_ty_strict_sub_type_of(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
    ) -> bool {
        self.is_type_related_to(source, target, relation::RelationKind::StrictSubtype)
    }

    fn is_prototype_prop(&self, symbol: SymbolID) -> bool {
        let s = self.symbol(symbol);
        let flags = s.flags;
        if flags.contains(SymbolFlags::METHOD)
            || self
                .get_check_flags(symbol)
                .contains(CheckFlags::SYNTHETIC_METHOD)
        {
            true
        } else if let Some(value_declaration) = s.value_decl
            && let nq = self.node_query(value_declaration.module())
            && nq.is_in_js_file(value_declaration)
        {
            todo!()
        } else {
            false
        }
    }

    fn is_type_subset_of(&mut self, source: &'cx ty::Ty<'cx>, target: &'cx ty::Ty<'cx>) -> bool {
        source == target
            || source.flags.contains(TypeFlags::NEVER)
            || target.kind.as_union().is_some_and(|target_union| {
                self.is_ty_subset_of_union(source, target, target_union)
            })
    }

    fn is_ty_subset_of_union(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
        target_union: &'cx ty::UnionTy<'cx>,
    ) -> bool {
        debug_assert!(std::ptr::eq(target.kind.expect_union(), target_union));
        if let Some(source) = source.kind.as_union() {
            for s in source.tys {
                if !target_union.tys.contains(s) {
                    return false;
                }
            }
            return true;
        }

        if source.flags.contains(TypeFlags::ENUM_LIKE)
            && self.get_base_ty_of_enum_like_ty_worker(source) == target
        {
            return true;
        }

        target_union.tys.contains(&source)
    }

    fn get_constituent_ty_for_key_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        key_ty: &'cx ty::Ty<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let uid = ty.kind.expect_union().union_ty_links;
        debug_assert!(self.union_ty_links_arena[uid].get_key_prop_name().is_some());
        let id = self.get_regular_ty_of_literal_ty(key_ty);
        let result = self.constituent_map_for_union_ty[&uid]
            .as_ref()
            .and_then(|map| map.get(id))?;

        if self.unknown_ty.eq(result) {
            None
        } else {
            Some(result)
        }
    }

    fn create_flow_ty(&self, ty: &'cx ty::Ty<'cx>, incomplete: bool) -> FlowTy<'cx> {
        if incomplete {
            let ty = if ty.flags.contains(TypeFlags::NEVER) {
                self.silent_never_ty
            } else {
                ty
            };
            FlowTy::Incomplete {
                _flags: TypeFlags::empty(),
                ty,
            }
        } else {
            FlowTy::Ty(ty)
        }
    }

    fn prepend_ty_mapping(
        &self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
        mapper: Option<&'cx dyn ty::TyMap<'cx>>,
    ) -> &'cx dyn ty::TyMap<'cx> {
        if let Some(mapper) = mapper {
            let mapper1 = ty::TyMapper::make_unary(source, target);
            let mapper1 = self.alloc(mapper1);
            self.alloc(ty::MergedTyMapper {
                mapper1,
                mapper2: mapper,
            })
        } else {
            let mapper = ty::TyMapper::make_unary(source, target);
            self.alloc(mapper)
        }
    }

    fn append_ty_mapping(
        &self,
        mapper: Option<&'cx dyn ty::TyMap<'cx>>,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
    ) -> &'cx dyn ty::TyMap<'cx> {
        if let Some(mapper) = mapper {
            let mapper2 = ty::TyMapper::make_unary(source, target);
            let mapper2 = self.alloc(mapper2);
            self.alloc(ty::MergedTyMapper {
                mapper1: mapper,
                mapper2,
            })
        } else {
            let mapper = ty::TyMapper::make_unary(source, target);
            self.alloc(mapper)
        }
    }

    fn is_tuple_like(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.is_tuple()
            || (self.is_array_like_ty(ty)
                && self
                    .get_ty_of_prop_of_ty(ty, SymbolName::Atom(keyword::IDENT_LENGTH))
                    .is_some_and(|length_ty| {
                        self.every_type(length_ty, |_, t| {
                            t.flags.intersects(TypeFlags::NUMBER_LITERAL)
                        })
                    }))
            || self
                .get_prop_of_ty::<false, false>(ty, SymbolName::EleNum((0.).into()))
                .is_some()
    }

    fn for_each_mapped_ty_prop_key_ty_and_index_sig_key_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        include: TypeFlags,
        string_only: bool,
        mut cb: impl FnMut(&mut Self, &'cx ty::Ty<'cx>),
    ) {
        let props = self.get_props_of_ty(ty);
        for prop in props {
            let prop = self.get_literal_ty_from_prop(*prop, include, false);
            cb(self, prop)
        }
        if ty.flags.contains(TypeFlags::ANY) {
            cb(self, self.string_ty);
        } else {
            let infos = self.get_index_infos_of_ty(ty);
            for info in infos {
                if !string_only
                    || info
                        .key_ty
                        .flags
                        .intersects(TypeFlags::STRING.union(TypeFlags::TEMPLATE_LITERAL))
                {
                    cb(self, info.key_ty);
                }
            }
        }
    }

    fn get_known_keys_of_tuple_ty(&mut self, ty: &'cx ty::TupleTy<'cx>) -> &'cx ty::Ty<'cx> {
        let mut v = Vec::with_capacity(ty.element_flags.len() + 1);
        v.extend((0..ty.fixed_length).map(|i| {
            let atom = self.atoms.atom(i.to_string().as_str());
            self.get_string_literal_type_from_string(atom)
        }));
        let t = if ty.readonly {
            self.global_readonly_array_ty()
        } else {
            self.global_array_ty()
        };
        let t = self.get_index_ty(t, IndexFlags::empty());
        v.push(t);
        self.get_union_ty::<false>(&v, ty::UnionReduction::Lit, None, None, None, None)
    }

    fn get_lower_bound_of_key_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if let Some(index_ty) = ty.kind.as_index_ty() {
            let t = self.get_apparent_ty(index_ty.ty);
            if t.kind.is_generic_tuple_type() {
                let tuple = t.as_tuple().unwrap();
                self.get_known_keys_of_tuple_ty(tuple)
            } else {
                self.get_index_ty(t, ty::IndexFlags::empty())
            }
        } else if let Some(c) = ty.kind.as_cond_ty() {
            if c.root.is_distributive
                && let constraint = self.get_lower_bound_of_key_ty(c.check_ty)
                && constraint != c.check_ty
            {
                let mapper = self.prepend_ty_mapping(c.root.check_ty, constraint, c.mapper);
                self.get_cond_ty_instantiation::<false>(ty, mapper, None, None)
            } else {
                ty
            }
        } else if ty.kind.is_union() {
            self.map_ty(ty, |this, t| Some(this.get_lower_bound_of_key_ty(t)), true)
                .unwrap()
        } else if let Some(i) = ty.kind.as_intersection() {
            let tys = i.tys;
            if tys.len() == 2
                && tys[0].flags.intersects(
                    TypeFlags::STRING
                        .union(TypeFlags::NUMBER)
                        .union(TypeFlags::BIG_INT),
                )
                && tys[1] == self.empty_ty_literal_ty()
            {
                ty
            } else {
                let tys = self
                    .same_map_tys(Some(tys), |this, t, _| this.get_lower_bound_of_key_ty(t))
                    .unwrap();
                self.get_intersection_ty(tys, IntersectionFlags::None, None, None)
            }
        } else {
            ty
        }
    }

    fn is_error(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty == self.error_ty || (ty.flags.contains(TypeFlags::ANY) && ty.alias_symbol().is_some())
    }

    fn get_element_ty_of_array_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> Option<&'cx ty::Ty<'cx>> {
        ty.kind.is_array(self).then(|| self.get_ty_arguments(ty)[0])
    }

    fn get_element_ty_of_slice_of_tuple_ty<const WRITING: bool, const NO_REDUCTIONS: bool>(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        index: usize,
        end_skip_count: usize,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let length = Self::get_ty_reference_arity(ty) - end_skip_count;
        let tup = ty.as_tuple().unwrap();
        if index < length {
            let ty_args = self.get_ty_arguments(ty);
            let mut element_tys = Vec::with_capacity(length);
            for (i, t) in ty_args.iter().enumerate().take(length).skip(index) {
                let t = if tup.element_flags[i].intersects(ElementFlags::VARIADIC) {
                    self.get_indexed_access_ty(t, self.number_ty, None, None, None, None)
                } else {
                    t
                };
                element_tys.push(t);
            }
            Some(if WRITING {
                self.get_intersection_ty(&element_tys, IntersectionFlags::None, None, None)
            } else {
                self.get_union_ty::<false>(
                    &element_tys,
                    if NO_REDUCTIONS {
                        ty::UnionReduction::None
                    } else {
                        ty::UnionReduction::Lit
                    },
                    None,
                    None,
                    None,
                    None,
                )
            })
        } else {
            None
        }
    }

    fn is_empty_literal_ty(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        if self.config.compiler_options().strict_null_checks() {
            ty == self.implicit_never_ty
        } else {
            ty == self.undefined_widening_ty
        }
    }

    fn is_empty_array_lit_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        let Some(element_ty) = self.get_element_ty_of_array_ty(ty) else {
            return false;
        };
        self.is_empty_literal_ty(element_ty)
    }

    fn is_non_generic_object_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.kind.is_object() && !self.is_generic_mapped_ty(ty)
    }

    fn is_generic_mapped_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.kind.as_object_mapped().is_some_and(|m| {
            let constraint_ty = self.get_constraint_ty_from_mapped_ty(m);
            if self.is_generic_index_ty(constraint_ty) {
                true
            } else {
                self.get_name_ty_from_mapped_ty(m).is_some_and(|name_ty| {
                    let source = self.get_ty_param_from_mapped_ty(m);
                    let mapper = TyMapper::make_unary(source, constraint_ty);
                    let mapper = self.alloc(mapper);
                    let ty = self.instantiate_ty(name_ty, Some(mapper));
                    self.is_generic_index_ty(ty)
                })
            }
        })
    }

    fn is_generic_object_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        self.get_generic_object_flags(ty)
            .intersects(ObjectFlags::IS_GENERIC_OBJECT_TYPE)
    }

    fn is_generic_index_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        self.get_generic_object_flags(ty)
            .intersects(ObjectFlags::IS_GENERIC_INDEX_TYPE)
    }

    fn get_generic_object_flags(&mut self, ty: &'cx ty::Ty<'cx>) -> ObjectFlags {
        if let Some(tys) = ty.kind.tys_of_union_or_intersection() {
            // TODO: cache?
            let object_flags = self
                .reduced_left(
                    tys,
                    |this, flags, t, _| flags | this.get_generic_object_flags(t),
                    |_, _| unreachable!(),
                    Some(ObjectFlags::empty()),
                    None,
                    None,
                )
                .unwrap();
            object_flags.intersection(ObjectFlags::IS_GENERIC_TYPE)
        } else if let Some(ty) = ty.kind.as_substitution_ty() {
            // TODO: cache?
            (self.get_generic_object_flags(ty.base_ty)
                | self.get_generic_object_flags(ty.constraint))
                & ObjectFlags::IS_GENERIC_TYPE
        } else {
            (if ty.kind.is_instantiable_non_primitive()
                || self.is_generic_mapped_ty(ty)
                || ty.kind.is_generic_tuple_type()
            {
                ObjectFlags::IS_GENERIC_OBJECT_TYPE
            } else {
                ObjectFlags::empty()
            }) | (if ty.kind.is_instantiable_non_primitive()
                || ty.kind.is_index_ty()
                || ty.is_generic_string_like()
            {
                ObjectFlags::IS_GENERIC_INDEX_TYPE
            } else {
                ObjectFlags::empty()
            })
        }
    }

    fn is_generic_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        !self.get_generic_object_flags(ty).is_empty()
    }

    /// for example, normalize `{ [S in string]: T; }[string]` to `T`.
    fn get_normalized_ty<const WRITING: bool>(
        &mut self,
        mut ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let should_normalize_intersection = |this: &mut Self, ty: &'cx ty::IntersectionTy<'cx>| {
            let mut has_instantiable = false;
            let mut has_nullable_or_empty = false;
            for t in ty.tys {
                has_instantiable |= t.flags.intersects(TypeFlags::INSTANTIABLE);
                has_nullable_or_empty |=
                    t.flags.intersects(TypeFlags::NULLABLE) || this.is_empty_anonymous_object_ty(t);
                if has_instantiable && has_nullable_or_empty {
                    return true;
                }
            }
            false
        };
        loop {
            let t = if self.is_fresh_literal_ty(ty) {
                self.get_regular_ty(ty).unwrap()
            } else if ty.kind.is_generic_tuple_type() {
                // get normalized tuple type
                let elements = self.get_element_tys(ty);
                let normalized_elements = self
                    .same_map_tys(Some(elements), |this, t, _| {
                        if t.flags.intersects(TypeFlags::SIMPLIFIABLE) {
                            this.get_simplified_ty::<WRITING>(t)
                        } else {
                            t
                        }
                    })
                    .unwrap();
                if std::ptr::eq(normalized_elements, elements) {
                    ty
                } else {
                    let target = ty.kind.expect_object_reference().target;
                    self.create_normalized_tuple_ty(target, normalized_elements)
                }
            } else if ty.get_object_flags().contains(ObjectFlags::REFERENCE) {
                let (node, target) = match ty.kind.expect_object().kind {
                    ty::ObjectTyKind::Reference(t) => (t.node, t.target),
                    ty::ObjectTyKind::Tuple(tup) => (None, tup.ty),
                    _ => unreachable!(),
                };
                if node.is_some() {
                    let type_arguments = self.get_ty_arguments(ty);
                    self.create_type_reference(
                        target,
                        Some(type_arguments),
                        ObjectFlags::empty(),
                        None,
                    )
                } else {
                    self.get_single_base_for_non_augmenting_subtype(ty)
                        .unwrap_or(ty)
                }
            } else if ty.flags.intersects(TypeFlags::UNION_OR_INTERSECTION) {
                // get_normalize_union_or_intersection_ty
                let reduced = self.get_reduced_ty(ty);
                if reduced != ty {
                    reduced
                } else if let Some(i) = ty.kind.as_intersection()
                    && should_normalize_intersection(self, i)
                    && let normalized_tys = self
                        .same_map_tys(Some(i.tys), |this, t, _| {
                            this.get_normalized_ty::<WRITING>(t)
                        })
                        .unwrap()
                    && !std::ptr::eq(normalized_tys, i.tys)
                {
                    self.get_intersection_ty(normalized_tys, IntersectionFlags::None, None, None)
                } else {
                    ty
                }
            } else if let Some(s) = ty.kind.as_substitution_ty() {
                if WRITING {
                    s.base_ty
                } else {
                    self.get_substitution_intersection(ty)
                }
            } else if ty.flags.intersects(TypeFlags::SIMPLIFIABLE) {
                self.get_simplified_ty::<WRITING>(ty)
            } else {
                ty
            };
            if t == ty {
                break t;
            };
            ty = t;
        }
    }

    fn get_ty_of_init(&mut self, init: &'cx ast::Expr<'cx>) -> &'cx ty::Ty<'cx> {
        if let Some(ty) = self.get_node_links(init.id()).get_resolved_ty() {
            ty
        } else {
            self.get_ty_of_expr(init)
        }
    }

    fn get_init_ty_of_var_decl(&mut self, var_decl: &'cx ast::VarDecl<'cx>) -> &'cx ty::Ty<'cx> {
        if let Some(init) = var_decl.init {
            self.get_ty_of_init(init)
        } else {
            self.error_ty
        }
    }

    fn ty_maybe_assignable_to(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
    ) -> bool {
        if let Some(u) = source.kind.as_union() {
            for t in u.tys {
                if self.is_type_assignable_to(t, target) {
                    return true;
                }
            }
        } else {
            return self.is_type_assignable_to(source, target);
        }
        false
    }

    fn get_assign_reduced_ty(
        &mut self,
        decl_ty: &'cx ty::Ty<'cx>,
        assigned_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        if decl_ty == assigned_ty {
            decl_ty
        } else if assigned_ty.flags.intersects(TypeFlags::NEVER) {
            assigned_ty
        } else {
            // TODO: cache
            assert!(decl_ty.kind.is_union());
            let filtered_ty = self.filter_type(decl_ty, |this, t| {
                this.ty_maybe_assignable_to(assigned_ty, t)
            });
            let reduced_ty = if assigned_ty.flags.intersects(TypeFlags::BOOLEAN_LIKE)
                && self.is_fresh_literal_ty(assigned_ty)
            {
                self.map_ty(
                    filtered_ty,
                    |this, t| Some(this.get_fresh_ty_of_literal_ty(t)),
                    false,
                )
                .unwrap()
            } else {
                filtered_ty
            };
            if self.is_type_assignable_to(assigned_ty, reduced_ty) {
                reduced_ty
            } else {
                decl_ty
            }
        }
    }

    fn get_common_sub_ty(&mut self, tys: &[&'cx ty::Ty<'cx>]) -> &'cx ty::Ty<'cx> {
        self.reduced_left(
            tys,
            |this, s, t, _| {
                if this.is_ty_sub_type_of(t, s) { t } else { s }
            },
            |_, t| t,
            None,
            None,
            None,
        )
        .unwrap()
    }

    fn get_nullable_ty(&mut self, ty: &'cx ty::Ty<'cx>, flags: TypeFlags) -> &'cx ty::Ty<'cx> {
        let missing = (flags & !ty.flags) & TypeFlags::UNDEFINED.union(TypeFlags::NULL);
        if missing.is_empty() {
            ty
        } else if missing == TypeFlags::UNDEFINED {
            self.get_union_ty::<false>(
                &[ty, self.undefined_ty],
                ty::UnionReduction::Lit,
                None,
                None,
                None,
                None,
            )
        } else if missing == TypeFlags::NULL {
            self.get_union_ty::<false>(
                &[ty, self.null_ty],
                ty::UnionReduction::Lit,
                None,
                None,
                None,
                None,
            )
        } else {
            self.get_union_ty::<false>(
                &[ty, self.undefined_ty, self.null_ty],
                ty::UnionReduction::Lit,
                None,
                None,
                None,
                None,
            )
        }
    }

    fn get_common_super_ty(&mut self, tys: &'cx [&'cx ty::Ty<'cx>]) -> &'cx ty::Ty<'cx> {
        if tys.len() == 1 {
            return tys[0];
        }

        let primary_tys = if self.config.compiler_options().strict_null_checks() {
            self.same_map_tys(Some(tys), |this, t, _| {
                this.filter_type(t, |_, u| !u.flags.intersects(TypeFlags::NULLABLE))
            })
            .unwrap()
        } else {
            tys
        };

        let literal_tys_with_same_base_ty =
            |this: &mut TyChecker<'cx>, tys: &[&'cx ty::Ty<'cx>]| {
                let mut common_base_ty = None;
                for t in tys {
                    if !t.flags.intersects(TypeFlags::NEVER) {
                        let base_ty = this.get_base_ty_of_literal_ty(t);
                        if common_base_ty.is_none() {
                            common_base_ty = Some(base_ty);
                        };
                        if common_base_ty == Some(t) || base_ty != common_base_ty.unwrap() {
                            return false;
                        }
                    }
                }
                true
            };

        let super_ty_or_union = if literal_tys_with_same_base_ty(self, primary_tys) {
            self.get_union_ty::<false>(primary_tys, ty::UnionReduction::Lit, None, None, None, None)
        } else {
            let candidate = self
                .reduced_left(
                    primary_tys,
                    |this, s, t, _| {
                        if this.is_type_related_to(s, t, relation::RelationKind::StrictSubtype) {
                            t
                        } else {
                            s
                        }
                    },
                    |_, t| t,
                    None,
                    None,
                    None,
                )
                .unwrap();
            if primary_tys.iter().all(|&t| {
                t == candidate
                    || self.is_type_related_to(t, candidate, relation::RelationKind::StrictSubtype)
            }) {
                candidate
            } else {
                self.reduced_left(
                    primary_tys,
                    |this, s, t, _| {
                        if this.is_type_related_to(s, t, relation::RelationKind::Subtype) {
                            t
                        } else {
                            s
                        }
                    },
                    |_, t| t,
                    None,
                    None,
                    None,
                )
                .unwrap()
            }
        };

        if primary_tys == tys {
            super_ty_or_union
        } else {
            let flags = self
                .get_combined_ty_flags(tys)
                .intersection(TypeFlags::NULLABLE);
            self.get_nullable_ty(super_ty_or_union, flags)
        }
    }

    fn get_combined_ty_flags(&mut self, tys: &[&'cx ty::Ty<'cx>]) -> TypeFlags {
        self.reduced_left(
            tys,
            |this, flags, t, _| {
                flags
                    | (if let Some(u) = t.kind.as_union() {
                        this.get_combined_ty_flags(u.tys)
                    } else {
                        t.flags
                    })
            },
            |_, _| unreachable!(),
            Some(TypeFlags::empty()),
            None,
            None,
        )
        .unwrap()
    }

    fn reduced_left<T: Copy, U>(
        &mut self,
        array: &[T],
        f: impl Fn(&mut Self, U, T, usize) -> U,
        t_into_u: impl Fn(&mut Self, &T) -> U,
        init: Option<U>,
        start: Option<usize>,
        count: Option<usize>,
    ) -> Option<U> {
        if !array.is_empty() {
            let size = array.len();
            if size > 0 {
                let mut pos = start.unwrap_or(0);
                let end = count.map_or(size - 1, |count| {
                    if pos + count > size - 1 {
                        size - 1
                    } else {
                        pos + count
                    }
                });
                let mut result;
                if init.is_none() && start.is_none() && count.is_none() {
                    result = t_into_u(self, &array[pos]);
                    pos += 1;
                } else {
                    result = init.unwrap();
                };
                while pos <= end {
                    result = f(self, result, array[pos], pos);
                    pos += 1;
                }
                return Some(result);
            }
        }
        init
    }

    fn is_array_like_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.kind.is_array(self)
            || !ty.flags.intersects(TypeFlags::NULLABLE)
                && self.is_type_assignable_to(ty, self.any_readonly_array_ty())
    }

    fn substitute_indexed_mapped_ty(
        &mut self,
        object_ty: &'cx ty::Ty<'cx>,
        index_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let object_mapped_ty = object_ty.kind.expect_object_mapped();
        let source = self.get_ty_param_from_mapped_ty(object_mapped_ty);
        let mapper = self.alloc(TyMapper::make_unary(source, index_ty));
        let template_mapper = self.combine_ty_mappers(object_mapped_ty.mapper, mapper);
        let instantiated_template_ty = {
            let m = object_mapped_ty
                .target
                .map(|t| t.kind.expect_object_mapped())
                .unwrap_or(object_mapped_ty);
            let template_ty = self.get_template_ty_from_mapped_ty(m);
            self.instantiate_ty_worker(template_ty, template_mapper)
        };
        let is_optional = self.get_mapped_ty_optionality(object_mapped_ty) > 0
            || (if self.is_generic_ty(object_ty) {
                let ty = self.get_modifiers_ty_from_mapped_ty(object_mapped_ty);
                self.get_combined_mapped_ty_optionality(ty) > 0
            } else {
                // could_access_optional_property
                self.get_base_constraint_of_ty(index_ty)
                    .is_some_and(|index_constraint| {
                        self.get_props_of_ty(object_ty).iter().any(|&p| {
                            self.symbol(p).flags.contains(SymbolFlags::OPTIONAL) && {
                                let lit_ty = self.get_literal_ty_from_prop(
                                    p,
                                    TypeFlags::STRING_OR_NUMBER_LITERAL_OR_UNIQUE,
                                    false,
                                );
                                self.is_type_assignable_to(lit_ty, index_constraint)
                            }
                        })
                    })
            });
        self.add_optionality::<true>(instantiated_template_ty, is_optional)
    }

    fn is_circular_mapped_prop(&self, symbol: SymbolID) -> bool {
        if !self.get_check_flags(symbol).intersects(CheckFlags::MAPPED) {
            false
        } else {
            assert_eq!(symbol.module(), bolt_ts_span::ModuleID::TRANSIENT);
            self.transient_symbol_links[symbol.index_as_usize()]
                .get_ty()
                .is_none()
                && self
                    .find_resolution_cycle_start_index(ResolutionKey::Type(symbol))
                    .is_some()
        }
    }

    fn get_mapped_ty_optionality(&self, ty: &'cx ty::MappedTy<'cx>) -> i32 {
        let ms = ty.decl.get_modifiers();
        if ms.contains(ast::MappedTyModifiers::EXCLUDE_OPTIONAL) {
            -1
        } else if ms.contains(ast::MappedTyModifiers::INCLUDE_OPTIONAL) {
            1
        } else {
            0
        }
    }

    fn get_combined_mapped_ty_optionality(&mut self, ty: &'cx ty::Ty<'cx>) -> i32 {
        if ty.get_object_flags().contains(ObjectFlags::MAPPED) {
            let m = ty.kind.expect_object_mapped();
            let n = self.get_mapped_ty_optionality(m);
            if n != 0 {
                n
            } else {
                let t = self.get_modifiers_ty_from_mapped_ty(m);
                self.get_combined_mapped_ty_optionality(t)
            }
        } else if let Some(intersection) = ty.kind.as_intersection() {
            let optionality = self.get_combined_mapped_ty_optionality(intersection.tys[0]);
            if intersection.tys.iter().enumerate().all(|(i, t)| {
                if i == 0 {
                    true
                } else {
                    self.get_combined_mapped_ty_optionality(t) == optionality
                }
            }) {
                optionality
            } else {
                0
            }
        } else {
            0
        }
    }

    fn get_rest_ty_of_tuple_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> Option<&'cx ty::Ty<'cx>> {
        let t = ty.as_tuple().unwrap();
        self.get_element_ty_of_slice_of_tuple_ty::<false, false>(ty, t.fixed_length, 0)
    }

    fn get_string_like_ty_for_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if ty.flags.intersects(TypeFlags::ANY | TypeFlags::STRING_LIKE) {
            ty
        } else {
            self.get_template_lit_ty(&[keyword::IDENT_EMPTY, keyword::IDENT_EMPTY], &[ty])
        }
    }

    fn is_generic_reducible_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        match ty.kind {
            ty::TyKind::Union(u) => self.is_generic_reducible_ty_for_union(u),
            ty::TyKind::Intersection(i) => self.is_reducible_intersection(ty, i),
            _ => false,
        }
    }

    fn is_generic_reducible_ty_for_union(&mut self, u: &'cx ty::UnionTy<'cx>) -> bool {
        u.object_flags.contains(ObjectFlags::CONTAINS_INTERSECTIONS)
            && u.tys.iter().any(|t| self.is_generic_reducible_ty(t))
    }

    fn is_reducible_intersection(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        i: &'cx ty::IntersectionTy<'cx>,
    ) -> bool {
        debug_assert!(std::ptr::eq(ty.kind.expect_intersection(), i));
        let links = i.links;
        if let Some(cache) =
            self.intersection_ty_links_arena[links].get_unique_literal_filled_instantiation()
        {
            return self.get_reduced_ty(cache) != cache;
        }
        let mapper = self.unique_literal_mapper;
        let ty = self.instantiate_ty_worker(ty, mapper);
        self.intersection_ty_links_arena[links].set_unique_literal_filled_instantiation(ty);
        self.get_reduced_ty(ty) != ty
    }

    fn is_nullable_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        self.has_type_facts(ty, TypeFacts::IS_UNDEFINED_OR_NULL)
    }

    fn is_generic_ty_with_undefined_constraint(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.flags.intersects(TypeFlags::INSTANTIABLE) && {
            let base_ty = self
                .get_base_constraint_of_ty(ty)
                .unwrap_or(self.unknown_ty);
            base_ty.maybe_type_of_kind(TypeFlags::UNDEFINED)
        }
    }

    fn get_non_undefined_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        let ty_or_constraint = if self.some_type(ty, Self::is_generic_ty_with_undefined_constraint)
        {
            self.map_ty(
                ty,
                |this, t| {
                    Some(if t.flags.intersects(TypeFlags::INSTANTIABLE) {
                        this.get_base_constraint_or_ty(t)
                    } else {
                        t
                    })
                },
                false,
            )
            .unwrap()
        } else {
            ty
        };
        self.get_ty_with_facts(ty_or_constraint, TypeFacts::NE_UNDEFINED)
    }

    fn get_non_nullable_ty_if_needed(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if self.is_nullable_ty(ty) {
            self.get_non_nullable_ty(ty)
        } else {
            ty
        }
    }

    fn is_distribution_dependent(&mut self, root: &ty::CondTyRoot<'cx>) -> bool {
        root.is_distributive
            && (self.is_ty_param_possibly_referenced(root.check_ty, root.node.true_ty.id())
                || self.is_ty_param_possibly_referenced(root.check_ty, root.node.false_ty.id()))
    }

    fn is_ty_param_possibly_referenced(&mut self, ty: &'cx ty::Ty<'cx>, node: ast::NodeID) -> bool {
        struct ContainReferenceVisitor<'cx, 'checker> {
            tp: &'cx ty::Ty<'cx>,
            checker: &'checker mut TyChecker<'cx>,
            contain_reference: bool,
        }

        impl<'cx, 'checker> ContainReferenceVisitor<'cx, 'checker> {
            fn new(ty: &'cx ty::Ty<'cx>, checker: &'checker mut TyChecker<'cx>) -> Self {
                debug_assert!(ty.kind.is_param());
                Self {
                    tp: ty,
                    checker,
                    contain_reference: false,
                }
            }
        }
        impl<'cx> bolt_ts_ast_visitor::Visitor<'cx> for ContainReferenceVisitor<'cx, '_> {
            type Result = bolt_ts_ast_visitor::ControlFlow;
            fn visit_this_ty(
                &mut self,
                _: &'cx bolt_ts_ast::ThisTy,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                let t = self.tp.kind.expect_param();
                if t.is_this_ty {
                    self.contain_reference = true;
                    return bolt_ts_ast_visitor::ControlFlow::Break;
                }
                bolt_ts_ast_visitor::ControlFlow::Continue
            }
            fn visit_ident(
                &mut self,
                n: &'cx bolt_ts_ast::Ident,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                debug_assert!(!self.contain_reference);
                let t = self.tp.kind.expect_param();
                let nq = self.checker.node_query(n.id.module());
                if !t.is_this_ty
                    && nq.is_part_of_ty_node(n.id)
                    && nq.maybe_ty_param_reference(n.id)
                    && self.checker.get_ty_from_ident(n) == self.tp
                {
                    self.contain_reference = true;
                    return bolt_ts_ast_visitor::ControlFlow::Break;
                }
                bolt_ts_ast_visitor::ControlFlow::Continue
            }
            fn visit_typeof_ty(
                &mut self,
                n: &'cx bolt_ts_ast::TypeofTy<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                debug_assert!(!self.contain_reference);
                let entity_name = n.name;
                let first_identifier = entity_name.get_first_identifier();
                if first_identifier.name != keyword::KW_THIS {
                    let first_identifier_symbol = self.checker.final_res(first_identifier.id);
                    let tp_symbol = self.checker.symbol(self.tp.symbol().unwrap());
                    let tp_decls = tp_symbol.decls.as_ref().unwrap();
                    debug_assert_eq!(tp_decls.len(), 1);
                    let tp_decl = tp_decls[0];
                    let tp_scope = if self.checker.p.node(tp_decl).is_ty_param() {
                        self.checker.parent(tp_decl)
                    } else if self.tp.kind.is_this_ty_param() {
                        Some(tp_decl)
                    } else {
                        None
                    };
                    if let Some(tp_scope) = tp_scope
                        && let s = self.checker.symbol(first_identifier_symbol)
                        && let Some(decls) = s.decls.as_ref()
                    {
                        if decls.into_iter().any(|id_decl| {
                            self.checker
                                .node_query(id_decl.module())
                                .is_descendant_of(*id_decl, tp_scope)
                        }) || n.ty_args.is_some_and(|ty_args| {
                            ty_args.list.iter().any(|ty| {
                                let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                                bolt_ts_ast_visitor::visit_ty(&mut v, ty);
                                v.contain_reference
                            })
                        }) {
                            self.contain_reference = true;
                            return bolt_ts_ast_visitor::ControlFlow::Break;
                        }
                        return bolt_ts_ast_visitor::ControlFlow::Continue;
                    }
                }

                self.contain_reference = true;
                bolt_ts_ast_visitor::ControlFlow::Break
            }
            fn visit_method_signature(
                &mut self,
                n: &'cx bolt_ts_ast::MethodSignature<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                debug_assert!(!self.contain_reference);
                if n.ty_params.is_some_and(|ty_params| {
                    ty_params.iter().any(|ty_param| {
                        let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                        bolt_ts_ast_visitor::visit_ty_param(&mut v, ty_param);
                        v.contain_reference
                    })
                }) || n.params.iter().any(|param| {
                    let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                    bolt_ts_ast_visitor::visit_param_decl(&mut v, param);
                    v.contain_reference
                }) || n.ty.is_some_and(|ty| {
                    let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                    bolt_ts_ast_visitor::visit_ty(&mut v, ty);
                    v.contain_reference
                }) {
                    self.contain_reference = true;
                    return bolt_ts_ast_visitor::ControlFlow::Break;
                }
                bolt_ts_ast_visitor::ControlFlow::Continue
            }
            fn visit_class_method_elem(
                &mut self,
                n: &'cx bolt_ts_ast::ClassMethodElem<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                debug_assert!(!self.contain_reference);
                if n.ty.is_none() && n.body.is_some()
                    || n.ty_params.is_some_and(|ty_params| {
                        ty_params.iter().any(|ty_param| {
                            let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                            bolt_ts_ast_visitor::visit_ty_param(&mut v, ty_param);
                            v.contain_reference
                        })
                    })
                    || n.params.iter().any(|param| {
                        let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                        bolt_ts_ast_visitor::visit_param_decl(&mut v, param);
                        v.contain_reference
                    })
                    || n.ty.is_some_and(|ty| {
                        let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                        bolt_ts_ast_visitor::visit_ty(&mut v, ty);
                        v.contain_reference
                    })
                {
                    self.contain_reference = true;
                    return bolt_ts_ast_visitor::ControlFlow::Break;
                }
                bolt_ts_ast_visitor::ControlFlow::Continue
            }
            fn visit_object_method_member(
                &mut self,
                n: &'cx bolt_ts_ast::ObjectMethodMember<'cx>,
            ) -> bolt_ts_ast_visitor::ControlFlow {
                debug_assert!(!self.contain_reference);
                if n.ty_params.is_some_and(|ty_params| {
                    ty_params.iter().any(|ty_param| {
                        let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                        bolt_ts_ast_visitor::visit_ty_param(&mut v, ty_param);
                        v.contain_reference
                    })
                }) || n.params.iter().any(|param| {
                    let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                    bolt_ts_ast_visitor::visit_param_decl(&mut v, param);
                    v.contain_reference
                }) || n.ty.is_some_and(|ty| {
                    let mut v = ContainReferenceVisitor::new(self.tp, self.checker);
                    bolt_ts_ast_visitor::visit_ty(&mut v, ty);
                    v.contain_reference
                }) {
                    self.contain_reference = true;
                    return bolt_ts_ast_visitor::ControlFlow::Break;
                }
                bolt_ts_ast_visitor::ControlFlow::Continue
            }
        }

        let tp = ty.kind.expect_param();
        let Some(tp_symbol) = tp.symbol else {
            return true;
        };
        let Some(decls) = &self.symbol(tp_symbol).decls else {
            return true;
        };
        if decls.len() != 1 {
            return true;
        }
        let decl = decls[0];
        let Some(container) = self.parent(decl) else {
            return true;
        };
        let mut n = node;
        while n != container {
            let node = self.p.node(n);
            if node.is_block_stmt()
                || node.as_cond_ty().is_some_and(|c| {
                    let mut v = ContainReferenceVisitor::new(ty, self);
                    bolt_ts_ast_visitor::visit_ty(&mut v, c.extends_ty);
                    v.contain_reference
                })
            {
                return true;
            };
            let Some(next) = self.parent(n) else {
                return true;
            };
            n = next;
        }
        let n = self.p.node(node);
        let mut v = ContainReferenceVisitor::new(ty, self);
        bolt_ts_ast_visitor::visit_node(&mut v, &n);
        v.contain_reference
    }

    fn get_annotated_accessor_ty(&mut self, n: ast::NodeID) -> Option<&'cx ty::Ty<'cx>> {
        self.p
            .get_annotated_accessor_ty_node(n)
            .map(|n| self.get_ty_from_type_node(n))
    }

    fn remove_definitely_falsy_tys(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        self.filter_type(ty, |this, t| this.has_type_facts(t, TypeFacts::TRUTHY))
    }

    fn get_union_index_infos(&mut self, tys: &[&'cx ty::Ty<'cx>]) -> ty::IndexInfos<'cx> {
        let source_infos = self.get_index_infos_of_ty(tys[0]);
        let mut result = Vec::with_capacity(source_infos.len());
        for info in source_infos {
            if tys
                .iter()
                .all(|t| self.get_index_info_of_ty(t, info.key_ty).is_some())
            {
                let is_readonly = tys.iter().any(|t| {
                    self.get_index_info_of_ty(t, info.key_ty)
                        .unwrap()
                        .is_readonly
                });
                let tys = tys
                    .iter()
                    .map(|t| self.get_index_ty_of_ty(t, info.key_ty).unwrap())
                    .collect::<Vec<_>>();
                let val_ty = self.get_union_ty::<false>(
                    &tys,
                    ty::UnionReduction::Lit,
                    None,
                    None,
                    None,
                    None,
                );
                let index_info = self.alloc(ty::IndexInfo {
                    key_ty: info.key_ty,
                    val_ty,
                    is_readonly,
                    symbol: Symbol::ERR,
                    declaration: None,
                });
                result.push(index_info);
            }
        }

        if result.is_empty() {
            self.empty_array()
        } else {
            self.alloc(result)
        }
    }

    pub(super) fn get_spread_symbol(&mut self, prop: SymbolID, readonly: bool) -> SymbolID {
        let prop_flags = self.symbol(prop).flags;
        let is_setonly_accessor = prop_flags.intersects(SymbolFlags::SET_ACCESSOR)
            && !prop_flags.intersects(SymbolFlags::GET_ACCESSOR);
        if !is_setonly_accessor && readonly == self.is_readonly_symbol(prop) {
            prop
        } else {
            // TODO: is_late_check_flags
            let check_flags = if readonly {
                CheckFlags::READONLY
            } else {
                CheckFlags::empty()
            };
            let flags = SymbolFlags::PROPERTY.union(SymbolFlags::TRANSIENT)
                | prop_flags.intersection(SymbolFlags::OPTIONAL);
            let name = self.symbol(prop).name;
            let name_ty = self.get_symbol_links(prop).get_name_ty();
            let ty = if is_setonly_accessor {
                self.undefined_ty
            } else {
                self.get_type_of_symbol(prop)
            };
            let links = SymbolLinks::default()
                .with_ty(ty)
                .with_check_flags(check_flags);
            let links = if let Some(name_ty) = name_ty {
                links.with_name_ty(name_ty)
            } else {
                links
            };
            let decls = self.symbol(prop).decls.clone();
            self.create_transient_symbol(name, flags, links, decls, None, None)
        }
    }

    fn get_return_type_of_single_non_generic_call_signature(
        &mut self,
        func_ty: &'cx ty::Ty<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        if let Some(sig) = self.get_single_call_or_ctor_sig(func_ty)
            && self.get_sig_links(sig.id).get_ty_params().is_none()
        {
            Some(self.get_return_type_of_signature(sig))
        } else {
            None
        }
    }

    fn get_quick_type_of_expression(
        &mut self,
        node: &'cx ast::Expr<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let expr = ast::Expr::skip_parens(node);
        // TODO: js doc
        match expr.kind {
            ast::ExprKind::Await(n) => {
                let ty = self.get_quick_type_of_expression(n.expr)?;
                self.get_awaited_ty(ty, None, NOOP_HEADING_ERROR)
            }
            ast::ExprKind::Call(n)
                if !matches!(n.expr.kind, ast::ExprKind::Super(_))
                    && !n.is_require_call::<true>()
                    && !self.is_symbol_or_symbol_for_call(n) =>
            {
                // TODO: && !isImportCall(expr)
                if self
                    .p
                    .node_flags(n.id)
                    .contains(ast::NodeFlags::OPTIONAL_CHAIN)
                {
                    // get_return_type_of_single_non_generic_signature_of_call_chain
                    let func_ty = self.check_expression::<false>(n.expr, None);
                    match self.get_return_type_of_single_non_generic_call_signature(func_ty) {
                        Some(return_ty) => {
                            let non_optional_ty = self.get_optional_expression_ty(func_ty, n.expr);
                            Some(self.propagate_optional_ty_marker(
                                return_ty,
                                n.id,
                                non_optional_ty != return_ty,
                            ))
                        }
                        None => None,
                    }
                } else {
                    let func_ty = self.check_non_null_expr(n.expr);
                    self.get_return_type_of_single_non_generic_call_signature(func_ty)
                }
            }
            // TODO: is_assertion
            // TODO: literal or boolean
            _ => None,
        }
    }

    pub(super) fn check_declaration_initializer(
        &mut self,
        decl: &impl VarLike<'cx>,
        check_mode: CheckMode,
        contextual_ty: Option<&'cx ty::Ty<'cx>>,
    ) -> &'cx ty::Ty<'cx> {
        let init = decl.init().unwrap();
        let ty = if let Some(ty) = self.get_quick_type_of_expression(init) {
            ty
        } else if let Some(contextual_ty) = contextual_ty {
            self.check_expr_with_contextual_ty(init, contextual_ty, None, check_mode)
        } else {
            self.check_expression_cached(init, Some(check_mode))
        };

        let decl_id = decl.id();
        let decl_node = self.p.node(decl_id);
        let parent = if decl_node.is_object_binding_elem() || decl_node.is_array_binding() {
            let id = self
                .node_query(decl_id.module())
                .walkup_binding_elements_and_patterns(decl_id);
            self.p.node(id)
        } else {
            decl_node
        };
        if parent.is_param_decl() {
            let name = decl.name();
            match name {
                ast::r#trait::VarLikeName::ObjectPat(pattern) if ty.is_object_literal() => {
                    return self.pad_object_literal_ty(ty, pattern);
                }
                ast::r#trait::VarLikeName::ArrayPat(_patt) if ty.is_tuple() => {
                    // TODO:
                }
                _ => {}
            }
        }
        ty
    }

    fn get_prop_name_from_object_binding_element(
        &mut self,
        element: &'cx ast::ObjectBindingElem<'cx>,
    ) -> Option<SymbolName> {
        let expr_ty = self.get_literal_ty_from_prop_name(&element.name.name());
        if expr_ty.usable_as_prop_name() {
            Some(self.get_prop_name_from_ty(expr_ty))
        } else {
            None
        }
    }

    fn pad_object_literal_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        pattern: &'cx ast::ObjectPat<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let mut missing_elements = vec![];
        for elem in pattern.elems {
            if elem.init.is_some()
                && let Some(name) = self.get_prop_name_from_object_binding_element(elem)
                && self.get_prop_of_ty::<false, false>(ty, name).is_none()
            {
                missing_elements.push(elem);
            }
        }
        if missing_elements.is_empty() {
            return ty;
        }
        let mut members = SymbolTable::new(missing_elements.len());
        for &prop in self.get_props_of_object_ty(ty) {
            let name = self.symbol(prop).name;
            members.0.insert(name, prop);
        }
        for e in missing_elements {
            let name = self.get_prop_name_from_object_binding_element(e).unwrap();
            let ty = self.get_ty_from_object_binding::<false, false>(e);
            let links = SymbolLinks::default().with_ty(ty);
            let symbol = self.create_transient_symbol(
                name,
                SymbolFlags::PROPERTY
                    .union(SymbolFlags::OPTIONAL)
                    .union(SymbolFlags::TRANSIENT),
                links,
                None,
                None,
                None,
            );
            members.0.insert(name, symbol);
        }

        let members = self.alloc(members.0);
        let index_infos = self.get_index_infos_of_ty(ty);
        self.create_anonymous_ty_with_resolved(
            ty.symbol(),
            ty.get_object_flags(),
            members,
            self.empty_array(),
            self.empty_array(),
            index_infos,
            None,
            None,
        )
    }

    pub fn check_external_module_exports(&mut self, node: ast::NodeID) {
        debug_assert!(matches!(
            self.p.node(node),
            ast::Node::BlockModuleDecl(_) | ast::Node::Program(_)
        ));
        let module_symbol = self.get_symbol_of_declaration(node);
        // TODO: can we use `debug_assert!(get_exports_checked().is_none())` here?
        if self
            .get_symbol_links(module_symbol)
            .get_exports_checked()
            .unwrap_or_default()
        {
            return;
        }
        let exports = self.get_exports_of_symbol(module_symbol);
        if let Some(export_equals_symbol) = exports.0.get(&SymbolName::ExportEquals)
            && exports
                .0
                .iter()
                .any(|(item_name, _)| *item_name != SymbolName::ExportEquals)
            && let s = self.binder.symbol(*export_equals_symbol)
            && let Some(decl) = s.get_decl_of_alias_symbol(&self.p).or(s.value_decl)
            && let nq = self.node_query(decl.module())
            && !nq.is_top_level_in_external_module_augmentation(decl)
            && !nq.is_in_js_file(decl)
        {
            let error = errors::AnExportAssignmentCannotBeUsedInAModuleWithOtherExportedElements {
                span: self.p.node(decl).span(),
            };
            self.push_error(Box::new(error));
        }

        let redeclared_exports = exports
            .0
            .iter()
            .filter_map(|(id, symbol)| {
                if matches!(id, SymbolName::ExportStar) {
                    return None;
                }
                let s = self.symbol(*symbol);
                if s.flags
                    .intersects(SymbolFlags::NAMESPACE.union(SymbolFlags::ENUM))
                {
                    return None;
                }
                let decls = s.decls.as_ref()?;
                let exported_declarations_count = decls
                    .iter()
                    .filter(|decl| {
                        let d = self.p.node(**decl);
                        d.is_not_overload() && d.is_not_accessor() && !d.is_interface_decl()
                    })
                    .count();
                if s.flags.contains(SymbolFlags::TYPE_ALIAS) && exported_declarations_count <= 2 {
                    return None;
                }
                if exported_declarations_count <= 1 {
                    return None;
                }
                // TODO: !is_duplicated_common_js_export
                Some(
                    decls
                        .iter()
                        .filter_map(|decl| {
                            let d = self.p.node(*decl);
                            if d.is_not_overload() {
                                Some(*decl)
                            } else {
                                None
                            }
                        })
                        .collect::<Vec<_>>(),
                )
            })
            .flatten()
            .collect::<Vec<_>>();
        for decl in redeclared_exports {
            let (name, span) = match self.p.node(decl) {
                n if n
                    .modifier_flags()
                    .is_some_and(|flags| flags.contains(ast::ModifierFlags::DEFAULT)) =>
                {
                    ("default".to_string(), n.span())
                }
                ast::Node::VarDecl(n) if let ast::BindingKind::Ident(name) = n.name.kind => {
                    (self.atoms.get(name.name).to_string(), n.span)
                }
                ast::Node::ObjectBindingElem(n) => match n.name {
                    ast::ObjectBindingName::Shorthand(n) => {
                        (self.atoms.get(n.name).to_string(), n.span)
                    }
                    ast::ObjectBindingName::Prop { name, .. }
                        if let ast::BindingKind::Ident(name) = name.kind =>
                    {
                        (self.atoms.get(name.name).to_string(), n.span)
                    }
                    _ => unreachable!(),
                },
                ast::Node::ArrayBinding(n) if let ast::BindingKind::Ident(name) = n.name.kind => {
                    (self.atoms.get(name.name).to_string(), n.span)
                }
                n => match n.ident_name() {
                    Some(ident_name) => {
                        (self.atoms.get(ident_name.name).to_string(), ident_name.span)
                    }
                    None => ("default".to_string(), n.span()),
                },
            };
            let error = errors::CannotRedeclareExportedVariableX { span, name };
            self.push_error(Box::new(error));
        }

        self.get_mut_symbol_links(module_symbol)
            .set_exports_checked(true);
    }

    pub(super) fn is_member_of_string_mapping(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
    ) -> bool {
        if target.flags.intersects(TypeFlags::ANY) {
            true
        } else if target
            .flags
            .intersects(TypeFlags::STRING.union(TypeFlags::TEMPLATE_LITERAL))
        {
            self.is_type_assignable_to(source, target)
        } else if target.flags.intersects(TypeFlags::STRING_MAPPING) {
            let mut target = target;
            let mut mapping_stack = Vec::with_capacity(8);
            while let Some(t_string_mapping_ty) = target.kind.as_string_mapping_ty() {
                mapping_stack.push(t_string_mapping_ty.symbol);
                target = t_string_mapping_ty.ty;
            }
            let mapped_source = mapping_stack.into_iter().fold(source, |memo, value| {
                self.get_string_mapping_ty(value, memo)
            });
            mapped_source == source && self.is_member_of_string_mapping(source, target)
        } else {
            false
        }
    }

    fn get_ty_with_facts(&mut self, ty: &'cx ty::Ty<'cx>, include: TypeFacts) -> &'cx ty::Ty<'cx> {
        self.filter_type(ty, |this, t| this.has_type_facts(t, include))
    }

    fn remove_missing_or_undefined_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if self
            .config
            .compiler_options()
            .exact_optional_property_types()
        {
            self.filter_type(ty, |this, t| t != this.missing_ty)
        } else {
            self.get_ty_with_facts(ty, TypeFacts::NE_UNDEFINED)
        }
    }

    fn has_skip_direct_inference_flags(&self, node: &ast::NodeID) -> bool {
        self.node_links
            .get(node)
            .is_some_and(|links| links.get_skip_direct_inference().unwrap_or_default())
    }

    fn enum_number_index_info(&self) -> &'cx ty::IndexInfo<'cx> {
        self.enum_number_index_info.get().unwrap()
    }

    fn any_base_type_index_info(&self) -> &'cx ty::IndexInfo<'cx> {
        self.any_base_type_index_info.get().unwrap()
    }

    fn is_from_inference_block_source(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.symbol()
            .and_then(|s| self.symbol(s).decls.as_ref())
            .is_some_and(|decls| {
                decls
                    .iter()
                    .any(|decl| self.has_skip_direct_inference_flags(decl))
            })
    }

    fn infer_ty_for_homomorphic_map_ty(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
        constraint_ty: &'cx ty::Ty<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        // TODO: cache
        self.create_reverse_mapped_ty(source, target, constraint_ty)
    }

    fn is_const_enum_object_ty(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.get_object_flags().contains(ObjectFlags::ANONYMOUS)
            && ty
                .symbol()
                .is_some_and(|symbol| self.symbol(symbol).flags.contains(SymbolFlags::CONST_ENUM))
    }

    #[inline(always)]
    pub fn ty(&self, id: TyID) -> &'cx ty::Ty<'cx> {
        debug_assert!(id.as_usize() < self.tys.len());
        unsafe { self.tys.get_unchecked(id.as_usize()) }
    }

    #[inline(always)]
    pub fn ty_len(&self) -> usize {
        self.tys.len()
    }

    fn get_constructor_for_ty_args(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        ty_args: Option<&'cx ast::Tys<'cx>>,
        loc: ast::NodeID,
    ) -> impl Iterator<Item = &'cx ty::Sig<'cx>> {
        let ty_arg_count = ty_args.map_or(0, |t| t.list.len());
        let sigs = self.get_signatures_of_type(ty, ty::SigKind::Constructor);
        let is_javascript = self.node_query(loc.module()).is_in_js_file(loc);
        sigs.iter().filter_map(move |sig| {
            let ty_params = self.get_sig_links(sig.id).get_ty_params();
            let min = self.get_min_ty_arg_count(ty_params);
            if (is_javascript || ty_arg_count >= min)
                && match ty_params {
                    Some(ty_params) => ty_arg_count <= ty_params.len(),
                    None => ty_arg_count == 0,
                }
            {
                Some(*sig)
            } else {
                None
            }
        })
    }

    fn get_instantiated_constructors_for_type_arguments(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        ty_args: Option<&'cx ast::Tys<'cx>>,
        loc: ast::NodeID,
    ) -> ty::Sigs<'cx> {
        let sigs = self
            .get_constructor_for_ty_args(ty, ty_args, loc)
            .collect::<Vec<_>>();
        let ty_args = ty_args.map(|t| {
            let ty_args = t
                .list
                .iter()
                .map(|ty| self.get_ty_from_type_node(ty))
                .collect::<Vec<_>>();
            self.alloc(ty_args) as ty::Tys<'cx>
        });
        let sigs = sigs
            .iter()
            .map(|sig| {
                if self.get_sig_links(sig.id).get_ty_params().is_some() {
                    self.get_sig_instantiation(sig, ty_args, false, None)
                } else {
                    sig
                }
            })
            .collect::<Vec<_>>();
        self.alloc(sigs)
    }

    fn get_target_symbol(&mut self, symbol: SymbolID) -> SymbolID {
        if self
            .get_check_flags(symbol)
            .contains(CheckFlags::INSTANTIATED)
        {
            self.transient_symbol_links[symbol.index_as_usize()].expect_target()
        } else {
            symbol
        }
    }

    fn apply_to_parameter_tys(
        &mut self,
        source: &'cx ty::Sig<'cx>,
        target: &'cx ty::Sig<'cx>,
        callback: impl Fn(&mut Self, &'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>),
    ) {
        let source_count = source.get_param_count(self);
        let target_count = target.get_param_count(self);
        let source_rest_ty = source.get_effective_rest_ty(self);
        let target_rest_ty = target.get_effective_rest_ty(self);
        let target_non_rest_count = if target_rest_ty.is_some() {
            target_count - 1
        } else {
            target_count
        };
        let param_count = if source_rest_ty.is_some() {
            target_non_rest_count
        } else {
            usize::min(source_count, target_non_rest_count)
        };
        if let Some(source_this_ty) = self.get_this_ty_of_sig(source)
            && let Some(target_this_ty) = self.get_this_ty_of_sig(target)
        {
            callback(self, source_this_ty, target_this_ty);
        }
        for i in 0..param_count {
            let source_ty = self.get_ty_at_pos(source, i);
            let target_ty = self.get_ty_at_pos(target, i);
            callback(self, source_ty, target_ty);
        }
        if let Some(target_rest_ty) = target_rest_ty {
            let readonly = false;
            let rest_ty = self.get_rest_ty_at_pos(source, param_count, readonly);
            callback(self, rest_ty, target_rest_ty);
        }
    }

    fn get_ty_without_sig(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if ty.kind.is_object() {
            self.resolve_structured_type_members(ty);
            let resolved = self.get_ty_links(ty.id).expect_structured_members();
            if !resolved.ctor_sigs.is_empty() || !resolved.call_sigs.is_empty() {
                let a = self.create_anonymous_ty(
                    ty.symbol(),
                    ObjectFlags::empty(),
                    None,
                    None,
                    None,
                    None,
                );
                let s = self.alloc(ty::StructuredMembers {
                    members: resolved.members,
                    call_sigs: self.empty_array(),
                    ctor_sigs: self.empty_array(),
                    index_infos: self.empty_array(),
                    props: resolved.props,
                });
                let prev = self
                    .ty_links
                    .insert(a.id, TyLinks::default().with_structured_members(s));
                debug_assert!(prev.is_none());
                return a;
            }
        } else if let Some(i) = ty.kind.as_intersection() {
            let tys = i
                .tys
                .iter()
                .map(|ty| self.get_ty_without_sig(ty))
                .collect::<Vec<_>>();
            let tys = self.alloc(tys);
            return self.get_intersection_ty(tys, IntersectionFlags::None, None, None);
        }
        ty
    }

    fn is_const_mapped_ty(&mut self, ty: &'cx ty::MappedTy<'cx>, depth: u8) -> bool {
        self.get_homomorphic_ty_var(ty)
            .is_some_and(|ty_var| self.is_const_ty_variable_worker(ty_var, depth))
    }

    fn is_const_ty_variable_worker(&mut self, ty: &'cx ty::Ty<'cx>, depth: u8) -> bool {
        if depth >= 5 {
            return false;
        }
        use ty::TyKind::*;
        match ty.kind {
            Param(t) => {
                let Some(symbol) = t.symbol else {
                    return false;
                };
                self.symbol(symbol).decls.as_ref().is_some_and(|decls| {
                    decls.iter().any(|decl| {
                        self.p
                            .node(*decl)
                            .modifier_flags()
                            .is_some_and(|ms| ms.contains(ast::ModifierFlags::CONST))
                    })
                })
            }
            Union(ty::UnionTy { tys, .. }) | Intersection(ty::IntersectionTy { tys, .. }) => tys
                .iter()
                .any(|ty| self.is_const_ty_variable_worker(ty, depth)),
            IndexedAccess(ty) => self.is_const_ty_variable_worker(ty.object_ty, depth + 1),
            Cond(_) => self
                .get_constraint_of_cond_ty(ty)
                .is_some_and(|ty| self.is_const_ty_variable_worker(ty, depth + 1)),
            Substitution(ty) => self.is_const_ty_variable_worker(ty.base_ty, depth),
            Object(object_ty) => {
                if let ty::ObjectTyKind::Mapped(m) = object_ty.kind {
                    self.is_const_mapped_ty(m, depth)
                } else if let Some(tup) = object_ty.kind.as_generic_tuple_type() {
                    let tys = self.get_element_tys(ty);
                    tys.iter().enumerate().any(|(i, t)| {
                        tup.element_flags[i].contains(ElementFlags::VARIADIC)
                            && self.is_const_ty_variable_worker(t, depth)
                    })
                } else {
                    false
                }
            }
            _ => false,
        }
    }

    pub fn is_const_ty_variable(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        self.is_const_ty_variable_worker(ty, 0)
    }

    pub(super) fn is_valid_const_assertion_argument(&self, node: ast::NodeID) -> bool {
        let n = self.p.node(node);
        use ast::Node::*;
        match n {
            StringLit(_)
            | NoSubstitutionTemplateLit(_)
            | NumLit(_)
            | BigIntLit(_)
            | BoolLit(_)
            | ArrayLit(_)
            | ObjectLit(_)
            | TemplateExpr(_) => true,
            ParenExpr(n) => self.is_valid_const_assertion_argument(n.expr.id()),
            PrefixUnaryExpr(n) => {
                use ast::ExprKind::*;
                use ast::PrefixUnaryOp::*;
                match n.op {
                    Minus if matches!(n.expr.kind, NumLit(_) | BigIntLit(_)) => true,
                    Plus if matches!(n.expr.kind, NumLit(_)) => true,
                    _ => false,
                }
            }
            PropAccessExpr(ast::PropAccessExpr { expr, .. })
            | EleAccessExpr(ast::EleAccessExpr { expr, .. }) => {
                let expr = ast::Expr::skip_parens(expr);
                let Some(symbol) = expr
                    .is_entity_name_expr()
                    .then(|| self.final_res(expr.id()))
                else {
                    return false;
                };
                self.symbol(symbol).flags.intersects(SymbolFlags::ENUM)
            }
            _ => false,
        }
    }

    fn is_const_context(&mut self, node: ast::NodeID) -> bool {
        let Some(parent) = self.parent(node) else {
            return false;
        };
        let p = self.p.node(parent);
        if p.is_assertion_expr() {
            let ty = match p {
                ast::Node::AsExpr(n) => n.ty,
                _ => unreachable!(),
            };
            ty.is_const_ty_refer()
            // TODO: is_js_doc_type_assertion
        }
        // TODO: is_valid_const_assertion_argument
        // else if self.is_valid_const_assertion_argument(node) {
        //     let ty = self.get_contextual_ty(node, Some(ContextFlags::empty()));
        //     ty.is_some_and(|ty| self.is_const_ty_variable(ty))
        // }
        else if p.is_array_lit() || p.is_paren_expr() || p.is_spread_element() {
            self.is_const_context(parent)
        } else if p.is_object_prop_assignment()
            || p.is_object_shorthand_member()
            || p.is_template_span()
        {
            let parent_parent = self.parent(parent).unwrap();
            self.is_const_context(parent_parent)
        } else {
            false
        }
    }

    fn has_type_facts(&mut self, ty: &'cx ty::Ty<'cx>, mark: TypeFacts) -> bool {
        !self.get_type_facts(ty, mark).is_empty()
    }

    fn get_type_facts(&mut self, ty: &'cx ty::Ty<'cx>, mark: TypeFacts) -> TypeFacts {
        self.get_type_facts_worker(ty, mark) & mark
    }

    fn get_type_facts_worker(
        &mut self,
        mut ty: &'cx ty::Ty<'cx>,
        caller_only_needs: TypeFacts,
    ) -> TypeFacts {
        if ty
            .flags
            .intersects(TypeFlags::INTERSECTION.union(TypeFlags::INSTANTIABLE))
        {
            ty = self
                .get_base_constraint_of_ty(ty)
                .unwrap_or(self.unknown_ty);
        }

        let flags = ty.flags;
        let strict_null_checks = self.config.compiler_options().strict_null_checks();

        if flags.intersects(TypeFlags::STRING.union(TypeFlags::STRING_MAPPING)) {
            if strict_null_checks {
                TypeFacts::STRING_STRICT_FACTS
            } else {
                TypeFacts::STRING_FACTS
            }
        } else if flags.intersects(TypeFlags::STRING_LITERAL.union(TypeFlags::TEMPLATE_LITERAL)) {
            let is_empty = if flags.contains(TypeFlags::STRING_LITERAL)
                && let Some(lit) = ty.kind.as_string_lit()
            {
                lit.val == keyword::IDENT_EMPTY
            } else {
                false
            };

            if strict_null_checks {
                if is_empty {
                    TypeFacts::ZERO_NUMBER_STRICT_FACTS
                } else {
                    TypeFacts::NON_ZERO_NUMBER_STRICT_FACTS
                }
            } else if is_empty {
                TypeFacts::ZERO_NUMBER_FACTS
            } else {
                TypeFacts::NON_ZERO_NUMBER_FACTS
            }
        } else if flags.intersects(TypeFlags::NUMBER.union(TypeFlags::ENUM)) {
            if strict_null_checks {
                TypeFacts::NUMBER_STRICT_FACTS
            } else {
                TypeFacts::NUMBER_FACTS
            }
        } else if let ty::TyKind::NumberLit(lit) = ty.kind {
            let is_zero = lit.is(0.);
            if strict_null_checks {
                if is_zero {
                    TypeFacts::ZERO_NUMBER_STRICT_FACTS
                } else {
                    TypeFacts::NON_ZERO_NUMBER_STRICT_FACTS
                }
            } else if is_zero {
                TypeFacts::ZERO_NUMBER_FACTS
            } else {
                TypeFacts::NON_ZERO_NUMBER_FACTS
            }
        } else if flags.contains(TypeFlags::BIG_INT) {
            if strict_null_checks {
                TypeFacts::BIGINT_STRICT_FACTS
            } else {
                TypeFacts::BIGINT_FACTS
            }
        } else if flags.contains(TypeFlags::BIG_INT_LITERAL) {
            let is_zero = ty.kind.expect_bigint_lit().val == keyword::NUMBER_ZERO;
            match (strict_null_checks, is_zero) {
                (true, true) => TypeFacts::ZERO_BIGINT_STRICT_FACTS,
                (true, false) => TypeFacts::NON_ZERO_BIGINT_STRICT_FACTS,
                (false, true) => TypeFacts::ZERO_BIGINT_FACTS,
                (false, false) => TypeFacts::NON_ZERO_BIGINT_FACTS,
            }
        } else if flags.contains(TypeFlags::BOOLEAN) {
            if strict_null_checks {
                TypeFacts::BOOLEAN_STRICT_FACTS
            } else {
                TypeFacts::BOOLEAN_FACTS
            }
        } else if flags.intersects(TypeFlags::BOOLEAN_LIKE) {
            let is_false = ty == self.false_ty || ty == self.regular_false_ty;
            if strict_null_checks {
                if is_false {
                    TypeFacts::FALSE_STRICT_FACTS
                } else {
                    TypeFacts::TRUE_STRICT_FACTS
                }
            } else if is_false {
                TypeFacts::FALSE_FACTS
            } else {
                TypeFacts::TRUE_FACTS
            }
        } else if flags.contains(TypeFlags::OBJECT) {
            let possible_facts = if strict_null_checks {
                TypeFacts::EMPTY_OBJECT_STRICT_FACTS
                    .union(TypeFacts::FUNCTION_STRICT_FACTS)
                    .union(TypeFacts::OBJECT_STRICT_FACTS)
            } else {
                TypeFacts::EMPTY_OBJECT_FACTS
                    .union(TypeFacts::FUNCTION_FACTS)
                    .union(TypeFacts::OBJECT_FACTS)
            };
            if !caller_only_needs.intersects(possible_facts) {
                return TypeFacts::empty();
            }
            let object_flags = ty.get_object_flags();
            if object_flags.contains(ObjectFlags::ANONYMOUS) && self.is_empty_object_ty(ty) {
                if strict_null_checks {
                    TypeFacts::EMPTY_OBJECT_STRICT_FACTS
                } else {
                    TypeFacts::EMPTY_OBJECT_FACTS
                }
            } else if self.is_fn_object_ty(ty) {
                if strict_null_checks {
                    TypeFacts::FUNCTION_STRICT_FACTS
                } else {
                    TypeFacts::FUNCTION_FACTS
                }
            } else if strict_null_checks {
                TypeFacts::OBJECT_STRICT_FACTS
            } else {
                TypeFacts::OBJECT_FACTS
            }
        } else if flags.contains(TypeFlags::VOID) {
            TypeFacts::VOID_FACTS
        } else if flags.contains(TypeFlags::UNDEFINED) {
            TypeFacts::UNDEFINED_FACTS
        } else if flags.contains(TypeFlags::NULL) {
            TypeFacts::NULL_FACTS
        } else if flags.intersects(TypeFlags::ES_SYMBOL_LIKE) {
            if strict_null_checks {
                TypeFacts::SYMBOL_STRICT_FACTS
            } else {
                TypeFacts::SYMBOL_FACTS
            }
        } else if flags.contains(TypeFlags::NON_PRIMITIVE) {
            if strict_null_checks {
                TypeFacts::OBJECT_STRICT_FACTS
            } else {
                TypeFacts::OBJECT_FACTS
            }
        } else if flags.contains(TypeFlags::NEVER) {
            TypeFacts::empty()
        } else if let Some(u) = ty.kind.as_union() {
            self.reduced_left(
                u.tys,
                |this, facts, t, _| facts.union(this.get_type_facts_worker(t, caller_only_needs)),
                |_, _| unreachable!(),
                Some(TypeFacts::empty()),
                None,
                None,
            )
            .unwrap()
        } else if let Some(i) = ty.kind.as_intersection() {
            // get_intersection_ty_facts
            let ignore_objects = ty.maybe_type_of_kind(TypeFlags::PRIMITIVE);
            let mut ored_facts = TypeFacts::empty();
            let mut anded_facts = TypeFacts::all();
            for t in i.tys {
                if !(ignore_objects && t.flags.contains(TypeFlags::OBJECT)) {
                    let f = self.get_type_facts_worker(t, caller_only_needs);
                    ored_facts |= f;
                    anded_facts &= f;
                }
            }
            ored_facts.intersection(TypeFacts::OR_FACTS_MASK)
                | anded_facts.intersection(TypeFacts::AND_FACTS_MASK)
        } else {
            TypeFacts::UNKNOWN_FACTS
        }
    }

    fn try_get_element_access_name(
        &mut self,
        n: &'cx ast::EleAccessExpr<'cx>,
    ) -> Option<SymbolName> {
        match n.arg.kind {
            ast::ExprKind::StringLit(n) => Some(SymbolName::Atom(n.val)),
            ast::ExprKind::NoSubstitutionTemplateLit(n) => Some(SymbolName::Atom(n.val)),
            ast::ExprKind::NumLit(n) => Some(SymbolName::EleNum(n.val.into())),
            _ if n.arg.is_entity_name_expr() => self.try_get_name_from_entity_name_expr(n.arg),
            _ => None,
        }
    }

    fn try_get_name_from_entity_name_expr(&mut self, n: &'cx ast::Expr<'cx>) -> Option<SymbolName> {
        let (id, symbol) = match n.kind {
            ast::ExprKind::Ident(n) => (n.id, self.final_res(n.id)),
            ast::ExprKind::PropAccess(n) => (
                n.id,
                self.resolve_qualified_name_like::<true, false>(
                    n.expr.id(),
                    n.name,
                    SymbolFlags::VALUE,
                ),
            ),
            _ => unreachable!(),
        };
        if symbol == Symbol::ERR {
            return None;
        }
        let s = self.symbol(symbol);
        if !(self.is_constant_variable(s) || s.flags.contains(SymbolFlags::ENUM_MEMBER)) {
            return None;
        }
        let decl = s.value_decl?;
        let decl_node = self.p.node(decl);
        if let Some(ty) = decl_node.ty_anno().map(|ty| self.get_ty_from_type_node(ty))
            && let Some(name) = self.try_get_name_from_ty(ty)
        {
            return Some(name);
        }

        if decl_node.has_only_expr_init()
            && self.is_block_scoped_name_declared_before_use(decl, id, n.span())
        {
            if let Some(init) = decl_node.initializer() {
                let init_ty = match self.p.node(self.parent(decl).unwrap()) {
                    ast::Node::ArrayBinding(_) => {
                        // TODO:
                        return None;
                    }
                    ast::Node::ObjectBindingElem(_) => {
                        // TODO:
                        return None;
                    }
                    _ => self.get_ty_of_expr(init),
                };
                return self.try_get_name_from_ty(init_ty);
            } else if let Some(enum_member) = decl_node.as_enum_member() {
                return Some(symbol_name_from_enum_member_name(&enum_member.name));
            }
        }

        None
    }

    fn get_accessed_prop_name(&mut self, access: ast::NodeID) -> Option<SymbolName> {
        match self.p.node(access) {
            ast::Node::PropAccessExpr(n) => Some(SymbolName::Atom(n.name.name)),
            ast::Node::EleAccessExpr(n) => self.try_get_element_access_name(n),
            ast::Node::ObjectBindingElem(n) => {
                // let parent = self.parent(access).unwrap();
                // let pat = self.p.node(parent).expect_object_pat();
                self.get_literal_prop_name(&n.name.name())
            }
            ast::Node::ArrayBinding(n) => {
                let parent = self.parent(access).unwrap();
                let pat = self.p.node(parent).expect_array_pat();
                let index = pat
                    .elems
                    .iter()
                    .position(|e| match e.kind {
                        ast::ArrayBindingElemKind::Omit(_) => false,
                        ast::ArrayBindingElemKind::Binding(e) => e.id == n.id,
                    })
                    .unwrap();
                let index = self.atoms.atom(&index.to_string());
                Some(SymbolName::Atom(index))
            }
            ast::Node::ParamDecl(_) => {
                let parent = self.parent(access).unwrap();
                let params = self.p.node(parent).params().unwrap();
                Some(param_index_in_parameter_list(access, params))
            }
            _ => None,
        }
    }

    fn get_literal_prop_name(&mut self, name: &ast::PropNameKind<'cx>) -> Option<SymbolName> {
        let ty = self.get_literal_ty_from_prop_name(name);
        match ty.kind {
            ty::TyKind::StringLit(lit) => Some(SymbolName::Atom(lit.val)),
            ty::TyKind::NumberLit(lit) => Some(SymbolName::EleNum(lit.val)),
            ty::TyKind::BigIntLit(_litt) => todo!(),
            _ => None,
        }
    }

    fn get_ty_of_prop_or_index_sig_of_ty(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
        name: SymbolName,
    ) -> Option<&'cx ty::Ty<'cx>> {
        if let Some(prop) = self.get_ty_of_prop_of_ty(ty, name) {
            return Some(prop);
        }
        let prop_ty = self.get_applicable_index_info_for_name(ty, name)?;
        Some(self.add_optionality::<true>(prop_ty.val_ty, true))
    }

    fn extract_tys_of_kind(&mut self, ty: &'cx ty::Ty<'cx>, kind: TypeFlags) -> &'cx ty::Ty<'cx> {
        self.filter_type(ty, |_, t| t.flags.intersects(kind))
    }

    fn exclude_props(
        &self,
        props: &[SymbolID],
        excludes: &FxHashSet<SymbolName>,
    ) -> impl Iterator<Item = SymbolID> {
        props.iter().filter_map(|prop| {
            let name = self.symbol(*prop).name;
            if excludes.contains(&name) {
                None
            } else {
                Some(*prop)
            }
        })
    }

    fn insert_union_constituent_map(
        &mut self,
        union_ty: &'cx ty::Ty<'cx>,
        map_by_key_prop: FxHashMap<&'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>>,
    ) {
        debug_assert!(union_ty.kind.is_union());
        let prev = self
            .union_ty_constituent_map
            .insert(union_ty.id, map_by_key_prop);
        debug_assert!(prev.is_none());
    }

    fn get_union_constituent_map(
        &mut self,
        union_ty: &'cx ty::Ty<'cx>,
    ) -> Option<&FxHashMap<&'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>>> {
        debug_assert!(union_ty.kind.is_union());
        self.union_ty_constituent_map.get(&union_ty.id)
    }

    fn replace_primitives_with_literals(
        &mut self,
        ty_with_primitives: &'cx ty::Ty<'cx>,
        ty_with_literals: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        if ty_with_primitives.maybe_type_of_kind(
            TypeFlags::STRING
                .union(TypeFlags::TEMPLATE_LITERAL)
                .union(TypeFlags::NUMBER)
                .union(TypeFlags::BIG_INT),
        ) && ty_with_literals.maybe_type_of_kind(
            TypeFlags::STRING_LITERAL
                .union(TypeFlags::TEMPLATE_LITERAL)
                .union(TypeFlags::STRING_MAPPING)
                .union(TypeFlags::NUMBER_LITERAL)
                .union(TypeFlags::BIG_INT_LITERAL),
        ) {
            self.map_ty(
                ty_with_primitives,
                |this, t| {
                    Some(if t.flags.contains(TypeFlags::STRING) {
                        this.extract_tys_of_kind(
                            ty_with_literals,
                            TypeFlags::STRING
                                .union(TypeFlags::STRING_LITERAL)
                                .union(TypeFlags::TEMPLATE_LITERAL)
                                .union(TypeFlags::STRING_MAPPING),
                        )
                    } else if t.is_pattern_lit_ty()
                        && !ty_with_literals.maybe_type_of_kind(
                            TypeFlags::STRING
                                .union(TypeFlags::TEMPLATE_LITERAL)
                                .union(TypeFlags::STRING_MAPPING),
                        )
                    {
                        this.extract_tys_of_kind(ty_with_literals, TypeFlags::STRING_LITERAL)
                    } else if t.flags.contains(TypeFlags::NUMBER) {
                        this.extract_tys_of_kind(
                            ty_with_literals,
                            TypeFlags::NUMBER.union(TypeFlags::NUMBER_LITERAL),
                        )
                    } else if t.flags.contains(TypeFlags::BIG_INT) {
                        this.extract_tys_of_kind(
                            ty_with_literals,
                            TypeFlags::BIG_INT.union(TypeFlags::BIG_INT_LITERAL),
                        )
                    } else {
                        t
                    })
                },
                false,
            )
            .unwrap()
        } else {
            ty_with_primitives
        }
    }

    fn check_ty_param_lists_identical(&mut self, symbol: SymbolID) {
        let s = self.binder.symbol(symbol);
        let Some(decls) = s.decls.as_ref() else {
            return;
        };
        if decls.len() <= 1 {
            return;
        }
        if self
            .get_symbol_links(symbol)
            .get_ty_params_checked()
            .unwrap_or_default()
        {
            return;
        }
        self.get_mut_symbol_links(symbol)
            .set_ty_params_checked(true);
        let s = self.binder.symbol(symbol);
        let decls: Vec<ast::NodeID> = s
            .decls
            .as_ref()
            .unwrap()
            .iter()
            .filter_map(|&decl| {
                let n = self.p.node(decl);
                matches!(n, ast::Node::ClassDecl(_) | ast::Node::InterfaceDecl(_)).then_some(decl)
            })
            .collect();
        let ty = self.get_declared_ty_of_symbol(symbol);
        let Some(i) = ty.as_class_or_interface_ty() else {
            unreachable!()
        };
        if !self.are_ty_params_identical(
            &decls,
            i.local_ty_params,
            Self::get_effective_ty_param_decls,
        ) {
            let s = self.binder.symbol(symbol);
            for decl in decls {
                let decl_name = self.p.node(decl).name().unwrap();
                let error = errors::AllDeclarationsOfXMustHaveIdenticalTypeParameters {
                    span: decl_name.span(),
                    name: s.name.to_string(&self.atoms),
                };
                self.diags.push(bolt_ts_errors::Diag {
                    inner: Box::new(error),
                });
            }
        }
    }

    fn are_ty_params_identical(
        &mut self,
        decls: &[ast::NodeID],
        target_params: Option<ty::Tys<'cx>>,
        get_ty_param_decl: impl FnOnce(&Self, ast::NodeID) -> ast::TyParams<'cx> + Copy,
    ) -> bool {
        let max_ty_argument_count = target_params.map_or(0, |target_params| target_params.len());
        let min_ty_argument_count = self.get_min_ty_arg_count(target_params);
        for decl in decls {
            let source_params = get_ty_param_decl(self, *decl);
            let num_ty_params = source_params.len();
            if num_ty_params < min_ty_argument_count || num_ty_params > max_ty_argument_count {
                return false;
            }
            for i in 0..num_ty_params {
                let source = source_params[i];
                let Some(target) = target_params.map(|target_params| target_params[i]) else {
                    continue;
                };
                let target_param_ty = target.kind.expect_param();
                let Some(target_param_ty_symbol) = target_param_ty.symbol else {
                    unreachable!()
                };
                if source.name.name != self.symbol(target_param_ty_symbol).name.expect_atom() {
                    return false;
                }
                if let Some(source_constraint) = self.get_effective_constraint_of_ty_param(source)
                    && let source_constraint = self.get_ty_from_type_node(source_constraint)
                    && let Some(target_constraint) = self.get_constraint_of_ty_param(target)
                    && !self.is_type_identical_to(source_constraint, target_constraint)
                {
                    return false;
                }

                if let Some(source_default) = source.default.map(|t| self.get_ty_from_type_node(t))
                    && let Some(target_default) = self.get_default_ty_from_ty_param(target)
                    && !self.is_type_identical_to(source_default, target_default)
                {
                    return false;
                }
            }
        }

        true
    }

    fn is_exhaustive_switch_stmt(&mut self, n: &'cx ast::SwitchStmt<'cx>) -> bool {
        let id = n.id;
        match self.get_node_links(id).get_is_exhaustive() {
            Some(ExhaustiveState::True) => return true,
            Some(ExhaustiveState::False) => return false,
            Some(ExhaustiveState::Computing) => {
                // Mimic TS: during recursion treat as non-exhaustive without overwriting state.
                return false;
            }
            None => {}
        }
        self.get_mut_node_links(id)
            .set_is_exhaustive(ExhaustiveState::Computing);
        let exhaustive = self.compute_exhaustive_switch_stmt(n);
        self.get_mut_node_links(id)
            .override_is_exhaustive(if exhaustive {
                ExhaustiveState::True
            } else {
                ExhaustiveState::False
            });
        exhaustive
    }

    fn get_switch_clause_ty_of_witnesses(
        &mut self,
        n: &'cx ast::SwitchStmt<'cx>,
    ) -> Option<Vec<Option<bolt_ts_atom::Atom>>> {
        if n.case_block.clauses.iter().any(|clause| match clause {
            ast::CaseOrDefaultClause::Case(n) => !n.expr.is_string_lit_like(),
            ast::CaseOrDefaultClause::Default(_) => false,
        }) {
            return None;
        }
        let mut witnesses = vec![];
        for clause in n.case_block.clauses {
            let text = match clause {
                ast::CaseOrDefaultClause::Case(n) => match n.expr.kind {
                    ast::ExprKind::StringLit(n) => Some(n.val),
                    ast::ExprKind::NoSubstitutionTemplateLit(n) => Some(n.val),
                    _ => unreachable!(),
                },
                ast::CaseOrDefaultClause::Default(_) => None,
            };
            if let Some(text) = text
                && !witnesses.contains(&Some(text))
            {
                witnesses.push(Some(text));
            } else {
                witnesses.push(None);
            }
        }
        Some(witnesses)
    }

    fn compute_exhaustive_switch_stmt(&mut self, n: &'cx ast::SwitchStmt<'cx>) -> bool {
        if let ast::ExprKind::Typeof(expr) = n.expr.kind {
            let Some(witnesses) = self.get_switch_clause_ty_of_witnesses(n) else {
                return false;
            };
            let operand_constraint = {
                let ty = self.check_expression_cached(expr.expr, None);
                self.get_base_constraint_or_ty(ty)
            };
            let not_equal_facts = self.get_not_equal_facts_from_ty_of_switch(0, 0, &witnesses);
            if operand_constraint.flags.contains(TypeFlags::ANY_OR_UNKNOWN) {
                (TypeFacts::ALL_TYPEOF_NE & not_equal_facts) == TypeFacts::ALL_TYPEOF_NE
            } else {
                !self.some_type(operand_constraint, |this, t| {
                    this.get_ty_facts(t, not_equal_facts) == not_equal_facts
                })
            }
        } else {
            let ty = self.check_expression_cached(n.expr, None);
            let ty = self.get_base_constraint_or_ty(ty);
            if !ty.is_literal_ty() {
                return false;
            }

            let switch_tys = self.get_switch_clause_tys(n);
            if switch_tys.is_empty()
                || switch_tys
                    .iter()
                    .any(|ty| ty.is_neither_unit_ty_nor_never())
            {
                false
            } else {
                let ty = self
                    .map_ty(
                        ty,
                        |this, t| Some(this.get_regular_ty_of_literal_ty(t)),
                        false,
                    )
                    .unwrap();
                self.each_ty_contained_in(ty, switch_tys)
            }
        }
    }

    fn get_ty_of_switch_clause(
        &mut self,
        n: &'cx ast::CaseOrDefaultClause<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        match n {
            ast::CaseOrDefaultClause::Case(n) => {
                let ty = self.get_ty_of_expr(n.expr);
                self.get_regular_ty_of_literal_ty(ty)
            }
            ast::CaseOrDefaultClause::Default(_) => self.never_ty,
        }
    }

    pub(super) fn get_switch_clause_tys(&mut self, n: &'cx ast::SwitchStmt<'cx>) -> ty::Tys<'cx> {
        if let Some(tys) = self.get_node_links(n.id).get_switch_tys() {
            return tys;
        }
        let tys = n
            .case_block
            .clauses
            .iter()
            .map(|clause| self.get_ty_of_switch_clause(clause))
            .collect::<Vec<_>>();
        let tys = self.alloc(tys);
        self.get_mut_node_links(n.id).set_switch_tys(tys);
        tys
    }

    fn get_not_equal_facts_from_ty_of_switch(
        &self,
        start: usize,
        end: usize,
        witnesses: &[Option<bolt_ts_atom::Atom>],
    ) -> TypeFacts {
        let mut facts = TypeFacts::empty();
        for i in 0..witnesses.len() {
            let witness = if i < start || i >= end {
                witnesses[i]
            } else {
                continue;
            };
            if let Some(witness) = witness {
                facts |= typeof_ne_facts(witness).unwrap_or(TypeFacts::TYPEOF_NE_HOST_OBJECT);
            }
        }

        facts
    }

    fn remove_ty(&mut self, ty: &'cx ty::Ty<'cx>, target_ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        self.filter_type(ty, |_, t| t != target_ty)
    }

    fn remove_missing_ty(&mut self, ty: &'cx ty::Ty<'cx>, is_optional: bool) -> &'cx ty::Ty<'cx> {
        if is_optional
            && self
                .config
                .compiler_options()
                .exact_optional_property_types()
        {
            self.remove_ty(ty, self.missing_ty)
        } else {
            ty
        }
    }

    fn contains_missing_ty(&self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty == self.missing_ty
            || ty
                .kind
                .as_union()
                .is_some_and(|u| u.tys[0] == self.missing_ty)
    }

    fn remove_from_each(&mut self, tys: &mut [&'cx ty::Ty<'cx>], flags: TypeFlags) {
        for ty in tys {
            *ty = self.filter_type(ty, |_, t| !t.flags.intersects(flags));
        }
    }

    fn get_apparent_mapped_ty_keys(
        &mut self,
        name_ty: &'cx ty::Ty<'cx>,
        target_ty: &'cx ty::MappedTy<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let modifiers_ty = {
            let t = self.get_modifiers_ty_from_mapped_ty(target_ty);
            self.get_apparent_ty(t)
        };
        let mut mapped_keys = vec![];
        self.for_each_mapped_ty_prop_key_ty_and_index_sig_key_ty(
            modifiers_ty,
            TypeFlags::STRING_OR_NUMBER_LITERAL_OR_UNIQUE,
            false,
            |this, t| {
                let source = this.get_ty_param_from_mapped_ty(target_ty);
                let mapper = this.append_ty_mapping(target_ty.mapper, source, t);
                let t = this.instantiate_ty_worker(name_ty, mapper);
                mapped_keys.push(t);
            },
        );
        self.get_union_ty::<false>(
            &mapped_keys,
            ty::UnionReduction::Lit,
            None,
            None,
            None,
            None,
        )
    }

    fn is_weak_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        if ty.flags.contains(TypeFlags::OBJECT) {
            self.resolve_structured_type_members(ty);
            let s = self.get_ty_links(ty.id).expect_structured_members();
            s.call_sigs.is_empty()
                && s.ctor_sigs.is_empty()
                && s.index_infos.is_empty()
                && !s.props.is_empty()
                && s.props
                    .iter()
                    .all(|prop| self.symbol(*prop).flags.contains(SymbolFlags::OPTIONAL))
        } else {
            match ty.kind {
                ty::TyKind::Substitution(ty) => self.is_weak_ty(ty.base_ty),
                ty::TyKind::Intersection(i) => i.tys.iter().all(|ty| self.is_weak_ty(ty)),
                _ => false,
            }
        }
    }

    fn get_single_base_for_non_augmenting_subtype(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
    ) -> Option<&'cx ty::Ty<'cx>> {
        let links = self.get_ty_links(ty.id);
        if links.get_identical_base_ty_constraint().is_some() {
            return links.get_cached_equivalent_base_ty();
        }
        self.get_mut_ty_links(ty.id)
            .set_identical_base_ty_constraint(true);
        // TODO: tuple
        let reference_ty = ty.kind.as_object_reference()?;
        let target = reference_ty.target;
        let target_i = target.as_class_or_interface_ty()?;
        if target.get_object_flags().contains(ObjectFlags::CLASS)
            && let Some(base_ty_node) = self.get_base_type_node_of_class(ty)
            && !matches!(
                base_ty_node.expr.kind,
                ast::ExprKind::Ident(_) | ast::ExprKind::PropAccess(_)
            )
        {
            return None;
        }
        let bases = self.get_base_tys(target);
        if bases.len() != 1 {
            return None;
        }
        let target_i_symbol = target_i.symbol.unwrap();
        if !self.get_members_of_symbol(target_i_symbol).0.is_empty() {
            return None;
        }
        let len = target_i.ty_params.map(|ty_params| ty_params.len());
        let type_arguments = self.get_ty_arguments(ty);
        let mut instantiated_base = if let Some(len) = len
            && len > 0
        {
            let type_arguments = &type_arguments[0..len];
            let mapper = self.create_ty_mapper(target_i.ty_params.unwrap(), type_arguments);
            self.instantiate_ty_worker(bases[0], mapper)
        } else {
            bases[0]
        };

        if type_arguments.len() > len.unwrap_or(0) {
            let last = type_arguments.last().copied();
            instantiated_base = self.get_type_with_this_argument::<false>(instantiated_base, last);
        }

        self.get_mut_ty_links(ty.id)
            .set_cached_equivalent_base_ty(instantiated_base);
        Some(instantiated_base)
    }

    fn check_generator_instantiation_assignability_to_return_ty(
        &mut self,
        return_ty: &'cx ty::Ty<'cx>,
        fn_flags: FnFlags,
        error_node: Option<ast::NodeID>,
    ) -> bool {
        let is_async = fn_flags.contains(FnFlags::ASYNC);
        let generator_yield_ty = self
            .get_iteration_ty_of_generator_fn_return_ty(
                IterationTypeKind::Yield,
                return_ty,
                is_async,
            )
            .unwrap_or(self.any_ty);
        let generator_return_ty = self
            .get_iteration_ty_of_generator_fn_return_ty(
                IterationTypeKind::Return,
                return_ty,
                is_async,
            )
            .unwrap_or(generator_yield_ty);
        let generator_next_ty = self
            .get_iteration_ty_of_generator_fn_return_ty(
                IterationTypeKind::Next,
                return_ty,
                is_async,
            )
            .unwrap_or(self.unknown_ty);
        let generator_instantiation = self.create_generator_ty(
            generator_yield_ty,
            generator_return_ty,
            generator_next_ty,
            is_async,
        );
        self.check_type_assignable_to(
            generator_instantiation,
            return_ty,
            error_node,
            NOOP_HEADING_ERROR,
        )
    }

    fn get_awaited_ty_of_promise(&mut self, ty: &'cx ty::Ty<'cx>) -> Option<&'cx ty::Ty<'cx>> {
        let promised_ty = self.get_promised_ty_of_promise(ty)?;
        self.get_awaited_ty(promised_ty, None, NOOP_HEADING_ERROR)
    }

    fn include_undefined_in_index_sig(&mut self, ty: &'cx ty::Ty<'cx>) -> &'cx ty::Ty<'cx> {
        if self.config.compiler_options().no_unchecked_indexed_access() {
            let tys = [ty, self.missing_ty];
            self.get_union_ty::<false>(&tys, ty::UnionReduction::Lit, None, None, None, None)
        } else {
            ty
        }
    }

    fn is_ty_reference_with_generic_arguments(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        ty.is_non_deferred_ty_reference()
            && self.get_ty_arguments(ty).iter().any(|t| {
                t.flags.contains(TypeFlags::TYPE_PARAMETER)
                    || self.is_ty_reference_with_generic_arguments(t)
            })
    }

    fn is_string_index_sig_only_ty(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        if ty.flags.contains(TypeFlags::OBJECT)
            && !self.is_generic_mapped_ty(ty)
            && self.get_props_of_ty(ty).is_empty()
            && self.get_index_infos_of_ty(ty).len() == 1
            && self.get_index_info_of_ty(ty, self.string_ty).is_some()
        {
            true
        } else if let Some(tys) = ty.kind.tys_of_union_or_intersection() {
            tys.iter().all(|t| self.is_string_index_sig_only_ty(t))
        } else {
            false
        }
    }

    fn is_type_equality_comparable_to(
        &mut self,
        source: &'cx ty::Ty<'cx>,
        target: &'cx ty::Ty<'cx>,
    ) -> bool {
        target.flags.intersects(TypeFlags::NULLABLE)
            || self.is_type_related_to(source, target, self::relation::RelationKind::Comparable)
    }

    fn alloc<T>(&self, value: T) -> &'cx T {
        self.arena.alloc(value)
    }

    fn create_empty_object_ty_from_string_literal(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        let mut members = SymbolTable::new(0);
        self.for_each_ty(ty, |this, t| {
            if !t.flags.contains(TypeFlags::STRING_LITERAL) {
                return;
            }
            let Some(s) = t.kind.as_string_lit() else {
                unreachable!()
            };
            let links = SymbolLinks::default().with_ty(this.any_ty);
            let mut declarations = None;
            let mut value_declaration = None;
            if let Some(symbol) = t.symbol() {
                let s = this.symbol(symbol);
                declarations = s.decls.clone();
                value_declaration = s.value_decl;
            }
            let literal_prop = this.create_transient_symbol(
                SymbolName::Atom(s.val),
                SymbolFlags::PROPERTY | SymbolFlags::TRANSIENT,
                links,
                declarations,
                value_declaration,
                None,
            );
            members.0.insert(SymbolName::Atom(s.val), literal_prop);
        });
        let members = self.alloc(members.0);
        let index_infos = if ty.flags.contains(TypeFlags::STRING) {
            self.alloc([self.alloc(ty::IndexInfo {
                symbol: Symbol::ERR,
                key_ty: self.string_ty,
                val_ty: self.empty_object_ty(),
                is_readonly: false,
                declaration: None,
            })])
        } else {
            self.empty_array()
        };
        self.create_anonymous_ty_with_resolved(
            None,
            ObjectFlags::OBJECT_LITERAL,
            members,
            self.empty_array(),
            self.empty_array(),
            index_infos,
            None,
            None,
        )
    }

    fn parse_valid_bigint(&mut self, ty: &'cx ty::StringLitTy<'cx>) -> (bool, Atom) {
        let str = self.atoms.get(ty.val);
        let neg = str.starts_with('-');
        let str = if neg { &str[1..] } else { str };
        let str = parse_pseudo_bigint(str);
        let atom = self.atoms.atom(&str);
        (neg, atom)
    }

    fn parse_bigint_literal_ty(&mut self, ty: &'cx ty::StringLitTy<'cx>) -> &'cx ty::Ty<'cx> {
        let (neg, val) = self.parse_valid_bigint(ty);
        self.get_bigint_literal_type(neg, val)
    }

    fn is_bigint_equal_to_str(
        &self,
        bigint: &'cx ty::BigIntLitTy<'cx>,
        str: &'cx ty::StringLitTy<'cx>,
    ) -> bool {
        let str_val = self.atoms.get(str.val);
        if bigint.neg {
            if str_val.starts_with('-') {
                &str_val[1..] == self.atoms.get(bigint.val)
            } else {
                false
            }
        } else if str_val.starts_with('-') {
            false
        } else {
            str_val == self.atoms.get(bigint.val)
        }
    }

    fn check_expression_for_mutable_location_with_contextual_type(
        &mut self,
        next: &'cx ast::Expr<'cx>,
        source_prop_ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        self.push_type_context::<false>(next.id(), Some(source_prop_ty));
        let result =
            self.check_expression_for_mutable_location::<false>(next, Some(CheckMode::CONTEXTUAL));
        self.pop_type_context();
        result
    }

    fn find_matching_discriminant_ty(
        &mut self,
        s: &'cx ty::Ty<'cx>,
        t: &'cx ty::Ty<'cx>,
        is_related_to: impl Fn(&mut Self, &'cx ty::Ty<'cx>, &'cx ty::Ty<'cx>) -> Ternary,
    ) -> Option<&'cx ty::Ty<'cx>> {
        if t.flags.contains(TypeFlags::UNION)
            && s.flags
                .intersects(TypeFlags::INTERSECTION.union(TypeFlags::OBJECT))
        {
            if let Some(matching) = self.get_matching_union_constituent_for_ty(t, s) {
                return Some(matching);
            }
            let source_props = self.get_props_of_ty(s);
            if !source_props.is_empty() {
                let source_props_filtered = self.find_discriminant_props(source_props, t);
                if !source_props_filtered.is_empty() {
                    let discriminators = source_props_filtered
                        .iter()
                        .map(|&p| {
                            let name = self.symbol(p).name;
                            let f = move |this: &mut Self| this.get_type_of_symbol(p);
                            (f, name)
                        })
                        .collect::<Vec<_>>();
                    let discriminant = self.discriminate_ty_by_discriminable_items(
                        t,
                        &discriminators,
                        is_related_to,
                    );
                    if discriminant != t {
                        return Some(discriminant);
                    }
                }
            }
        }

        None
    }

    fn filter_primitives_if_contains_non_primitive(
        &mut self,
        ty: &'cx ty::Ty<'cx>,
    ) -> &'cx ty::Ty<'cx> {
        debug_assert!(ty.kind.is_union());
        if ty.maybe_type_of_kind(TypeFlags::NON_PRIMITIVE)
            && let result = self.filter_type(ty, |_, t| !t.flags.contains(TypeFlags::PRIMITIVE))
            && result.flags.contains(TypeFlags::NEVER)
        {
            result
        } else {
            ty
        }
    }

    fn check_exports_on_merged_decls(&mut self, id: ast::NodeID) {
        debug_assert!(self.p.node(id).is_declaration());

        let symbol = match self.get_local_symbol_of_decl(id) {
            Some(symbol) => symbol,
            None => {
                let symbol = self.get_symbol_of_declaration(id);
                if self.binder.symbol(symbol).export_symbol.is_none() {
                    return;
                };
                symbol
            }
        };

        if let Some(checked) = self
            .get_symbol_links(symbol)
            .get_is_exports_on_merged_declaration_checked()
        {
            debug_assert!(checked);
            return;
        }
        self.get_mut_symbol_links(symbol)
            .set_is_exports_on_merged_declaration_checked(true);

        let node = self.p.node(id);
        let s = self.binder.symbol(symbol);
        if s.get_declaration_of_kind(|n| node.is_same_kind(&self.p.node(n)))
            .is_none()
        {
            return;
        }
        let Some(decls) = s.decls.clone() else {
            unreachable!()
        };

        let mut exported_declaration_spaces = DeclarationSpaces::empty();
        let mut non_exported_declaration_spaces = DeclarationSpaces::empty();
        let mut default_exported_declaration_spaces = DeclarationSpaces::empty();
        for &decl in &decls {
            let declaration_space = self.get_declaration_spaces(decl);
            let effective_declaration_flags = self.get_effective_declaration_flags(
                decl,
                ast::ModifierFlags::EXPORT.union(ast::ModifierFlags::DEFAULT),
            );
            if effective_declaration_flags.contains(ast::ModifierFlags::EXPORT) {
                if effective_declaration_flags.contains(ast::ModifierFlags::DEFAULT) {
                    default_exported_declaration_spaces |= declaration_space;
                } else {
                    exported_declaration_spaces |= declaration_space;
                }
            } else {
                non_exported_declaration_spaces |= declaration_space;
            }
        }

        let non_default_exported_declaration_spaces =
            exported_declaration_spaces | non_exported_declaration_spaces;
        let common_declaration_spaces_for_exports_and_locals =
            exported_declaration_spaces & non_exported_declaration_spaces;
        let common_declaration_spaces_for_exports_and_non_exports =
            default_exported_declaration_spaces & non_default_exported_declaration_spaces;

        if !common_declaration_spaces_for_exports_and_locals.is_empty()
            || !common_declaration_spaces_for_exports_and_non_exports.is_empty()
        {
            for &decl in &decls {
                // TODO: cache?
                let declaration_spaces = self.get_declaration_spaces(decl);
                if declaration_spaces
                    .intersects(common_declaration_spaces_for_exports_and_non_exports)
                {
                    let name = self.p.node(decl).name().unwrap();
                    let error = errors::MergedDeclarationCannotIncludeADefaultExportDeclarationConsiderAddingASeparateExportDefaultDeclarationInstead {
                        span: name.span(),
                        decl: name.to_string(&self.atoms),
                    };
                    self.push_error(Box::new(error));
                } else if declaration_spaces
                    .intersects(common_declaration_spaces_for_exports_and_locals)
                {
                    let name = self.p.node(decl).name().unwrap();
                    let error = errors::IndividualDeclarationsInMergedDeclarationMustBeAllExportedOrAllLocal {
                        span: name.span(),
                        decl: name.to_string(&self.atoms),
                    };
                    self.push_error(Box::new(error));
                }
            }
        }
    }

    fn get_declaration_spaces(&mut self, node: ast::NodeID) -> DeclarationSpaces {
        use ast::Node::*;
        let get_declaration_spaces_from_alias = |this: &mut Self, node: ast::NodeID| {
            let mut result = DeclarationSpaces::empty();
            let symbol = this.get_symbol_of_declaration(node);
            let target = this.resolve_alias(symbol);
            if let Some(decls) = this.symbol(target).decls.as_ref() {
                for decl in decls.clone() {
                    result |= this.get_declaration_spaces(decl);
                }
            }
            result
        };
        match self.p.node(node) {
            InterfaceDecl(_) | TypeAliasDecl(_) => {
                // TODO: jsDoc
                DeclarationSpaces::EXPORT_TYPE
            }
            NestedModuleDecl(n) => {
                if self
                    .node_query(node.module())
                    .get_module_instance_state_worker(n.block.module_block(), |n, _| self.parent(n))
                    != ModuleInstanceState::NonInstantiated
                {
                    DeclarationSpaces::EXPORT_NAMESPACE.union(DeclarationSpaces::EXPORT_VALUE)
                } else {
                    DeclarationSpaces::EXPORT_NAMESPACE
                }
            }
            BlockModuleDecl(n) => {
                if n.is_ambient()
                    || self
                        .node_query(node.module())
                        .get_module_instance_state(n.block, |n, _| self.parent(n))
                        != ModuleInstanceState::NonInstantiated
                {
                    DeclarationSpaces::EXPORT_NAMESPACE.union(DeclarationSpaces::EXPORT_VALUE)
                } else {
                    DeclarationSpaces::EXPORT_NAMESPACE
                }
            }
            ClassDecl(_) | EnumDecl(_) | EnumMember(_) => {
                DeclarationSpaces::EXPORT_TYPE.union(DeclarationSpaces::EXPORT_VALUE)
            }
            Program(_) => DeclarationSpaces::EXPORT_TYPE
                .union(DeclarationSpaces::EXPORT_VALUE)
                .union(DeclarationSpaces::EXPORT_NAMESPACE),
            ExportAssign(n) => {
                if !n.expr.is_entity_name_expr() {
                    DeclarationSpaces::EXPORT_VALUE
                } else {
                    get_declaration_spaces_from_alias(self, n.expr.id())
                }
            }
            BinExpr(n) => {
                if !n.right.is_entity_name_expr() {
                    DeclarationSpaces::EXPORT_VALUE
                } else {
                    get_declaration_spaces_from_alias(self, n.right.id())
                }
            }
            ImportEqualsDecl(_) | NsImport(_) | ImportClause(_) => {
                get_declaration_spaces_from_alias(self, node)
            }
            VarDecl(_)
            | ObjectBindingElem(_)
            | ArrayBinding(_)
            | FnDecl(_)
            | ImportShorthandSpec(_)
            | ImportNamedSpec(_)
            | Ident(_) => DeclarationSpaces::EXPORT_VALUE,
            MethodSignature(_) | PropSignature(_) => DeclarationSpaces::EXPORT_TYPE,
            _ => unreachable!(),
        }
    }

    fn get_declaring_class(&mut self, prop: SymbolID) -> Option<&'cx ty::Ty<'cx>> {
        let s = self.symbol(prop);
        if let Some(parent) = s.parent
            && let p = self.symbol(parent)
            && p.flags.contains(SymbolFlags::CLASS)
        {
            let p = self.get_parent_of_symbol(prop).unwrap();
            Some(self.get_declared_ty_of_symbol(p))
        } else {
            None
        }
    }

    fn is_mapped_ty_generic_indexed_access(&mut self, ty: &'cx ty::Ty<'cx>) -> bool {
        let Some(indexed_access_ty) = ty.kind.as_indexed_access() else {
            return false;
        };
        self.is_mapped_ty_generic_indexed_access_worker(indexed_access_ty)
    }

    fn is_mapped_ty_generic_indexed_access_worker(
        &mut self,
        indexed_access_ty: &'cx ty::IndexedAccessTy<'cx>,
    ) -> bool {
        let object_ty = indexed_access_ty.object_ty;
        if !object_ty.get_object_flags().contains(ObjectFlags::MAPPED) {
            return false;
        };
        let object_mapped_ty = object_ty.kind.expect_object_mapped();
        !self.is_generic_mapped_ty(object_ty)
            && self.is_generic_index_ty(indexed_access_ty.index_ty)
            && !object_mapped_ty
                .decl
                .get_modifiers()
                .contains(ast::MappedTyModifiers::EXCLUDE_OPTIONAL)
            && object_mapped_ty.decl.name_ty.is_none()
    }

    fn is_auto_typed_property(&self, symbol: SymbolID) -> bool {
        self.symbol(symbol)
            .value_decl
            .is_some_and(|n| self.is_auto_typed_property_worker(n))
    }

    fn is_auto_typed_property_worker(&self, value_declaration: ast::NodeID) -> bool {
        let n = self.p.node(value_declaration);
        let Some(n) = n.as_class_prop_elem() else {
            return false;
        };
        n.ty.is_none() && n.init.is_none() && {
            self.config.compiler_options().no_implicit_any()
                || self
                    .node_query(value_declaration.module())
                    .is_in_js_file(value_declaration)
        }
    }

    fn is_constant_reference(&mut self, node: ast::NodeID) -> bool {
        match self.p.node(node) {
            ast::Node::ThisExpr(_) => true,
            ast::Node::Ident(n) if !self.node_query(n.id.module()).is_this_in_type_query(n.id) => {
                let symbol = self.final_res(n.id);
                let s = self.symbol(symbol);
                self.is_constant_variable(s)
                    || (self.is_parameter_or_mutable_local_variable(s)
                        && !self.is_symbol_assigned(symbol))
                    || {
                        self.symbol(symbol)
                            .value_decl
                            .is_some_and(|n| self.p.node(n).is_fn_expr())
                    }
            }
            ast::Node::PropAccessExpr(ast::PropAccessExpr { id, expr, .. })
            | ast::Node::EleAccessExpr(ast::EleAccessExpr { id, expr, .. }) => {
                self.is_constant_reference(expr.id()) && {
                    self.get_node_links(*id)
                        .get_resolved_symbol()
                        .is_some_and(|s| self.is_readonly_symbol(s))
                }
            }
            ast::Node::ObjectPat(ast::ObjectPat { id, .. })
            | ast::Node::ArrayPat(ast::ArrayPat { id, .. }) => {
                let p = self.parent(*id).unwrap();
                let nq = self.node_query(p.module());
                let root_declaration_id = nq.get_root_decl(p);
                let root_declaration = self.p.node(root_declaration_id);
                if let Some(p) = root_declaration.as_param_decl() {
                    !self.is_some_symbol_assigned(&p.name.kind)
                } else if nq.is_catch_clause_var_declaration(root_declaration_id) {
                    let n = root_declaration.expect_var_decl();
                    !self.is_some_symbol_assigned(&n.name.kind)
                } else if let Some(n) = root_declaration.as_var_decl() {
                    nq.is_var_const_like(n.id)
                } else {
                    false
                }
            }
            _ => false,
        }
    }

    fn check_ambient_initializer(&mut self, n: &impl self::VarLike<'cx>) {
        let Some(init) = n.init() else {
            return;
        };

        let is_simple_lit_enum_reference = |this: &mut Self, expr: &'cx ast::Expr<'cx>| {
            match expr.kind {
                ast::ExprKind::PropAccess(_) => {}
                ast::ExprKind::EleAccess(n) if n.arg.is_string_or_number_lit_like() => {}
                _ => return false,
            };
            let ty = this.check_expression_cached(expr, None);
            ty.flags.intersects(TypeFlags::ENUM_LIKE)
        };

        let id = n.id();
        if self.invalid_initializer_in_ambient_context.contains(id) {
            let error = bolt_ts_wf_check_errors::XAreNotAllowedInAmbientContexts {
                kind: bolt_ts_wf_check_errors::AmbientContextKind::Initializers,
                span: init.span(),
            };
            self.push_error(Box::new(error));
        } else if self.invalid_initializer_in_ambient_context_under_const_or_readonly_and_not_has_ty_in_variable_like_decl.contains(id)
                && !is_simple_lit_enum_reference(self, init)
        {
            let error = errors::AConstInitializerInAnAmbientContextMustBeAStringOrNumericLiteralOrLiteralEnumReference {
                span: init.span(),
            };
            self.push_error(Box::new(error));
        }
    }

    pub fn is_optional_parameter(&mut self, n: &'cx ast::ParamDecl<'cx>) -> bool {
        if self.get_effective_question_token(n.id).is_some() {
            true
        } else if n.init.is_some() {
            let parent = self.parent(n.id).unwrap();
            let params = self.node(parent).params().unwrap();
            let parameter_index = params.iter().position(|p| std::ptr::eq(*p, n)).unwrap();
            let sig = self.get_sig_from_decl(parent);
            let min_count = self.get_min_arg_count(sig);
            parameter_index >= min_count
        } else if let parent = self.parent(n.id).unwrap()
            && let Some(iife) = self
                .node_query(n.id.module())
                .get_immediately_invoked_fn_expr(parent)
        {
            n.ty.is_none() && n.dotdotdot.is_none() && {
                let params = self.node(parent).params().unwrap();
                let parameter_index = params.iter().position(|p| std::ptr::eq(*p, n)).unwrap();
                let call_args_count = self.get_effective_call_arguments(iife).len();
                parameter_index >= call_args_count
            }
        } else {
            false
        }
    }

    fn report_erasable_syntax_error(&mut self, span: bolt_ts_span::Span) {
        if self.options().erasable_syntax_only() {
            std::hint::cold_path();
            let error = errors::ThisSyntaxIsNotAllowedWhenErasableSyntaxOnlyIsEnabled { span };
            self.push_error(Box::new(error));
        }
    }
}

macro_rules! global_ty {
    ($($name: ident),* $(,)?) => {
        impl<'cx> TyChecker<'cx> {
            $(
                #[inline(always)]
                pub fn $name(&self) -> &'cx ty::Ty<'cx> {
                    self.$name.get().unwrap()
                }
            )*
        }
    };
}

global_ty!(
    boolean_ty,
    unknown_union_ty,
    unknown_empty_object_ty,
    string_or_number_ty,
    string_number_symbol_ty,
    number_or_bigint_ty,
    numeric_string_ty,
    any_array_ty,
    auto_array_ty,
    any_fn_ty,
    circular_constraint_ty,
    resolving_default_type,
    empty_generic_ty,
    empty_object_ty,
    empty_ty_literal_ty,
    no_constraint_ty,
    typeof_ty,
    global_number_ty,
    global_string_ty,
    global_boolean_ty,
    global_array_ty,
    global_readonly_array_ty,
    global_this_ty,
    any_readonly_array_ty,
    global_fn_ty,
    global_callable_fn_ty,
    global_newable_fn_ty,
    global_object_ty,
    global_regexp_ty,
    template_constraint_ty,
    marker_super_ty,
    marker_sub_ty,
    marker_other_ty,
    empty_string_ty,
    zero_ty,
    zero_bigint_ty
);

fn resolve_external_module_name(
    mg: &ModuleGraph,
    module_spec: ast::NodeID,
    p: &bolt_ts_parser::ParsedMap<'_>,
) -> Option<bolt_ts_binder::SymbolID> {
    let from = module_spec.module();
    let name = match p.node(module_spec) {
        ast::Node::StringLit(lit) => lit.val,
        ast::Node::NoSubstitutionTemplateLit(lit) => lit.val,
        _ => unreachable!(),
    };
    let Some(dep) = mg.get_dep(from, name) else {
        // TODO: delay span bug
        return None;
    };

    match dep {
        ModuleRes::Err => None,
        ModuleRes::Res(module_id) => Some(bolt_ts_binder::SymbolID::container(module_id)),
    }
}

fn fast_is_js_to_number_and_js_to_string_equal_origin(s: &str) -> bool {
    debug_assert!(s != "NaN");
    debug_assert!(s != "Infinity");
    debug_assert!(s != "-Infinity");
    let bytes = s.as_bytes();
    if bytes.is_empty() {
        return false;
    }
    let neg = bytes.first() == Some(&b'-');
    let bytes = if neg { &bytes[1..] } else { bytes };
    let mut dot_offset = usize::MAX;
    let mut has_exponent = false;
    let mut number = 0;
    let mut neg_exp = false;
    let mut exponent = 0;
    let mut dot_number = 0.;
    let mut index = 0;
    let mut start_with_zero = false;
    while let Some(byte) = bytes.get(index) {
        match byte {
            b'0'..=b'9' => {
                if index == 0 && *byte == b'0' {
                    start_with_zero = true;
                } else if start_with_zero {
                    return false;
                }
                if has_exponent {
                    exponent = exponent * 10 + (byte - b'0') as i32;
                } else if dot_offset != usize::MAX {
                    dot_offset += 1;
                    dot_number += (byte - b'0') as f64 / 10_f64.powi(dot_offset as i32);
                } else {
                    number = number * 10 + (byte - b'0') as i64;
                }
            }
            b'.' => {
                if dot_offset != usize::MAX || has_exponent {
                    return false;
                }
                dot_offset = 0;
            }
            b'e' | b'E' => {
                if has_exponent {
                    return false;
                }
                let Some(next) = bytes.get(index + 1) else {
                    return false;
                };
                if next.eq(&b'-') {
                    neg_exp = true;
                    index += 1;
                }
                has_exponent = true;
            }
            _ => return false,
        }
        index += 1;
    }

    if !(-9007199254740992..=9007199254740992).contains(&number) {
        return false;
    }

    let number = (number as f64 + dot_number) * if neg { -1. } else { 1. };
    let number = if neg_exp {
        number / 10_f64.powi(exponent)
    } else {
        number * 10_f64.powi(exponent)
    };

    let abs_number = number.abs();
    if abs_number > 0. && abs_number < 1e-6 {
        debug_assert!(!has_exponent || neg_exp);
        has_exponent
    } else if abs_number > 1e21 {
        debug_assert!(has_exponent || !neg_exp);
        !has_exponent
    } else if has_exponent {
        false
    } else if number == 0. {
        !neg
    } else {
        true
    }
}

#[test]
fn test_fast_is_js_to_number_and_js_to_string_equal_origin() {
    #[track_caller]
    fn ensure(s: &str) {
        assert!(fast_is_js_to_number_and_js_to_string_equal_origin(s));
    }
    #[track_caller]
    fn ensure_not(s: &str) {
        assert!(!fast_is_js_to_number_and_js_to_string_equal_origin(s));
    }
    ensure("0");
    ensure("1");
    ensure("-1");
    ensure("-2.5");
    ensure("3.141592");
    ensure("1.2e-20");
    ensure("9007199254740992");
    ensure("-9007199254740992");
    ensure_not("1.2e10");
    ensure_not("1.2e+10");
    ensure_not("+1.2e+10");
    ensure_not("-1.2e+10");
    ensure_not("9007199254740993");
    ensure_not("-9007199254740993");
    ensure_not("1.2e");
    ensure_not("1.2e+");
    ensure_not(" 1");
    ensure_not("1    ");
    ensure_not("");
    ensure_not("    ");
    ensure_not("1 0 1");
    ensure_not("hunter2");
    ensure_not("+Infinity");
    ensure_not("+NaN");
    ensure_not("-NaN");
    ensure_not("+1");
    ensure_not("1e0");
    ensure_not("-0");
    ensure_not("-0e0");
    ensure_not("0xF00D");
    ensure_not("0xBEEF");
    ensure_not("0123");
    ensure_not("0o123");
    ensure_not("0b101101001010");
    ensure_not("0.000000000000000000012");
}
