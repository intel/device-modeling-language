# © 2021 Intel Corporation
# SPDX-License-Identifier: MPL-2.0

# Structure stuff

import itertools
import collections
import abc
import re
from contextlib import ExitStack
import functools
import operator
from . import objects, logging, crep, ast
from . import traits
from . import toplevel
from . import topsort
from . import slotsmeta
from . import ctree
from . import env
from . import serialize
from .logging import *
from .codegen import *
from .symtab import *
from .expr import *
from .ctree import *
from .expr_util import *
from .messages import *
from .types import *
import dml.globals
from . import template
from .template import Rank, RankDesc, ObjectSpec, InstantiatedTemplateSpec
from .reginfo import explode_registers
from . import dmlparse
from .set import Set
from . import breaking_changes
from .slotsmeta import auto_init
from . import provisional

__all__ = (
    'mkglobals', 'mkdev'
)

# A dictionary of extern declarations: name -> (site,type)
externs = {}

# A list of independent methods declared startup
startups = []

# A list of independent methods declared startup memoized
memoized_startups = []

def check_constant_expr(expr):
    '''Check that an expression in a constant declaration is either a
    proper value, or (recursively) a list of proper values; raise an
    error otherwise.'''
    if isinstance(expr, NonValue):
        if isinstance(expr, List):
            for sub in expr.value:
                check_constant_expr(sub)
        else:
            raise expr.exc()

def redundant_externs(stmts):
    '''Return a set of untyped 'extern' declarations that can be ignored
    in DML 1.2'''
    externs = {s for s in stmts if s.kind == 'extern'}
    typed = [s for s in externs if s.args[0][3] is not None]
    untyped = [s for s in externs if s.args[0][3] is None]
    if typed:
        return untyped
    else:
        return untyped[1:]

def mkglobals(stmts):
    "Collect all global constants and add them to the global scope"
    stmts = list(stmts)
    by_name = {}
    assert not global_scope.symbols()
    for stmt in stmts:
        if stmt.kind in {'extern', 'extern_typedef', 'dml_typedef'}:
            ((_, _, name, _),) = stmt.args
        else:
            name = stmt.args[0]
        by_name.setdefault(name, []).append(stmt)

    for name in by_name:
        clash = by_name[name]
        if len(clash) > 1 and not breaking_changes.dml12_remove_misc_quirks.enabled:
            # DML 1.2 permits multiple redundant 'extern foo;'
            # declarations; drop these
            for stmt in redundant_externs(clash):
                clash.remove(stmt)
                stmts.remove(stmt)
        if len(clash) <= 1:
            continue
        types = [s for s in clash if s.kind in {'extern_typedef', 'dml_typedef',
                                                'template', 'template_dml12'}]
        if len(types) == 1:
            # types may clash with values
            clash.remove(types[0])

        # Duplicate externs are handled seperately
        extern_clash = [s for s in clash if s.kind == 'extern']
        nonextern_clash = [s for s in clash if s.kind != 'extern']

        if len(nonextern_clash) > 1 or (extern_clash and nonextern_clash):
            second = extern_clash[0] if extern_clash else nonextern_clash[1]
            report(ENAMECOLL(nonextern_clash[0].site, second.site, name))
            stmts.remove(nonextern_clash[0])
            # retry with duplicate removed
            mkglobals(stmts)
            return

    # Evaluate constants first, this makes it possible to use them in
    # struct definitions (bug 6030).
    for stmt in stmts:
        try:
            if stmt[0] == 'constant':
                _, site, name, expr = stmt
                expr = codegen_expression_maybe_nonvalue(
                    expr, None, global_scope)
                check_constant_expr(expr)
                if expr.constant:
                    global_scope.add(ExpressionSymbol(name, expr, site))
                else:
                    raise ENCONST(expr, expr)
        except DMLError as e:
            report(e)

    # map name -> pair (ObjectSpec, list of trait statements or None)
    templates = {}
    new_symbols = []
    # all non-extern anonymous struct types, str -> type
    anonymous_structs = {}
    # names of non-extern typedefs
    new_typedefs = set()
    # Duplicate extern declarations
    extern_clashes = {}

    for stmt in stmts:
        try:
            if stmt.kind in {'template', 'template_dml12'}:
                (name, body) = stmt.args
                template_body = []
                trait_body = []
                for tstmt in body:
                    if tstmt.kind == 'sharedmethod':
                        trait_body.append(tstmt)
                    elif tstmt.kind == 'param':
                        (_, type_info, _, value) = tstmt.args
                        if (type_info is not None
                            and type_info.kind == 'paramtype'):
                            trait_body.append(tstmt)
                            # the form "param x: int = value;" has
                            # aspects of both trait and template,
                            # and the form "param x: int;" has some effect
                            # when explicit_param_decls is enabled
                            template_body.append(tstmt)
                        else:
                            template_body.append(tstmt)
                    elif tstmt.kind in {'session', 'saved'}:
                        template_body.append(tstmt)
                        if stmt.kind == 'template':
                            trait_body.append(tstmt)
                    elif tstmt.kind == 'sharedhook':
                        template_body.append(tstmt.args[0])
                        trait_body.append(tstmt.args[0])
                    else:
                        template_body.append(tstmt)
                if stmt.kind == 'template_dml12' and name != 'object':
                    # guaranteed by grammar.
                    assert trait_body == []
                    # means that no type is created
                    trait_body = None
                templates[name] = (stmt.site, template_body, trait_body)
            elif stmt[0] == 'extern':
                (_, esite, (_, site, name, typ)) = stmt
                if typ is None:
                    # guaranteed by grammar
                    assert dml.globals.dml_version == (1, 2)
                    if (breaking_changes.dml12_remove_misc_quirks.enabled
                        and not site.filename().endswith('simics-api.dml')):
                        report(EEXTERN(stmt.site))
                    typ = TUnknown()
                else:
                    (struct_defs, typ) = eval_type(
                        typ, site, None, global_scope, extern=True,
                        allow_void=site.dml_version() == (1, 2))
                    # any substructs are converted to anonymous extern structs
                    assert not struct_defs
                if name in externs:
                    extern_clashes.setdefault(name, []).append((site, typ))
                else:
                    new_symbols.append(LiteralSymbol(name, typ, site))
                    externs[name] = (site, typ)

            elif stmt[0] == 'extern_typedef':
                (_, site, (_, _, name, typ)) = stmt
                assert not typedefs.get(name, None)
                (struct_defs, typ) = eval_type(
                    typ, site, None, global_scope, typename=name, extern=True,
                    allow_void=True)
                # any substructs are converted to anonymous extern structs
                assert not struct_defs
                typedefs[name] = typ
            elif stmt[0] == 'dml_typedef':
                (_, site, (_, _, name, typ)) = stmt
                assert not typedefs.get(name, None)
                (struct_defs, typ) = eval_type(typ, site, None, global_scope,
                                               typename=name, allow_void=True)
                for (_, t) in struct_defs:
                    if t is not typ:
                        anonymous_structs[t.label] = t
                typedefs[name] = typ
                assert name not in new_typedefs
                new_typedefs.add(name)
            elif stmt[0] == 'loggroup':
                _, site, name = stmt
                if len(dml.globals.log_groups) >= 63:
                    report(ELOGGROUPS(site))
                dml.globals.log_groups.append(name)
                new_symbols.append(ExpressionSymbol(
                    name, LogGroup(site, name), site))
            elif stmt.kind != 'constant': # handled above
                raise ICE(stmt.site, 'bad AST kind: %s' % (stmt.kind,))
        except DMLError as e:
            report(e)

    for sym in new_symbols:
        global_scope.add(sym)

    (dml.globals.templates, dml.globals.traits) = template.process_templates(
        templates)
    assert 'object' in dml.globals.traits
    dml.globals.object_trait = dml.globals.traits['object']

    for (tname, tpl) in list(dml.globals.templates.items()):
        if tpl.trait:
            assert tname not in typedefs
            trait_type = tpl.trait.type()
            # any name collisions were caught earlier with ENAMECOLL
            typedefs[tname] = trait_type

    type_declaration_order = sort_type_declarations(new_typedefs,
                                                    anonymous_structs)
    global_type_declaration_order[:] = type_declaration_order
    global_anonymous_structs.clear()
    global_anonymous_structs.update(anonymous_structs)

    if breaking_changes.forbid_broken_unused_types.enabled:
        for t in typedefs.values():
            try:
                check_named_types(t)
            except ETYPE as e:
                report(e)
        for sym in new_symbols:
            try:
                check_named_types(sym.type)
            except ETYPE as e:
                report(e)
    elif dml.globals.dml_version != (1, 2):
        for t in typedefs.values():
            try:
                safe_realtype(t)
            except ETYPE as e:
                report(e)
        for sym in new_symbols:
            try:
                safe_realtype(sym.type)
            except ETYPE as e:
                report(e)

    for t in dml.globals.traits.values():
        t.typecheck_members()

    # Resolve duplicate externs
    for (name, clashes) in extern_clashes.items():
        (canonical_site, canonical_t) = externs[name]
        canonical_rt = safe_realtype(canonical_t)
        for (site, typ) in clashes:
            try:
                if not canonical_rt.eq(safe_realtype(typ)):
                    report(EEXTERNINCOMP(site, canonical_site, name, typ,
                                         canonical_t))
            except ETYPE as e:
                report(e)

def type_deps(t, include_structs, expanded_typedefs):
    '''Given that t appears inside a DML typedef, return the set of DML
    typedefs that need to appear before this typedef in generated C
    code. The location of a named struct ("typedef struct { ... } t;"
    in DML) in the dependency graph refers to the struct definition in
    C code ("struct t { ... }"); the type definition/struct
    declaration ("typedef struct t t;") appears
    before all other typedefs in generated C code.

    include_structs controls whether named structs count as
    dependencies. They do count for struct members and array types, since
    we otherwise would get an incomplete type.

    expanded_typedefs is used to avoid infinite recursion.
    '''
    if isinstance(t, TNamed):
        if t.c not in typedefs:
            raise ETYPE(t.declaration_site, t)
        if isinstance(typedefs[t.c], TStruct):
            if include_structs:
                if t.c in expanded_typedefs:
                    return [t.c]
                # Need to recurse explicitly to ensure we get all
                # dependencies, because of this example:
                #  typedef struct { } A;
                #  typedef A B;
                #  typedef struct { B b; } C;
                # Here, B does not depend on A, but C
                # depends on A via B.
                return [t.c] + type_deps(typedefs[t.c], True,
                                         expanded_typedefs + [t.c])
            else:
                return []
        else:
            return [t.c]
    elif isinstance(t, TStruct):
        t.resolve()
        deps = []
        if include_structs:
            deps.append(t.label)
        for (_, mt) in t.members:
            deps.extend(type_deps(mt, True, expanded_typedefs))
        return deps
    elif isinstance(t, TArray):
        return type_deps(t.base, True, expanded_typedefs)
    elif isinstance(t, (TPtr, TVector)):
        return type_deps(t.base, False, expanded_typedefs)
    elif isinstance(t, TFunction):
        return ([dep for pt in t.input_types
                 for dep in type_deps(pt, False, expanded_typedefs)]
                + type_deps(t.output_type, False, expanded_typedefs))
    elif isinstance(t, (IntegerType, TVoid, TBool, TFloat, TTrait)):
        return []
    elif isinstance(t, TExternStruct):
        # extern structs are assumed to be self-contained
        return []
    else:
        raise ICE(t.declaration_site, "unknown type %r" % t)

def remove_type(name):
    del typedefs[name]
    if name in new_global_types:
        new_global_types.remove(name)

def sort_type_declarations(new_typedefs, anonymous_structs):
    deps = {}
    for name in typedefs:
        if name in new_typedefs:
            try:
                deplist = type_deps(typedefs[name], False, [])
            except DMLError as e:
                report(e)
                del typedefs[name]
                return sort_type_declarations(new_typedefs - {name},
                                              anonymous_structs)
            else:
                deps[name] = deplist
        else:
            # extern typedef
            deps[name] = []
    for tn in anonymous_structs:
        assert tn not in deps
        try:
            deps[tn] = type_deps(anonymous_structs[tn], False, [])
        except DMLError as e:
            report(e)
    try:
        type_order = topsort.topsort(deps)
    except topsort.CycleFound as e:
        report(ETREC([typedefs[n].declaration_site for n in e.cycle
                      if n in typedefs],
                     typedefs[e.cycle[0]]))
        for n in e.cycle:
            del typedefs[n]
        # retry with this cycle removed
        return sort_type_declarations(
            new_typedefs.difference(e.cycle), anonymous_structs)
    # TODO: we could check that no extern typedef depends on a
    # non-extern typedef, SIMICS-9987
    return [n for n in type_order
            # exclude extern typedefs
            if n in new_typedefs or n in anonymous_structs]

unused_field_methods = {'after_read',
                        'before_read',
                        'after_write',
                        'before_write',
                        'after_set',
                        'before_set',
                        'after_get',
                        'before_get',
                        'after_hard_reset',
                        'after_soft_reset'}

def is_unused_default(node):
    parent = node.parent
    if not parent:
        # The device object
        return False

    # Warn for methods that are present in a field but only has effect
    # in a register
    if node.objtype == 'method' and parent.objtype == 'field':
        return node.name in unused_field_methods

    # Warn if the read or write method is overridden in a register
    # with fields
    if node.objtype == 'method' and parent.objtype == 'register':
        return (node.name in {'read', 'write'}
                and not parent.wholefield
                # Presence of non-None default_impl means that the
                # method does have a non-default implementation
                and node.default_method.node)

    return False

dml12_methods = {
    'attribute': {'before_set', 'after_set'},
    'bank': {
        'access', 'get_write_value', 'set_read_value',
        'read_access_memop', 'finalize_read_access',
        'read_access', 'miss_read_access', 'write_access_memop',
        'finalize_write_access', 'write_access',
        'miss_write_access',
        '_unmapped_read_access', '_unmapped_write_access',
        'miss_access'},
    'register': {
        'after_hard_reset', 'after_soft_reset', 'read_access',
        'read_access_main', 'write_access', 'write_access_main',
        'before_read', 'after_read', 'before_write', 'after_write'},
    'field': {'read_access', 'write_access'},
    'connect': {'before_set', 'after_set', 'validate_port'},
}

def is_dml12_method(node):
    if node.objtype != 'method':
        return False
    objtype = node.parent.objtype
    if node.name in dml12_methods.get(objtype, ()):
        return True

def check_unused_and_warn(node):
    """Check for unused object in the object tree and warn if they are
    not used. This usually applies to methods and parameters."""

    if node.refcount == 0:
        if not warning_is_ignored('WUNUSED'):
            report(WUNUSED(node))
        elif is_unused_default(node):
            report(WUNUSEDDEFAULT(node))
        elif dml.globals.dml_version != (1, 2) and is_dml12_method(node):
            report(WUNUSED_DML12(node))

    for n in node.get_components():
        check_unused_and_warn(n)

def wrap_sites(site_constructor, spec, issite, *rest):
    '''Instantiate a template, or the body of an 'in each', or whatever
    site_constructor represents, by traversing it and replacing sites, and
    return corresponding arguments for the construction of an ObjectSpec'''
    templates = [(site_constructor(site, issite, *rest), t, abstract)
                 for (site, t, abstract) in spec.templates]
    params = [ast.param(site_constructor(site, issite, *rest),
                        name, typeinfo, is_default, value)
              for (_, site, name, typeinfo, is_default, value)
              in spec.params]

    blocks = []
    for (preconds, shallow, composite, in_eachs) in spec.blocks:
        shallow_wrapped = []
        for stmt in shallow:
            asttype = stmt.kind
            if asttype == 'method':
                (_, site, name, value, overridable, explicit_decl, export,
                 rsite) = stmt
                shallow_wrapped.append(ast.method(
                    site_constructor(site, issite, *rest), name, value,
                    overridable, explicit_decl, export, rsite))
            elif asttype == 'error':
                (_, site, msg) = stmt
                shallow_wrapped.append(
                    ast.error(site_constructor(site, issite, *rest), msg))
            elif asttype == 'session':
                (_, site, decls, inits) = stmt
                shallow_wrapped.append(
                    ast.session(site_constructor(site, issite, *rest),
                                decls, inits))
            elif asttype == 'saved':
                (_, site, decls, inits) = stmt
                shallow_wrapped.append(
                    ast.saved(site_constructor(site, issite, *rest),
                              decls, inits))
            elif asttype == 'hook':
                (_, site, *args) = stmt
                shallow_wrapped.append(
                    ast.hook(site_constructor(site, issite, *rest),
                             *args))
            else:
                raise ICE(issite, 'unknown node type %r %r' % (asttype, stmt))
        composite_wrapped = [
            (objtype, name, arrayinfo, is_extension,
             ObjectSpec(*wrap_sites(site_constructor, spec, issite, *rest)))
            for (objtype, name, arrayinfo, is_extension, spec) in composite]
        in_eachs_wrapped = [(tgt_pred, ObjectSpec(
            *wrap_sites(site_constructor, spec, issite, *rest)))
                            for (tgt_pred, spec) in in_eachs]
        blocks.append((preconds, shallow_wrapped, composite_wrapped,
                       in_eachs_wrapped))

    return (site_constructor(spec.site, issite, *rest), spec.rank,
            templates, params, blocks)

def setparam(node, name, mkexpr):
    """
    Set a parameter from an expression.
    """
    assert isinstance(mkexpr, objects.ParamExpr)

    pnode = node.get_component(name, 'parameter')
    if not pnode:
        raise ICE(mkexpr.site, "Unknown parameter '%s' in setparam" % (name,))
    pnode.set_expr(mkexpr)

def add_templates(obj_specs, each_stmts):
    used_templates = {}
    queue = sum((obj_spec.templates for obj_spec in obj_specs), [])

    i = 0
    while i < len(queue):
        (site, tpl, _) = queue[i]
        i += 1
        if (tpl.name in dml.globals.missing_templates
            and (
                # SIMICS-22403: dml12_remove_misc_quirks makes DML *less* strict,
                # which is a bug, and we use a breaking change to
                # gradually fix that bug. We also preserve the
                # stricter checking in 1.2, because that doesn't hurt.
                breaking_changes.forbid_broken_conditional_is.enabled
                or not breaking_changes.dml12_remove_misc_quirks.enabled)):
            report(ENTMPL(site, tpl.name))
            continue
        if tpl in used_templates:
            continue

        if tpl.name.startswith('@'):
            obj_spec = tpl.spec
        else:
            obj_spec = InstantiatedTemplateSpec(
                tpl, *wrap_sites(TemplateSite, tpl.spec, site, tpl.name))
        used_templates[tpl] = obj_spec

        for (tpls, orig_tpls, spec) in each_stmts.get(tpl, []):
            for t in tpls:
                if t not in used_templates:
                    # One template did not match, at least not yet. It
                    # can happen that this template is instantiated
                    # but just not yet processed; add an entry to
                    # each_stmts so we will re-consider this in-each
                    # statement when the missing template is instantiated.
                    each_stmts = each_stmts.copy()
                    each_stmts[t] = (each_stmts.get(t, [])
                                     + [(tpls, orig_tpls, spec)])
                    break
            else:
                # All templates match; expand the each statement.
                obj_specs.append(
                    ObjectSpec(*wrap_sites(InEachSite, spec, spec.site,
                                           [t.name for t in orig_tpls])))
                queue.extend(spec.templates)

        obj_specs.append(obj_spec)
        queue.extend(obj_spec.templates)

    check_abstract_templates(obj_specs)

    if logging.show_porting:
        PWUNUSED.used_templates.update(used_templates)

    return (obj_specs, used_templates)

def check_abstract_templates(obj_specs):
    '''Report each 'is abstract(t)' where no spec of the object has a
    non-abstract 'is t'. Since all abstract instantiations are checked, and
    template instantiation is acyclic, this guarantees that every template is
    reachable through non-abstract instantiations.'''
    concrete = {tpl for spec in obj_specs
                for (_, tpl, abstract) in spec.templates if not abstract}
    for spec in obj_specs:
        for (site, tpl, abstract) in spec.templates:
            if abstract and tpl not in concrete:
                report(EABSTRACTIS(site, tpl.name))

def merge_parameters_dml12(params, obj_specs):
    defs = [(rank, param) for (rank, param) in params
            if param.args[1] is None and param.args[3] is not None]
    # Backward compatibility: If there is exactly one
    # non-default definition, then disregard template
    # instantiation relations and give the non-default definition
    # precedence
    nondefault = [(r, p) for (r, p) in defs if not p.args[2]]

    if len(nondefault) == 1:
        def_map = dict(defs)
        minimal_ancestry = traits.calc_minimal_ancestry(frozenset(def_map))
        superior = [(rank, def_map[rank]) for rank in minimal_ancestry[None]]
        [(nd_rank, nd_param)] = nondefault
        # Add 'is' declaration in 1.4. In the odd case where
        # t1 overrides t2 but the non-default declaration is
        # in t2, do nothing (the right thing is likely to
        # remove the definition in t2)
        if (logging.show_porting and len(superior) > 1
            and nd_rank in minimal_ancestry[None]):
            for (r, p) in superior:
                if r != nd_rank:
                    report_poverride(nd_rank, r, obj_specs)
        return nd_param
    return None

def merge_parameters(params, obj_specs):
    '''Given a list of parameters along with the templates they are
    defined in, as (rank, ast.param) pairs, return the
    declaration to use for the parameter, or raise a DMLError.'''

    # Handle 'auto' declarations separately. It's easy; an 'auto'
    # declaration must be alone.
    autos = [
        p for (_, p) in params
        if p.args[1] is not None and p.args[1].kind == 'auto']
    if autos:
        for (_, p) in params:
            (name, _, _, value) = p.args
            if value is not None:
                raise EAUTOPARAM(p.site, name)
        if len(autos) != 1:
            raise EAUTOPARAM(autos[0].site, autos[0].args[0])
        return autos[0]

    if dml.globals.dml_version == (1, 2):
        p = merge_parameters_dml12(params, obj_specs)
        if p is not None:
            return p

    decls = {}
    defs = {}
    for (rank, param) in params:
        (name, type_info, _, value) = param.args
        if value is None:
            assert type_info is None or type_info.kind == 'paramtype'
            # "parameter x;", "parameter x: type;", handled separately
            decls[rank] = param
        else:
            if rank in defs:
                raise ENAMECOLL(param.site, defs[rank].site, name)
            defs[rank] = param

    if not defs:
        [decl, *_] = decls.values()
        (name, _, _, _) = decl.args
        raise ENPARAM(decl.site, name)

    all_inferior = set().union(*(rank.inferior for rank in defs))
    superior = [(rank, p) for (rank, p) in defs.items()
                if rank not in all_inferior]

    if len(superior) > 1:
        def decl_is_default(decl):
            (_, p) = decl
            (_, _, is_default, _) = p.args
            return is_default

        # If two declarations are non-default, then blame them (bug 24322)
        [(rank1, p1), (rank2, p2)] = sorted(
            superior, key=decl_is_default)[:2]
        (name, _, _, _) = p1.args
        raise EAMBINH(
            p1.site, p2.site, name, rank1.desc, rank2.desc,
            decl_is_default((rank1, p1)))

    all_ranks = {rank for (rank, _) in params}
    minimal_ancestry = traits.calc_minimal_ancestry(frozenset(all_ranks))

    for (rank, p) in defs.items():
        if p.site.provisional_enabled(provisional.explicit_param_decls):
            (name, type_info, is_default, _) = p.args
            if type_info is None:
                declared_as_override = True
            else:
                assert type_info.kind in {'walrus', 'paramtype'}
                declared_as_override = False
            parent_ranks = minimal_ancestry[rank]
            if not declared_as_override and parent_ranks:
                [parent, *_] = (parent for (parent_rank, parent) in params
                                if parent_rank in parent_ranks)
                report(EOVERRIDEPARAM(type_info.site, parent.site, name,
                                      'default' if is_default else '='))
            if not declared_as_override and rank in decls:
                report(EOVERRIDEPARAM(type_info.site, decls[rank].site, name,
                                      'default' if is_default else '='))
            elif (not parent_ranks and declared_as_override
                  and rank not in decls):
                report(ENOVERRIDEPARAM(
                    p.site, name, 'default' if is_default else '='))

    [(rank0, param0)] = superior

    for (rank, param) in defs.items():
        (name, _, is_default, _) = param.args
        if not is_default and rank is not rank0:
            # Attempt to override non-default parameter
            report(EINVOVER(param0.site, param.site, name))
            return param

    if dml.globals.dml_version == (1, 2):
        # New inheritance rules are kept internal for now
        if len(defs) == 2:
            (_, _, is_default, _) = param0.args
            if is_default:
                report(WEXPERIMENTAL(
                    param0.site, "parameter with two default declarations"))
        elif len(defs) > 2:
            report(WEXPERIMENTAL(
                param0.site, "more than one level of parameter overrides"))

    return param0

def typecheck_method_override(m1, m2, location, check_throws=True):
    '''check that m1 can override m2'''
    assert m1.kind == m2.kind == 'method'
    (_, (inp1, outp1, throws1, qualifiers1, _), _, _, _, _) \
        = m1.args
    (_, (inp2, outp2, throws2, qualifiers2, _), _, _, _, _) \
        = m2.args
    (independent1, startup1, memoized1) = ('independent' in qualifiers1,
                                           'startup' in qualifiers1,
                                           'memoized' in qualifiers1)
    (independent2, startup2, memoized2) = ('independent' in qualifiers2,
                                           'startup' in qualifiers2,
                                           'memoized' in qualifiers2)

    # We should also check parameter types here (SIMICS-9337)
    if len(inp1) != len(inp2):
        raise EMETH(m1.site, m2.site, "different number of input parameters")
    if len(outp1) != len(outp2):
        raise EMETH(m1.site, m2.site, "different number of output parameters")
    if check_throws and throws1 != throws2:
        raise EMETH(m1.site, m2.site, "different 'throws' annotations")
    for (idx, (a1, a2)) in enumerate(zip(inp1, inp2)):
        ((n1, t1), (n2, t2)) = (a1.args, a2.args)
        if (t1 is None) != (t2 is None):
            if dml.globals.dml_version == (1, 2):
                if t1 is None and logging.show_porting:
                    try:
                        (struct_defs, type2) = eval_type(
                            t2, a2.site, location, global_scope)
                    except DMLError:
                        # uncommon but can happen, e.g. an argument
                        # with static array length that depends on a
                        # parameter
                        pass
                    else:
                        # Not that we really EXPECT the discard identifier here
                        ident = n1.args[0] if n1.kind == 'variable' else '_'

                        report(PINARGTYPE(a1.site, type2.declaration(ident)))
            else:
                raise EMETH(m1.site, m2.site, "different inline args")
        if (t1 and t2
            and a1.site.dml_version() != (1, 2)
            and a2.site.dml_version() != (1, 2)):
            # TODO move to caller
            (_, type1) = eval_type(t1, a1.site, location, global_scope)
            (_, type2) = eval_type(t2, a2.site, location, global_scope)
            type1 = safe_realtype_unconst(type1)
            type2 = safe_realtype_unconst(type2)

            ok = (type1.eq_fuzzy(type2)
                  if not breaking_changes.strict_typechecking.enabled
                  else type1.eq(type2))
            if not ok:
                ref = f"'{n1.args[0]}'" if n1.kind == 'variable' else (idx + 1)

                raise EMETH(a1.site, a2.site,
                            f"mismatching types in input argument {ref}")

    for (i, (a1, a2)) in enumerate(zip(outp1, outp2)):
        if a1.site.dml_version() != (1, 2) and a2.site.dml_version() != (1, 2):
            ((n1, t1), (n2, t2)) = (a1.args, a2.args)
            (_, type1) = eval_type(t1, a1.site, location, global_scope)
            (_, type2) = eval_type(t2, a2.site, location, global_scope)
            type1 = safe_realtype_unconst(type1)
            type2 = safe_realtype_unconst(type2)
            ok = (type1.eq_fuzzy(type2)
                  if not breaking_changes.strict_typechecking.enabled
                  else type1.eq(type2))
            if not ok:
                msg = "mismatching types in return value"
                if len(outp1) > 1:
                    msg += f" {i + 1}"
                raise EMETH(a1.site, a2.site, msg)

    if (logging.show_porting
        and all(a2.args[1] for a2 in inp2)
        and any(not a1.args[1] for a1 in inp1)):
        # hack to change 'inline method' -> 'method' if needed
        report(PINARGTYPE(m1.site, 'method'))

    def qualifier_check(qualifier_name, qualifier1, qualifier2):
        if qualifier1 != qualifier2:
            raise EMETH(m1.site, m2.site,
                        (f"one declaration is qualified as {qualifier_name}, "
                         + "but the other is not"))

    qualifier_check('independent', independent1, independent2)
    qualifier_check('startup', startup1, startup2)
    qualifier_check('memoized', memoized1, memoized2)


def report_poverride(sup, inf, obj_specs):
    if inf in sup.inferior:
        # rank already established
        return
    sup_objs = [o for o in obj_specs if o.rank is sup]
    assert sup_objs
    for sup_obj in sup_objs:
        if inf.desc.kind == 'template':
            report(POVERRIDE(sup_obj.site, inf.desc.text))
        else:
            report(POVERRIDE_IMPORT(sup_obj.site, inf.desc.text))

def merge_subobj_defs(name, defs, parent):
    specs = [spec for (_, _, _, spec) in defs]
    (objtype, arrayinfo, _, _) = defs[0]
    for (ot, ai, _, spec) in defs[1:]:
        if ot != objtype:
            report(ENAMECOLL(specs[0].site, spec.site, name))
            return merge_subobj_defs(name, defs[1:], parent)
        if len(ai) != len(arrayinfo):
            raise EAINCOMP(specs[0].site, spec.site, name,
                           "mixing declarations with different number "
                           "of array dimensions")

    # None -> dual extension and decl
    # True -> extension
    # False -> explicit decl
    if all(extension_status is True for (_, _, extension_status, _) in defs):
        for spec in specs:
            report(EEXTENSION(spec.site, name))

    explicit_decls = [
        spec for (_, _, extension_status, spec) in defs if extension_status is False]
    if len(explicit_decls) > 1:
        # Report error on all declarations except one, which is
        # printed as context. Pick the first declaration as context,
        # unless some other declaration has strictly lower rank.
        lowest = explicit_decls[0]
        for other in explicit_decls[1:]:
            if other.rank in lowest.rank.inferior:
                lowest = other
        for decl in explicit_decls:
            if decl is not lowest:
                report(EMULTIOBJDECL(decl.site, lowest.site, objtype, name))

    merged_arrayinfo = []
    if arrayinfo:
        parent_scope = Location(parent, static_indices(parent))
        for (dim_i, dim) in enumerate(
                zip(*(arrayinfo for (_, arrayinfo, _, _) in defs))):
            (idxvar_asts, len_asts) = zip(*dim)

            candidates = {}
            for idxvar_ast in idxvar_asts:
                if idxvar_ast.kind != 'discard':
                    assert idxvar_ast.kind == 'variable', idxvar_ast
                    [idxvar] = idxvar_ast.args
                    candidates.setdefault(idxvar, []).append(idxvar_ast)
            if len(candidates) == 0:
                idxvar = None
            else:
                [(idxvar, first_asts), *rest] = candidates.items()
                for (_, conflicting_asts) in rest:
                    for ast in conflicting_asts:
                        report(EAINCOMP(
                            ast.site, first_asts[0].site, name,
                            "mismatching index variables"))

            candidates = {}
            for len_ast in len_asts:
                if len_ast is not None:
                    length = eval_arraylen(len_ast, parent_scope)
                    candidates.setdefault(length, []).append(len_ast)
            if len(candidates) == 0:
                idxref = (f" (with index variable '{idxvar}')"
                          if idxvar else "")
                report(EAUNKDIMSIZE(specs[0].site, dim_i, idxref))
                length = 1
                lensite = specs[0].site
            else:
                [(length, asts), *rest] = candidates.items()
                lensite = asts[0].site
                for (_, asts) in rest:
                    for ast in asts:
                        report(EAINCOMP(ast.site, lensite, name,
                                        "mismatching array sizes"))

            merged_arrayinfo.append((idxvar, length, lensite))

    return (objtype, name, merged_arrayinfo, [spec for (_, _, _, spec) in defs])

def method_is_std(node, methname):
    """
    Return true if the method implementation is taken from dml-builtins.dml.
    """
    meth = node.get_component(methname)
    if not meth:
        # can happen after a compile error
        return True
    return meth.site.filename().endswith("dml-builtins.dml")

def mkdata(spec, parent):
    site, name, typ, astinit = spec

    parent_scope = Location(parent, static_indices(parent))
    (struct_defs, dtype) = eval_type(
        typ, site, parent_scope, global_scope)
    dtype = dtype.resolve()
    add_late_global_struct_defs(struct_defs)
    obj = objects.Session(name, dtype, astinit, site, parent)
    if astinit:
        dml.globals.device.add_init_data(obj)
    try:
        realtype(crep.node_storage_type(obj))
    except DMLUnknownType as e:
        raise ETYPE(obj, e.type)
    return obj

def mksaved(spec, parent):
    site, name, typ, astinit = spec

    parent_scope = Location(parent, static_indices(parent))
    (struct_defs, dtype) = eval_type(typ, site, parent_scope, global_scope)
    add_late_global_struct_defs(struct_defs)
    dtype.resolve()
    if deep_const(dtype):
        raise ESAVEDCONST(site, dtype)
    obj = objects.Saved(name, dtype, astinit, site, parent)
    if astinit:
        dml.globals.device.add_init_data(obj)
    typ = crep.node_storage_type(obj)
    try:
        realtype(typ)
    except DMLUnknownType as e:
        raise ETYPE(obj, e.type)

    serialize.mark_for_serialization(site, typ)

    return obj

def mkhook(spec, parent):
    (_, site, name, arraylen_asts, type_asts) = spec
    parent_scope = Location(parent, static_indices(parent))
    types = []
    for type_ast in type_asts:
        (struct_defs, dtype) = eval_type(type_ast, site, parent_scope,
                                         global_scope)
        add_late_global_struct_defs(struct_defs)
        typ = dtype.resolve()
        try:
            safe_realtype(typ).key()
        except DMLUnkeyableType as e:
            report(EHOOKTYPE(typ.declaration_site or site, typ,
                             e.clarification))
        types.append(typ)

    array_lens = tuple(eval_arraylen(len_ast, parent_scope)
                       for len_ast in arraylen_asts)

    return objects.Hook(name, site, parent, types, array_lens)

def register_fields(reg):
    '''Return a generator returning all field instances of a
    register. Also reports errors if the msb, lsb or bitsize parameter
    is not constant across register indices.'''
    assert dml.globals.dml_version == (1, 2)
    for g in reg.get_components('group'):
        # If we would allow a hierarchy reg -> group -> field, then we
        # would run into trouble because the implicit field is added
        # before we can know that the group actually contains a field.
        # For this reason, in DML 1.2 we disallow groups in regs
        # altogether.
        report(ENALLOW(g.site, reg))
    unexpanded = reg.get_components('field')
    for field in unexpanded:

        bitsizes = []
        for fieldi in itertools.product(
                *(list(range(sz)) for sz in field.dimsizes[reg.dimensions:])):
            indices = static_indices(reg) + tuple(
                mkIntegerLiteral(field.site, i) for i in fieldi)
            lsb = param_int(field, 'lsb', indices=indices)
            msb = param_int(field, 'msb', indices=indices)
            if msb < lsb:
                raise EBITRN(field, msb, lsb)
            yield (field, fieldi, lsb, msb)
            # bitsize is defined in terms of lsb and msb, so we
            # don't need to evaluate it across register indices
            bitsize = param_expr(field, 'bitsize',
                tuple(mkIntegerLiteral(field.site, i)
                      for i in (0,) * reg.dimensions + fieldi))
            if not bitsize.constant:
                # guaranteed by dml-builtins.dml
                raise ICE(reg.site, 'non-constant bitsize')
            bitsizes.append(bitsize.value)

        if any(sz != bitsizes[0] for sz in bitsizes[1:]):
            # bitsize is defined in dml-builtins, so the 'msb'
            # site is probably more relevant
            report(EFARRSZ(param_expr_site(field, 'msb')))

def report_unused_templates():
    for tpl in PWUNUSED.used_templates:
        if not tpl.name.startswith('@'):
            report(PNO_WUNUSED(tpl.site, 'template', tpl.name))
    for tpl in set(dml.globals.templates.values()) - PWUNUSED.used_templates:
        if not tpl.name.startswith('@'):
            report(PWUNUSED(tpl.site, 'template', tpl.name))

def report_unused_conds():
    for cond in PWUNUSED.positive_conds:
        if cond in PWUNUSED.satisfied_conds:
            report(PNO_WUNUSED(cond.site, 'if', None))
        else:
            report(PWUNUSED(cond.site, 'if', None))
    for cond in PWUNUSED.negative_conds:
        if cond in PWUNUSED.satisfied_conds:
            report(PNO_WUNUSED(cond.site, 'else', None))
        else:
            report(PWUNUSED(cond.site, 'else', None))

def mkdev(devname, obj_specs):
    dev = mkobj(devname, 'device', (), obj_specs, None, {})
    if logging.show_porting:
        report_unused_conds()
        report_unused_templates()
    return dev

# Map frozenset of Trait objects, to implicit trait inheriting those
# traits
implicit_traits = {}

def mkobj(ident, objtype, arrayinfo, obj_specs, parent, each_stmts):
    # Sometimes we need to pick a single site to point at for a given
    # object, even if the declaration is dispersed over multiple
    # locations. The first element of obj_specs is usually has high
    # rank, so that's a relevant site to pick.
    site = obj_specs[0].site

    (index_vars, arraylens, index_sites) = list(zip(*arrayinfo)) or ((), (), ())

    obj = create_object(site, ident, objtype, parent,
                        arraylens, index_vars)
    num_elems = functools.reduce(operator.mul, obj.dimsizes, 1)
    if num_elems >= 1 << 31:
        raise EASZLARGE(site, num_elems)

    with ErrorContext(obj):
        (obj_specs, used_templates) = add_templates(obj_specs, each_stmts)
        obj.templates = used_templates
        obj_params = create_parameters(obj, obj_specs, index_vars, index_sites)
        return mkobj2(obj, obj_specs, obj_params, each_stmts)

def create_object(site, ident, objtype, parent,
                  arraylens, index_vars):
    if objtype == 'device':
        assert not arraylens
        return objects.Device(ident, site)
    elif objtype == 'bank':
        if (ident is None
            and breaking_changes.dml12_remove_misc_quirks.enabled):
            report(ESYNTAX(site, 'bank', 'anonymous banks are not allowed'))
        return objects.Bank(ident, site, parent, arraylens, index_vars)
    elif objtype == 'group':
        return objects.Group(ident, site, parent, arraylens, index_vars)
    elif objtype == 'register':
        return objects.Register(ident, site, parent,
                                arraylens, index_vars)
    elif objtype == 'field':
        return objects.Field(ident, site, parent, arraylens, index_vars)
    elif objtype == 'connect':
        return objects.Connection(ident, site, parent,
                                  arraylens, index_vars)
    elif objtype == 'interface':
        assert not arraylens
        return objects.Interface(ident, site, parent)
    elif objtype == 'attribute':
        return objects.Attribute(ident, site, parent, arraylens, index_vars)
    elif objtype == 'event':
        return objects.Event(ident, site, parent, arraylens, index_vars)
    elif objtype == 'port':
        return objects.Port(ident, site, parent, arraylens, index_vars)
    elif objtype == 'subdevice':
        return objects.Subdevice(ident, site, parent, arraylens, index_vars)
    elif objtype == 'implement':
        assert not arraylens
        return objects.Implement(ident, site, parent)

    raise ICE(site, "unknown object type %s" % (objtype,))

def make_autoparams(obj, index_vars, index_sites):
    site = obj.site

    autoparams = {}

    if dml.globals.dml_version == (1, 2):
        autoparams['name'] = SimpleParamExpr(
            mkStringConstant(site, obj.ident) if obj.ident
            else mkUndefined(site))
    else:
        autoparams['_ident'] = SimpleParamExpr(
            mkStringConstant(site, obj.ident))

    index_params = ()
    # Handle array information
    for (dim, (index_var, isite)) in enumerate(zip(index_vars, index_sites)):
        index_param = IndexParamExpr(isite,
                                     obj.parent.dimensions + dim,
                                     index_var)
        index_params += (index_param,)
        if index_var is not None:
            # This will refer to the index coupled with the idxvar,
            # innermost overrides
            autoparams[index_var] = index_param

    # Assign auto parameters related to array info
    # In 1.4; The 'indices' auto-param is a list containing local indices
    # In 1.2; The 'index' auto-param is a list containing local indices
    #         if in a multi-dimensional array, the local index if in a simple
    #         array, and undefined otherwise
    #         The 'indexvar' auto-param is the name of index variable that the
    #         local index is stored in if in a simple array, undefined otherwise
    if dml.globals.dml_version == (1, 2):
        if len(index_vars) == 1:
            ([index_var], [index_param], [index_site]) = (
                index_vars, index_params, index_sites)
            # TODO: Add this documentation to dml.docu
            # If in a multi-dimensional array, this will be set to undefined
            # So in 1.2 you can verify if you are in a multi-dimensional
            # array by checking if this is defined
            autoparams['indexvar'] = SimpleParamExpr(
                mkStringConstant(
                    # TODO or maybe 'i'?
                    index_site, '' if index_var is None else index_var))
            autoparams['index'] = index_param
        elif index_vars:
            autoparams['indexvar'] = SimpleParamExpr(mkUndefined(site))
            autoparams['index'] = IndexListParamExpr(site, index_params)
        else:
            autoparams['indexvar'] = SimpleParamExpr(mkUndefined(site))
            autoparams['index'] = SimpleParamExpr(mkUndefined(site))
    else:
        autoparams['indices'] = IndexListParamExpr(site, index_params)

    if obj.objtype == 'device':
        with crep.DeviceInstanceContext():
            autoparams['obj'] = SimpleParamExpr(mkDeviceObject(site))
        if dml.globals.dml_version == (1, 2):
            autoparams['banks'] = UninitializedParamExpr(site, 'banks')
        else:
            autoparams['NULL'] = NullParamExpr(site)
            autoparams['_be_bitorder'] = SimpleParamExpr(
                mkBoolConstant(site, site.bitorder() == 'be'))
        autoparams['simics_api_version'] = SimpleParamExpr(
            mkStringConstant(site, dml.globals.api_version.str))
        for change in breaking_changes.changes.values():
            autoparams[f'_breaking_change_{change.ident()}'] = SimpleParamExpr(
                mkBoolConstant(site, change.enabled))
        dml.globals.device = obj

    elif obj.objtype == 'bank':
        if dml.globals.dml_version == (1, 2):
            for pname in ['mapped_registers', 'unmapped_registers',
                          'numbered_registers']:
                autoparams[pname] = UninitializedParamExpr(site, pname)

    elif obj.objtype == 'register':
        if dml.globals.dml_version == (1, 2):
            autoparams['fields'] = UninitializedParamExpr(site, 'fields')
            autoparams['_regname'] = QNameParamExpr(obj, 'bank')

    elif obj.objtype == 'field':
        if dml.globals.dml_version == (1, 2):
            # If this is an automatic field, create msb/lsb parameter from
            # the size of the register
            if obj.ident:
                autoparams['explicit'] = SimpleParamExpr(
                    mkBoolConstant(site, True))
            else:
                autoparams['name'] = SimpleParamExpr(
                    param_expr(obj.parent, 'name'))
                autoparams['explicit'] = SimpleParamExpr(
                    mkBoolConstant(site, False))

    elif obj.objtype == 'connect':
        if dml.globals.dml_version == (1, 2):
            autoparams['interfaces'] = UninitializedParamExpr(
                site, 'interfaces')
        else:
            autoparams['_interfaces_doc'] = InterfacesDocParamExpr(site, obj)
    elif obj.objtype == 'event':
        autoparams['evclass'] = EventClassParamExpr(obj)

    if (obj.objtype in {'attribute', 'register', 'connect'}
          and dml.globals.dml_version != (1, 2)):
        autoparams['_attr_name'] = ConfAttrNameParamExpr(site, obj)
        autoparams['_parent_obj_class'] = \
            ConfAttrParentObjectClassParamExpr(site, obj)
        autoparams['_parent_obj_proxy_info'] = \
            ConfAttrParentObjectProxyInfoParamExpr(site, obj)

    # Add common automatic parameters
    autoparams['qname'] = QNameParamExpr(obj, 'device')
    if dml.globals.dml_version != (1, 2):
        autoparams['_static_qname'] = StaticQNameParamExpr(obj, 'device')

    if obj.parent:
        autoparams['parent'] = ParentParamExpr(obj)
    else:
        autoparams['parent'] = SimpleParamExpr(mkUndefined(obj.site))
    if dml.globals.dml_version != (1, 2):
        if obj.nongroup_parent:
            autoparams['_nongroup_parent'] = NongroupParentParamExpr(obj.site,
                                                                     obj)
        else:
            autoparams['_nongroup_parent'] = SimpleParamExpr(
                mkUndefined(obj.site))

        autoparams['templates'] = TemplatesParamExpr(obj.site, obj)

    return autoparams

def implicit_params(obj, index_vars, index_sites):
    # Find index_vars collisions
    ivar_sites = {}
    for (var, site) in zip(index_vars, index_sites):
        if var in ivar_sites and var is not None:
            report(ENAMECOLL(ivar_sites[var], site, var))
        ivar_sites[var] = site
    params = [ast.param(site, var, ast.auto(site), False, None)
              for (var, site) in zip(index_vars, index_sites) if var is not None]

    if (dml.globals.dml_version == (1, 2)
        and obj.objtype == 'field'
        and obj.ident is None):
        site = obj.site
        regsize = param_int(obj.parent, 'size')
        params.extend([
            ast.param(obj.site, 'msb', None, False, ast.int(site, regsize * 8 - 1)),
            ast.param(obj.site, 'lsb', None, False, ast.int(site, 0))])
    return params

def create_parameters(obj, obj_specs, index_vars, index_sites):
    '''Merge parameter ASTs and convert to Parameter objects'''

    # "automatic" parameters are declared 'parameter xyz auto;' in
    # dml-builtins, where the 'auto' is substituted by a magic value
    # by the compiler.
    # "implicit" parameters are instead parameters where the entire
    # declaration is magically added by the compiler
    implicit_rank = Rank(set(), RankDesc('verbatim',
                                         '<implicit parameter block>'))
    # map parameter name -> list of (Rank, ast.param object)
    parameters = {param.args[0]: [(implicit_rank, param)]
                  for param in implicit_params(obj, index_vars, index_sites)}
    for obj_spec in obj_specs:
        for s in obj_spec.params:
            assert s.kind == 'param'
            (name, _, _, _) = s.args
            parameters.setdefault(name, []).append((obj_spec.rank, s))

    autoparams = make_autoparams(obj, index_vars, index_sites)
    for name in autoparams:
        assert name in parameters, name
    return [mkparam(obj, autoparams,
                    merge_parameters(parameters[name], obj_specs))
            for name in sorted(parameters)]

def eval_precond(cond_ast, obj, global_scope):
    try:
        with ErrorContext(obj, cond_ast.site):
            cond = codegen_expression(
                cond_ast, Location(obj, static_indices(obj, cond_ast.site)),
                global_scope)
    except DMLError as e:
        report(e)
        return False # whatever
    else:
        cond = as_bool(cond)
        if cond.constant:
            # guaranteed by as_bool()
            assert isinstance(cond.ctype(), TBool)
            return cond.value
        else:
            report(ENCONST(cond, cond))
            return False # whatever

class InvalidDefault(objects.MethodDefault):
    '''Method default value that cannot be called'''
    def __init__(self, sym):
        self.sym = sym
    node = None
    def default_sym(self, indices):
        return self.sym

class DefaultMethodObj(objects.MethodDefault):
    __slots__ = ('node',)
    def __init__(self, node):
        self.node = node
    def default_sym(self, indices):
        return ExpressionSymbol(
            'default',
            mkNodeRef(self.node.site, self.node, indices),
            self.node.site)

class DefaultTraitMethod(objects.MethodDefault):
    '''The 'default' symbol of a non-trait method that overrides a trait
    method'''
    def __init__(self, trait_method, trait_node):
        # TraitMethod instance
        self.trait_method = trait_method
        # object whose trait the method belongs to, i.e., the method's
        # parent node.
        self.trait_node = trait_node
    node = None
    def default_sym(self, indices):
        site = self.trait_method.site
        default_def_trait = self.trait_method.trait

        ancestry_path = self.trait_node.traits.ancestry_paths[
            default_def_trait][0]
        if default_def_trait is not self.trait_method.vtable_trait:
            # This is safe; ancestry paths are tuples
            ancestry_path += default_def_trait.ancestry_paths[
                self.trait_method.vtable_trait][0]
        return ExpressionSymbol(
            'default',
            TraitMethodDirect(
                site, ObjTraitRef(
                    site, self.trait_node, self.trait_method.vtable_trait,
                    indices,
                    ancestry_path=ancestry_path),
                self.trait_method),
            site)

def report_pbefaft(obj, method_asts):
    '''before/after methods, e.g. before_write + after_write, are merged
    into one method, e.g. write(uint64 value), which calls default() between
    callbacks.
    '''
    # Standard before/after methods that are to be converted, together
    # with the method to replace them with, and the call to default().
    # Some special handling is needed for read and write.
    before_after_pairs = {
        'register': [
             ('before_set', 'after_set',
              'set(uint64 value)', 'default(value)'),
            ('before_write', 'after_write',
             # value arg is renamed if before_write is present;
             # handled with special case below
             'write_register(uint64 value, uint64 enabled_bytes, void *aux)',
             'default(value, enabled_bytes, aux)'),
            ('before_read', 'after_read',
             # default statement must be adjusted if after_read
             # is present; handled with special case below
             'read_register(uint64 enabled_bytes, void *aux) -> (uint64)',
             'return default(enabled_bytes, aux)'),
            (None, 'after_hard_reset', 'hard_reset()', 'default()'),
            (None, 'after_soft_reset', 'soft_reset()', 'default()')],
        'attribute': [('before_set', 'after_set',
                       'set(attr_value_t value) throws', 'default(value)')],
        'connect': [('before_set', 'after_set',
                     'set(conf_object_t *obj)', 'default(obj)')],
    }
    if obj.objtype in before_after_pairs:
        for (before_name, after_name, method_decl, default_call) in (
                before_after_pairs[obj.objtype]):
            # map rank -> AST
            before_asts = {spec.rank: stmt
                           for (spec, stmt) in method_asts.get(before_name, [])
                           }
            after_asts = {spec.rank: stmt
                          for (spec, stmt) in method_asts.get(after_name, [])
                          }
            # map rank -> (before, after)
            combined = {r: (before_asts.get(r), after_asts[r])
                        for r in after_asts}
            for r in set(before_asts) - set(after_asts):
                combined[r] = (before_asts[r], None)
            # don't update standard lib
            lib_tpl = ('conf_attribute' if before_name == 'before_set'
                       else obj.objtype)
            del combined[dml.globals.templates[lib_tpl].spec.rank]
            for (bef, aft) in combined.values():
                if aft:
                    (_, _, _, _, aft_body) = aft.args[1]
                    aft_args = [aft.site, dmlparse.start_site(aft_body.site),
                                dmlparse.end_site(aft_body.site)]
                else:
                    aft_args = [None, None, None]
                if after_name == 'after_read':
                    if aft:
                        default_call = ('local uint64 value'
                                        + ' = default(enabled_bytes, aux)')
                        return_stmt = 'return value;'
                    else:
                        return_stmt = None
                else:
                    return_stmt = None
                if bef:
                    (bef_inp, _, _, _, bef_body) = bef.args[1]
                    if before_name == 'before_write':
                        # find name of 'value' arg
                        (_, _, _, value_cdecl) = bef_inp
                        (value_arg, _) = value_cdecl.args
                        assert value_arg.kind == 'variable'
                        (value_arg,) = value_arg.args

                        method_decl = method_decl.replace('value', value_arg)
                        default_call = default_call.replace('value', value_arg)
                    report(PBEFAFT(bef.site, dmlparse.start_site(bef_body.site),
                                   method_decl, default_call, return_stmt,
                                   bef.site, dmlparse.start_site(bef_body.site),
                                   dmlparse.end_site(bef_body.site),
                                   *aft_args))
                else:
                    report(PBEFAFT(aft.site, dmlparse.start_site(aft_body.site),
                                   method_decl, default_call, return_stmt,
                                   None, None, None,
                                   *aft_args))
                if obj.objtype == 'register':
                    tramp_site = bef.site if bef else aft.site
                    if before_name == 'before_read':
                        report(PTRAMPOLINE(tramp_site, None,
                                           'is dml12_compat_read_register;'))
                    elif before_name == 'before_write':
                        report(PTRAMPOLINE(tramp_site, None,
                                           'is dml12_compat_write_register;'))


def wrap_method_body_in_try(site, overridden_site, obj, name, body,
                            rbrace_site):
    if (obj.objtype != 'implement'
        and not site.filename().endswith('dml-builtins.dml')):
        report(WTHROWS_DML12(site, overridden_site))
    return ast.compound(site, [
        ast.try_(site, body, ast.log(
            site, 'error', ast.int(site, 1), None, ast.int(site, 0),
            'Unexpected exception in %s.%s, ignoring'
            % (obj.logname_anonymized(), name), []))], rbrace_site)

class ObjMethodHandle(traits.MethodHandle):
    shared = False
    def __init__(self, method_ast, obj_spec):
        (name, (inp, outp, throws, qualifiers, body), overridable,
          _extern, explicit_decl, _rbrace_site) = method_ast.args
        super(ObjMethodHandle, self).__init__(
            method_ast.site, name, obj_spec, overridable, body is None,
            explicit_decl, inp, outp, throws, 'independent' in qualifiers,
            'startup' in qualifiers, 'memoized' in qualifiers)
        self.method_ast = method_ast

class TraitMethodHandle(traits.MethodHandle):
    shared = True
    def __init__(self, trait_method, obj_spec):
        super(TraitMethodHandle, self).__init__(
            trait_method.site, trait_method.name, obj_spec,
            trait_method.overridable, False, None, trait_method.inp,
            trait_method.outp, trait_method.throws, trait_method.independent,
            trait_method.startup, trait_method.memoized)
        self.trait_method = trait_method

class AbstractTraitMethodHandle(traits.MethodHandle):
    shared = True
    def __init__(self, name, vtable_trait):
        (site, *sig) = vtable_trait.vtable_methods[name]
        obj_spec = dml.globals.templates[vtable_trait.name].spec
        super(AbstractTraitMethodHandle, self).__init__(
            site, name, obj_spec, True, True, None, *sig)

def process_method_declarations(obj, name, declarations,
                                shared_impl_traits, shared_absdecl_traits,
                                obj_specs, vtable_nothrow_dml14):
    # A method can have both shared and non-shared declarations.
    # We will create a MethodHandle object for either, which
    # sort_method_implementations() uses to resolve override order.
    unshared_methods = [
        ObjMethodHandle(method_ast, obj_spec)
        for (obj_spec, method_ast) in declarations]
    shared_methods = [
        TraitMethodHandle(
            impl_trait.method_impls[name],
            dml.globals.templates[impl_trait.name].spec)
        for impl_trait in shared_impl_traits]
    shared_abstract_methods = [
        AbstractTraitMethodHandle(name, vtable_trait)
        for vtable_trait in shared_absdecl_traits]

    methods = unshared_methods + shared_methods + shared_abstract_methods
    impls = [meth for meth in methods if not meth.abstract]

    if dml.globals.dml_version == (1, 2) and len(impls) == 2:
        # Backward compatibility: If there is exactly one default and
        # one non-default implementation, then disregard template
        # instantiation relations.
        [m1, m2] = impls
        # create fake ranks to make sure methods end up in the right order
        if m1.overridable and not m2.overridable:
            if logging.show_porting:
                report_poverride(m2.obj_spec.rank, m1.obj_spec.rank, obj_specs)
            m2.rank = Rank({m1.rank}, m2.rank.desc)
        elif not m1.overridable and m2.overridable:
            if logging.show_porting:
                report_poverride(m1.rank, m2.rank, obj_specs)
            m1.rank = Rank({m2.rank}, m1.rank.desc)

    rank_to_methods = {}
    for meth in methods:
        rank_to_methods.setdefault(meth.rank, []).append(meth)

    minimal_ancestry = traits.calc_minimal_ancestry(frozenset(rank_to_methods))

    for (r, meths) in rank_to_methods.items():
        [impl, *others] = sorted(meths, key=lambda meth: meth.abstract)
        if impl.abstract:
            continue

        for other in others:
            if not other.abstract:
                # two conflicting method definitions in the same block
                raise ENAMECOLL(other.site, impl.site, other.name)

        if (not impl.shared # Handled separately
            and impl.site.provisional_enabled(
                provisional.explicit_method_decls)):
            existing = others or [m for anc in minimal_ancestry[r]
                                  for m in rank_to_methods[anc]]
            if impl.explicit_decl:
                if existing:
                    report(EOVERRIDEMETH(impl.site, existing[0].site,
                                         impl.name,
                                         'default ' * impl.overridable))
            elif not existing:
                report(ENOVERRIDEMETH(impl.site, impl.name,
                                      'default ' * impl.overridable))

    (default_map, method_order) = traits.sort_method_implementations(impls)

    location = Location(obj, static_indices(obj))

    nonshared_impls = []

    for impl in method_order:
        if impl.shared:
            if default_map[impl]:
                # shared method overrides a non-shared method
                report(ETMETH(
                    default_map[impl][0].site, impl.site, name))
        else:
            nonshared_impls.append(impl)

    abstract_decls = [meth for meth in methods
                      if meth.abstract and not meth.shared]

    # Typecheck nonshared abstract decls against each other
    for (meth0, meth1) in itertools.pairwise(abstract_decls):
        typecheck_method_override(meth0.method_ast, meth1.method_ast,
                                  location)

    # Then typecheck any shared abstract declaration -- or, failing that,
    # the highest ranking implementation -- against some arbitrary abstract
    # decl
    # This prioritization is because we consider the trait authorative for what
    # the type should be.
    if abstract_decls:
        if shared_abstract_methods:
            traits.typecheck_method_override(
                abstract_decls[0].signature,
                shared_abstract_methods[0].signature)
        elif method_order:
            impl = method_order[0]
            if impl.shared:
                traits.typecheck_method_override(
                    impl.signature, abstract_decls[0].signature)
            else:
                # Any non-throwing abstract declaration is considered evidence
                # that all 1.2 implementations are meant to be non-throwing,
                # so 1.2 implementations shouldn't be rejected on the basis
                # that they throw
                typecheck_method_override(
                    impl.method_ast, abstract_decls[0].method_ast, location,
                    check_throws=not (impl.throws
                                      and impl.site.dml_version() == (1, 2)))
        else:
            # This only done in this path because we favor reporting
            # EABSTEMPLATE (done by the caller) over EABSMETH
            report(EABSMETH(abstract_decls[0].site, name))

    if not nonshared_impls:
        return None

    nothrow_evidence = vtable_nothrow_dml14 or next(
        (decl.site for decl in abstract_decls if not decl.throws), None)

    impl_to_method = {}
    for (default_level, impl) in reversed(list(enumerate(nonshared_impls))):
        defaults = default_map[impl]
        if len(defaults) == 0:
            default = InvalidDefault(traits.NoDefaultSymbol(impl.site))
        elif len(defaults) == 1:
            if defaults[0].shared:
                default = DefaultTraitMethod(defaults[0].trait_method, obj)
            else:
                default = DefaultMethodObj(
                    impl_to_method[defaults[0]])
        else:
            default = InvalidDefault(traits.AmbiguousDefaultSymbol(
                [m.site for m in defaults]))
        (name, (inp_ast, outp_ast, throws, qualifiers, body), _,
         _, _, rbrace_site) = impl.method_ast.args
        independent = 'independent' in qualifiers
        startup = 'startup' in qualifiers
        memoized = 'memoized' in qualifiers
        if (startup and not independent) or (memoized and not startup):
            raise ICE(impl.site,
                      'Invalid qualifier combination: '
                      + ' '.join(['independent']*independent
                                 + ['startup']*startup
                                 + ['memoized']*memoized))

        if impl.site.dml_version() == (1, 2) and throws and nothrow_evidence:
            body = wrap_method_body_in_try(
                impl.site, nothrow_evidence,
                obj, name, body, rbrace_site)
            throws = False
        for overridden in default_map[impl]:
            if not overridden.overridable:
                raise EDMETH(impl.site, overridden.site, name)
            # the override of trait ASTs is checked later, by
            # traits.typecheck_method_override
            if not overridden.shared:
                # captured with ETMETH above
                assert not impl.shared
                typecheck_method_override(impl.method_ast,
                                          overridden.method_ast,
                                          location,
                                          check_throws=False)
            if (impl.site.dml_version() == (1, 2) and throws
                and not overridden.throws
                and overridden.site.dml_version() == (1, 4)):
                # If a 1.4 library file defines an overrideable
                # non-throwing method, and a 1.2 device overrides
                # this, then assume that the method was never
                # intended to throw, and that the throws ->
                # nothrow change is part of the migration to 1.4.
                # We modify the override to nothrow, and patch it
                # to catch any exceptions.
                body = wrap_method_body_in_try(
                    impl.site, overridden.site,
                    obj, name, body, rbrace_site)
                throws = False
            elif throws != overridden.throws:
                if (dml.globals.dml_version == (1, 2)
                      and not throws):
                    # Permit a nonthrowing method to override
                    # a throwing 1.2 method, with no warning.
                    # This is needed for some common standard
                    # library overrides, e.g. read, write,
                    # get, set, when sharing code between DML
                    # 1.2 and 1.4,
                    pass
                else:
                    raise EMETH(impl.site, overridden.site,
                                "different 'throws' annotations")

        template = (impl.obj_spec.parent_template
                    if isinstance(impl.obj_spec, InstantiatedTemplateSpec)
                    else None)
        method = mkmethod(impl.site, rbrace_site,
                          location,
                          obj, name, inp_ast,
                          outp_ast, throws, independent, startup, memoized,
                          body, default, default_level, template)
        impl_to_method[impl] = method
        if template is not None:
            if (template, name) in obj.template_method_impls:
                raise ICE(impl.site,
                          f"{template.name} provides multiple"
                          + f"implementations of {name} for {obj.ident}")
            obj.template_method_impls[(template, name)] = method

    if dml.globals.dml_version == (1, 2):
        for (_, method_ast) in declarations:
            (_, msite, _, _, _, exported, _, _) = method_ast
            if exported:
                if not method.fully_typed:
                    raise EEXTERN(method.site)
                func = method_instance(method)
                mark_method_referenced(func)
                mark_method_exported(func, crep.cref_method(method), msite)
                break
        # Export hard_reset and soft_reset from device objects in 1.2
        # automatically
        if (obj.objtype == 'device' and
            name in {'hard_reset', 'soft_reset'}):
            func = method_instance(method)
            mark_method_referenced(func)
            mark_method_exported(func, crep.cref_method(method), obj.site)

    return method

ident_re = re.compile(r'[A-Za-z_][\w_]*')
# Second stage of object creation, protected by error context
# TODO: we should probably split up mkobj into several methods with
# clearer responsibilities
def mkobj2(obj, obj_specs, params, each_stmts):
    for param in params:
        obj.add_component(param)

    # For each symbol defined in this object's scope, map symbol name
    # to site. For name collision detection.
    symbols = {param.name: param.site for param in params}
    if dml.globals.dml_version == (1, 4):
        objname = param_str_fixup(obj, 'name', obj.ident)
        if not ident_re.match(objname):
            report(ENAMEID(param_expr_site(obj, 'name'), objname))
            objname = obj.ident
        obj.name = objname
    else:
        obj.name = obj.ident
    if obj.objtype == 'device':
        pnode = obj.get_component('_build_confidentiality')
        if pnode and pnode.objtype == 'parameter':
            val = pnode.get_expr(())
            if isinstance(val, IntegerConstant) and val.value > 0:
                dml.globals.build_confidentiality = val.value

    if obj.objtype == 'register':
        if not param_defined(obj, 'size'):
            raise EREGNSZ(obj)

        if param_int(obj, 'size') > 8:
            raise EREGISZ(obj)

    obj_traits = []
    for obj_spec in obj_specs:
        for (issite, tpl, _) in obj_spec.templates:
            if tpl.trait:
                obj_traits.append((issite, tpl.trait))

    each_stmts_for_children = each_stmts
    (shallow_subobjs, composite_subobjs) = ([], [])
    for obj_spec in obj_specs:
        for (preconds, shallow, composite, in_eachs) in obj_spec.blocks:
            if all(eval_precond(cond, obj, global_scope)
                   for cond in preconds):
                if logging.show_porting:
                    PWUNUSED.satisfied_conds.update(preconds)
                shallow_subobjs.append((shallow, obj_spec))
                composite_subobjs.append((composite, obj_spec))
                for (templates, spec) in in_eachs:
                    if each_stmts_for_children is each_stmts:
                        each_stmts_for_children = each_stmts.copy()
                    each_stmts_for_children[templates[0]] = (
                        each_stmts_for_children.get(templates[0], [])
                        + [(templates[1:], templates, spec)])

    # name -> list of (ObjectSpec, ast.method)
    method_asts = {}
    sessions = {}
    saved = {}
    hooks = {}
    # list of export stmnts
    exports = []
    for (stmts, obj_spec) in shallow_subobjs:
        for s in stmts:
            if s.kind == 'error':
                _, esite, msg = s
                raise EERRSTMT(esite, msg or "explicit error")
            elif s.kind == 'method':
                (name, _, _, _, _, _) = s.args
                if name not in method_asts:
                    if name in symbols:
                        report(ENAMECOLL(s.site, symbols[name], name))
                    else:
                        symbols[name] = s.site
                        method_asts[name] = [(obj_spec, s)]
                else:
                    method_asts[name].append((obj_spec, s))
            elif s.kind == 'session':
                (decls, inits) = s.args
                if inits is not None and len(decls) != len(inits):
                    report(ESYNTAX(s.site, None,
                                   'wrong number of initializers:\n'
                                   + f'{len(decls)} variables declared\n'
                                   + f'{len(inits)} initializers specified'))
                else:
                    if inits is None:
                        inits = [None]*len(decls)
                    for (decl_ast, init_ast) in zip(decls, inits):
                        (name, typ_ast) = decl_ast.args
                        if name in symbols:
                            report(ENAMECOLL(s.site, symbols[name], name))
                        else:
                            symbols[name] = s.site
                            sessions[name] = (s.site, name, typ_ast, init_ast)

            elif s.kind == 'saved':
                (decls, inits) = s.args
                if inits is not None and len(decls) != len(inits):
                    report(ESYNTAX(s.site, None,
                                   'wrong number of initializers:\n'
                                   + f'{len(decls)} variables declared\n'
                                   + f'{len(inits)} initializers specified'))
                else:
                    if inits is None:
                        inits = [None]*len(decls)
                    for (decl_ast, init_ast) in zip(decls, inits):
                        (name, typ_ast) = decl_ast.args
                        if name in symbols:
                            report(ENAMECOLL(s.site, symbols[name], name))
                        else:
                            symbols[name] = s.site
                            saved[name] = (s.site, name, typ_ast, init_ast)
            elif s.kind == 'export':
                exports.append(s)
            elif s.kind == 'hook':
                (name, _, _) = s.args
                if name in symbols:
                    report(ENAMECOLL(s.site, symbols[name], name))
                else:
                    symbols[name] = s.site
                    hooks[name] = s
            else:
                raise ICE(s.site, 'UNKNOWN %r' % (s,))

    subobj_spec_by_ident = {}
    for (stmts, obj_spec) in composite_subobjs:
        for s in stmts:
            (objtype, ident, arrayinfo, is_extension, subobj_spec) = s

            if ident is None:
                assert (dml.globals.dml_version == (1, 2)
                        and objtype in {'bank', 'field'})
            subobj_spec_by_ident.setdefault(ident, []).append(
                (objtype, arrayinfo, is_extension, subobj_spec))
    subobj_defs = {}
    for (ident, defs) in subobj_spec_by_ident.items():
        if ident in symbols:
            for (_, _, _, subobj_spec) in defs:
                report(ENAMECOLL(subobj_spec.site, symbols[ident], ident))
        else:
            subobj_defs[ident] = merge_subobj_defs(ident, defs, obj)

    explicit_traits = Set(t for (_, t) in obj_traits)
    ancestors = explicit_traits.union(
        *(t.ancestors for t in explicit_traits))

    for traitset in traits.required_implicit_traits(ancestors):
        if traitset not in implicit_traits:
            direct_parents = traitset.difference(*(
                t.ancestors for t in traitset))
            new_trait = traits.mktrait(
                obj.site, "__implicit_" + "__".join(sorted(
                    t.name for t in direct_parents)),
                # traitset is a frozenset, with undefined iteration order;
                # must sort it to keep compilation deterministic
                Set(sorted(traitset)), {}, {}, {}, {}, {})
            implicit_traits[traitset] = new_trait
            if new_trait.name in dml.globals.traits:
                raise ICE(
                    obj.site,
                    'implicit trait %s already exists' % (new_trait.name,))
            # We add a trait, but no typedef, to avoid exposing the
            # type to DML code
            dml.globals.traits[new_trait.name] = new_trait
        ancestors.add(implicit_traits[traitset])
    direct_parents = ancestors.difference(*(t.ancestors for t in ancestors))

    # TODO: this call is not memoized in any way, while it could be per
    # set of highest-rank unrelated traits. We should investigate if the
    # current state presents a bottleneck for devices that feature a large
    # amount of objects that instantiate the same set of templates; if so,
    # memoization should be applied.
    trait_method_impls = traits.merge_method_impl_maps(
        obj.site, explicit_traits)

    obj_scope = Location(obj, static_indices(obj))
    # Create all method nodes
    for name in sorted(method_asts):
        if dml.globals.dml_version == (1, 2):
            for trait in ancestors:
                if name in trait.vtable_methods:
                    (tsite, _, _, throws_in_vtable, _, _, _) = \
                        trait.vtable_methods[name]
                    # Whether a 1.4 file declares the method as
                    # non-throwing in a vtable
                    vtable_nothrow_dml14 = (
                        tsite if (trait.site.dml_version() == (1, 4)
                                  and not throws_in_vtable)
                        else None)
                    break
            else:
                vtable_nothrow_dml14 = False
        declarations = method_asts[name]
        if (dml.globals.dml_version != (1, 2)
            and name in {
                'register': {'read', 'write', 'read_field', 'write_field'},
                'field': {'read', 'write', 'read_field', 'write_field',
                          'get', 'set'},
            }.get(obj.objtype, set())):
            if dml.globals.traits[name] not in ancestors:
                (_, mast) = declarations[0]
                report(WNOIS(mast.site, name))

        trait_impls = trait_method_impls.get(name, [])
        trait_abstract_decls = Set()
        # Right now, calculating trait_abstract_decls is only relevant when
        # trait_impls is empty, so we don't calculate it otherwise
        if not trait_impls:
            for t in explicit_traits:
                decl = t.member_declaration(name)
                if (decl is not None
                    and t.member_kind(name) == 'method'):
                    trait_abstract_decls.add(t.vtable_trait(name))

        try:
            method = process_method_declarations(
                obj, name, declarations,
                trait_method_impls.get(name, []), trait_abstract_decls,
                obj_specs,
                dml.globals.dml_version == (1, 2) and vtable_nothrow_dml14)
        except DMLError as e:
            report(e)
        else:
            if method is not None:
                obj.add_component(method)

    if logging.show_porting:
        report_pbefaft(obj, method_asts)

    subobjs = []

    if dml.globals.dml_version == (1, 2):
        # If there are no fields defined, create a field that covers
        # the whole register.
        if obj.objtype == 'register' and not any(
                objtype == 'field'
                for (objtype, _, _, _) in list(subobj_defs.values())):
            # The implicit field instantiates the built-in field
            # template and does nothing else.
            subobjs.append(mkobj(
                None, 'field', (),
                [ObjectSpec(
                    obj.site,
                    # technically this rank is incorrect, but doesn't
                    # matter since it's not applied to any parameters
                    # or methods
                    Rank(set(), RankDesc('verbatim', '<implicit field>')),
                    [(obj.site, dml.globals.templates['field'], False)],
                    [], [])],
                obj, each_stmts_for_children))

    for name in sorted(sessions):
        session_spec = sessions[name]
        try:
            subobj = mkdata(session_spec, obj)
        except DMLError as e:
            report(e)
        else:
            subobjs.append(subobj)
    for name in sorted(saved):
        saved_spec = saved[name]
        try:
            subobj = mksaved(saved_spec, obj)
        except DMLError as e:
            report(e)
        else:
            subobjs.append(subobj)
    for name in sorted(hooks):
        try:
            subobj = mkhook(hooks[name], obj)
        except DMLError as e:
            report(e)
        else:
            subobjs.append(subobj)

    # map logical subobj name to whatever set the name (ident or name param)
    subobj_name_defs = {}

    for name in sorted(subobj_defs, key=lambda name: name or ''):
        (objtype, ident, arrayinfo, subobj_specs) = subobj_defs[name]
        if (not obj.accepts_child_type(objtype)
            # HACK: disallow non-toplevel banks in DML 1.2, see SIMICS-19009
            or (dml.globals.dml_version == (1, 2)
                and obj.objtype != 'device'
                and objtype == 'bank')):
            report(ENALLOW(subobj_specs[0].site, obj))
            continue
        try:
            subobj = mkobj(ident, objtype, arrayinfo, subobj_specs, obj,
                           each_stmts_for_children)
        except DMLError as e:
            report(e)
        else:
            if subobj.name:
                if subobj.name in subobj_name_defs:
                    report(ENAMECOLL(subobj.name_site,
                                     subobj_name_defs[subobj.name],
                                     subobj.name))
                    continue
                # Prevent malicious users from having a top-level object
                # named "dev", as the device object's serialized identity
                # logname is "dev", and must be unique
                elif subobj.name == 'dev' and obj.objtype == 'device':
                    report(ENAMECOLL(subobj.name_site, obj.site, 'dev'))
                    continue
                subobj_name_defs[subobj.name] = (
                    subobj.name_site if
                    isinstance(subobj, objects.CompositeObject) else
                    subobj.site)
            subobjs.append(subobj)

    for o in subobjs:
        obj.add_component(o)

    # Map name to MethodFunc.
    trait_method_overrides = {}
    # Map name to objects.Parameter.
    trait_param_nodes = {}
    for trait in direct_parents:
        for member in trait.members():
            match = trait.member_declaration(member)
            if match is None:
                # template member invisible to shared methods
                continue
            (decl_site, decl_trait) = match
            member_kind = decl_trait.member_kind(member)
            override = obj.get_component(member)
            if member_kind == 'session':
                # an implicit data object has been added earlier on
                assert override and override.objtype in {'session', 'saved'}
                # handled as a special case in vtable initialization
                continue
            elif member_kind == 'hook':
                # an implicit hook has been added earlier on
                assert override and override.objtype == 'hook'
                # handled as a special case in vtable initialization
                continue
            if not override:
                impl_traits = trait.method_impl_traits.get(member, [])
                if not impl_traits:
                    # report error: override required by parameter or
                    # abstract method
                    assert member_kind in {'method', 'parameter'}
                    for (tsite, t) in obj_traits:
                        if t.implements(decl_trait):
                            raise EABSTEMPLATE(
                                tsite, decl_site, decl_trait.name,
                                member_kind, member)
                    raise ICE(decl_trait.site,
                              'no site found for EABSTEMPLATE(%s)' % (member,))
                elif len(impl_traits) > 1:
                    # report error: override required to resolve ambiguity
                    assert member_kind == 'method'
                    sm0 = impl_traits[0].method_impls[member]
                    sm1 = impl_traits[1].method_impls[member]

                    raise EAMBINH(sm0.site,
                                  sm1.site,
                                  sm0.name,
                                  RankDesc('template', sm0.trait.name),
                                  RankDesc('template', sm1.trait.name),
                                  # Things can only have gotten to this point
                                  # if all shared impls. are overridable
                                  True)
                continue

            if override.objtype != decl_trait.member_kind(member):
                # e.g. an attempt to override a parameter with a method
                report(ENAMECOLL(override.site, decl_site, member))
                continue

            vtable_trait = trait.vtable_trait(member)
            if member_kind == 'method':
                (tsite, tinp, toutp, tthrows, tindep, tstartup, tmemod) \
                    = vtable_trait.vtable_methods[member]
                if not override.fully_typed:
                    for p in override.inp:
                        if p.inlined:
                            raise EMETH(
                                override.site, tsite,
                                'input argument declared without a type')
                    if dml.globals.dml_version == (1, 2):
                        # untyped outputs only exist in 1.2
                        for (n, t) in override.outp:
                            if not t:
                                raise EMETH(
                                    override.site, tsite,
                                    'output argument declared without a type')
                    raise ICE(override.site, 'no untyped args')

                traits.typecheck_method_override(
                    (override.site, override.inp, override.outp,
                     override.throws, override.independent, override.startup,
                     override.memoized),
                    (tsite, tinp, toutp, tthrows, tindep, tstartup, tmemod))
                trait_method_overrides[member] = override
            else:
                assert member_kind == 'parameter'
                trait_param_nodes[member] = override

    obj.set_traits(
        traits.ObjTraits(
            obj, ancestors, traits.merge_ancestor_vtables(ancestors, obj.site),
            trait_method_overrides, trait_param_nodes))

    # Fixup some parameters and stuff

    if obj.objtype == 'device':
        banks = obj.get_recursive_components('bank')
        if dml.globals.dml_version == (1, 2):
            # Check for duplicate bank functions
            used = {}
            setparam(obj, 'banks', ObjectListParamExpr(
                obj.site, [(b, (), b.dimsizes) for b in banks]))

            for b in banks:
                for indices in all_index_exprs(b):
                    funexpr = param_expr(b, 'function', indices)
                    if defined(funexpr):
                        funnum = expr_intval(funexpr)
                        if funnum in used:
                            report(EDBFUNC(param_expr(b, 'function'),
                                           param_expr(used[funnum], 'function'),
                                           funnum))
                        else:
                            used[funnum] = b
        for b in banks:
            sort_registers(b)
        set_confidential_object(obj)

        if dml.globals.dml_version == (1, 2):
            # top-level parameters defined in 1.4 files can be accessed
            # without $. This allows 'constant' declarations in 1.2 files
            # to be converted compatibly to 'param' in unified 1.2+1.4 files.
            with crep.DeviceInstanceContext():
                for p in params:
                    if (p.site.dml_version() == (1, 4)
                        and global_scope.lookup(p.name) is None):
                        try:
                            global_scope.add(
                                ExpressionSymbol(p.name, p.get_expr(()), p.site))
                        except DMLError:
                            # handled later
                            pass

        # Evaluate all parameters once, to early smoke out non-existing
        # identifiers. TODO: perhaps this should not be done?
        zero_index = (mkIntegerLiteral(obj.site, 0),)
        for param in obj.get_recursive_components('parameter'):
            with ExitStack() as stack:
                stack.enter_context(ErrorContext(param, None))
                stack.enter_context(crep.DeviceInstanceContext())
                try:
                    try:
                        # Evaluate statically, because it triggers caching
                        # in ASTParamExpr
                        param.get_expr(static_indices(param.parent))
                    except EIDXVAR as e:
                        # Dependency on index variable, re-evaluate at one
                        # index to capture errors early
                        param.get_expr(zero_index * param.dimensions)
                except DMLError as e:
                    if (dml.globals.dml_version == (1, 2)
                        and dml.globals.api_version <= breaking_changes.api_5
                        and isinstance(e, EREF)):
                        # We forgive some errors in unused parameters, to
                        # avoid the annoyance caused by hard errors from code
                        # that used to compile fine.
                        #
                        # Note that this error suppression is a hack
                        # which introduces irregularities: The EREF
                        # exception is raised on the first encountered
                        # EREF error; if any other subexpressions
                        # contain other kinds of errors, then those
                        # errors will be suppressed as well.
                        #
                        # In future versions, we should not forgive
                        # broken dead parameters. This is SIMICS-9886.
                        WREF.instances.append(WREF(
                            param.site, param.logname(), e))
                    else:
                        report(e)
        if (dml.globals.dml_version != (1, 2)
            or breaking_changes.dml12_remove_misc_quirks.enabled):
            # TODO: this should be handled cleaner in the case of pure
            # 1.4 code
            for p in obj.get_components():
                sym = global_scope.lookup(p.name)
                if sym and (
                        # hacky workaround for the ExpressionSymbol
                        # implicitly added above. Needed when importing 1.4
                        # code from 1.2 with --breaking-change=dml12_remove_misc_quirks
                        dml.globals.dml_version != (1, 2)
                        or p.site.dml_version() == (1, 2)
                        or p.site != sym.site):
                    report(ENAMECOLL(p.site, sym.site, p.name))

        # At this point, methods and subobjs are created and we can
        # try to evaluate their exporting
        for export in exports:
            method_ref_ast, name_ast = (export.args)
            method_ref = codegen_expression_maybe_nonvalue(
                method_ref_ast, obj_scope, global_scope)
            name_expr = codegen_expression(name_ast, obj_scope, global_scope)
            # By continuing we can discover more error, since exports
            # have no effect if invalid
            if not isinstance(method_ref, NodeRef):
                report(ENOBJ(method_ref_ast.site, method_ref))
                continue
            method, indices = method_ref.get_ref()
            if not isinstance(method, objects.Method):
                report(ENMETH(method_ref_ast.site, method))
                continue
            if indices:
                report(EEXPORT(method.site, method))
                continue
            if not method.fully_typed:
                report(EEXPORT(method.site, export.site))
                continue
            name = expr_strval(name_expr)
            if not re.match(r"[A-Za-z_][\w_]*", name):
                report(ENAMEID(name_ast.site, name))
                continue
            if method.throws or len(method.outp) > 1:
                report(EEXPORT(method.site, export.site))
                continue
            func = method_instance(method)
            mark_method_referenced(func)
            mark_method_exported(func, name, export.site)

    elif obj.objtype == 'bank':
        set_confidential_object(obj)
        if logging.show_porting:
            if param_defined(obj, 'function'):
                report(PABSTRACT_TEMPLATE(symbols['function'],
                                          'function_mapped_bank'))

    elif obj.objtype == 'register':
        set_confidential_object(obj)
        if dml.globals.dml_version == (1, 2):
            def field_msb(field):
                (_0, _1, _2, msb1) = field
                return msb1

            fields = sorted(
                register_fields(obj),
                key = field_msb)
            if obj.wholefield:
                if not param_bool_fixup(obj, 'allocate', True):
                    if method_is_std(obj, 'set'):
                        obj.writable = False
                    if method_is_std(obj, 'get'):
                        obj.readable = False
            else:
                if not any(param_bool_fixup(f, 'allocate', True)
                           for (f, _, _, _) in fields):
                    if all(method_is_std(f, 'set') for (f, _, _, _) in fields):
                        obj.writable = False
                    if all(method_is_std(f, 'get') for (f, _, _, _) in fields):
                        obj.readable = False

            # 'fields' might be an empty list, if each field caused
            # DMLError to be raised.
            if fields:
                # Check that the fields don't overlap
                (lsf, _, lsb, _) = fields[0]
                if lsb < 0:
                    raise EBITRR(lsf)
                for ((lsf, li, lsb, _), (msf, mi, _, msb)) in zip(fields[1:],
                                                                  fields[:-1]):
                    if lsb <= msb:
                        reg_indices = (0,) * (lsf.dimensions - len(li))
                        report(EBITRO(lsf, tuple(mkIntegerLiteral(None, i)
                                                 for i in reg_indices + li),
                                      msf, tuple(mkIntegerLiteral(None, i)
                                                 for i in reg_indices + mi)))
                (msf, _, _, msb) = fields[-1]
                if msb >= param_int(obj, 'bitsize'):
                    raise EBITRR(msf)

            # Set the 'fields' parameter
            obj.fields = [field for (field, _, _, _) in fields]
            setparam(obj, 'fields', ObjectListParamExpr(
                obj.site,
                # Always expand all indices: the list order is
                # significant, and two field arrays may be interleaved
                [(f, tuple(mkIntegerLiteral(f.site, i) for i in indices), ())
                 for (f, indices, _, _) in fields]))
        else: # DML version >= 1.4
            if not param_bool(obj, 'writable'):
                obj.writable = False
            if not param_bool(obj, 'readable'):
                obj.readable = False
            check_register_fields(obj)
        if not obj.writable or not obj.readable:
            confparam = param_str(obj, 'configuration')
            if not obj.writable and not obj.readable and confparam != "none":
                raise EANULL(obj.site)
            if confparam in {'required', 'optional'}:
                raise EACHK(obj.site)

    elif obj.objtype == 'field':
        if dml.globals.dml_version == (1, 2) and obj.ident == None:
            obj.parent.wholefield = obj
        set_confidential_object(obj)

    elif obj.objtype == 'attribute':
        if not param_defined(obj,
                             'attr_type' if dml.globals.dml_version == (1, 2)
                             else '_attr_type'):
            raise EATYPE(obj)

        if ((dml.globals.dml_version == (1, 2)
             and method_is_std(obj, 'set_attribute')
             and not param_defined(obj, 'allocate_type')
             and method_is_std(obj, 'set'))
            or (dml.globals.dml_version != (1, 2)
                and not param_bool(obj, 'writable'))):
            obj.writable = False
        if ((dml.globals.dml_version == (1, 2)
             and method_is_std(obj, 'get_attribute')
             and not param_defined(obj, 'allocate_type')
             and method_is_std(obj, 'get'))
            or (dml.globals.dml_version != (1, 2)
                and not param_bool(obj, 'readable'))):
            obj.readable = False

        if not obj.writable or not obj.readable:
            confparam = param_str(obj, 'configuration')
            if not obj.writable and not obj.readable and confparam != "none":
                raise EANULL(obj.site)
            if confparam in {'required', 'optional'}:
                raise EACHK(obj.site)

        if logging.show_porting and dml.globals.dml_version == (1, 2):
            param = obj.get_component('allocate_type')
            atype_expr = param.get_expr(static_indices(obj))
            if defined(atype_expr):
                atype = expr_strval(atype_expr)
                type_param = obj.get_component('type')
                # if 'parameter type = "i"' appears together with allocate_type,
                # then remove that as well
                if type_param.site.filename() == param.site.filename():
                    type_site = type_param.site
                else:
                    type_site = None
                # integer attributes of all sizes are converted to
                # the corresponding 64-bit type
                expected_type = {'double': 'f', 'bool': 'b'}.get(atype, 'i')
                if param_str(obj, 'type') not in {expected_type,
                                                  f'{expected_type}|n'}:
                    # allocate_type doesn't match attribute type, could e.g.
                    # be enum saved as string. Trust that the getter/setter
                    # works in this case, but remove the allocate_type
                    # (SIMICS-23126).
                    report(PATTRIBUTE(obj.site, None, param.site, None))
                elif atype.startswith('uint'):
                    report(PATTRIBUTE(obj.site, 'uint64_attr', param.site,
                                      type_site))
                elif atype.startswith('int'):
                    report(PATTRIBUTE(obj.site, 'int64_attr', param.site,
                                      type_site))
                elif atype in {'double', 'bool'}:
                    report(PATTRIBUTE(obj.site, atype + '_attr', param.site,
                                      type_site))

    elif obj.objtype == 'connect':
        if dml.globals.dml_version == (1, 2):
            interfaces = obj.get_components('interface')
            assert all(i.dimensions == obj.dimensions for i in interfaces)
            setparam(obj, 'interfaces', ObjectListParamExpr(
                obj.site, [(i, (), ()) for i in interfaces]))

    elif obj.objtype == 'interface':
        typename = param_str(obj, 'c_type' if dml.globals.dml_version == (1, 2)
                             else '_c_type')
        t = TPtr(TNamed(typename, const=True))
        t.declaration_site = obj.site
        try:
            realtype(t)
        except DMLUnknownType:
            raise EIFTYPE(obj, t)

    elif obj.objtype == 'event':
        if (dml.globals.dml_version == (1, 2)
            and param_str(obj, 'timebase') == 'stacked'):
            report(WDEPRECATED(obj.get_component('timebase').site,
                               "stacked events are deprecated"))
        if logging.show_porting and dml.globals.dml_version == (1, 2):
            timebase = param_str(obj, 'timebase')
            param_site = obj.get_component('timebase').site
            if param_site.filename().endswith('dml-builtins.dml'):
                param_site = None
            suffix = ('_time_event' if timebase == 'seconds'
                      else '_cycle_event')
            if method_is_std(obj, 'get_event_info'):
                prefix = 'simple'
                report(PCHANGE_INARGS(obj.get_component('event').site,
                                      'method event()'))
            else:
                prefix = 'custom'
            report(PEVENT(obj.site, f'{prefix}{suffix}', param_site, None))

    return obj

def set_confidential_object(obj):
    expr = param_expr(obj, '_confidentiality')
    val = expr_intval(expr) if defined(expr) else 0
    if (val - dml.globals.build_confidentiality) > 0:
        obj._confidential = True
        if obj.objtype in {'register', 'field'} and obj.name:
            setparam(obj, 'name', SimpleParamExpr(mkHiddenName(
                obj.site, obj.name, obj)))
            setparam(obj, 'qname', HiddenQNameParamExpr(obj))

def get_register_registers(reg, indexvars):
    # Get a flat list of all individual registers in a potential
    # register array. Return it as list of NodeRef objects
    # Obtain all combinations of indices into a potentially
    # multi-dimensional array
    index_crossproduct = itertools.product(*(
        (mkIntegerLiteral(reg.site, i) for i in range(array_len))
        for array_len in reg.arraylens()))
    return [mkNodeRef(reg.site, reg,
                      indexvars +
                      indices) for indices in index_crossproduct]

def get_group_registers(group, indexvars):
    # Get a flat list of all individual registers in a bank/group.
    # Return it as list of NodeRef objects
    subnodes = group.get_components('group', 'register')

    regs = []

    if group.isindexed():
        # Obtain all combinations of indices into a potentially
        # multi-dimensional array
        index_crossproduct = itertools.product(*(
            (mkIntegerLiteral(None, i) for i in range(array_len))
            for array_len in group.arraylens()))
        for indices in index_crossproduct:
            subindexvars = indexvars + indices
            for node in subnodes:
                if node.objtype == 'group':
                    regs.extend(get_group_registers(node, subindexvars))
                else:
                    regs.extend(get_register_registers(node, subindexvars))
    else:
        for node in subnodes:
            if node.objtype == 'group':
                regs.extend(get_group_registers(node, indexvars))
            else:
                regs.extend(get_register_registers(node, indexvars))

    return regs

def param_linear_int(param):
    '''If possible, return tuple of coefficients (i0, i1, .., iN, k) such
    that param's value can be equivalently expressed as
    (i0*v0 + i1*v1 + ... + iN*vN + k), in DML's 64-bit arithmetic,
    where vN are index variables. Return None if no such
    representation can be found.

    If a tuple is returned, then the parameter value either has type
    uint64 or int64.
    '''
    class IndexVar(Expression):
        type = TInt(64, True)
        @slotsmeta.auto_init
        def __init__(self, site, variables): pass

    indices = tuple(IndexVar(param.site,
                             tuple(1 if x == i else 0
                                   for x in range(param.dimensions + 1)))
                    for i in range(param.dimensions))
    class NotLinear(Exception): pass
    def expr_linear_int(expr):
        if isinstance(expr, ctree.Add):
            return tuple(l + r
                         for (l, r) in zip(expr_linear_int(expr.lh),
                                           expr_linear_int(expr.rh)))
        elif isinstance(expr, ctree.Mult):
            l = expr_linear_int(expr.lh)
            r = expr_linear_int(expr.rh)
            if any(r[:-1]):
                if any(l[:-1]):
                    # bilinear
                    raise NotLinear()
                # normalize: all variables in 'l'
                (l, r) = (r, l)
            return tuple(x * r[-1] for x in l)
        elif isinstance(expr, ctree.Subtract):
            return tuple(l - r
                         for (l, r) in zip(expr_linear_int(expr.lh),
                                           expr_linear_int(expr.rh)))
        elif isinstance(expr, ctree.IntegerConstant):
            return (0,) * param.dimensions + (expr.value,)
        elif isinstance(expr, IndexVar):
            return expr.variables
        elif (isinstance(expr, ctree.Cast) and expr.type.is_int
              and expr.type.bits == 64):
            return expr_linear_int(expr.expr)
        raise NotLinear()

    try:
        expr = param.get_expr(indices)
    except DMLError:
        return None
    try:
        return tuple(c & ((1 << 64) - 1) for c in expr_linear_int(expr))
    except NotLinear:
        return None

def sort_registers(bank):
    # TODO: partition_registers is expensive, and all it gives in 1.4
    # is to check for errors such as EREGOL. It would be better with a
    # function that only checks for those problems, but which yields a
    # warning instead. That way, we can naturally allow the
    # (expensive) check to be skipped by disabling the warning. See US1610.
    if dml.globals.dml_version == (1, 2):
        (bank.mapped_registers, bank.unmapped_registers,
         bank.numbered_registers) = explode_registers(bank)
        setparam(bank, 'mapped_registers', ObjectListParamExpr(
            bank.site,
            [instance
             for reg in bank.mapped_registers
             for instance in reg.node_instances()]))

        setparam(bank, 'unmapped_registers', ObjectListParamExpr(
            bank.site,
            [instance
             for reg in bank.unmapped_registers
             for instance in reg.node_instances()]))

        setparam(bank, 'numbered_registers', ObjectListParamExpr(
            bank.site,
            [instance
             for reg in bank.numbered_registers
             for instance in reg.node_instances()]))
    else:
        def reg_coords(reg):
            return itertools.product(
                *(range(i) for i in reg.dimsizes[bank.dimensions:]))
        def explode_offsets(reg):
            param = reg.get_component('offset')
            assert param.objtype == 'parameter'
            coeffs = param_linear_int(param)
            if coeffs and any(coeffs[:bank.dimensions]):
                # offset depends linearly on bank index. Delegate to
                # the code for the non-linear case to report this as an error.
                coeffs = None
            if coeffs is None:
                bank_indices = tuple(StaticIndex(reg.site, var)
                                     for var in bank.idxvars())
                return [(param_int(reg, 'offset',
                                   indices=bank_indices + reg_indices), coord)
                        for (reg_indices, coord) in zip(
                                itertools.product(
                                    *([mkIntegerLiteral(reg.site, i)
                                       for i in range(dimsize)]
                                      for dimsize in reg.dimsizes[
                                              bank.dimensions:])),
                                reg_coords(reg))]
            else:
                return [
                    (coeffs[-1] + sum(a * b for (a, b)
                                      in zip(coeffs[bank.dimensions:], coord)),
                     coord)
                    for coord in reg_coords(reg)]

        # list of quadruples (start, end, DMLObject, coord)
        # where coord is a tuple integer indices of this instance,
        # and [start, end] is a half-open offset interval.
        all_offsets = []
        mask = (1 << 64) - 1
        for reg in bank.get_recursive_components('register'):
            try:
                size = param_int(reg, 'size')
                all_offsets.extend((offset & mask, (offset + size) & mask,
                                    reg, coord)
                                   for (offset, coord) in explode_offsets(reg))
            except DMLError as e:
                report(e)
        all_offsets.sort(key=lambda t: t[0])
        while all_offsets and all_offsets[-1][0] == mask:
            del all_offsets[-1]
        for (a, b) in zip(all_offsets, all_offsets[1:]):
            if a[1] > b[0]:
                report(EREGOL(a[2], b[2], a[3], b[3]))

def check_register_fields(reg):
    assert dml.globals.dml_version != (1, 2)
    bitsize = param_int(reg, 'bitsize')
    def explode_ranges(field):
        param = field.get_component('lsb')
        assert param.objtype == 'parameter'
        ranges = []
        for field_indices in itertools.product(
                *([mkIntegerLiteral(field.site, i) for i in range(dimsize)]
                  for dimsize in field.dimsizes[reg.dimensions:])):
            reg_indices = tuple(StaticIndex(field.site, var)
                                for var in reg.idxvars())
            indices = reg_indices + field_indices
            try:
                lsb_expr = param_expr(field, 'lsb', indices)
                msb_expr = param_expr(field, 'msb', indices)
            except EIDXVAR:
                # msb/lsb expression dependent on bank/register indices.
                # Disregard this field when checking ranges.
                return []
            for expr in (lsb_expr, msb_expr):
                if isinstance(expr, NonValue):
                    raise expr.exc()
                if expr.constant and not isinstance(expr.value, int):
                    raise EBTYPE(expr.site, expr.ctype(), "integer")

            if lsb_expr.constant and msb_expr.constant:
                lsb = lsb_expr.value
                msb = msb_expr.value
                if lsb < 0 or bitsize <= msb:
                    raise EBITRR(field)
                if msb < lsb:
                    raise EBITRN(field, msb, lsb)
                ranges.append((lsb, msb, indices))
        return ranges

    # list of quadruples (lsb, msb, DMLObject, indices)
    all_ranges = []
    for field in reg.get_recursive_components('field'):
        all_ranges.extend((lsb, msb, field, indices)
                          for (lsb, msb, indices) in explode_ranges(field))
    all_ranges.sort(key=lambda t: t[0])
    for (a, b) in zip(all_ranges, all_ranges[1:]):
        if a[1] >= b[0]:
            report(EBITRO(a[2], a[3], b[2],  b[3]))

class ParentParamExpr(objects.ParamExpr):
    def __init__(self, obj):
        self.obj = obj
    @property
    def site(self): return self.obj.site
    def mkexpr(self, indices):
        assert len(indices) == self.obj.dimensions
        if self.obj.isindexed():
            indices = indices[:-self.obj.local_dimensions()]
        return mkNodeRef(self.obj.site, self.obj.parent, indices)

class QNameParamExpr(objects.ParamExpr):
    def __init__(self, node, relative):
        assert node
        self.node = node
        self.relative = relative
    @property
    def site(self): return self.node.site
    def mkexpr(self, indices):
        return QName(self.node.site, self.node, self.relative, indices)

class HiddenQNameParamExpr(objects.ParamExpr):
    def __init__(self, node):
        self.node = node
    @property
    def site(self): return self.node.site
    def mkexpr(self, indices):
        return HiddenQName(self.node.site, self.node, indices)

class ObjectListParamExpr(objects.ParamExpr):
    '''List of DML objects, using a common parent'''
    __slots__ = ('site', 'instances')
    def __init__(self, site, instances):
        self.site = site
        self.instances = instances
    def mkexpr(self, indices):
        return mkObjectList(
            self.site,
            [(node, indices + parent_relative_indices, dimsizes)
             for (node, parent_relative_indices, dimsizes) in self.instances])

class StaticQNameParamExpr(objects.ParamExpr):
    '''The _static_qname parameter of any object, i.e. qname with placeholder
       indices. Is always anonymized.'''
    def __init__(self, node, relative):
        assert node
        self.node = node
        self.relative = relative
        self.cached = None
    @property
    def site(self): return self.node.site
    def mkexpr(self, indices):
        if self.cached is not None:
            return self.cached
        self.cached = mkStringConstant(
            self.node.site,
            self.node.logname_anonymized(relative=self.relative))
        return self.cached

class ASTParamExpr(objects.ParamExpr):
    '''Expression AST, codegen:ed on lookup'''
    __slots__ = ('ast', 'parent', 'cached')
    params_on_stack = []
    def __init__(self, ast, parent):
        self.ast = ast
        self.parent = parent
        self.cached = None
    @property
    def site(self): return self.ast.site
    def mkexpr(self, indices):
        if self.cached:
            return self.cached
        if self in self.params_on_stack:
            raise ERECPARAM([pe.ast.site for pe in self.params_on_stack[
                self.params_on_stack.index(self):]])
        self.params_on_stack.append(self)
        try:
            expr = codegen_expression_maybe_nonvalue(
                self.ast, Location(self.parent, indices), global_scope)
        finally:
            popped = self.params_on_stack.pop()
            assert popped is self
        if all(isinstance(i, StaticIndex) for i in indices) and expr.constant:
            # cannot possibly evaluate to a different value
            self.cached = expr
        return expr

class UninitializedParamExpr(objects.ParamExpr):
    __slots__ = ('site', 'name')
    def __init__(self, site, name):
        self.site = site
        self.name = name
    def mkexpr(self, indices):
        raise EUNINITIALIZED(self.site, self.name)

class EventClassExpr(ctree.LValue):
    slots = ('node', 'indices')
    type = TPtr(TNamed('event_class_t'), const=True)
    @auto_init
    def __init__(self, site, node, indices): pass
    def __str__(self):
        return f'{self.node.logname()}.evclass'
    def read(self):
        indices = ''.join(f'[{i.read()}]' for i in self.indices)
        return f'{crep.get_evclass(self.node)}{indices}'

class EventClassParamExpr(objects.ParamExpr):
    '''The evclass parameter of an event object'''
    __slots__ = ('node',)

    def __init__(self, node):
        assert node.objtype == 'event'
        self.node = node

    @property
    def site(self): return self.node.site

    def mkexpr(self, indices):
        for i in indices:
            if isinstance(i, NonValue):
                # implicit reference to index variable
                raise i.exc()
        return EventClassExpr(self.node.site, self.node, indices)

class IndexParamExpr(objects.ParamExpr):
    '''Parameter containing a simple index'''
    __slots__ = ('dimension', 'varname', 'site')
    def __init__(self, site, dimension, varname):
        self.dimension = dimension
        self.varname = varname
        self.site = site
    def mkexpr(self, indices):
        if self.dimension > len(indices) - 1:
            raise ICE(self.site, "Too few indices given: %s" % (indices,))
        idx = indices[self.dimension]
        return idx

class IndexListParamExpr(objects.ParamExpr):
    '''Parameter containing a list of IndexParamExpr'''
    __slots__ = ('site', 'params')
    def __init__(self, site, params):
        for p in params:
            assert(isinstance(p, IndexParamExpr))
        self.params = params
        self.site = site
    def mkexpr(self, indices):
        return mkList(self.site,
                      [param.mkexpr(indices) for param in self.params])

class NullParamExpr(objects.ParamExpr):
    '''The NULL parameter'''
    __slots__ = ('site', )

    def __init__(self, site):
        self.site = site

    def mkexpr(self, indices):
        return mkNullConstant(self.site)

class NongroupParentParamExpr(objects.ParamExpr):
    '''The _nongroup_parent parameter of any object but the device'''
    __slots__ = ('site', 'node',)

    def __init__(self, site, node):
        assert node.objtype != "device"
        self.site = site
        self.node = node

    def mkexpr(self, indices):
        return mkNodeRef(self.site, self.node.nongroup_parent,
                         indices[:self.node.nongroup_parent.dimensions])


class TemplatesParamExpr(objects.ParamExpr):
    '''The 'templates' parameter'''
    __slots__ = ('site', 'node')

    def __init__(self, site, node):
        self.site = site
        self.node = node

    def mkexpr(self, indices):
        return mkTemplatesRef(self.site, self.node, indices)

def port_class_ident(port):
    '''The C identifier used for a port class within the device class
    initialization function'''
    return ('class' if port.objtype == 'device'
            else '_port_class_' + port.attrname())

def get_attr_name(prefix, node):
    if node.objtype == 'register' and node.is_confidential():
        return ctree.get_anonymized_name(node)
    else:
        return prefix + node.name

# NOTE: on caching the result of mkexpr
# In general, this is not safe as the context in which mkexpr is called or the
# environmental data it may rely on do not have to be constant or consistent
# throughout DMLC's execution.
#
# There are a number of factors involved for the below ParamExpr:s that make
# their use of caching more-than-certain to be safe:
#   - mkexpr's result is (at least) quasi-constant; in particular, mkexpr is
#     indices-independent and device-independent.
#   - mkexpr leverages either only static properties of objects or parameters
#     fetched through param_const
#   - The parameter each ParamExpr is used for is internal, making it simpler
#     to predict under what conditions mkexpr is called
#
# Any future ParamExpr leveraging caching should be similarly careful to ensure
# it *can't go wrong*. In particular, any ParamExpr where a cached result
# would need to be invalidated shouldn't employ caching at all.

class ConfAttrNameParamExpr(objects.ParamExpr):
    '''The _attr_name parameter of an _conf_attribute object'''
    __slots__ = ('site', 'node', 'cached',)

    def __init__(self, site, node):
        self.site = site
        self.node = node
        self.cached = None

    def mkexpr(self, indices):
        if self.cached is not None:
            return self.cached
        parent = self.node.parent
        prefix = ""

        while parent.objtype not in {'device', 'bank', 'port', 'subdevice'}:
            prefix = parent.name + "_" + prefix
            parent = parent.parent

        self.cached = mkStringConstant(self.site,
                                       get_attr_name(prefix, self.node))
        return self.cached

class ConfAttrParentObjectClassParamExpr(objects.ParamExpr):
    '''The _parent_obj_class parameter of an a _conf_attribute object.
       Non-NULL if the attribute belongs to an object other than the device.'''
    __slots__ = ('site', 'node', 'cached',)

    def __init__(self, site, node):
        self.site = site
        self.node = node
        self.cached = None

    def mkexpr(self, indices):
        if self.cached is not None:
            return self.cached

        object_parent = self.node.object_parent

        if object_parent and object_parent is not dml.globals.device:
            lit = f'&{port_class_ident(object_parent)}'
        else:
            lit = 'NULL'
        self.cached = mkLit(self.site, lit, TPtr(TPtr(TNamed('conf_class_t'))))
        return self.cached

def need_port_proxy_attrs(port):
    assert port.objtype in {'port', 'bank', 'subdevice'}
    return (port.objtype in {'port', 'bank'}
            and port.dimensions <= 1
            and port.parent is dml.globals.device
            and not breaking_changes.remove_port_proxy_attrs.enabled)

class ConfAttrParentObjectProxyInfoParamExpr(objects.ParamExpr):
    '''The _parent_obj_proxy_info parameter of a attribute, register, or
        connect object.
       Holds data necessary to create proxy attributes for attributes within
       ports/banks.'''
    __slots__ = ('site', 'node', 'cached',)

    def __init__(self, site, node):
        assert node.objtype in {'attribute', 'register', 'connect'}
        self.site = site
        self.node = node
        self.cached = None

    def mkexpr(self, indices):
        if self.cached is not None:
            return self.cached
        object_parent = self.node.object_parent
        if (object_parent is not dml.globals.device
            and need_port_proxy_attrs(object_parent)):
            is_bank = 'true' if object_parent.objtype == 'bank' else 'false'
            is_array = 'true' if object_parent.dimensions == 1 else 'false'

            self.cached = ctree.mkLit(
                self.site,
                '(_dml_attr_parent_obj_proxy_info_t) { .valid = true,'
                + f'.is_bank = {is_bank}, .is_array = {is_array}, '
                + f'.portname = "{object_parent.name}" }}',
                TNamed('_dml_attr_parent_obj_proxy_info_t'))
        else:
            self.cached = mkLit(
                self.site,
                '(_dml_attr_parent_obj_proxy_info_t) { .valid = false }',
                TNamed('_dml_attr_parent_obj_proxy_info_t'))
        return self.cached

class InterfacesDocParamExpr(objects.ParamExpr):
    '''The _interfaces_doc parameter of a connect object'''
    __slots__ = ('site', 'node', 'cached',)

    def __init__(self, site, node):
        assert node.objtype == 'connect'
        self.site = site
        self.node = node
        self.cached = None

    def mkexpr(self, indices):
        if self.cached is not None:
            return self.cached
        iface_nodes = self.node.get_components('interface')
        if iface_nodes:
            (required, optional) = ([], [])
            for i in iface_nodes:
                (required if param_bool(i, 'required') else optional).append(i.name)
            text = ''
            for (req, ifaces) in [('Required', required),
                                  ('Optional', optional)]:
                if ifaces:
                    s = 's' if len(ifaces) > 1 else ''
                    text += (f'\n\n{req} interface{s}: '
                             + ', '.join(f'<tt>{iface}</tt>'
                                         for iface in sorted(ifaces)))
            self.cached = mkStringConstant(self.site, text)
        else:
            self.cached = mkUndefined(self.site)
        return self.cached

def mkparam(obj, autoparams, param):
    (_, site, name, type_info, is_default, value) = param
    auto = type_info is not None and type_info.kind == 'auto'

    # auto-parameters are like normal "hard" assignments
    if name in autoparams:
        if not auto:
            # seems that dml-builtins lacks a declaration
            # 'parameter ... auto;'
            raise ICE(site, 'missing auto declaration: %s' % (name,))
        return objects.DMLParameter(
            name, site, obj, autoparams[name])
    elif auto:
        # user-supplied 'auto' declaration
        raise EAUTOPARAM(site, name)

    # caught earlier, ENPARAM
    assert value is not None

    return objects.DMLParameter(name, site, obj, ASTParamExpr(value, obj))

def port_builtin_method_overrides(name, site, inp_ast, parent_obj):
    if ((name in {'read', 'write'}
         and parent_obj.objtype in {'register', 'field'})
        or (name in {'get', 'set', 'read_access', 'write_access'}
            and parent_obj.objtype == 'field')
        or (name in {'hard_reset', 'soft_reset'}
            and parent_obj.objtype in {'bank', 'device'})):
        tpl_name = {'read_access': 'read_field',
                    'write_access': 'write_field'}.get(name, name)
        report(PABSTRACT_TEMPLATE(site, tpl_name))

    known_signatures = {
        'bank': {
            # remove difficult args to trigger errors, and rely on PTRAMPOLINE
            'access': ('old_access', [(0, 'generic_transaction_t *'),
                                      (1, 'uint64 '),
                                      (2, 'uint64 ')], True),
            'read_access_memop': ('old_read_access_memop',
                                  [(0, 'generic_transaction_t *'),
                                   (1, 'uint64 '),
                                   (2, 'uint64 ')], True),
            'write_access_memop': ('old_write_access_memop',
                                   [(0, 'generic_transaction_t *'),
                                    (1, 'uint64 '),
                                    (2, 'uint64 '),
                                    (3, 'uint64 ')], True),
            'read_access': ('old_read_access', [(1, 'uint64 ')], False),
            'write_access': ('old_write_access', [(1, 'uint64 '),
                                                  (3, 'uint64 ')], False),
            'miss_access': ('old_miss_access', [(1, 'uint64 ')], True),
            'miss_read_access': ('old_miss_read_access',
                                 [(0, 'uint64 ')], False),
            'miss_write_access': ('old_miss_write_access',
                                  [(0, 'uint64 '), (2, 'uint64 ')], False),
        },
        'connect': {
            'validate_port': ('validate', [(0, 'conf_object_t *')], False)
        },
        'attribute': {
            'set': ('set', [(0, 'attr_value_t ')], True)
        },
        'register': {
            'set': ('set', [(0, 'uint64 ')], False),
            'write': ('write', [(0, 'uint64 ')], False),
            'read_access': ('read_register', [('enabled_bytes', 'uint64 '),
                                              ('aux', 'void *')], False),
            'write_access': ('write_register', [(3, 'uint64 '),
                                                ('enabled_bytes', 'uint64 '),
                                                ('aux', 'void *')], False),
        },
        'field': {
            'set': ('set', [(0, 'uint64 ')], False),
            'write': ('write', [(0, 'uint64 ')], False),

            'read_access': ('read_field', [('enabled_bits', 'uint64 '),
                                           ('aux', 'void *')], False),
            'write_access': ('write_field', [(0, 'uint64 '),
                                             ('enabled_bits', 'uint64 '),
                                             ('aux', 'void *')], False),
        },
    }
    methods = known_signatures.get(parent_obj.objtype, {})
    if name in methods:
        (new_name, args, throws) = methods[name]
        new_inp = []
        for (old_idx, new_type) in args:
            if isinstance(old_idx, int):
                old_arg = inp_ast[old_idx]
                ((kind, _, n), _) = old_arg.args
                assert kind == 'variable'
            else:
                n = old_idx
            new_inp.append(new_type + n)
        report(PCHANGE_INARGS(site, 'method %s(%s)%s' % (
            new_name, ', '.join(new_inp), ' throws' if throws else '')))
    # Mapping objkind -> (1.4 trampoline, 1.2 trampoline)
    # Two cases:
    #
    # 1. Neither trampoline is None: The 1.2 method communicates
    #    errors with exceptions, while the 1.4 method uses return
    #    value. In this case, known_signatures renames the original
    #    implementation to old_* and removes any 1.4-incompatible
    #    args, and we create a 1.4 trampoline that translates the exception
    #    into a return value. We also create a 1.2 trampoline that calls the
    #    1.4 method.
    #
    #    The user can then move old_* into the 1.4 method and change it
    #    to use a return value.
    #
    # 2. 1.4 trampoline is None: The 1.2 method signature can be translated
    #    to work in 1.4; we only need to create a trampoline to call this from
    #    DML 1.2.
    trampolines = {
        'bank': {
            'access': ('''\
param use_io_memory = true;
method io_memory_access(generic_transaction_t *memop, uint64 offset, void *aux) -> (bool) {
    // TODO: further conversion likely needed; probably move
    // old_access implementation into this method
    try {
        old_access(memop, offset, SIM_get_mem_op_size(memop));
    } catch {
        return false;
    }
    return true;
}''', 'is dml12_compat_io_memory_access;'),
            'miss_read_access': ('''\
method unmapped_read(uint64 offset, uint64 bits, void *aux)
    -> (uint64) throws {
    local bool ok;
    local uint64 value;
    (ok, value) = old_miss_read_access(offset);
    if (!ok)
        throw;
    return value;
}''', '''\
method miss_read_access(uint64 offset, uint64 size) -> (bool, uint64) {
    try {
        local uint64 value;
        value = unmapped_read(offset, (~0)[size * 8 - 1 : 0], NULL);
        return (true, value);
    } catch {
        return (false, 0);
    }
}'''),
            'miss_write_access': ('''\
method unmapped_write(uint64 offset, uint64 bits, uint64 value, void *aux) throws {
    if (!old_miss_write_access(offset, value))
        throw;
}''', '''\
method miss_write_access(uint64 offset, uint64 size, uint64 value) -> (bool) {
    try {
        unmapped_write(offset, value, (~0)[size * 8 - 1 : 0], NULL);
        return true;
    } catch {
        return false;
    }
}'''),
            'miss_access': ('''\
method unmapped_read(uint64 offset, uint64 bits, void *aux)
    -> (uint64) throws {
    // TODO: manual conversion likely needed
    old_miss_access(offset);
    return 0;
}

method unmapped_write(uint64 offset, uint64 bits, uint64 value, void *aux) throws {
    // TODO: manual conversion likely needed
    old_miss_access(offset);
}''', '''\
inline method miss_access(inline memop, inline offset, inline size) throws {
    if (SIM_mem_op_is_read(memop)) {
        local uint64 value;
        value = unmapped_read(offset, (~0)[size * 8 - 1 : 0], NULL);
    } else {
        local uint64 value;
        value = get_write_value(memop);
        unmapped_write(offset, value, (~0)[size * 8 - 1 : 0], NULL);
    }
}'''),
            'read_access': ('''\
method read(uint64 offset, uint64 enabled_bytes, void *aux) -> (uint64) throws {
    local bool ok;
    local uint64 value;
    // TODO: further conversion likely needed; probably move
    // old_read_access implementation into this method
    (ok, value) = old_read_access(offset);
    if (!ok) {
        throw;
    }
    return value;
}''', '''\
method read_access(generic_transaction_t *memop, physical_address_t offset,
                   physical_address_t size)
    -> (bool, uint64) {
    try {
        local uint64 value;
        value = read(offset, (1 << (size * 8)) - 1, NULL);
        return (true, value);
    } catch {
        return (false, 0);
    }
}'''),
            'read_access_memop': ('''\
param use_io_memory = true;
method io_memory_access(generic_transaction_t *memop, uint64 offset, void *aux) -> (bool) {
    // TODO: further conversion likely needed; probably move
    // old_read_access_memop implementation into this method
    try {
        old_read_access_memop(memop, offset, SIM_get_mem_op_size(memop));
    } catch {
        return false;
    }
    return true;
}''', 'is dml12_compat_io_memory_access;'),
            'write_access': ('''\
method write(uint64 offset, uint64 enabled_bytes, uint64 value, void *aux) throws {
    // TODO: further conversion likely needed; probably move
    // old_write_access implementation into this method
    if (!old_write_access(offset, value)) {
        throw;
    }
}''', '''\
method write_access(generic_transaction_t *memop, physical_address_t offset,
                    physical_address_t size, uint64 writevalue) -> (bool) {
    try {
        write(offset, (1 << (size * 8)) - 1, writevalue, NULL);
        return true;
    } catch {
        return false;
    }
}'''),
            'write_access_memop': ('''\
param use_io_memory = true;
method io_memory_access(generic_transaction_t *memop, uint64 offset, void *aux) -> (bool) {
    // TODO: further conversion likely needed; probably move
    // old_write_access_memop implementation into this method
    try {
        old_write_access_memop(memop, offset, SIM_get_mem_op_size(memop),
                               this.byte_order == "little-endian"
                               #? SIM_get_mem_op_value_le(memop)
                               #: SIM_get_mem_op_value_be(memop));
    } catch {
        return false;
    }
    return true;
}''', 'is dml12_compat_io_memory_access;'),
        },
        'field': {
            'read_access': (None, 'is dml12_compat_read_field;'),
            'write_access': (None, 'is dml12_compat_write_field;'),
        },
        'register': {
            'read_access': (None, 'is dml12_compat_read_register;'),
            'write_access': (None, 'is dml12_compat_write_register;'),
        },
    }
    trampoline_methods = trampolines.get(parent_obj.objtype, {})
    if name in trampoline_methods:
        (tramp14, tramp12) = trampoline_methods[name]
        if 'is dml12_compat' in tramp12:
            report(PIMPORT_DML12COMPAT(site))
        else:
            tramp12 = ('#if (dml_1_2) {\n    %s\n}'
                       % (tramp12.replace('\n', '\n    ')))
        report(PTRAMPOLINE(site, tramp14, tramp12))


def mkmethod(site, rbrace_site, location, parent_obj, name, inp_ast,
             outp_ast, throws, independent, startup, memoized, body, default,
             default_level, template):
    # check for duplicate parameter names
    named_args = [ast.cdecl(s, ident.args[0], typ)
                  for (_, s, ident, typ) in inp_ast
                  if ident.kind == 'variable']
    if body.site.dml_version() == (1, 2):
        named_args = named_args + outp_ast
    argnames = set()
    for (_, tsite, n, t) in named_args:
        if n in argnames:
            raise EARGD(tsite, n)
        argnames.add(n)

    if logging.show_porting and body.site.dml_version() == (1, 2):
        # Untyped output args are forbidden in 1.4; make sure to
        # insert a type. For now, we guess uint64, because that will
        # work most of the time. We could make a more qualified guess,
        # e.g. based on parameter name or actual uses, but untyped
        # non-integer outputs seem to be rather uncommon.
        for (_, psite, pname, ptype) in outp_ast:
            if not ptype:
                report(PTYPEDOUTPARAM(psite, 'uint64'))
        if not isinstance(default, InvalidDefault):
            port_builtin_method_overrides(name, site, inp_ast, parent_obj)
            if (default.node and default.node.throws
                and default.node.site.dml_version() == (1, 4)):
                report(PTHROWS(body.site))

    inp = eval_method_inp(inp_ast, location, global_scope)
    outp = eval_method_outp(outp_ast, location, global_scope)

    for t in [p.typ for p in inp] + [t for (_, t) in outp]:
        if t:
            check_named_types(t)
            t = realtype(t)
            if t.is_int and t.is_endian:
                raise EEARG(site)

    for (n, t) in outp:
        # See SIMICS-19028
        if t and deep_const(t):
            raise ICE(site,
                      'Methods with (partially) const output/return '
                      + 'values are not yet supported.')
    if default_level:
        if template:
            name = f'templates__{template.name}__{name}'
        else:
            name += f'___default{default_level}'
    method = objects.Method(name, site, parent_obj,
                            inp, outp, throws, independent, startup, memoized,
                            body, default, rbrace_site)
    if startup:
        (memoized_startups if memoized else startups).append(method)
        func = method_instance(method)
        mark_method_referenced(func)

    if logging.show_porting:
        if method.fully_typed:
            PWUNUSED.typed_methods.add(method)
        else:
            PWUNUSED.inline_methods[method.site] = method
    return method
