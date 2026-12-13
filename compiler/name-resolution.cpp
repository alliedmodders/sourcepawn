// vim: set ts=8 sts=4 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2024-2026 AlliedModders LLC
// Copyright (c) ITB CompuPhase, 1997-2005

#include <unordered_set>

#include <amtl/am-raii.h>

#include "array-helpers.h"
#include "errors.h"
#include "parse-node.h"
#include "ir-node.h"
#include "parser.h"
#include "sc.h"
#include "scopes.h"
#include "semantics.h"
#include "symbols.h"

namespace sp {
namespace cc {

AutoEnterScope::AutoEnterScope(SemaContext& sc, SymbolScope* scope)
  : sc_(sc),
    prev_(sc.scope())
{
    sc.set_scope(scope);
}

AutoEnterScope::AutoEnterScope(SemaContext& sc, ScopeKind kind)
  : sc_(sc),
    prev_(sc.scope())
{
    sc.set_scope(new SymbolScope(sc.scope(), kind));
}

AutoEnterScope::~AutoEnterScope()
{
    sc_.set_scope(prev_);
}

bool SemaContext::BindType(const token_pos_t& pos, TypenameInfo* ti) {
    if (ti->has_type())
        return true;

    Type* type;
    if (!BindType(pos, ti->type_atom(), ti->is_label(), &type))
        return false;

    *ti = TypenameInfo(type);
    return true;
}

bool SemaContext::BindType(const token_pos_t& pos, typeinfo_t* ti, bool allow_pstruct) {
    if (ti->resolved) {
        assert(ti->type);
        return true;
    }

    // Inner typename might already be bound. If not, bind it now.
    if (!ti->type) {
        if (!BindType(pos, ti->type_atom, ti->is_label, &ti->type))
            return false;
    }

    if (ti->type->isPstruct() && !allow_pstruct) {
        report(pos, 495) << ti->type;
        return false;
    }

    if (ti->type->asEnumStruct()) {
        if (ti->reference) {
            report(pos, 136);
            return false;
        }
    } else if (ti->reference) {
        if (ti->type->isHeapItem() || ti->type->isLegacyFunction()) {
            report(pos, 494) << ti->type;
            return false;
        }
        ti->type = cc_.types()->defineReference(ti->type);
    }

    ti->resolved = true;
    return true;
}

bool SemaContext::BindType(const token_pos_t& pos, Atom* atom, bool is_label, Type** out_type) {
    Type* type = ResolveType(*this, atom);
    if (!type) {
        report(pos, 139) << atom;
        return false;
    }

    if (type->isTypedef()) {
        if (!type->inner()) {
            report(pos, 139) << atom;
            return false;
        }
        type = type->inner();
    }

    *out_type = type;
    return true;
}

bool
ParseTree::ResolveNames(SemaContext& sc)
{
    bool ok = true;
    ok &= stmts_->EnterTypes(sc);
    ok &= stmts_->EnterNames(sc);
    ok &= stmts_->Bind(sc);
    return ok;
}

static bool DoEnterTypes(Stmt* stmt, SemaContext& sc) {
    switch (stmt->kind()) {
        case StmtKind::ChangeScopeNode:
            sc.set_scope(stmt->to<ChangeScopeNode>()->scope());
            return true;
        case StmtKind::EnumDecl:
            return stmt->to<EnumDecl>()->EnterTypes(sc);
        case StmtKind::PstructDecl:
            return stmt->to<PstructDecl>()->EnterTypes(sc);
        case StmtKind::TypedefDecl:
            return stmt->to<TypedefDecl>()->EnterTypes(sc);
        case StmtKind::TypesetDecl:
            return stmt->to<TypesetDecl>()->EnterTypes(sc);
        case StmtKind::EnumStructDecl:
            return stmt->to<EnumStructDecl>()->EnterTypes(sc);
        case StmtKind::ClassDecl:
            return stmt->to<ClassDecl>()->EnterTypes(sc);
        case StmtKind::MethodmapDecl:
            return stmt->to<MethodmapDecl>()->EnterTypes(sc);
        case StmtKind::StmtList:
            return stmt->to<StmtList>()->EnterTypes(sc);
        case StmtKind::FunctionDecl:
            return true;
        default:
            return true;
    }
}

bool StmtList::EnterTypes(SemaContext& sc) {
    bool ok = true;
    for (const auto& stmt : stmts_)
        ok &= DoEnterTypes(stmt, sc);
    return ok;
}

bool
StmtList::EnterNames(SemaContext& sc)
{
    bool ok = true;
    for (const auto& stmt : stmts_)
        ok &= stmt->EnterNames(sc);
    return ok;
}

bool
StmtList::Bind(SemaContext& sc)
{
    bool ok = true;
    for (const auto& stmt : stmts_) {
        sc.cc().reports()->ResetErrorFlag();

        ok &= stmt->Bind(sc);
    }
    return ok;
}

bool
BlockStmt::Bind(SemaContext& sc)
{
    if (stmts_.empty())
        return true;

    AutoCreateScope enter_scope(sc, sLOCAL, &scope_);

    return StmtList::Bind(sc);
}

bool EnumDecl::EnterTypes(SemaContext& sc) {
    auto types = sc.cc().types();
    if (label_) {
        type_ = ResolveType(sc, label_);
        if (!type_) {
            type_ = types->defineEnumTag(label_->chars(), this);
            AddScopedType(sc, type_);
        }
    }
    if (name_) {
        type_ = ResolveType(sc, name_);
        if (!type_) {
            type_ = types->defineEnumTag(name_->chars(), this);
            AddScopedType(sc, type_);
        }
    }
    if (!type_)
        type_ = types->type_int();
    return true;
}

bool EnumDecl::EnterNames(SemaContext& sc) {
    AutoErrorPos error_pos(pos_);

    if (label_) {
        Type* label_type = ResolveType(sc, label_);
        if (label_type->isInt()) {
            // No implicit-int allowed.
            report(pos_, 169);
            label_ = nullptr;
        } else if (label_type->kind() != TypeKind::Methodmap && label_type->kind() != TypeKind::Enum) {
            report(pos_, 432) << label_;
        }
    }

    if (name_) {
        if (label_)
            error(pos_, 168);

        if (type_->kind() != TypeKind::Methodmap && type_->kind() != TypeKind::Enum)
            report(pos_, 432) << name_;
    } else {
        // The name is automatically the label.
        name_ = label_;
    }

    if (name_) {
        bool is_methodmap = false;
        if (vclass_ == sGLOBAL) {
            if (auto* type = sc.scope()->FindType(name_)) {
                if (type->isMethodmap()) {
                    set_mm(type->asMethodmap());
                    is_methodmap = true;
                }
            }
        }

        if (!is_methodmap) {
            if (CheckNameRedefinition(sc, name_, pos_, vclass_))
                DefineSymbol(sc, this, vclass_);
        }
    }

    cell value = 0;
    for (const auto& field : fields_ ) {
        AutoErrorPos error_pos(field->pos());

        if (field->value() && field->value()->Bind(sc)) {
            if (ir::Value* node = sc.sema()->CheckExprForConst(field->value())) {
                QualType val = node->qual_type();
                if (val->isWideType()) {
                    report(field->pos(), 459) << *val;
                    return false;
                }
                if (!val->isInt())
                    sc.sema()->CheckCoercion(field->pos(), type_, val, CvtContext::Assignment);
                value = node->to<ir::Constant>()->get_cell();
            }
        }

        field->set_type(type_);
        field->set_const_val(value);

        if (!CheckNameRedefinition(sc, field->name(), field->pos(), vclass_))
            continue;
        DefineSymbol(sc, field, vclass_);

        if (multiplier_ == 1)
            value += increment_;
        else
            value *= increment_ * multiplier_;
    }

    // set the enum name to the "next" value (typically the last value plus one)
    array_size_ = value;
    return true;
}

bool
EnumDecl::Bind(SemaContext& sc)
{
    if (vclass_ == sLOCAL) {
        if (!EnterTypes(sc))
            return false;
        return EnterNames(sc);
    }
    return true;
}

bool PstructDecl::EnterTypes(SemaContext& sc) {
    assert(sc.scope()->IsGlobalOrFileStatic());
    if (sc.cc().types()->findBuiltin(name_)) {
        report(pos_, 432) << name_;
        return false;
    }
    if (!isupper(*name_->chars())) {
        report(pos_, 109) << "struct";
        return false;
    }
    type_ = sc.cc().types()->definePstruct(this);
    sc.cc().globals()->AddType(name_, type_);
    return true;
}

static inline bool IsValidPstructFieldType(QualType type) {
    if (type->isBool() || type->isInt())
        return true;
    if (auto array = type->as<ArrayType>()) {
        if (array->inner()->isChar() && array->size() == 0)
            return true;
    }
    return false;
}

bool PstructDecl::EnterNames(SemaContext& sc) {
    if (!type_)
        return false;  // EnterTypes failed; error already reported

    size_t position = 0;
    for (auto& field : fields_) {
        if (FindField(field->name()) != field) {
            report(field, 103) << field->name() << "struct";
            return false;
        }

        if (!sc.BindType(field->pos(), &field->mutable_type_info()))
            return false;

        if (field->type_info().type->isEnumStruct()) {
            report(field, 446);
            return false;
        }
        if (!field->type_info().dim_exprs.empty())
            ResolveArrayType(sc.sema(), field->pos(), &field->mutable_type_info(), sGLOBAL);

        if (!IsValidPstructFieldType(field->type())) {
            report(field, 435) << field->type();
            return false;
        }

        field->set_offset(position);

        position++;
    }
    return true;
}

bool PstructDecl::Bind(SemaContext& sc) {
    bool ok = true;
    for (const auto& field : fields_)
        ok &= sc.BindType(field->pos(), &field->mutable_type_info());
    return ok;
}

bool TypedefDecl::EnterTypes(SemaContext& sc) {
    if (!CheckTypeNameRedefinition(sc, name_, pos_))
        return false;
    placeholder_ = sc.cc().types()->declareTypedef(name_);
    AddScopedType(sc, placeholder_);
    return true;
}

bool TypedefDecl::EnterNames(SemaContext& sc) {
    if (type_) {
        auto ft = type_->Bind(sc);
        if (!ft)
            return false;
        placeholder_->setTypedef(ft);
    } else {
        if (!sc.BindType(pos(), ti_))
            return false;
        if (ti_->dim_exprs.size() && !ResolveArrayType(sc.sema(), pos(), ti_, sGLOBAL))
            return false;
        if (ti_->type->isArray()) {
            report(this, 465) << ti_->type;
            return false;
        }
        placeholder_->setTypedef(ti_->type);
    }
    return true;
}

bool TypedefDecl::Bind(SemaContext& sc) {
    return true;
}

// Disallow "const" on object types. Transitive const is kind of silly and this
// eliminates any potential confusion around it in the SP2 object model.
static void CheckConstOnObjectType(const token_pos_t& pos, const typeinfo_t& type) {
    if (!type.is_const || !type.type)
        return;

    // Unresovled arrays are validated later.
    if (!type.dim_exprs.empty())
        return;

    Type* t = type.type;
    if (t->isReference())
        t = t->inner();

    if (t->isClass())
        report(pos, 491) << t;
}

FunctionType* TypedefInfo::Bind(SemaContext& sc) {
    if (!sc.BindType(pos, &ret_type))
        return nullptr;

    bool variadic = false;
    std::vector<QualType> ft_args;
    for (auto& arg : args) {
        if (!sc.BindType(pos, &arg->type))
            return nullptr;

        if (!arg->type.dim_exprs.empty())
            ResolveArrayType(sc.sema(), pos, &arg->type, sARGUMENT);

        CheckConstOnObjectType(pos, arg->type);

        if (arg->type.is_varargs)
            variadic = true;
        else
            ft_args.emplace_back(arg->type.qualified());
    }

    return sc.cc().types()->defineFunction(QualType(ret_type.type()), ft_args, variadic, conv);
}

bool TypesetDecl::EnterTypes(SemaContext& sc) {
    assert(sc.scope()->IsGlobalOrFileStatic());
    if (ResolveType(sc, name_)) {
        report(pos_, 432) << name_;
        return false;
    }

    fe_ = new funcenum_t;
    fe_->name = name_;
    fe_->anonymous = false;
    fe_->type = sc.cc().types()->defineFunction(name_, fe_);
    AddScopedType(sc, fe_->type);
    return true;
}

bool TypesetDecl::EnterNames(SemaContext& sc) {
    return true;
}

bool
TypesetDecl::Bind(SemaContext& sc)
{
    bool ok = true;

    std::vector<FunctionType*> tags;
    for (const auto& type : types_) {
        auto ft = type->Bind(sc);
        if (!ft) {
            ok = false;
            continue;
        }
        tags.emplace_back(ft);
    }

    new (&fe_->entries) PoolArray<FunctionType*>(tags);
    return ok;
}

bool ConstDecl::EnterNames(SemaContext& sc) {
    if (!CheckNameRedefinition(sc, name(), pos(), vclass()))
        return false;
    DefineSymbol(sc, this, vclass());

    // Bind early to make the constant value available during name-binding.
    if (!sc.func() && !Bind(sc))
        return false;
    return true;
}

bool
ConstDecl::Bind(SemaContext& sc)
{
    if (already_bound_)
        return true;

    if (sc.func() && !EnterNames(sc))
        return false;

    if (!sc.BindType(pos_, &type_))
        return false;

    if (type_.type->isWideType()) {
        report(this, 459) << type_.type;
        return false;
    }

    if (!expr_->Bind(sc))
        return false;

    ir::Value* node = sc.sema()->CheckExprForConst(expr_);
    if (!node)
        return false;

    sc.sema()->CheckCoercion(node, type_.type, node->qual_type(), CvtContext::Assignment);

    value_ = node->to<ir::Constant>()->value();

    already_bound_ = true;
    return true;
}

bool VarDeclBase::Bind(SemaContext& sc) {
    if (already_bound_)
        return true;

    // |int x = x| should bind to outer x, not inner.
    if (init_ && !as<ArgDecl>())
        init_rhs()->Bind(sc);

    if (!type_.is_auto) {
        if (!sc.BindType(pos(), &type_, CanUsePstruct()))
            return false;
    }

    if (!type_.dim_exprs.empty()) {
        if (!ResolveArrayType(sc.sema(), this))
            return false;
    }

    if (!type_.is_auto && type()->isVoid())
        error(pos_, 144);

    bool def_ok = CheckNameRedefinition(sc, name_, pos_, vclass_);

    if (!type_.is_auto && type()->isPstruct()) {
        type_.is_const = true;
    } else {
        if (type_.is_varargs)
            markusage(this, uREAD);
    }

    // |this| is always const. We don't have a way to distinguish transitive
    // const from "immutable variable", so we just skip the const legality
    // checks here. It doesn't actually impact anything since the error is just
    // to prevent accidental use. There are no semantics around const objects.
    if (!is_this())
        CheckConstOnObjectType(pos_, type_);

    if (is_public_)
        is_read_ = true;

    if (def_ok)
        DefineSymbol(sc, this, vclass_);

    // Track 'let shared' variables so we can check they're captured.
    if (is_shared_)
        sc.shared_locals().push_back(this);

    // LHS bind should now succeed.
    if (init_)
        init_->left()->BindLval(sc);
    return true;
}

bool VarDeclBase::EnterNames(SemaContext& sc) {
    if (vclass_ != sGLOBAL && vclass_ != sSTATIC)
        return true;

    if (!Bind(sc))
        return false;

    already_bound_ = true;
    return true;
}

bool VarDeclBase::BindType(SemaContext& sc) {
    return sc.BindType(pos(), &type_, CanUsePstruct());
}

bool VarDeclBase::CanUsePstruct() const {
    if (vclass_ != sGLOBAL && vclass_ != sSTATIC)
        return false;
    return !type_.reference && type_.dim_exprs.empty();
}

bool
SymbolExpr::Bind(SemaContext& sc)
{
    return DoBind(sc, false);
}

bool
SymbolExpr::BindLval(SemaContext& sc)
{
    return DoBind(sc, true);
}

bool SymbolExpr::DoBind(SemaContext& sc, bool is_lval) {
    AutoErrorPos aep(pos_);

    if (sc.cc().in_preprocessor()) {
        sc.cc().detected_illegal_preproc_symbols() = true;

        report(pos_, 230) << name_;
    }

    ResolvedSymbol rs;
    if (!ResolveSymbol(&sc, sc.scope(), name_, &rs, kResolveIdent | kResolveType)) {
        report(pos_, 17) << name_;
        return false;
    }

    decl_ = rs.decl;

    if (auto fun = decl_->as<FunctionDecl>()) {
        assert(fun->canonical());
        decl_ = fun->canonical();
    }

    // Handle upvars.
    if (rs.enclosure) {
        auto var = decl_->to<VarDeclBase>();

        if (var->is_shared())
            rs.enclosure->AddSharedVar(var);

        decl_ = sc.func()->AddUpvar(pos_, rs.enclosure, var);
    }

    if (!is_lval)
        markusage(decl_, uREAD);
    return true;
}

bool ThisExpr::Bind(SemaContext& sc) {
    AutoErrorPos aep(pos_);

    if (auto decl = FindSymbol(sc, sc.cc().atom("this")))
        decl_ = decl->as<VarDeclBase>();

    if (!decl_) {
        error(pos_, 166);
        return false;
    }
    return true;
}

bool
CallExpr::Bind(SemaContext& sc)
{
    AutoErrorPos aep(pos_);

    if (!target_->Bind(sc))
        return false;

    bool ok = true;
    for (const auto& arg : args_)
       ok &= arg->Bind(sc);
    return ok;
}

bool
CommaExpr::Bind(SemaContext& sc)
{
    AutoErrorPos aep(pos_);

    bool ok = true;
    for (const auto& expr : exprs_) {
       ok &= expr->Bind(sc);
    }
    return ok;
}

bool
ArrayExpr::Bind(SemaContext& sc)
{
    AutoErrorPos aep(pos_);

    bool ok = true;
    for (const auto& expr : exprs_) {
       ok &= expr->Bind(sc);
    }
    return ok;
}

bool SizeofExpr::Bind(SemaContext& sc) {
    AutoErrorPos aep(pos_);

    if (!child_->Bind(sc))
        return false;
    return true;
}

bool
ChainedCompareExpr::Bind(SemaContext& sc)
{
    AutoErrorPos aep(pos_);

    bool ok = first_->Bind(sc);
    for (const auto& op : ops_)
        ok &= op.expr->Bind(sc);
    return ok;
}

bool
BinaryExprBase::Bind(SemaContext& sc)
{
    bool ok = true;
    if (IsAssignOp(token_))
        ok &= left_->BindLval(sc);
    else
        ok &= left_->Bind(sc);
    ok &= right_->Bind(sc);
    return ok;
}

bool
NewArrayExpr::Bind(SemaContext& sc)
{
    if (analyzed())
        return sema_result() != nullptr;

    if (!sc.BindType(pos_, &type_))
        return false;

    std::vector<int> dims;
    for (size_t i = 0; i < exprs_.size(); i++)
        dims.emplace_back(0);

    auto array_type = sc.cc().types()->defineArray(type_.type(), dims.data(), (int)dims.size());
    type_ = TypenameInfo(array_type);

    bool ok = true;
    for (const auto& expr : exprs_)
        if (expr)
            ok &= expr->Bind(sc);
    return ok;
}

bool
StructExpr::Bind(SemaContext& sc)
{
    bool ok = true;
    for (const auto& field : fields_)
        ok &= field->value->Bind(sc);
    return ok;
}

bool
IfStmt::Bind(SemaContext& sc)
{
    bool ok = cond_->Bind(sc);
    ok &= on_true_->Bind(sc);
    if (on_false_)
        ok &= on_false_->Bind(sc);
    return ok;
}

bool
ReturnStmt::Bind(SemaContext& sc)
{
    if (!expr_)
        return true;

    return expr_->Bind(sc);
}

bool
DoWhileStmt::Bind(SemaContext& sc)
{
    bool ok = cond_->Bind(sc);
    ok &= body_->Bind(sc);
    return ok;
}

bool
ForStmt::Bind(SemaContext& sc)
{
    bool ok = true;

    ke::Maybe<AutoCreateScope> enter_scope;
    if (init_) {
        if (!init_->is(StmtKind::ExprStmt))
            enter_scope.init(sc, sLOCAL, &scope_);

        ok &= init_->Bind(sc);
    }

    if (cond_)
        ok &= cond_->Bind(sc);
    if (advance_)
        ok &= advance_->Bind(sc);
    ok &= body_->Bind(sc);
    return ok;
}

bool
SwitchStmt::Bind(SemaContext& sc)
{
    bool ok = expr_->Bind(sc);

    if (default_case_)
        ok &= default_case_->Bind(sc);

    for (const auto& pair : cases_) {
        for (const auto& expr : pair.first)
            ok &= expr->Bind(sc);
        ok &= pair.second->Bind(sc);
    }
    return ok;
}

bool FunctionDecl::EnterNames(SemaContext& sc) {
    FunctionDecl* other = nullptr;
    // Handle forwards.
    if (Decl* found = FindSymbol(sc, name_)) {
        if ((other = CanRedefine(found)) == nullptr)
            return false;
        assert(!other || !other->proto_or_impl_);
    }

    if (other) {
        proto_or_impl_ = other;
        other->proto_or_impl_ = this;
    } else {
        auto scope = is_static() ? sSTATIC : sGLOBAL;
        DefineSymbol(sc, this, scope);
    }
    return true;
}

FunctionDecl* FunctionDecl::CanRedefine(Decl* other_decl) {
    FunctionDecl* fun = other_decl->as<FunctionDecl>();
    if (!fun) {
        report(pos_, 21) << name_;
        return nullptr;
    }

    if (fun->is_forward() && !is_forward() && !is_native() && !is_stock() && !is_static()) {
        if (!is_public()) {
            report(pos_, 245) << name_;

            set_is_public();
            return fun;
        }

        if (fun->impl()) {
            report(pos_, 21) << name_;
            return nullptr;
        }
        return fun;
    }

    if (fun->body()) {
        if (is_forward() && !fun->is_public()) {
            report(pos_, 412) << name_;
            return nullptr;
        }
        if (body()) {
            report(pos_, 21) << name_;
            return nullptr;
        }
        if (fun->proto_or_impl_) {
            report(pos_, 21) << name_;
            return nullptr;
        }
        return fun;
    }

    report(pos(), 21) << name_;
    return nullptr;
}

bool FunctionExpr::Bind(SemaContext& sc) {
    if (!decl_->name()) {
        auto enclosing = sc.func();
        uint32_t file_idx = sc.cc().sources()->GetSourceFileIndex(pos_);
        std::string name = ".fn_expr@";
        name += sc.cc().sources()->opened_files()[file_idx]->basename();
        name += ":" + std::to_string(pos_.line) + ".";
        name += std::to_string(enclosing ? enclosing->next_lambda_id()
                                         : sc.sema()->next_fun_expr_count());
        decl_->set_name(sc.cc().atom(name));
    }

    if (sc.func())
        sc.func()->AddReferenceTo(decl_->canonical());

    return decl_->Bind(sc);
}

bool FunctionDecl::Bind(SemaContext& outer_sc) {
    if (is_bound_)
        return true;
    set_is_bound();

    if (outer_sc.func())
        outer_ = outer_sc.func();

    if (!outer_sc.BindType(pos_, &decl_.type))
        return false;

    if (!decl_.type.dim_exprs.empty())
        ResolveArrayType(outer_sc.sema(), pos_, &decl_.type, sLOCAL);

    CheckConstOnObjectType(pos_, decl_.type);

    // The forward's prototype is canonical. If this symbol has a forward, we
    // don't set or override the return type when we see the public
    // implementation. Note that args are checked similarly in BindArgs.
    if (!prototype()->is_forward() || is_forward_)
        explicit_return_type_ = decl_.type.is_new;

    // Ensure |this| argument exists.
    if (this_type_) {
        typeinfo_t typeinfo = {};
        typeinfo.set_type(this_type_);
        // Enum structs are never const, even as |this|.
        typeinfo.is_const = !this_type_->isEnumStruct();

        auto decl = new ArgDecl(pos_, outer_sc.cc().atom("this"), typeinfo, sARGUMENT,
                                VARDECL_DEFAULT, nullptr);
        decl->set_is_this();
        assert(args_[0] == nullptr);
        args_[0] = decl;
    }

    // Bind all argument types, so we can get an operator name if needed.
    bool ok = true;
    for (const auto& decl : args_)
        ok &= decl->BindType(outer_sc);

    // Bind default arguments with the outer scope, so they can't see other arguments.
    for (const auto& decl : args_) {
        if (decl && decl->init())
            ok &= decl->init_rhs()->Bind(outer_sc);
    }

    if (!ok)
        return false;

    SemaContext sc(outer_sc, this);
    auto restore_sc = ke::MakeScopeGuard([&outer_sc]() {
        outer_sc.sema()->set_context(&outer_sc);
    });
    sc.sema()->set_context(&sc);

    if (name_ && name_->str() == uMAINFUNC) {
        if (!args_.empty())
            error(pos_, 5);     /* "main()" functions may not have any arguments */
        is_live_ = true;
        is_public_ = true;
    }

    ke::Maybe<AutoEnterScope> enter_scope;
    if (!args_.empty()) {
        enter_scope.init(sc, sARGUMENT);
        scope_ = sc.scope();

        for (const auto& arg : args_)
            ok &= arg->Bind(sc);

        if (this_type_ && ok)
            markusage(args_[0], uREAD);
    }

    // Create FunctionType from resolved signature. This must happen after
    // arg->Bind(), which resolves array dimensions into the arg types.
    std::vector<QualType> ft_args;
    bool variadic = false;
    for (const auto& arg : args_) {
        if (arg->type_info().is_varargs) {
            variadic = true;
        } else {
            ft_args.emplace_back(arg->type());
        }
    }
    FunctionType::Convention conv = outer_ ? FunctionType::Closure : FunctionType::Typed;
    auto ft = outer_sc.cc().types()->defineFunction(
        QualType(decl_.type.type, decl_.type.is_const), ft_args, variadic, conv);
    set_function_type(ft);

    ok &= BindArgs(sc);

    if (body_)
        ok &= body_->Bind(sc);

    // Check for 'shared' variables that were never captured by any closure.
    for (auto* stmt : prebody()) {
        if (auto* var = stmt->as<VarDeclBase>()) {
            if (var->is_shared() && !var->is_captured()) {
                report(var->pos(), 482) << var->name()->chars();
                ok = false;
            }
        }
    }

    for (auto* var : sc.shared_locals()) {
        if (!var->is_captured()) {
            report(var->pos(), 482) << var->name()->chars();
            ok = false;
        }
    }

    return ok;
}

bool FunctionDecl::BindArgs(SemaContext& sc) {
    AutoCountErrors errors;

    for (auto& var : args_) {
        if (var->type()->isReference())
            var->set_is_read();
        if (is_callback_ || is_public_)
            var->set_is_read();

        /* arguments of a public function may not have a default value */
        if (is_public_ && var->init_rhs())
            report(var->pos(), 59) << var->name();
    }

    if (!proto_or_impl_)
        return errors.ok();

    // If we get here, we're a public and forward pair, and we need to compare
    // to make sure the argument lists are compatible.
    token_pos_t error_pos = impl()->pos();

    size_t fwd_argc = prototype()->args().size();
    size_t impl_argc = impl()->args().size();

    // We allow forwards to omit arguments in their signature, so this is not
    // a straight-up equality test.
    if (this == impl() && impl_argc > fwd_argc) {
        report(error_pos, 25);
        return false;
    }

    if (!canonical()->checked_one_signature) {
        canonical()->checked_one_signature = true;
        return errors.ok();
    }
    if (!canonical()->compared_prototype_args) {
        if (this == impl() &&
            prototype()->return_type()->isVoid() &&
            return_type()->isInt() &&
            !type_info().is_new)
        {
	    // We got something like:
	    //    forward void X();
	    //    public X()
	    //
	    // Switch our decl type to void.
            update_return_type(prototype()->return_type());
        }
        auto impl_fun = impl();
        auto proto_fun = prototype();
        for (size_t i = 0; i < impl_argc; i++) {
            if (!argcompare(impl_fun->args()[i], proto_fun->args()[i]))
                report(error_pos, 181) << impl_fun->args()[i]->name();
        }
        canonical()->compared_prototype_args = true;
    }
    return errors.ok();
}

bool
PragmaUnusedStmt::Bind(SemaContext& sc)
{
    std::vector<Decl*> symbols;
    for (const auto& name : names_) {
        auto decl = FindSymbol(sc, name);
        if (!decl || !(decl->as<VarDeclBase>() || decl->as<FunctionDecl>())) {
            report(pos_, 17) << name;
            continue;
        }
        symbols.emplace_back(decl);
    }

    symbols_ = PoolArray<Decl*>(symbols);

    return names_.size() == symbols_.size();
}

class EnumStructRecursionChecker final {
  public:
    explicit EnumStructRecursionChecker(Type* es)
      : es_(es)
    {}

    bool CheckRecursion(Type* other) {
        visited_.clear();

        if (!Enqueue(other))
            return false;

        while (!worklist_.empty()) {
            auto type = ke::PopBack(&worklist_);

            if (auto at = type->as<ArrayType>()) {
                // Dynamic references are ok (even though we don't allow them
                // anyway). Fixed are problematic since it would lead to
                // recursive construction.
                if (at->size() == 0)
                    continue;

                if (!Enqueue(at->inner()))
                    return false;
            } else if (auto es = type->asEnumStruct()) {
                for (const auto& field : es->fields()) {
                    auto ti = field->type_info();
                    if (ti.type && !Enqueue(ti.type))
                        return false;
                }
            }
        }

        return true;
    }

    bool Enqueue(Type* type) {
        if (type == es_)
            return false;

        if (auto result = visited_.insert(type); result.second)
            worklist_.emplace_back(type);
        return true;
    }

  private:
    Type* es_;
    std::vector<Type*> worklist_;
    std::unordered_set<Type*> visited_;
};

bool EnumStructDecl::EnterTypes(SemaContext& sc) {
    if (!CheckTypeNameRedefinition(sc, name_, pos_))
        return false;

    type_ = sc.cc().types()->defineEnumStruct(name_, this);
    AddScopedType(sc, type_);
    return true;
}

bool EnumStructDecl::EnterNames(SemaContext& sc) {
    AutoCountErrors errors;

    AutoErrorPos error_pos(pos_);

    if (!CheckNameRedefinition(sc, name(), pos_, sGLOBAL))
        return false;

    std::unordered_set<Atom*> seen;
    EnumStructRecursionChecker esrc(type_);

    for (auto& field : fields_) {
        if (!sc.BindType(field->pos(), &field->mutable_type_info()))
            continue;

        if (!field->type_info().dim_exprs.empty()) {
            if (!ResolveArrayType(sc.sema(), field->pos(), &field->mutable_type_info(),
                                  sENUMFIELD)) {
                continue;
            }

            auto at = field->type()->as<ArrayType>();
            if (at->inner()->isArray()) {
                error(field->pos(), 65);
                continue;
            }
            if (at->size() == 0) {
                error(field->pos(), 81);
                continue;
            }
        }

        if (field->type()->isHeapItem()) {
            report(field->pos(), 83) << field->name();
            continue;
        }

        if (field->type_info().is_const)
            report(field->pos(), 94) << field->name();

        if (seen.count(field->name())) {
            report(field->pos(), 103) << field->name() << "enum struct";
            continue;
        }
        seen.emplace(field->name());

        if (!esrc.CheckRecursion(field->type().unqualified())) {
            report(field->pos(), 87) << name_;
            continue;
        }

        if (!field->type()->isAllowedInNativeCall())
            type_->forbidInNativeCall();
    }

    if (fields_.empty())
        report(pos_, 119) << name_;

    for (const auto& decl : methods_) {
        if (seen.count(decl->name())) {
            report(decl->pos(), 103) << decl->name() << "enum struct";
            continue;
        }
        seen.emplace(decl->name());
    }

    return errors.ok();
}

bool EnumStructDecl::Bind(SemaContext& sc) {
    AutoCountErrors errors;
    for (const auto& fun : methods_) {
        auto inner_name = DecorateInnerName(name_, fun->decl_name());
        if (!inner_name)
            continue;

        fun->set_name(inner_name);
        fun->set_this_type(type_);
        fun->Bind(sc);
    }
    return errors.ok();
}

bool ClassDecl::EnterTypes(SemaContext& sc) {
    if (!CheckTypeNameRedefinition(sc, name_, pos_))
        return false;
    type_ = sc.cc().types()->defineClass(name_, this);
    AddScopedType(sc, type_);
    return true;
}

bool ClassDecl::EnterNames(SemaContext& sc) {
    AutoCountErrors errors;

    AutoErrorPos error_pos(pos_);

    if (!CheckNameRedefinition(sc, name(), pos_, sGLOBAL))
        return false;

    std::unordered_set<Atom*> seen;

    for (auto& field : fields_) {
        if (!sc.BindType(field->pos(), &field->mutable_type_info()))
            continue;

        if (!field->type_info().dim_exprs.empty()) {
            if (!ResolveArrayType(sc.sema(), field->pos(), &field->mutable_type_info(),
                                  sCLASSFIELD)) {
                continue;
            }
        }

        if (field->type_info().is_const)
            report(field->pos(), 94) << field->name();

        if (seen.count(field->name())) {
            report(field->pos(), 103) << field->name() << "class";
            continue;
        }
        seen.emplace(field->name());

        if (!field->type()->isAllowedInNativeCall())
            type_->forbidInNativeCall();
    }

    for (const auto& prop : properties_) {
        if (seen.count(prop->name())) {
            report(prop->pos(), 103) << prop->name() << "class";
            continue;
        }
        seen.emplace(prop->name());
    }

    for (const auto& decl : methods_) {
        if (seen.count(decl->name())) {
            report(decl->pos(), 103) << decl->name() << "class";
            continue;
        }
        seen.emplace(decl->name());

        if (decl->is_ctor()) {
            if (ctor_) {
                report(decl, 485);
                continue;
            }
            ctor_ = decl;
        }
    }

    return errors.ok();
}

static Atom* DecoratePropertyAccessorName(Atom* class_name, Atom* prop_name, const char* suffix) {
    auto full = ke::StringPrintf("%s.%s%s", class_name->chars(), prop_name->chars(), suffix);
    return CompileContext::get().atom(full);
}

bool ClassDecl::Bind(SemaContext& sc) {
    AutoCountErrors errors;
    for (const auto& prop : properties_) {
        if (!sc.BindType(prop->pos(), &prop->mutable_type_info()))
            continue;

        if (prop->type_info().dim_exprs.size() > 0) {
            report(prop, 82);
            continue;
        }
        if (prop->type_info().type->isEnumStruct()) {
            report(prop, 117);
            continue;
        }

        if (prop->getter() && BindGetter(sc, prop, type_)) {
            auto name = DecoratePropertyAccessorName(name_, prop->name(), ".get");
            prop->getter()->set_name(name);
        }
        if (prop->setter() && BindSetter(sc, prop, type_)) {
            auto name = DecoratePropertyAccessorName(name_, prop->name(), ".set");
            prop->setter()->set_name(name);
        }
    }

    for (const auto& fun : methods_) {
        if (fun->is_ctor()) {
            if (fun->is_static())
                report(fun, 175);

            auto& type = fun->mutable_type_info();
            type.set_type(sc.cc().types()->type_void());

            if (!fun->is_static())
                fun->set_this_type(type_);
        } else if (!fun->is_static()) {
            fun->set_this_type(type_);
        }

        if (!fun->Bind(sc))
            continue;

        if (fun->is_ctor() && fun->signature()->variadic())
            report(fun, 486);

        fun->set_name(DecorateInnerName(name_, fun->decl_name()));
    }
    return errors.ok();
}

Atom*
Decl::DecorateInnerName(Atom* parent_name, Atom* field_name)
{
    auto full_name = ke::StringPrintf("%s.%s", parent_name->chars(), field_name->chars());
    return CompileContext::get().atom(full_name);
}

bool MethodmapDecl::EnterTypes(SemaContext& sc) {
    assert(sc.scope()->IsGlobalOrFileStatic());
    if (auto type = ResolveType(sc, name_)) {
        if (!type->isEnum()) {
            report(pos_, 432) << name_;
            return false;
        }
        type->setMethodmap(this);
        type_ = type;
    } else {
        type_ = sc.cc().types()->defineMethodmap(name_, this);
        AddScopedType(sc, type_);
    }
    return true;
}

bool MethodmapDecl::EnterNames(SemaContext& sc) {
    AutoErrorPos error_pos(pos_);

    auto& cc = sc.cc();
    if (auto prev_decl = FindSymbol(cc.globals(), name_)) {
        auto ed = prev_decl->as<EnumDecl>();
        if (!ed) {
            report(pos_, 11) << name_;
            return false;
        }
        if (ed->mm()) {
            report(pos_, 443) << name_;
            return false;
        }
        ed->set_mm(this);
    }

    std::unordered_map<Atom*, Decl*> names;
    for (auto& prop : properties_) {
        if (names.count(prop->name())) {
            report(prop, 103) << prop->name() << "methodmap";
            continue;
        }
        names.emplace(prop->name(), prop);
    }

    for (auto& method : methods_) {
        if (names.count(method->decl_name())) {
            report(method->pos(), 103) << method->decl_name() << "methodmap";
            continue;
        }
        names.emplace(method->decl_name(), method);

        if (method->is_dtor()) {
            if (dtor_) {
                report(method, 154) << method->name();
                continue;
            }

            if (method->decl_name() != name_)
                report(method, 440);

            // Hack: modify name.
            method->decl().name = cc.atom("~" + name_->str());

            dtor_ = method;
        } else if (method->is_ctor()) {
            if (ctor_) {
                report(method, 113) << method->name();
                continue;
            }
            ctor_ = method;
        }
    }
    return true;
}

bool MethodmapDecl::Bind(SemaContext& sc) {
    AutoCountErrors errors;

    is_bound_ = true;

    if (extends_) {
        Type* parent_type = ResolveType(sc, extends_);
        if (parent_type && parent_type->kind() == TypeKind::Methodmap)
            parent_ = parent_type->asMethodmap();
        if (!parent_)
            report(pos_, 102) << "methodmap" << extends_;
    }

    if (parent_) {
        if (!parent_->is_bound())
            report(pos_, 409) << extends_;

        for (auto iter = parent_; iter; iter = iter->parent_) {
            if (iter == this) {
                parent_ = nullptr;
                report(pos_, 410);
            }
        }
    }

    if (parent_)
        nullable_ = parent_->nullable();

    for (const auto& prop : properties_) {
        if (!sc.BindType(prop->pos(), &prop->mutable_type_info()))
            return false;

        if (prop->type_info().dim_exprs.size() > 0) {
            report(prop, 82);
            continue;
        }
        if (prop->type_info().type->isEnumStruct()) {
            report(prop, 117);
            continue;
        }

        if (prop->getter() && BindGetter(sc, prop, type_)) {
            auto name = DecoratePropertyAccessorName(name_, prop->name(), ".get");
            prop->getter()->set_name(name);
        }
        if (prop->setter() && BindSetter(sc, prop, type_)) {
            auto name = DecoratePropertyAccessorName(name_, prop->name(), ".set");
            prop->setter()->set_name(name);
        }
    }

    for (const auto& method : methods_) {
        if (method->is_ctor()) {
            // Constructors may not be static.
            if (method->is_static())
                report(method, 175);

            auto& type = method->mutable_type_info();
            type.set_type(type_);
            type.is_new = true;
        } else if (method->is_dtor()) {
            if (method->is_static())
                report(method, 441);
            if (method->args().size() > 1)
                report(method, 438);
            if (!method->is_native())
                report(method, 118);

            auto& type = method->mutable_type_info();
            if (type.type || type.type_atom)
                report(method, 439);
            type.set_type(sc.cc().types()->type_void());
            type.is_new = true;
        } else if (!method->type_info().bindable()) {
            // Parsed as a constructor, but not using the map name. This is illegal.
            report(method, 114) << "constructor" << "methodmap" << name_;
            continue;
        }

        if (!method->is_static() && !method->is_ctor())
            method->set_this_type(type_);

        if (!method->Bind(sc))
            continue;

        method->set_name(DecorateInnerName(name_, method->decl_name()));
    }
    return errors.ok();
}

bool LayoutDecl::BindGetter(SemaContext& sc, PropertyDecl* prop, Type* type) {
    auto fun = prop->getter();

    // There should be no extra arguments.
    size_t expected_args = prop->is_static() ? 0 : 1;
    if (fun->args().size() > expected_args) {
        report(fun->pos(), 127);
        return false;
    }

    if (!prop->is_static())
        fun->set_this_type(type);

    if (!fun->Bind(sc))
        return false;
    return true;
}

bool LayoutDecl::BindSetter(SemaContext& sc, PropertyDecl* prop, Type* type) {
    auto fun = prop->setter();

    size_t expected_args = prop->is_static() ? 1 : 2;
    if (fun->args().size() != expected_args) {
        report(prop, 150) << prop->type();
        return false;
    }

    if (!prop->is_static())
        fun->set_this_type(type);

    if (!fun->Bind(sc))
        return false;

    auto decl = fun->args()[expected_args - 1];
    if (decl->init_rhs() || decl->type_info().qualified() != prop->type()) {
        report(prop, 150) << prop->type();
        return false;
    }
    return true;
}

bool
CastExpr::Bind(SemaContext& sc)
{
    bool ok = true;
    ok &= sc.BindType(pos_, &type_);
    ok &= expr_->Bind(sc);
    return ok;
}

bool
StaticAssertStmt::Bind(SemaContext& sc)
{
    return expr_->Bind(sc);
}

bool
ChangeScopeNode::EnterNames(SemaContext& sc)
{
    sc.set_scope(scope_);
    return true;
}

bool
ChangeScopeNode::Bind(SemaContext& sc)
{
    sc.set_scope(scope_);
    return true;
}

SymbolScope* SemaContext::ScopeForAdd() {
    if (!scope_creator_)
        return scope();

    // Note, when lazily creating scopes, the initial parent may be wrong. We
    // do this so scope lookups work as normal. However if we wind up having
    // to lazily create an intervening scope, the parent chain gets fixed up
    // automatically.
    //
    // Once we leave a scope, the hierarchy is never used again, so this fixup
    // is not super important (yet).
    if (scope_ == scope_creator_->prev())
        scope_ = new SymbolScope(scope_, scope_creator_->kind());
    return scope_;
}

AutoCreateScope::AutoCreateScope(SemaContext& sc, ScopeKind kind, SymbolScope** where)
  : sc_(sc),
    kind_(kind),
    where_(where),
    prev_(sc.scope()),
    prev_creator_(sc.scope_creator())
{
    sc.set_scope_creator(this);
}

AutoCreateScope::~AutoCreateScope() {
    if (sc_.scope() == prev_) {
        // We never changed scopes. If there's another lazy scope context, move
        // all the pending scopes (needing a parent) upwards. Otherwise, we'll
        // need to reparent to the top scope.
        if (prev_creator_)
            ke::MoveExtend(&prev_creator_->pending_, &pending_);
    } else {
        *where_ = sc_.scope();

        // Reparent the new scope.
        if (prev_creator_)
            prev_creator_->pending_.emplace_back(sc_.scope());
        else
            sc_.scope()->set_parent(prev_);
    }

    // Reparent our pending list. If we never created a new scope, these get
    // assigned to the previous top scope.
    for (const auto& child : pending_)
        child->set_parent(sc_.scope());

    sc_.set_scope(prev_);
    sc_.set_scope_creator(prev_creator_);
}

} // namespace cc
} // namespace sp
