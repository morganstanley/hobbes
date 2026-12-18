/* A Bison parser, made by GNU Bison 3.8.2.  */

/* Bison implementation for Yacc-like parsers in C

   Copyright (C) 1984, 1989-1990, 2000-2015, 2018-2021 Free Software Foundation,
   Inc.

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program.  If not, see <https://www.gnu.org/licenses/>.  */

/* As a special exception, you may create a larger work that contains
   part or all of the Bison parser skeleton and distribute that work
   under terms of your choice, so long as that work isn't itself a
   parser generator using the skeleton or a modified version thereof
   as a parser skeleton.  Alternatively, if you modify or redistribute
   the parser skeleton itself, you may (at your option) remove this
   special exception, which will cause the skeleton and the resulting
   Bison output files to be licensed under the GNU General Public
   License without this special exception.

   This special exception was added by the Free Software Foundation in
   version 2.2 of Bison.  */

/* C LALR(1) parser skeleton written by Richard Stallman, by
   simplifying the original so-called "semantic" parser.  */

/* DO NOT RELY ON FEATURES THAT ARE NOT DOCUMENTED in the manual,
   especially those whose name start with YY_ or yy_.  They are
   private implementation details that can be changed or removed.  */

/* All symbols defined below should begin with yy or YY, to avoid
   infringing on user name space.  This should be done even for local
   variables, as they might otherwise be expanded by user macros.
   There are some unavoidable exceptions within include files to
   define necessary library symbols; they are noted "INFRINGES ON
   USER NAME SPACE" below.  */

/* Identify Bison output, and Bison version.  */
#define YYBISON 30802

/* Bison version string.  */
#define YYBISON_VERSION "3.8.2"

/* Skeleton name.  */
#define YYSKELETON_NAME "yacc.c"

/* Pure parsers.  */
#define YYPURE 0

/* Push parsers.  */
#define YYPUSH 0

/* Pull parsers.  */
#define YYPULL 1




/* First part of user prologue.  */
#line 1 "hexpr.y"

#include <exception>
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wold-style-cast"

using YYLTYPE = struct YYLTYPE {
  int first_line;
  int first_column;
  int last_line;
  int last_column;
};
#define YYLTYPE_IS_DECLARED 1

#define YYLLOC_DEFAULT(L, R, N) \
  if (N) { \
    (L).first_line   = YYRHSLOC(R, 1).first_line; \
    (L).first_column = YYRHSLOC(R, 1).first_column; \
    (L).last_line    = YYRHSLOC(R, N).last_line; \
    (L).last_column  = YYRHSLOC(R, N).last_column; \
  } else { \
    (L).first_line = (L).last_line = YYRHSLOC(R, 0).last_line; \
    (L).first_column = (L).last_column = YYRHSLOC(R, 0).last_column; \
  }
#line 26 "hexpr.y"

#include <cstdio>
#include <hobbes/db/bindings.H>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/module.H>
#include <hobbes/lang/pat/pattern.H>
#include <hobbes/lang/type.H>
#include <hobbes/lang/typepreds.H>
#include <hobbes/parse/grammar.H>
#include <hobbes/parse/lalr.H>
#include <hobbes/read/pgen/hexpr.parse.H>
#include <hobbes/util/array.H>
#include <hobbes/util/autorelease.H>
#include <hobbes/util/str.H>
#include <stdexcept>
#include <string>
#include <vector>

using namespace hobbes;

using LetBinding = std::pair<PatternPtr, ExprPtr>;
using LetBindings = std::vector<LetBinding>;

cc*         yyParseCC;
Module*     yyParsedModule = nullptr;
std::string yyParsedVar;
Expr*       yyParsedExpr   = nullptr;
std::string yyMatchDiagram;
std::string yyModulePath;
YYLTYPE     yyErrPos;

extern std::string yyVexpLexError;

extern void wantIndent(bool f);

extern int yylex();
void yyerror(const char* s) {
  yyVexpLexError = std::string(s);
  yyErrPos       = yylloc;
}

LexicalAnnotation m(const YYLTYPE& p) {
  return LexicallyAnnotated::make(Pos(p.first_line, p.first_column), Pos(p.last_line, p.last_column));
}

LexicalAnnotation m(const YYLTYPE& p0, const YYLTYPE& p1) {
  return LexicallyAnnotated::make(Pos(p0.first_line, p0.first_column), Pos(p1.last_line, p1.last_column));
}

#define TAPP0(fn,la)          new App(fn, list<ExprPtr>(), la)
#define TAPP1(fn,x0,la)       new App(fn, list(ExprPtr(x0)), la)
#define TAPP2(fn,x0,x1,la)    new App(fn, list(ExprPtr(x0),ExprPtr(x1)), la)
#define TAPP3(fn,x0,x1,x2,la) new App(fn, list(ExprPtr(x0),ExprPtr(x1),ExprPtr(x2)), la)

Expr* pickNestedExp(Exprs* exprs, const LexicalAnnotation& la) {
  if (exprs->empty()) {
    return new Unit(la);
  } else if (exprs->size() == 1) {
    // copying recurs once per level, and runs before the parser's nesting bound
    // sees the tree: '(1+1+...)' with 200,000 terms overflowed the stack here
    // although the same chain without the parentheses is rejected cleanly
    checkNestingDepth((*exprs)[0]);
    return (*exprs)[0]->clone();
  } else {
    MkRecord::FieldDefs fds;
    for (size_t i = 0; i < exprs->size(); ++i) {
      fds.push_back(MkRecord::FieldDef(".f" + str::from(i), (*exprs)[i]));
    }
    return new MkRecord(fds, la);
  }
}

Pattern* pickNestedPat(Patterns* pats, const LexicalAnnotation& la) {
  if (pats->empty()) {
    return new MatchLiteral(PrimitivePtr(new Unit(la)), la);
  } else {
    MatchRecord::Fields fds;
    for (size_t i = 0; i < pats->size(); ++i) {
      fds.push_back(MatchRecord::Field(".f" + str::from(i), (*pats)[i]));
    }
    return new MatchRecord(fds, la);
  }
}

PatternRows normPatternRules(PatternRows rs, const LexicalAnnotation& la) {
  if (!rs.empty() && !rs.back().result) {
    throw annotated_error(la, "match table can't end with fall-through row");
  }

  for (size_t i = rs.size(); i > 0; --i) {
    if (!rs[i-1].result) {
      rs[i-1].result = rs[i].result;
    }
  }
  return rs;
}

// (the bindings are compiled together rather than one at a time around the
//  rest, which read the body once for every binding -- see compileLetMatch)
Expr* compileNestedLetMatch(const LetBindings& bs, const ExprPtr& e, const LexicalAnnotation& la) {
  return compileLetMatch(yyParseCC, bs, e, la)->clone();
}

Expr* makeRefutablePatternFn(const Patterns& ps, const ExprPtr& e, const LexicalAnnotation& la) {
  str::seq vns;
  Exprs    vnes;
  Patterns els;
  for (size_t i = 0; i < ps.size(); ++i) {
    std::string vname = ".arg" + str::from(i);
    vns.push_back(vname);
    vnes.push_back(isUnitPat(ps[i]) ? assume(var(vname, la), primty("unit"), la) : var(vname, la));
    els.push_back(PatternPtr(new MatchAny("_", la)));
  }
  return
    new Fn(vns,
      compileMatch(yyParseCC, vnes, list(
        PatternRow(ps,  justE(e, la)),
        PatternRow(els, nothingE(la))
      ), la),
      la
    );
}

Expr* makeIrrefutablePatternFn(const Patterns& ps, const ExprPtr& e, const LexicalAnnotation& la) {
  str::seq vns;
  Exprs    vnes;
  for (size_t i = 0; i < ps.size(); ++i) {
    std::string vname = ".arg" + str::from(i);
    vns.push_back(vname);
    vnes.push_back(isUnitPat(ps[i]) ? assume(var(vname, la), primty("unit"), la) : var(vname, la));
  }
  return new Fn(vns, compileMatch(yyParseCC, vnes, list(PatternRow(ps, e)), la), la);
}

Expr* makePatternFn(const Patterns& ps, const ExprPtr& e, const LexicalAnnotation& la) {
  for (const auto& p : ps) {
    if (refutable(p)) {
      return makeRefutablePatternFn(ps, e, la);
    }
  }
  return makeIrrefutablePatternFn(ps, e, la);
}

Expr* makeProjSeq(Expr* rec, const str::seq& fields, const LexicalAnnotation& la) {
  for (const auto& f : fields) {
    rec = new Proj(ExprPtr(rec), f, la);
  }
  return rec;
}

// a quoted expression becomes part of a type, and making that type prints
// the expression (TExpr::make interns it by its printed form). That runs in
// the parser action, before the nesting check readExpr/readModule apply to
// what the parse returns (see parser.C), so it is applied here first: a
// quoted expression that nests past the bound would otherwise run the stack
// out in show() before the parse finished
MonoTypePtr quotedExprType(Expr* e) {
  ExprPtr ep(e);
  checkNestingDepth(ep);
  return TApp::make(primty("quote"), list(texpr(ep)));
}

// The parser's own stack bounds how deeply most type syntax can nest, since
// each level of it is a symbol held there. Two things escape that, and made
// types as deep as the text was long (or deeper), which the actions below
// then walked by recursion while the parse was still under way -- to replace
// aliases in a parenthesised type, to lay out a record, to print a quoted
// expression -- and ran the stack out:
//
//  * 'T@?' is left-recursive, so each '@?' is reduced as it is read and
//    'int@?@?...' nests a level for every two characters;
//  * a type alias the compiler already knows stands for a type of any depth,
//    and an alias with parameters multiplies: with 'type W a = a@?@?...',
//    '(W (W (W int)))' is three times as deep as W.
//
// So a type is bounded where either of those makes one, by the limit that
// expressions have (the two are levels of one nesting: see nestingDepth),
// and before the type made is handed on. What an alias is applied to is
// bounded before the alias is expanded as well, because expanding walks it.
// Other type syntax (records, arrays, functions) is bounded only by the
// parser's stack, which holds up to 10,000 symbols (YYMAXDEPTH), each of them
// a level or two. So a type can still pass the limit by a few thousand levels
// while it is being read, until the checks on what the parse returns see it
// (see parser.C); the actions that build that syntax do not walk it.
//
// These run at every '@?' and every parenthesis, on types that contain the
// ones measured a moment before, so the depths found are remembered for the
// length of the read (the NestingDepthScope that each read opens: see
// parser.C) and each check walks only what is new.
MonoTypePtr boundedType(const MonoTypePtr& t) {
  checkNestingDepth(t);
  return t;
}

MonoTypePtr boundedFileRefTy(const MonoTypePtr& t) {
  return boundedType(fileRefTy(t));
}

MonoTypePtr withoutTypeAliases(const MonoTypePtr& t) {
  return boundedType(yyParseCC->replaceTypeAliases(boundedType(t)));
}

Expr* mkAIndex(const ExprPtr& arr, const ExprPtr& idx, const LexicalAnnotation& la) {
  return new AIndex(arr, fncall(var("arrayIndexFrom", la), list(idx), la), la);
}

Expr* maybeArraySliceWithTime(const ExprPtr& e, const std::string& t, const LexicalAnnotation& la) {
  auto cs = str::csplit(t, ":");
  if (cs.size() == 2) {
    auto i = str::to<int>(cs[0]);
    auto f = str::to<int>(cs[1]);
    return new App(var("slice", la), list(e, constant(i, la), constant(f, la)), la);
  } else {
    return mkAIndex(e, ExprPtr(mkTimeExpr(t, la)), la);
  }
}

MonoTypePtr monoTypeByName(const std::string& tn) {
  if (isPrimName(tn) || yyParseCC->isTypeAliasName(tn)) {
    return withoutTypeAliases(Prim::make(tn));
  } else if (yyParseCC->isTypeName(tn)) {
    return boundedType(Prim::make(tn, yyParseCC->namedTypeRepresentation(tn)));
  } else {
    return TVar::make(tn);
  }
}

MonoTypePtr accumTApp(const MonoTypes& ts) {
  if (ts.empty()) {
    throw std::runtime_error("Internal parser error for type applications");
  } else if (ts.size() == 1) {
    return ts[0];
  } else {
    return MonoTypePtr(TApp::make(ts[0], drop(ts, 1)));
  }
}

// a qualified type that opens with "(" id ... ")" reads as a constraint list to
// this LALR(1) parser, so a type application written that way -- "(Box0 int)",
// "(Box0 int) -> int" -- is first reduced as a constraint and only then found
// not to be followed by "=>".  Recover the type it spells.
MonoTypePtr tyAppFromConstraints(const Constraints& cs) {
  if (cs.size() != 1) {
    throw std::runtime_error("syntax error, expecting => after a list of type constraints");
  }
  const auto& c = *cs[0];
  return withoutTypeAliases(MonoTypePtr(TApp::make(monoTypeByName(c.name()), c.arguments())));
}

MonoTypePtr makeTupleType(const MonoTypes& mts) {
  if (mts.size() == 1) {
    return clone(mts[0]);
  } else {
    Record::Members tms;
    for (unsigned int i = 0; i < mts.size(); ++i) {
      tms.push_back(Record::Member(".f" + str::from(i), mts[i]));
    }
    return Record::make(tms);
  }
}

MonoTypePtr makeSumType(const MonoTypes& mts) {
  Variant::Members ms;
  for (unsigned int i = 0; i < mts.size(); ++i) {
    ms.push_back(Variant::Member(".f" + str::from(i), mts[i], i));
  }
  return Variant::make(ms);
}

MonoTypePtr makeRecType(const Record::Members& tms) {
  return Record::make(tms);
}

static MonoTypePtr makePVarTypeImp(const Variant::Members &vms,
                                   const LexicalAnnotation *la) {
  const auto sanityCheck = [&] {
    auto tvms = vms;
    std::sort(tvms.begin(), tvms.end(),
              [](const auto &a, const auto &b) { return a.id < b.id; });
    const auto it = std::adjacent_find(
        tvms.cbegin(), tvms.cend(),
        [](const auto &a, const auto &b) { return a.id == b.id; });
    if (it != tvms.cend()) {
      const auto es =
          "penum has duplicated value(" + std::to_string(it->id) + ")";
      if (la != nullptr) {
        throw annotated_error(*la, es);
      } else {
        throw std::runtime_error(es);
      }
    }
  };

  sanityCheck();
  return Variant::make(vms);
}

MonoTypePtr makePVarType(const Variant::Members &vms) {
  return makePVarTypeImp(vms, nullptr);
}

MonoTypePtr makePVarType(const Variant::Members &vms,
                         const LexicalAnnotation &la) {
  return makePVarTypeImp(vms, &la);
}

MonoTypePtr makeVarType(const Variant::Members& vms) {
  Variant::Members tvms = vms;
  for (unsigned int i = 0; i < tvms.size(); ++i) {
    tvms[i].id = i;
  }
  return Variant::make(tvms);
}

str::seq tupSectionFields(const std::string& x) {
  str::seq r = str::csplit(x.substr(1), ".");
  for (std::string& f : r) {
    f = ".f" + f;
  }
  return r;
}

// override var and pat-var construction
namespace hobbes {
using VarCtorFn = Expr *(*)(const std::string &, const LexicalAnnotation &);
using PatVarCtorFn = Pattern *(*)(const std::string &, const LexicalAnnotation &);
extern VarCtorFn varCtorFn;
extern PatVarCtorFn patVarCtorFn;
}


#line 427 "hexpr.parse.C"

# ifndef YY_CAST
#  ifdef __cplusplus
#   define YY_CAST(Type, Val) static_cast<Type> (Val)
#   define YY_REINTERPRET_CAST(Type, Val) reinterpret_cast<Type> (Val)
#  else
#   define YY_CAST(Type, Val) ((Type) (Val))
#   define YY_REINTERPRET_CAST(Type, Val) ((Type) (Val))
#  endif
# endif
# ifndef YY_NULLPTR
#  if defined __cplusplus
#   if 201103L <= __cplusplus
#    define YY_NULLPTR nullptr
#   else
#    define YY_NULLPTR 0
#   endif
#  else
#   define YY_NULLPTR ((void*)0)
#  endif
# endif

//#include "hexpr.parse.H"
/* Symbol kind.  */
enum yysymbol_kind_t
{
  YYSYMBOL_YYEMPTY = -2,
  YYSYMBOL_YYEOF = 0,                      /* "end of file"  */
  YYSYMBOL_YYerror = 1,                    /* error  */
  YYSYMBOL_YYUNDEF = 2,                    /* "invalid token"  */
  YYSYMBOL_TPARSEMODULE = 3,               /* "domodule"  */
  YYSYMBOL_TPARSEDEFN = 4,                 /* "dodefn"  */
  YYSYMBOL_TPARSEEXPR = 5,                 /* "doexpr"  */
  YYSYMBOL_TOPTION = 6,                    /* "option"  */
  YYSYMBOL_TMODULE = 7,                    /* "module"  */
  YYSYMBOL_TWHERE = 8,                     /* "where"  */
  YYSYMBOL_TIMPORT = 9,                    /* "import"  */
  YYSYMBOL_TTYPE = 10,                     /* "type"  */
  YYSYMBOL_TDATA = 11,                     /* "data"  */
  YYSYMBOL_TCLASS = 12,                    /* "class"  */
  YYSYMBOL_TINST = 13,                     /* "instance"  */
  YYSYMBOL_TINDENT = 14,                   /* "indent"  */
  YYSYMBOL_TBOOL = 15,                     /* "boolV"  */
  YYSYMBOL_TCHAR = 16,                     /* "charV"  */
  YYSYMBOL_TBYTE = 17,                     /* "byteV"  */
  YYSYMBOL_TBYTES = 18,                    /* "bytesV"  */
  YYSYMBOL_TSHORT = 19,                    /* "shortV"  */
  YYSYMBOL_TINT = 20,                      /* "intV"  */
  YYSYMBOL_TLONG = 21,                     /* "longV"  */
  YYSYMBOL_TINT128 = 22,                   /* "int128V"  */
  YYSYMBOL_TFLOAT = 23,                    /* "floatV"  */
  YYSYMBOL_TDOUBLE = 24,                   /* "doubleV"  */
  YYSYMBOL_TIDENT = 25,                    /* "id"  */
  YYSYMBOL_TSTRING = 26,                   /* "stringV"  */
  YYSYMBOL_TREGEX = 27,                    /* "regexV"  */
  YYSYMBOL_TTIMEINTERVAL = 28,             /* "timespanV"  */
  YYSYMBOL_TTIME = 29,                     /* "timeV"  */
  YYSYMBOL_TDATETIME = 30,                 /* "dateTimeV"  */
  YYSYMBOL_TTUPSECTION = 31,               /* "tupSection"  */
  YYSYMBOL_TCSTARROW = 32,                 /* "=>"  */
  YYSYMBOL_TARROW = 33,                    /* "->"  */
  YYSYMBOL_TCOLON = 34,                    /* ":"  */
  YYSYMBOL_TEXISTS = 35,                   /* "exists"  */
  YYSYMBOL_TASSIGN = 36,                   /* "<-"  */
  YYSYMBOL_TPARROW = 37,                   /* ":="  */
  YYSYMBOL_TEQUALS = 38,                   /* "="  */
  YYSYMBOL_TASSUMP = 39,                   /* "::"  */
  YYSYMBOL_TAPPEND = 40,                   /* "++"  */
  YYSYMBOL_TPLUS = 41,                     /* "+"  */
  YYSYMBOL_TMINUS = 42,                    /* "-"  */
  YYSYMBOL_TTIMES = 43,                    /* "*"  */
  YYSYMBOL_TDIVIDE = 44,                   /* "/"  */
  YYSYMBOL_TREM = 45,                      /* "%"  */
  YYSYMBOL_TDOT = 46,                      /* "."  */
  YYSYMBOL_TEQUIV = 47,                    /* "=="  */
  YYSYMBOL_TEQ = 48,                       /* "==="  */
  YYSYMBOL_TCIEQ = 49,                     /* "~"  */
  YYSYMBOL_TNEQ = 50,                      /* "!="  */
  YYSYMBOL_TLT = 51,                       /* "<"  */
  YYSYMBOL_TLTE = 52,                      /* "<="  */
  YYSYMBOL_TGT = 53,                       /* ">"  */
  YYSYMBOL_TGTE = 54,                      /* ">="  */
  YYSYMBOL_TNOT = 55,                      /* "!"  */
  YYSYMBOL_TLET = 56,                      /* "let"  */
  YYSYMBOL_TCASE = 57,                     /* "case"  */
  YYSYMBOL_TDEFAULT = 58,                  /* "default"  */
  YYSYMBOL_TMATCH = 59,                    /* "match"  */
  YYSYMBOL_TMATCHES = 60,                  /* "matches"  */
  YYSYMBOL_TPARSE = 61,                    /* "parse"  */
  YYSYMBOL_TWITH = 62,                     /* "with"  */
  YYSYMBOL_TOF = 63,                       /* "of"  */
  YYSYMBOL_TAND = 64,                      /* "and"  */
  YYSYMBOL_TOR = 65,                       /* "or"  */
  YYSYMBOL_TIF = 66,                       /* "if"  */
  YYSYMBOL_TTHEN = 67,                     /* "then"  */
  YYSYMBOL_TELSE = 68,                     /* "else"  */
  YYSYMBOL_TIN = 69,                       /* "in"  */
  YYSYMBOL_TPACK = 70,                     /* "pack"  */
  YYSYMBOL_TUNPACK = 71,                   /* "unpack"  */
  YYSYMBOL_TDO = 72,                       /* "do"  */
  YYSYMBOL_TRETURN = 73,                   /* "return"  */
  YYSYMBOL_TLPAREN = 74,                   /* "("  */
  YYSYMBOL_TRPAREN = 75,                   /* ")"  */
  YYSYMBOL_TLBRACKET = 76,                 /* "["  */
  YYSYMBOL_TRBRACKET = 77,                 /* "]"  */
  YYSYMBOL_TLBRACE = 78,                   /* "{"  */
  YYSYMBOL_TRBRACE = 79,                   /* "}"  */
  YYSYMBOL_TBAR = 80,                      /* "|"  */
  YYSYMBOL_TCOMMA = 81,                    /* ","  */
  YYSYMBOL_TSEMICOLON = 82,                /* ";"  */
  YYSYMBOL_TFN = 83,                       /* "\\"  */
  YYSYMBOL_TFNL = 84,                      /* "fn"  */
  YYSYMBOL_TCOMPOSE = 85,                  /* "o"  */
  YYSYMBOL_TUPTO = 86,                     /* ".."  */
  YYSYMBOL_TCARET = 87,                    /* "^"  */
  YYSYMBOL_TAT = 88,                       /* "@"  */
  YYSYMBOL_TDOLLAR = 89,                   /* "$"  */
  YYSYMBOL_TQUESTION = 90,                 /* "?"  */
  YYSYMBOL_TSQUOTE = 91,                   /* "'"  */
  YYSYMBOL_TEQUOTE = 92,                   /* "`"  */
  YYSYMBOL_TUNSAFE = 93,                   /* "UNSAFE"  */
  YYSYMBOL_TSAFE = 94,                     /* "SAFE"  */
  YYSYMBOL_TLPRAGMA = 95,                  /* "{-#"  */
  YYSYMBOL_TRPRAGMA = 96,                  /* "#-}"  */
  YYSYMBOL_97_ = 97,                       /* "=~"  */
  YYSYMBOL_YYACCEPT = 98,                  /* $accept  */
  YYSYMBOL_s = 99,                         /* s  */
  YYSYMBOL_module = 100,                   /* module  */
  YYSYMBOL_defs = 101,                     /* defs  */
  YYSYMBOL_def = 102,                      /* def  */
  YYSYMBOL_importdef = 103,                /* importdef  */
  YYSYMBOL_pragmadef = 104,                /* pragmadef  */
  YYSYMBOL_pragmaty = 105,                 /* pragmaty  */
  YYSYMBOL_tydef = 106,                    /* tydef  */
  YYSYMBOL_vartybind = 107,                /* vartybind  */
  YYSYMBOL_vardef = 108,                   /* vardef  */
  YYSYMBOL_classdef = 109,                 /* classdef  */
  YYSYMBOL_fundeps = 110,                  /* fundeps  */
  YYSYMBOL_fundep = 111,                   /* fundep  */
  YYSYMBOL_cmembers = 112,                 /* cmembers  */
  YYSYMBOL_cmember = 113,                  /* cmember  */
  YYSYMBOL_instdef = 114,                  /* instdef  */
  YYSYMBOL_imembers = 115,                 /* imembers  */
  YYSYMBOL_imember = 116,                  /* imember  */
  YYSYMBOL_names = 117,                    /* names  */
  YYSYMBOL_nameseq = 118,                  /* nameseq  */
  YYSYMBOL_name = 119,                     /* name  */
  YYSYMBOL_opname = 120,                   /* opname  */
  YYSYMBOL_idseq = 121,                    /* idseq  */
  YYSYMBOL_types = 122,                    /* types  */
  YYSYMBOL_l0expr = 123,                   /* l0expr  */
  YYSYMBOL_lhexpr = 124,                   /* lhexpr  */
  YYSYMBOL_l1expr = 125,                   /* l1expr  */
  YYSYMBOL_l2expr = 126,                   /* l2expr  */
  YYSYMBOL_l3expr = 127,                   /* l3expr  */
  YYSYMBOL_l4expr = 128,                   /* l4expr  */
  YYSYMBOL_l5expr = 129,                   /* l5expr  */
  YYSYMBOL_letbindings = 130,              /* letbindings  */
  YYSYMBOL_letbinding = 131,               /* letbinding  */
  YYSYMBOL_dobindings = 132,               /* dobindings  */
  YYSYMBOL_dobinding = 133,                /* dobinding  */
  YYSYMBOL_cselconds = 134,                /* cselconds  */
  YYSYMBOL_cselection = 135,               /* cselection  */
  YYSYMBOL_cselections = 136,              /* cselections  */
  YYSYMBOL_l6expr = 137,                   /* l6expr  */
  YYSYMBOL_prules = 138,                   /* prules  */
  YYSYMBOL_prule = 139,                    /* prule  */
  YYSYMBOL_prdefs = 140,                   /* prdefs  */
  YYSYMBOL_prdef = 141,                    /* prdef  */
  YYSYMBOL_pbelems = 142,                  /* pbelems  */
  YYSYMBOL_pbelem = 143,                   /* pbelem  */
  YYSYMBOL_pvalue = 144,                   /* pvalue  */
  YYSYMBOL_tsseq = 145,                    /* tsseq  */
  YYSYMBOL_l6exprs = 146,                  /* l6exprs  */
  YYSYMBOL_patternexps = 147,              /* patternexps  */
  YYSYMBOL_patternexp = 148,               /* patternexp  */
  YYSYMBOL_patterns = 149,                 /* patterns  */
  YYSYMBOL_refutablep = 150,               /* refutablep  */
  YYSYMBOL_irrefutablep = 151,             /* irrefutablep  */
  YYSYMBOL_pattern = 152,                  /* pattern  */
  YYSYMBOL_patternseq = 153,               /* patternseq  */
  YYSYMBOL_patternseqn = 154,              /* patternseqn  */
  YYSYMBOL_recpatfields = 155,             /* recpatfields  */
  YYSYMBOL_recpatfield = 156,              /* recpatfield  */
  YYSYMBOL_recfields = 157,                /* recfields  */
  YYSYMBOL_recfieldname = 158,             /* recfieldname  */
  YYSYMBOL_recfieldpath = 159,             /* recfieldpath  */
  YYSYMBOL_varfields = 160,                /* varfields  */
  YYSYMBOL_varbind = 161,                  /* varbind  */
  YYSYMBOL_cargs = 162,                    /* cargs  */
  YYSYMBOL_qtype = 163,                    /* qtype  */
  YYSYMBOL_pal1mtype = 164,                /* pal1mtype  */
  YYSYMBOL_pamtuplist = 165,               /* pamtuplist  */
  YYSYMBOL_pamsumlist = 166,               /* pamsumlist  */
  YYSYMBOL_pal0mtype = 167,                /* pal0mtype  */
  YYSYMBOL_cst = 168,                      /* cst  */
  YYSYMBOL_tpreds = 169,                   /* tpreds  */
  YYSYMBOL_tpred = 170,                    /* tpred  */
  YYSYMBOL_l1mtargl = 171,                 /* l1mtargl  */
  YYSYMBOL_ltmtype = 172,                  /* ltmtype  */
  YYSYMBOL_l0mtype = 173,                  /* l0mtype  */
  YYSYMBOL_l1mtype = 174,                  /* l1mtype  */
  YYSYMBOL_tyind = 175,                    /* tyind  */
  YYSYMBOL_cppid = 176,                    /* cppid  */
  YYSYMBOL_l0mtargl = 177,                 /* l0mtargl  */
  YYSYMBOL_l0mtarglt = 178,                /* l0mtarglt  */
  YYSYMBOL_mtuplist = 179,                 /* mtuplist  */
  YYSYMBOL_msumlist = 180,                 /* msumlist  */
  YYSYMBOL_mreclist = 181,                 /* mreclist  */
  YYSYMBOL_mvarlist = 182,                 /* mvarlist  */
  YYSYMBOL_mpvarlist = 183,                /* mpvarlist  */
  YYSYMBOL_mpvar = 184,                    /* mpvar  */
  YYSYMBOL_id = 185                        /* id  */
};
typedef enum yysymbol_kind_t yysymbol_kind_t;



/* Unqualified %code blocks.  */
#line 379 "hexpr.y"

std::exception_ptr yyParseThrown;

static int yylexNoThrow() {
  try {
    return yylex();
  } catch (...) {
    yyParseThrown = std::current_exception();
    return YYerror;
  }
}
#define yylex yylexNoThrow

#line 661 "hexpr.parse.C"

#ifdef short
# undef short
#endif

/* On compilers that do not define __PTRDIFF_MAX__ etc., make sure
   <limits.h> and (if available) <stdint.h> are included
   so that the code can choose integer types of a good width.  */

#ifndef __PTRDIFF_MAX__
# include <limits.h> /* INFRINGES ON USER NAME SPACE */
# if defined __STDC_VERSION__ && 199901 <= __STDC_VERSION__
#  include <stdint.h> /* INFRINGES ON USER NAME SPACE */
#  define YY_STDINT_H
# endif
#endif

/* Narrow types that promote to a signed type and that can represent a
   signed or unsigned integer of at least N bits.  In tables they can
   save space and decrease cache pressure.  Promoting to a signed type
   helps avoid bugs in integer arithmetic.  */

#ifdef __INT_LEAST8_MAX__
typedef __INT_LEAST8_TYPE__ yytype_int8;
#elif defined YY_STDINT_H
typedef int_least8_t yytype_int8;
#else
typedef signed char yytype_int8;
#endif

#ifdef __INT_LEAST16_MAX__
typedef __INT_LEAST16_TYPE__ yytype_int16;
#elif defined YY_STDINT_H
typedef int_least16_t yytype_int16;
#else
typedef short yytype_int16;
#endif

/* Work around bug in HP-UX 11.23, which defines these macros
   incorrectly for preprocessor constants.  This workaround can likely
   be removed in 2023, as HPE has promised support for HP-UX 11.23
   (aka HP-UX 11i v2) only through the end of 2022; see Table 2 of
   <https://h20195.www2.hpe.com/V2/getpdf.aspx/4AA4-7673ENW.pdf>.  */
#ifdef __hpux
# undef UINT_LEAST8_MAX
# undef UINT_LEAST16_MAX
# define UINT_LEAST8_MAX 255
# define UINT_LEAST16_MAX 65535
#endif

#if defined __UINT_LEAST8_MAX__ && __UINT_LEAST8_MAX__ <= __INT_MAX__
typedef __UINT_LEAST8_TYPE__ yytype_uint8;
#elif (!defined __UINT_LEAST8_MAX__ && defined YY_STDINT_H \
       && UINT_LEAST8_MAX <= INT_MAX)
typedef uint_least8_t yytype_uint8;
#elif !defined __UINT_LEAST8_MAX__ && UCHAR_MAX <= INT_MAX
typedef unsigned char yytype_uint8;
#else
typedef short yytype_uint8;
#endif

#if defined __UINT_LEAST16_MAX__ && __UINT_LEAST16_MAX__ <= __INT_MAX__
typedef __UINT_LEAST16_TYPE__ yytype_uint16;
#elif (!defined __UINT_LEAST16_MAX__ && defined YY_STDINT_H \
       && UINT_LEAST16_MAX <= INT_MAX)
typedef uint_least16_t yytype_uint16;
#elif !defined __UINT_LEAST16_MAX__ && USHRT_MAX <= INT_MAX
typedef unsigned short yytype_uint16;
#else
typedef int yytype_uint16;
#endif

#ifndef YYPTRDIFF_T
# if defined __PTRDIFF_TYPE__ && defined __PTRDIFF_MAX__
#  define YYPTRDIFF_T __PTRDIFF_TYPE__
#  define YYPTRDIFF_MAXIMUM __PTRDIFF_MAX__
# elif defined PTRDIFF_MAX
#  ifndef ptrdiff_t
#   include <stddef.h> /* INFRINGES ON USER NAME SPACE */
#  endif
#  define YYPTRDIFF_T ptrdiff_t
#  define YYPTRDIFF_MAXIMUM PTRDIFF_MAX
# else
#  define YYPTRDIFF_T long
#  define YYPTRDIFF_MAXIMUM LONG_MAX
# endif
#endif

#ifndef YYSIZE_T
# ifdef __SIZE_TYPE__
#  define YYSIZE_T __SIZE_TYPE__
# elif defined size_t
#  define YYSIZE_T size_t
# elif defined __STDC_VERSION__ && 199901 <= __STDC_VERSION__
#  include <stddef.h> /* INFRINGES ON USER NAME SPACE */
#  define YYSIZE_T size_t
# else
#  define YYSIZE_T unsigned
# endif
#endif

#define YYSIZE_MAXIMUM                                  \
  YY_CAST (YYPTRDIFF_T,                                 \
           (YYPTRDIFF_MAXIMUM < YY_CAST (YYSIZE_T, -1)  \
            ? YYPTRDIFF_MAXIMUM                         \
            : YY_CAST (YYSIZE_T, -1)))

#define YYSIZEOF(X) YY_CAST (YYPTRDIFF_T, sizeof (X))


/* Stored state numbers (used for stacks). */
typedef yytype_int16 yy_state_t;

/* State numbers in computations.  */
typedef int yy_state_fast_t;

#ifndef YY_
# if defined YYENABLE_NLS && YYENABLE_NLS
#  if ENABLE_NLS
#   include <libintl.h> /* INFRINGES ON USER NAME SPACE */
#   define YY_(Msgid) dgettext ("bison-runtime", Msgid)
#  endif
# endif
# ifndef YY_
#  define YY_(Msgid) Msgid
# endif
#endif


#ifndef YY_ATTRIBUTE_PURE
# if defined __GNUC__ && 2 < __GNUC__ + (96 <= __GNUC_MINOR__)
#  define YY_ATTRIBUTE_PURE __attribute__ ((__pure__))
# else
#  define YY_ATTRIBUTE_PURE
# endif
#endif

#ifndef YY_ATTRIBUTE_UNUSED
# if defined __GNUC__ && 2 < __GNUC__ + (7 <= __GNUC_MINOR__)
#  define YY_ATTRIBUTE_UNUSED __attribute__ ((__unused__))
# else
#  define YY_ATTRIBUTE_UNUSED
# endif
#endif

/* Suppress unused-variable warnings by "using" E.  */
#if ! defined lint || defined __GNUC__
# define YY_USE(E) ((void) (E))
#else
# define YY_USE(E) /* empty */
#endif

/* Suppress an incorrect diagnostic about yylval being uninitialized.  */
#if defined __GNUC__ && ! defined __ICC && 406 <= __GNUC__ * 100 + __GNUC_MINOR__
# if __GNUC__ * 100 + __GNUC_MINOR__ < 407
#  define YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN                           \
    _Pragma ("GCC diagnostic push")                                     \
    _Pragma ("GCC diagnostic ignored \"-Wuninitialized\"")
# else
#  define YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN                           \
    _Pragma ("GCC diagnostic push")                                     \
    _Pragma ("GCC diagnostic ignored \"-Wuninitialized\"")              \
    _Pragma ("GCC diagnostic ignored \"-Wmaybe-uninitialized\"")
# endif
# define YY_IGNORE_MAYBE_UNINITIALIZED_END      \
    _Pragma ("GCC diagnostic pop")
#else
# define YY_INITIAL_VALUE(Value) Value
#endif
#ifndef YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
# define YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
# define YY_IGNORE_MAYBE_UNINITIALIZED_END
#endif
#ifndef YY_INITIAL_VALUE
# define YY_INITIAL_VALUE(Value) /* Nothing. */
#endif

#if defined __cplusplus && defined __GNUC__ && ! defined __ICC && 6 <= __GNUC__
# define YY_IGNORE_USELESS_CAST_BEGIN                          \
    _Pragma ("GCC diagnostic push")                            \
    _Pragma ("GCC diagnostic ignored \"-Wuseless-cast\"")
# define YY_IGNORE_USELESS_CAST_END            \
    _Pragma ("GCC diagnostic pop")
#endif
#ifndef YY_IGNORE_USELESS_CAST_BEGIN
# define YY_IGNORE_USELESS_CAST_BEGIN
# define YY_IGNORE_USELESS_CAST_END
#endif


#define YY_ASSERT(E) ((void) (0 && (E)))

#if 1

/* The parser invokes alloca or malloc; define the necessary symbols.  */

# ifdef YYSTACK_USE_ALLOCA
#  if YYSTACK_USE_ALLOCA
#   ifdef __GNUC__
#    define YYSTACK_ALLOC __builtin_alloca
#   elif defined __BUILTIN_VA_ARG_INCR
#    include <alloca.h> /* INFRINGES ON USER NAME SPACE */
#   elif defined _AIX
#    define YYSTACK_ALLOC __alloca
#   elif defined _MSC_VER
#    include <malloc.h> /* INFRINGES ON USER NAME SPACE */
#    define alloca _alloca
#   else
#    define YYSTACK_ALLOC alloca
#    if ! defined _ALLOCA_H && ! defined EXIT_SUCCESS
#     include <stdlib.h> /* INFRINGES ON USER NAME SPACE */
      /* Use EXIT_SUCCESS as a witness for stdlib.h.  */
#     ifndef EXIT_SUCCESS
#      define EXIT_SUCCESS 0
#     endif
#    endif
#   endif
#  endif
# endif

# ifdef YYSTACK_ALLOC
   /* Pacify GCC's 'empty if-body' warning.  */
#  define YYSTACK_FREE(Ptr) do { /* empty */; } while (0)
#  ifndef YYSTACK_ALLOC_MAXIMUM
    /* The OS might guarantee only one guard page at the bottom of the stack,
       and a page size can be as small as 4096 bytes.  So we cannot safely
       invoke alloca (N) if N exceeds 4096.  Use a slightly smaller number
       to allow for a few compiler-allocated temporary stack slots.  */
#   define YYSTACK_ALLOC_MAXIMUM 4032 /* reasonable circa 2006 */
#  endif
# else
#  define YYSTACK_ALLOC YYMALLOC
#  define YYSTACK_FREE YYFREE
#  ifndef YYSTACK_ALLOC_MAXIMUM
#   define YYSTACK_ALLOC_MAXIMUM YYSIZE_MAXIMUM
#  endif
#  if (defined __cplusplus && ! defined EXIT_SUCCESS \
       && ! ((defined YYMALLOC || defined malloc) \
             && (defined YYFREE || defined free)))
#   include <stdlib.h> /* INFRINGES ON USER NAME SPACE */
#   ifndef EXIT_SUCCESS
#    define EXIT_SUCCESS 0
#   endif
#  endif
#  ifndef YYMALLOC
#   define YYMALLOC malloc
#   if ! defined malloc && ! defined EXIT_SUCCESS
void *malloc (YYSIZE_T); /* INFRINGES ON USER NAME SPACE */
#   endif
#  endif
#  ifndef YYFREE
#   define YYFREE free
#   if ! defined free && ! defined EXIT_SUCCESS
void free (void *); /* INFRINGES ON USER NAME SPACE */
#   endif
#  endif
# endif
#endif /* 1 */

#if (! defined yyoverflow \
     && (! defined __cplusplus \
         || (defined YYLTYPE_IS_TRIVIAL && YYLTYPE_IS_TRIVIAL \
             && defined YYSTYPE_IS_TRIVIAL && YYSTYPE_IS_TRIVIAL)))

/* A type that is properly aligned for any stack member.  */
union yyalloc
{
  yy_state_t yyss_alloc;
  YYSTYPE yyvs_alloc;
  YYLTYPE yyls_alloc;
};

/* The size of the maximum gap between one aligned stack and the next.  */
# define YYSTACK_GAP_MAXIMUM (YYSIZEOF (union yyalloc) - 1)

/* The size of an array large to enough to hold all stacks, each with
   N elements.  */
# define YYSTACK_BYTES(N) \
     ((N) * (YYSIZEOF (yy_state_t) + YYSIZEOF (YYSTYPE) \
             + YYSIZEOF (YYLTYPE)) \
      + 2 * YYSTACK_GAP_MAXIMUM)

# define YYCOPY_NEEDED 1

/* Relocate STACK from its old location to the new one.  The
   local variables YYSIZE and YYSTACKSIZE give the old and new number of
   elements in the stack, and YYPTR gives the new location of the
   stack.  Advance YYPTR to a properly aligned location for the next
   stack.  */
# define YYSTACK_RELOCATE(Stack_alloc, Stack)                           \
    do                                                                  \
      {                                                                 \
        YYPTRDIFF_T yynewbytes;                                         \
        YYCOPY (&yyptr->Stack_alloc, Stack, yysize);                    \
        Stack = &yyptr->Stack_alloc;                                    \
        yynewbytes = yystacksize * YYSIZEOF (*Stack) + YYSTACK_GAP_MAXIMUM; \
        yyptr += yynewbytes / YYSIZEOF (*yyptr);                        \
      }                                                                 \
    while (0)

#endif

#if defined YYCOPY_NEEDED && YYCOPY_NEEDED
/* Copy COUNT objects from SRC to DST.  The source and destination do
   not overlap.  */
# ifndef YYCOPY
#  if defined __GNUC__ && 1 < __GNUC__
#   define YYCOPY(Dst, Src, Count) \
      __builtin_memcpy (Dst, Src, YY_CAST (YYSIZE_T, (Count)) * sizeof (*(Src)))
#  else
#   define YYCOPY(Dst, Src, Count)              \
      do                                        \
        {                                       \
          YYPTRDIFF_T yyi;                      \
          for (yyi = 0; yyi < (Count); yyi++)   \
            (Dst)[yyi] = (Src)[yyi];            \
        }                                       \
      while (0)
#  endif
# endif
#endif /* !YYCOPY_NEEDED */

/* YYFINAL -- State number of the termination state.  */
#define YYFINAL  74
/* YYLAST -- Last index in YYTABLE.  */
#define YYLAST   3006

/* YYNTOKENS -- Number of terminals.  */
#define YYNTOKENS  98
/* YYNNTS -- Number of nonterminals.  */
#define YYNNTS  88
/* YYNRULES -- Number of rules.  */
#define YYNRULES  385
/* YYNSTATES -- Number of states.  */
#define YYNSTATES  841

/* YYMAXUTOK -- Last valid token kind.  */
#define YYMAXUTOK   352


/* YYTRANSLATE(TOKEN-NUM) -- Symbol number corresponding to TOKEN-NUM
   as returned by yylex, with out-of-bounds checking.  */
#define YYTRANSLATE(YYX)                                \
  (0 <= (YYX) && (YYX) <= YYMAXUTOK                     \
   ? YY_CAST (yysymbol_kind_t, yytranslate[YYX])        \
   : YYSYMBOL_YYUNDEF)

/* YYTRANSLATE[TOKEN-NUM] -- Symbol number corresponding to TOKEN-NUM
   as returned by yylex.  */
static const yytype_int8 yytranslate[] =
{
       0,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     1,     2,     3,     4,
       5,     6,     7,     8,     9,    10,    11,    12,    13,    14,
      15,    16,    17,    18,    19,    20,    21,    22,    23,    24,
      25,    26,    27,    28,    29,    30,    31,    32,    33,    34,
      35,    36,    37,    38,    39,    40,    41,    42,    43,    44,
      45,    46,    47,    48,    49,    50,    51,    52,    53,    54,
      55,    56,    57,    58,    59,    60,    61,    62,    63,    64,
      65,    66,    67,    68,    69,    70,    71,    72,    73,    74,
      75,    76,    77,    78,    79,    80,    81,    82,    83,    84,
      85,    86,    87,    88,    89,    90,    91,    92,    93,    94,
      95,    96,    97
};

#if YYDEBUG
/* YYRLINE[YYN] -- Source line where rule number YYN was defined.  */
static const yytype_int16 yyrline[] =
{
       0,   641,   641,   642,   643,   644,   647,   648,   649,   651,
     652,   653,   655,   656,   657,   658,   659,   660,   662,   663,
     664,   665,   666,   667,   668,   669,   670,   671,   672,   673,
     674,   675,   676,   677,   678,   679,   680,   681,   682,   685,
     688,   691,   692,   693,   696,   697,   700,   702,   705,   706,
     707,   708,   709,   710,   711,   712,   714,   715,   717,   719,
     720,   722,   725,   726,   727,   728,   730,   731,   733,   736,
     738,   740,   741,   743,   745,   747,   748,   749,   750,   751,
     752,   753,   754,   755,   756,   757,   758,   759,   760,   761,
     762,   763,   764,   765,   767,   768,   770,   771,   774,   775,
     776,   777,   779,   780,   781,   782,   783,   784,   786,   787,
     789,   790,   791,   792,   793,   794,   795,   796,   797,   799,
     800,   801,   802,   803,   805,   806,   807,   808,   810,   813,
     814,   817,   820,   823,   835,   836,   839,   841,   842,   844,
     846,   847,   849,   850,   852,   853,   855,   856,   858,   859,
     862,   863,   866,   867,   868,   869,   870,   871,   872,   873,
     874,   877,   878,   879,   880,   881,   884,   885,   886,   889,
     892,   895,   896,   899,   900,   901,   902,   903,   904,   905,
     906,   907,   908,   909,   910,   911,   912,   915,   918,   919,
     920,   921,   922,   923,   924,   925,   926,   927,   928,   929,
     930,   931,   932,   933,   934,   935,   938,   940,   941,   943,
     945,   946,   948,   950,   951,   953,   954,   956,   957,   958,
     960,   961,   963,   964,   966,   967,   969,   970,   973,   974,
     976,   977,   978,   979,   980,   981,   982,   983,   984,   985,
     986,   987,   988,   989,   990,   991,   992,   993,   994,   995,
     996,   997,   998,   999,  1001,  1002,  1003,  1004,  1005,  1007,
    1009,  1010,  1012,  1013,  1015,  1016,  1018,  1020,  1021,  1022,
    1024,  1025,  1026,  1027,  1028,  1029,  1030,  1031,  1032,  1033,
    1034,  1035,  1036,  1037,  1038,  1044,  1045,  1046,  1047,  1049,
    1050,  1052,  1053,  1054,  1056,  1057,  1058,  1060,  1061,  1062,
    1067,  1068,  1069,  1071,  1072,  1074,  1075,  1077,  1078,  1079,
    1082,  1084,  1085,  1087,  1088,  1089,  1090,  1091,  1092,  1093,
    1094,  1095,  1096,  1098,  1099,  1100,  1101,  1103,  1104,  1105,
    1106,  1108,  1109,  1110,  1112,  1113,  1115,  1116,  1118,  1119,
    1120,  1122,  1123,  1124,  1125,  1126,  1127,  1128,  1129,  1130,
    1131,  1132,  1133,  1134,  1135,  1136,  1137,  1138,  1139,  1140,
    1142,  1143,  1145,  1146,  1148,  1149,  1151,  1152,  1154,  1155,
    1157,  1158,  1160,  1161,  1163,  1164,  1165,  1166,  1168,  1169,
    1171,  1172,  1173,  1174,  1175,  1177
};
#endif

/** Accessing symbol of state STATE.  */
#define YY_ACCESSING_SYMBOL(State) YY_CAST (yysymbol_kind_t, yystos[State])

#if 1
/* The user-facing name of the symbol whose (internal) number is
   YYSYMBOL.  No bounds checking.  */
static const char *yysymbol_name (yysymbol_kind_t yysymbol) YY_ATTRIBUTE_UNUSED;

/* YYTNAME[SYMBOL-NUM] -- String name of the symbol SYMBOL-NUM.
   First, the terminals, then, starting at YYNTOKENS, nonterminals.  */
static const char *const yytname[] =
{
  "\"end of file\"", "error", "\"invalid token\"", "\"domodule\"",
  "\"dodefn\"", "\"doexpr\"", "\"option\"", "\"module\"", "\"where\"",
  "\"import\"", "\"type\"", "\"data\"", "\"class\"", "\"instance\"",
  "\"indent\"", "\"boolV\"", "\"charV\"", "\"byteV\"", "\"bytesV\"",
  "\"shortV\"", "\"intV\"", "\"longV\"", "\"int128V\"", "\"floatV\"",
  "\"doubleV\"", "\"id\"", "\"stringV\"", "\"regexV\"", "\"timespanV\"",
  "\"timeV\"", "\"dateTimeV\"", "\"tupSection\"", "\"=>\"", "\"->\"",
  "\":\"", "\"exists\"", "\"<-\"", "\":=\"", "\"=\"", "\"::\"", "\"++\"",
  "\"+\"", "\"-\"", "\"*\"", "\"/\"", "\"%\"", "\".\"", "\"==\"",
  "\"===\"", "\"~\"", "\"!=\"", "\"<\"", "\"<=\"", "\">\"", "\">=\"",
  "\"!\"", "\"let\"", "\"case\"", "\"default\"", "\"match\"",
  "\"matches\"", "\"parse\"", "\"with\"", "\"of\"", "\"and\"", "\"or\"",
  "\"if\"", "\"then\"", "\"else\"", "\"in\"", "\"pack\"", "\"unpack\"",
  "\"do\"", "\"return\"", "\"(\"", "\")\"", "\"[\"", "\"]\"", "\"{\"",
  "\"}\"", "\"|\"", "\",\"", "\";\"", "\"\\\\\"", "\"fn\"", "\"o\"",
  "\"..\"", "\"^\"", "\"@\"", "\"$\"", "\"?\"", "\"'\"", "\"`\"",
  "\"UNSAFE\"", "\"SAFE\"", "\"{-#\"", "\"#-}\"", "\"=~\"", "$accept", "s",
  "module", "defs", "def", "importdef", "pragmadef", "pragmaty", "tydef",
  "vartybind", "vardef", "classdef", "fundeps", "fundep", "cmembers",
  "cmember", "instdef", "imembers", "imember", "names", "nameseq", "name",
  "opname", "idseq", "types", "l0expr", "lhexpr", "l1expr", "l2expr",
  "l3expr", "l4expr", "l5expr", "letbindings", "letbinding", "dobindings",
  "dobinding", "cselconds", "cselection", "cselections", "l6expr",
  "prules", "prule", "prdefs", "prdef", "pbelems", "pbelem", "pvalue",
  "tsseq", "l6exprs", "patternexps", "patternexp", "patterns",
  "refutablep", "irrefutablep", "pattern", "patternseq", "patternseqn",
  "recpatfields", "recpatfield", "recfields", "recfieldname",
  "recfieldpath", "varfields", "varbind", "cargs", "qtype", "pal1mtype",
  "pamtuplist", "pamsumlist", "pal0mtype", "cst", "tpreds", "tpred",
  "l1mtargl", "ltmtype", "l0mtype", "l1mtype", "tyind", "cppid",
  "l0mtargl", "l0mtarglt", "mtuplist", "msumlist", "mreclist", "mvarlist",
  "mpvarlist", "mpvar", "id", YY_NULLPTR
};

static const char *
yysymbol_name (yysymbol_kind_t yysymbol)
{
  return yytname[yysymbol];
}
#endif

#define YYPACT_NINF (-617)

#define yypact_value_is_default(Yyn) \
  ((Yyn) == YYPACT_NINF)

#define YYTABLE_NINF (-378)

#define yytable_value_is_error(Yyn) \
  0

/* YYPACT[STATE-NUM] -- Index in YYTABLE of the portion describing
   STATE-NUM.  */
static const yytype_int16 yypact[] =
{
     360,  1331,  2126,  2126,    84,    52,    52,    52,    34,    34,
      77,    77,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,   610,
      64,  2126,   354,   -21,   354,    52,    80,  1575,  2126,   610,
     230,  2126,   376,  -617,  1440,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,   167,  -617,   258,   293,   166,   176,  2672,  2516,
    2126,  1658,  2917,  2917,  -617,   100,   217,   528,   442,   483,
    -617,   202,  -617,  -617,  -617,  1331,   299,   287,  -617,  2909,
      44,  -617,  -617,   129,  1220,   377,    34,   397,  1930,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  2917,    52,    -7,  -617,   348,
    -617,   328,   208,  2828,    52,   208,   380,  2204,   378,   390,
    2594,   398,   431,   444,   610,   454,   456,   460,   477,   479,
     482,   494,   498,  2360,   517,   519,   520,  -617,  -617,   521,
    -617,   366,   386,   266,   424,   453,   508,    57,   497,    52,
      52,   501,  -617,  2008,  2008,  2917,  2126,  1892,   166,  -617,
    -617,   610,  2126,    42,  -617,  -617,   531,   378,   390,  2594,
     398,   431,   444,   454,   456,   460,   479,   482,   494,   498,
     517,   519,   520,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  2917,  2917,    52,   256,
     293,  1354,  -617,  -617,  -617,  2851,  2438,  2438,  2438,  2438,
    2516,  2672,  2672,  2672,  2672,  2672,  2672,  2672,  2672,  2672,
    2672,  2672,  2750,  2750,  2750,  2126,  -617,  1440,    52,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  2008,  -617,  2008,  -617,
    -617,  -617,    52,    52,   157,   675,  2086,  2086,    52,  2126,
     406,  -617,   471,  2086,    52,    25,    34,  2909,    52,   157,
      52,    52,    53,  -617,    13,   568,   559,   565,  -617,  -617,
     411,   527,   435,  -617,   572,  2126,    56,  2516,   534,   535,
     208,    24,  -617,   588,   354,  1736,   610,   544,  1814,  -617,
     589,   593,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  2126,  2917,  1970,  -617,  -617,   252,  2126,  2126,
    2126,  -617,  -617,  -617,  -617,  -617,   872,  -617,    31,   594,
     591,  -617,   606,  -617,  -617,  -617,   420,   562,  2126,    37,
    -617,  -617,  2126,   143,  2126,   421,   359,   487,   602,   142,
    2126,  -617,  2126,   205,   557,   557,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  1440,  -617,  -617,  -617,   597,   373,   569,
    -617,  1030,  -617,     9,  1930,  -617,   473,   157,    74,   491,
     616,   122,    98,   503,  -617,   162,   607,   560,  -617,  1220,
     357,  2086,  2086,   610,  2086,  2086,  2086,   983,  2086,   566,
      34,   653,    52,    52,  1930,   587,   635,   171,   658,  -617,
    2086,  2086,  2086,  2086,  -617,   598,  2917,  -617,    30,  2917,
    -617,  2126,  -617,  -617,   341,  2917,   535,  -617,  -617,  -617,
    -617,   225,  -617,  -617,  -617,  -617,  -617,  -617,  -617,  -617,
    -617,  -617,  -617,  -617,  -617,  1736,  2282,   610,   388,   293,
    -617,   572,  -617,  2126,  -617,  -617,  2126,  -617,  -617,   148,
     638,  -617,   603,  -617,   641,  -617,   601,   604,   157,   180,
    2086,  2086,  1065,  2086,  2086,  1930,  -617,  -617,   609,  2048,
    -617,  -617,  2126,   209,   619,  -617,   613,  -617,   612,  -617,
      45,  2917,  2917,  -617,  -617,  -617,  2086,  -617,  -617,  -617,
    -617,  2086,   611,  -617,  2086,  -617,    52,  1930,  2086,  1930,
    -617,    52,  -617,    52,  1930,   525,  2086,  -617,  -617,  2086,
    2086,  2086,    38,    47,   409,   566,   566,   566,  -617,   566,
     566,    32,    34,   653,  -617,    26,  -617,   184,  -617,  -617,
     124,  1930,  1930,  1930,    34,   658,  -617,   566,   566,   566,
     566,  -617,  -617,  -617,  -617,  -617,  -617,   659,   505,  -617,
     416,  1533,  -617,   617,  -617,    22,   354,   654,   161,   620,
     629,  -617,  2917,  2126,  -617,  2126,  -617,  -617,   566,   566,
    -617,   566,   566,   566,  -617,  -617,  -617,   640,  -617,  2126,
     250,  2126,  -617,  -617,  -617,   632,   643,   566,   210,   418,
     179,   681,  -617,    10,   257,   644,   694,  -617,   655,   650,
      33,   656,   657,   660,   662,   664,   566,    85,   103,   699,
       3,   700,  2086,  2086,  2086,  2086,  2086,   653,    52,  -617,
    -617,   653,    52,    52,  -617,   658,  -617,   429,  -617,  -617,
     702,  -617,    52,   684,   341,    52,  2126,  2126,  2126,  -617,
    -617,  -617,  2126,  -617,  -617,   709,   208,  2282,  2282,  -617,
    -617,  -617,  -617,   663,  -617,  -617,  -617,  2126,   270,  -617,
    -617,  -617,   712,  -617,   713,  -617,   716,  1930,  2086,   718,
     720,  1930,   724,  2086,  -617,  -617,  -617,  -617,  -617,  2086,
    2086,  2086,  2086,  2086,   566,   566,   566,   566,   566,   653,
      29,   653,  -617,    52,   658,  -617,  1930,  2126,   719,  2126,
    -617,   726,  -617,   732,  -617,  -617,   687,   372,  2438,  -617,
    2126,   277,  2086,   692,  2086,  -617,   212,  2086,  2086,  -617,
    2086,   279,   228,   226,   131,   334,     4,   653,  -617,  -617,
    2126,  -617,  2126,  2126,  -617,  -617,  -617,   205,   689,  -617,
    2126,   285,   566,  -617,   566,   733,   566,   566,   566,   734,
    -617,  -617,  2086,  -617,  2086,   653,  -617,  -617,  -617,  2438,
    -617,  2126,   292,  2086,  2086,   333,   335,   205,  -617,  2126,
     304,   566,   566,  -617,  -617,  -617,  2126,   310,  -617,  2126,
     313,  -617,  2126,   315,  -617,  2126,   316,  -617,  2126,   319,
    -617,  2126,   324,  -617,  2126,   330,  -617,  2126,   364,  -617,
    2126,   368,  -617,  2126,   382,  -617,  2126,   736,  -617,  2126,
    -617
};

/* YYDEFACT[STATE-NUM] -- Default reduction number in state STATE-NUM.
   Performed when YYTABLE does not specify something else to do.  Zero
   means the default is an error.  */
static const yytype_int16 yydefact[] =
{
       0,     9,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,   173,   174,   175,   176,   177,   178,   179,   180,
     181,   182,   385,   183,   170,   220,   185,   186,   288,     0,
       0,     0,     0,     0,     0,     0,     0,   294,   294,   267,
       0,     0,     0,     2,     8,    10,    12,    17,    13,    14,
      15,    16,     0,    39,   128,   184,   169,   151,     0,     0,
       0,   294,     0,     0,     4,   101,   107,   109,   118,   123,
     127,   151,     5,   151,     1,     9,     0,    40,   362,     0,
       0,    71,    73,     0,     0,     0,     0,     0,     0,   278,
     273,   277,   272,   271,   274,   275,   283,   284,   276,   279,
     280,   281,   282,   287,   270,   261,     0,     0,   138,     0,
     254,     0,   223,     0,     0,   171,     0,     0,     0,     0,
       0,     0,     0,     0,    78,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,    77,    80,     0,
     295,     0,   295,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    11,     0,     0,     0,   294,     0,   168,   221,
     286,     0,     0,     0,   122,   102,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,   230,   231,   232,   238,   233,   234,   235,
     236,   237,   239,   243,   241,   242,   261,   261,     0,     0,
     240,     0,   259,   229,   253,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     6,     9,     0,    88,
      89,    90,    91,    92,    93,    78,    82,    81,    79,    83,
      84,    85,    86,    75,    76,    87,     0,    72,     0,   353,
     352,   358,     0,     0,     0,     0,     0,     0,     0,     0,
       0,   311,     0,   341,     0,    52,    69,    73,     0,     0,
       0,     0,    62,    96,   368,     0,   339,   340,   341,   263,
       0,   260,     0,   265,     0,     0,     0,     0,     0,     0,
     222,     0,   208,     0,     0,   261,   267,     0,     0,   141,
       0,   151,   188,   189,   190,   191,   192,   193,   196,   195,
     194,   197,   198,   201,   199,   200,   205,   202,   203,   204,
      74,   187,     0,     0,     0,   155,   166,     0,     0,     0,
       0,   163,   206,    42,    43,    41,     0,    46,   303,   308,
     309,   299,   300,   298,   136,   132,     0,   185,     0,     0,
     285,    18,     0,     0,     0,     0,     0,     0,     0,     0,
       0,   228,     0,   100,   103,   104,   105,   106,   112,   111,
     110,   113,   114,   115,   116,   117,   121,   119,   120,   124,
     125,   126,     3,     7,   363,    44,    45,     0,     0,     0,
     351,     0,   337,   368,     0,   343,     0,     0,     0,     0,
     341,     0,     0,     0,   379,   341,     0,     0,   310,     0,
       0,     0,     0,     0,     0,     0,     0,     0,   313,   334,
       0,     0,     0,     0,     0,   337,     0,   377,     0,    97,
       0,     0,     0,     0,   255,     0,     0,   257,     0,     0,
     129,     0,   137,   139,     0,     0,   131,   225,   133,   207,
     214,     0,   173,   174,   175,   176,   177,   178,   179,   180,
     182,   183,   170,   185,   186,   261,   261,   267,     0,   184,
     151,     0,   143,     0,   134,   140,     0,   296,   149,     0,
       0,   153,     0,   167,     0,   268,     0,     0,     0,   368,
       0,     0,     0,     0,     0,     0,   150,   156,     0,     0,
     157,    19,     0,     0,     0,   249,     0,   244,     0,   251,
       0,     0,     0,   246,    98,    99,     0,   342,   346,   347,
     336,     0,     0,   344,     0,   348,     0,     0,     0,     0,
     349,     0,   350,     0,     0,     0,     0,   359,   312,     0,
       0,     0,     0,     0,     0,   314,   316,   315,   356,   355,
     335,    48,     0,    54,    59,    53,    56,     0,    94,    70,
      63,     0,     0,     0,     0,    64,    66,   370,   338,   369,
     371,   256,   262,   258,   264,   266,   130,     0,     0,   289,
       0,     0,   224,   209,   211,     0,     0,     0,     0,     0,
       0,   154,     0,     0,   152,     0,   162,   161,   307,   305,
     302,   301,   304,   306,   297,   160,   159,     0,    20,     0,
       0,     0,   250,   245,   252,     0,     0,   354,     0,     0,
       0,     0,   373,   368,     0,     0,   375,   378,     0,   376,
     368,     0,     0,     0,     0,     0,   357,     0,     0,   341,
       0,   341,     0,     0,     0,     0,     0,     0,     0,    61,
      60,     0,     0,     0,    95,     0,   366,     0,   376,    68,
       0,    67,     0,   164,     0,     0,     0,     0,     0,   214,
     219,   218,     0,   213,   216,   217,   172,     0,     0,   163,
     135,   142,   148,   147,   269,   158,    21,     0,     0,   108,
     248,   247,     0,   361,     0,   360,     0,     0,     0,     0,
       0,     0,     0,     0,   382,   384,   383,   381,   380,     0,
       0,     0,     0,     0,   333,   326,   325,   324,   323,    50,
      49,    55,    57,    58,    65,   365,     0,     0,     0,     0,
     290,     0,   291,     0,   226,   210,     0,     0,     0,    22,
       0,     0,     0,     0,     0,   372,     0,     0,     0,   374,
       0,   370,     0,     0,     0,     0,     0,     0,   367,    47,
       0,   165,     0,     0,   212,   215,   217,   145,   146,    23,
       0,     0,   322,   345,   320,     0,   328,   332,   331,     0,
     319,   317,     0,   327,     0,    51,   293,   292,   227,     0,
      24,     0,     0,     0,     0,     0,     0,   144,    25,     0,
       0,   321,   330,   318,   329,    26,     0,     0,    27,     0,
       0,    28,     0,     0,    29,     0,     0,    30,     0,     0,
      31,     0,     0,    32,     0,     0,    33,     0,     0,    34,
       0,     0,    35,     0,     0,    36,     0,     0,    37,     0,
      38
};

/* YYPGOTO[NTERM-NUM].  */
static const yytype_int16 yypgoto[] =
{
    -617,  -617,   701,   548,   -27,  -617,  -617,  -617,  -617,   227,
    -617,  -617,   130,   128,  -616,  -533,  -617,   126,  -535,  -393,
     514,     7,   515,   132,   363,    -2,  -199,   -34,   445,   -26,
     339,    21,  -617,   502,  -617,   485,  -617,   192,  -617,   -28,
    -617,   499,  -617,   123,  -617,  -617,    54,   -49,  -617,  -617,
     347,   -51,  -617,   -91,   -44,  -173,  -617,  -187,  -397,  -617,
      -8,   -52,  -617,   134,   -33,  -126,  -617,  -617,  -617,  -617,
     577,  -617,   385,  -617,   540,   -85,   795,  -617,   543,  -617,
    -617,  -617,  -617,  -617,  -617,  -617,   267,   450
};

/* YYDEFGOTO[NTERM-NUM].  */
static const yytype_int16 yydefgoto[] =
{
       0,     4,    43,    44,    45,    46,    47,   151,    48,    49,
     659,    50,   555,   556,   553,   554,    51,   565,   566,   265,
     266,    52,   139,   557,   272,   140,    65,    66,    67,    68,
      69,    70,   107,   108,   298,   299,   768,   478,   479,    54,
     291,   292,   583,   584,   585,   673,   674,    55,   113,   446,
     447,   201,   202,   109,   279,   280,   281,   282,   283,   144,
     145,    56,   578,   579,   141,   337,   338,   339,   340,   341,
     342,   260,   261,   418,   391,   343,   274,   694,    77,   275,
     657,   276,   277,   399,   402,   403,   404,    73
};

/* YYTABLE[YYPACT[STATE-NUM]] -- What to do in state STATE-NUM.  If
   positive, shift that token.  If negative, reduce the rule whose
   number is the opposite.  If YYTABLE_NINF, syntax error.  */
static const yytype_int16 yytable[] =
{
      64,    72,   158,   273,   112,   143,   115,   363,   364,   365,
     366,   357,   205,   200,   200,    81,    81,   152,   203,   203,
     650,   103,    53,   355,   356,   165,   300,   551,   344,   111,
     661,   719,   164,   421,   651,   721,   142,   757,   670,   148,
     647,   574,  -364,  -364,   712,   784,  -364,    22,   671,    22,
     430,   430,   521,   698,   430,    22,   200,   114,   166,    22,
     158,   428,   285,   158,   490,    53,  -364,    22,   249,    22,
      22,   499,   491,   250,   703,   286,   642,    22,    22,   251,
     352,    22,   246,   643,    74,   290,   644,   247,   252,    22,
     247,   417,   417,    81,   164,   330,    53,   417,   417,   165,
     672,   417,    22,   448,   253,   422,   200,   652,    79,   573,
     652,   345,   648,   574,   500,   297,   103,   524,    79,   492,
     385,   417,   386,   346,   614,   441,   417,   269,   709,   255,
     105,   270,   655,   271,   106,   417,   206,   331,   105,   249,
     258,   785,   106,   164,   250,   259,   710,   200,   200,    22,
     251,    84,   200,   350,    22,   349,   200,   361,   117,   252,
     351,   361,   417,   528,   207,   208,   529,   248,    22,   392,
     392,   660,   249,   417,   782,   253,   367,   250,   530,   531,
     512,   502,    22,   251,   425,   209,   650,   429,   650,   661,
     389,   417,   252,   376,   377,   378,   534,   160,   269,   678,
     255,    22,   270,    79,   271,   563,   153,   300,   253,    22,
     417,   258,   161,  -364,   162,   -73,   259,   653,   410,   417,
     411,   430,   513,   382,   412,   591,   413,   414,   592,   415,
     416,   269,   390,   255,    22,   270,   535,   271,   158,    28,
     225,   679,  -377,  -377,   258,   535,   469,   609,    53,   259,
     146,   425,   650,   443,    29,    22,    28,   407,   696,    89,
      90,    91,    92,    93,    94,    95,   451,   417,   417,   207,
     208,    29,    96,   247,   200,    22,   358,    22,    97,   480,
     357,    22,   156,   440,   157,   692,   210,    98,   687,    28,
     209,   775,   355,   356,   586,    22,   297,   154,   417,   156,
     417,   157,    22,   780,    29,   781,   520,   227,   740,   522,
      22,   520,   392,    99,   417,   770,   417,    22,   155,   484,
     477,   159,   482,   791,   100,   101,   485,   486,   487,    22,
     799,   483,   156,   228,   157,    22,   102,   699,    22,   273,
      22,    22,   806,   325,    22,   417,   498,   322,   809,    22,
     501,   812,   504,   815,   818,    22,   152,   821,   514,   779,
     515,   577,   824,     1,     2,     3,    22,   417,   827,    12,
      13,    14,    15,    16,    17,    18,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,   287,   200,   670,    22,
     200,   288,   572,    22,   581,   575,   200,    22,   671,   158,
      29,   203,   830,   425,    53,   544,   833,    22,   587,   264,
     604,    31,   803,    22,   783,   804,   469,   469,   294,   228,
     836,   417,   417,   417,    34,    35,   517,    81,    61,   268,
      38,   539,    39,   143,    40,   540,   507,   541,   693,   576,
     508,   321,   622,    22,   625,   645,    41,   322,   646,   629,
     665,    57,    71,   302,   666,    75,    76,    78,    82,    82,
      86,    88,   200,   200,   142,   303,   323,   615,   616,   149,
     150,   589,   324,   305,   590,   429,   656,   622,   658,   104,
     110,   408,   219,   220,   221,   116,   434,   409,   249,   104,
     147,   328,   435,   250,    57,   496,   505,   607,    22,   251,
     608,   322,   506,   326,   725,   327,   306,   163,   252,   410,
     726,   411,   204,   204,   437,   412,   438,   413,   414,   307,
     415,   416,    80,    83,   253,    57,   222,   223,   224,   308,
      82,   309,   200,    82,   263,   310,   267,   361,   278,   767,
     631,   632,   633,   200,   634,   635,   329,   269,   480,   255,
     523,   270,   311,   271,   312,   204,   284,   313,   676,   417,
     258,   379,   380,   381,   293,   259,   509,   301,   510,   314,
     525,    81,   526,   315,   104,   211,   212,   213,   214,   215,
     216,   217,   218,   532,   533,   663,   664,    85,    87,   332,
     797,   683,   317,   684,   318,   319,   320,   335,   354,   333,
     334,   431,   432,   278,   278,   204,   433,   686,   436,   689,
     439,   104,   745,   353,   444,   445,   749,    89,    90,    91,
      92,    93,    94,    95,   158,   450,   472,   476,   469,   469,
      96,  -254,   494,   615,   616,    22,    97,   493,   495,   497,
     511,   758,   209,   516,   518,    98,   204,   204,   284,   359,
     527,   204,   537,   536,   417,   204,   368,   369,   370,   371,
     372,   373,   374,   375,   732,   733,   734,   552,   561,   562,
     736,    99,   564,   571,   593,   486,   487,    57,   384,   595,
     594,   596,   100,   101,   597,   739,   605,   611,   612,   613,
     249,   619,   677,   662,   102,   250,   278,   669,   278,   680,
      22,   251,   387,    78,   278,   278,   400,   405,   406,   394,
     252,   681,   690,   278,   420,   697,    82,   685,   424,   278,
     426,   427,   278,   691,   700,   759,   253,   761,   701,   535,
     702,   704,   705,   711,   713,   706,   110,   707,   769,   708,
     727,   293,   729,   737,   738,   470,   471,   743,   301,   269,
     742,   255,   395,   270,   744,   271,   747,   760,   786,   748,
     787,   788,   258,   750,   762,   763,   764,   259,   790,   773,
     789,   793,   794,   204,   839,   383,   226,   104,   720,   649,
     722,   724,   423,   475,   682,   723,   263,   560,   442,   798,
     449,   765,   735,   582,   538,   396,   388,   805,   730,     0,
     627,     0,     0,   503,   808,     0,     0,   811,     0,     0,
     814,     0,     0,   817,     0,     0,   820,     0,     0,   823,
       0,     0,   826,     0,     0,   829,     0,     0,   832,     0,
       0,   835,     0,    57,   838,     0,     0,   840,     0,     0,
       0,   278,     0,     0,   278,     0,   278,   278,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,   263,
       0,   278,   278,   104,   278,   278,   278,   278,   278,     0,
     267,     0,   558,   559,   278,     0,     0,     0,     0,   262,
     278,   278,   278,   278,     0,     0,   204,   249,   284,   204,
       0,     0,   250,     0,   580,   204,     0,    22,   251,     0,
       0,     0,     0,     0,     0,   389,     0,   252,     0,     0,
       0,     0,     0,     0,     0,   470,   470,   471,   588,     0,
       0,     0,     0,   253,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,   278,     0,
     278,   278,   278,   278,   278,   278,   488,   390,   255,     0,
     256,     0,   257,   610,     0,     0,     0,     0,     0,   258,
     284,   204,   204,     0,   259,     0,   278,     0,     0,     0,
       0,   278,     0,     0,   278,     0,   621,   278,   278,   278,
       0,   626,     0,   628,   278,     0,   278,     0,     0,   278,
     639,   641,     0,     0,     0,     0,     0,     0,   249,     0,
       0,     0,    82,   250,     0,     0,     0,   654,    22,   251,
     278,   278,   278,   278,   267,     0,     0,     0,   252,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,   204,     0,     0,   253,   675,     0,     0,     0,     0,
       0,     0,   204,     0,     0,   249,     0,     0,     0,   393,
     250,   398,   401,     0,     0,    22,   251,   397,   419,   255,
     688,   270,     0,   271,     0,   252,     0,     0,     0,   695,
     258,     0,     0,   548,     0,   259,     0,     0,     0,     0,
     249,   253,     0,     0,     0,   250,     0,     0,     0,     0,
      22,   251,   278,   278,   278,   278,   278,     0,   558,     0,
     252,     0,   558,   558,   269,   519,   255,     0,   270,     0,
     271,     0,   728,     0,   580,   731,   253,   258,     0,     0,
       0,     0,   259,     0,     0,     0,     0,   470,   470,     0,
       0,   489,     0,     0,     0,     0,     0,     0,   741,   397,
       0,   255,     0,   270,     0,   271,     0,   278,   278,     0,
       0,   278,   258,   278,     0,   600,     0,   259,     0,   278,
     278,   278,   278,   278,     0,     0,     0,     0,     0,     0,
       0,     0,     0,   654,     0,     0,   278,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,   766,     0,     0,
       0,   771,   278,     0,   278,     0,     0,   278,   278,     0,
     278,     0,     0,     0,   262,     0,   542,   543,     0,   545,
     546,   547,   549,   550,     0,     0,     0,     0,     0,     0,
       0,   792,     0,     0,     0,   567,   568,   569,   570,     0,
       0,     0,   278,     0,   278,   249,     0,     0,     0,     0,
     250,     0,   800,   278,   278,    22,   251,     0,     0,     0,
     807,     0,     0,     0,     0,   252,     0,   810,     0,     0,
     813,     0,     0,   816,     0,     0,   819,     0,     0,   822,
       0,   253,   825,     0,     0,   828,     0,     0,   831,     0,
       0,   834,     0,   393,   837,   598,   599,   601,   602,   603,
       0,     0,     0,     0,   254,     0,   255,     0,   256,     0,
     257,     0,     0,     0,     0,     0,     0,   258,     0,     0,
       0,   617,   259,     0,     0,     0,   618,     0,     0,   620,
       0,     0,   623,   624,     0,     0,     0,     0,     0,   630,
       0,   636,     0,     0,   637,   638,   640,     5,     6,     0,
       7,     8,     9,    10,    11,     0,    12,    13,    14,    15,
      16,    17,    18,    19,    20,    21,    22,    23,    24,    25,
      26,    27,    28,     0,     0,     0,     0,     0,     0,   183,
     184,   185,   186,   187,   188,   189,   190,    29,   191,    22,
     192,   193,    25,   194,   195,     0,     0,    30,    31,     0,
      32,     0,    33,     0,     0,     0,     0,     0,     0,     0,
     360,    34,    35,    36,     0,    37,     0,    38,     0,    39,
       0,    40,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,    41,     0,     0,    42,     0,   196,     0,
     197,     0,   198,     0,   199,     0,     0,   714,   715,   716,
     717,   718,     0,     0,     0,     0,     0,     0,     0,     7,
       8,     9,    10,    11,     0,    12,    13,    14,    15,    16,
      17,    18,    19,    20,    21,    22,    23,    24,    25,    26,
      27,    28,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    29,     0,     0,     0,
       0,     0,     0,   746,     0,     0,    30,    31,   751,    32,
       0,    33,     0,     0,   752,   753,   754,   755,   756,     0,
      34,    35,    36,     0,    37,     0,    38,     0,    39,     0,
      40,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    41,     0,     0,    42,     0,   772,     0,   774,
       0,   667,   776,   777,     0,   778,     0,     0,   183,   184,
     185,   186,   187,   188,   189,   190,     0,   191,    22,   192,
     193,    25,   194,   195,     0,     0,   668,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,   795,     0,   796,
       0,     0,     0,     0,     0,     0,     0,     0,   801,   802,
      12,    13,    14,    15,    16,    17,    18,    19,    20,    21,
      22,    23,    24,    25,    26,    27,    28,   196,     0,   197,
       0,   198,     0,   199,     0,   118,   119,   120,   121,   122,
     123,   124,   125,   126,   127,   128,   129,   130,   131,   132,
     133,    30,    31,     0,    32,     0,    33,     0,     0,   134,
     135,    60,     0,     0,   136,    34,    35,    36,     0,    61,
       0,    38,     0,    39,     0,    40,     0,     0,    62,    63,
     137,     0,     0,     0,     0,     0,     0,    41,     0,     0,
       0,     0,   138,    12,    13,    14,    15,    16,    17,    18,
      19,    20,    21,    22,    23,    24,    25,    26,    27,    28,
       0,     0,     0,     0,     0,     0,     0,     0,   167,   168,
     169,   170,   171,   172,    29,   173,   174,   175,   128,   176,
     177,   178,   179,   133,    30,    31,     0,    32,     0,    33,
       0,     0,   180,   181,    60,     0,     0,   182,    34,    35,
      36,     0,    61,     0,    38,     0,    39,     0,    40,     0,
       0,    62,    63,     0,     0,     0,     0,     0,     0,     0,
      41,   452,   453,   454,   455,   456,   457,   458,   459,    20,
     460,    22,   461,   462,    25,   463,   464,    28,     0,     0,
       0,     0,     0,     0,     0,     0,   167,   168,   169,   170,
     171,   172,    29,   173,   174,   175,   128,   176,   177,   178,
     179,   133,    30,    31,     0,    32,     0,    33,     0,     0,
     180,   181,    60,     0,     0,   182,    34,    35,    36,     0,
     465,     0,   466,     0,   467,     0,   468,     0,     0,    62,
      63,     0,     0,     0,     0,     0,     0,     0,    41,    12,
      13,    14,    15,    16,    17,    18,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    58,     0,     0,     0,
      29,     0,     0,     0,     0,     0,     0,     0,     0,    59,
      30,    31,     0,    32,     0,    33,     0,     0,     0,     0,
      60,     0,     0,     0,    34,    35,    36,   473,   295,     0,
      38,     0,   296,   474,    40,     0,     0,    62,    63,     0,
       0,     0,     0,     0,     0,     0,    41,    12,    13,    14,
      15,    16,    17,    18,    19,    20,    21,    22,    23,    24,
      25,   347,    27,    28,     0,     0,   348,     0,     0,     0,
       0,     0,     0,     0,    58,     0,     0,     0,    29,     0,
       0,     0,     0,     0,     0,   249,     0,    59,    30,    31,
     250,    32,     0,    33,     0,    22,   251,     0,    60,     0,
       0,     0,    34,    35,    36,   252,    61,     0,    38,     0,
      39,     0,    40,     0,     0,    62,    63,     0,     0,     0,
       0,   253,     0,     0,    41,    12,    13,    14,    15,    16,
      17,    18,    19,    20,    21,    22,    23,    24,    25,    26,
      27,    28,     0,     0,   269,     0,   255,     0,   270,     0,
     271,     0,    58,     0,     0,     0,    29,   258,     0,     0,
       0,     0,   259,   249,     0,    59,    30,    31,   250,    32,
       0,    33,     0,    22,   251,     0,    60,     0,     0,     0,
      34,    35,    36,   252,    61,     0,    38,   481,    39,     0,
      40,     0,     0,    62,    63,     0,     0,     0,     0,   253,
       0,     0,    41,    12,    13,    14,    15,    16,    17,    18,
      19,    20,    21,    22,    23,    24,    25,    26,    27,    28,
       0,     0,   336,     0,   255,     0,   270,     0,   271,     0,
      58,     0,     0,     0,    29,   258,     0,     0,     0,     0,
     259,   249,     0,    59,    30,    31,   250,    32,     0,    33,
       0,    22,   251,     0,    60,     0,     0,     0,    34,    35,
      36,   252,    61,     0,    38,   606,    39,     0,    40,     0,
       0,    62,    63,     0,     0,     0,     0,   253,     0,     0,
      41,    12,    13,    14,    15,    16,    17,    18,    19,    20,
      21,    22,    23,    24,    25,    26,    27,    28,     0,     0,
     397,     0,   255,     0,   270,     0,   271,     0,    58,     0,
       0,     0,    29,   258,     0,     0,     0,     0,   259,     0,
       0,    59,    30,    31,     0,    32,     0,    33,     0,     0,
       0,     0,    60,     0,     0,     0,    34,    35,    36,     0,
      61,     0,    38,     0,    39,     0,    40,     0,     0,    62,
      63,     0,     0,     0,     0,     0,     0,     0,    41,    12,
      13,    14,    15,    16,    17,    18,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    58,     0,     0,     0,
      29,     0,     0,     0,     0,     0,     0,     0,     0,    59,
      30,    31,     0,    32,     0,    33,     0,     0,     0,     0,
      60,     0,     0,     0,    34,    35,    36,     0,   295,     0,
      38,     0,   296,     0,    40,     0,     0,    62,    63,     0,
       0,     0,     0,     0,     0,     0,    41,   452,   453,   454,
     455,   456,   457,   458,   459,    20,   460,    22,   461,   462,
      25,   463,   464,    28,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,    58,     0,     0,     0,    29,     0,
       0,     0,     0,     0,     0,     0,     0,    59,    30,    31,
       0,    32,     0,    33,     0,     0,     0,     0,    60,     0,
       0,     0,    34,    35,    36,     0,   465,     0,   466,     0,
     467,     0,   468,     0,     0,    62,    63,     0,     0,     0,
       0,     0,     0,     0,    41,    12,    13,    14,    15,    16,
      17,    18,    19,    20,    21,    22,    23,    24,    25,    26,
      27,    28,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    58,     0,     0,     0,    29,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    30,    31,     0,    32,
       0,    33,     0,     0,     0,     0,    60,     0,     0,     0,
      34,    35,    36,     0,    61,   316,    38,     0,    39,     0,
      40,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    41,    12,    13,    14,    15,    16,    17,    18,
      19,    20,    21,    22,    23,    24,    25,    26,    27,    28,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
      58,     0,     0,     0,    29,     0,     0,     0,     0,     0,
       0,     0,     0,    59,    30,    31,     0,    32,     0,    33,
       0,     0,     0,     0,    60,     0,     0,     0,    34,    35,
      36,     0,    61,     0,    38,     0,    39,     0,    40,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
      41,    12,    13,    14,    15,    16,    17,    18,    19,    20,
      21,    22,    23,    24,    25,    26,    27,    28,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,    58,     0,
       0,     0,    29,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    30,    31,     0,    32,     0,    33,     0,     0,
       0,     0,    60,     0,     0,     0,    34,    35,    36,     0,
      61,     0,    38,     0,    39,     0,    40,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,    41,    12,
      13,    14,    15,    16,    17,    18,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    58,     0,     0,     0,
      29,     0,     0,     0,     0,     0,     0,     0,     0,     0,
      30,    31,     0,    32,     0,    33,     0,     0,     0,     0,
       0,     0,     0,     0,    34,    35,    36,     0,    61,   304,
      38,     0,    39,     0,    40,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    41,    12,    13,    14,
      15,    16,    17,    18,    19,    20,    21,    22,    23,    24,
      25,    26,    27,    28,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,    58,     0,     0,     0,    29,     0,
       0,     0,     0,     0,     0,     0,     0,     0,    30,    31,
       0,    32,     0,    33,     0,     0,     0,     0,     0,     0,
       0,     0,    34,    35,    36,     0,    61,     0,    38,     0,
      39,     0,    40,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,    41,    12,    13,    14,    15,    16,
      17,    18,    19,    20,    21,    22,    23,    24,    25,    26,
      27,    28,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    29,     0,     0,     0,
       0,     0,     0,     0,     0,     0,    30,    31,     0,    32,
       0,    33,     0,     0,     0,     0,     0,     0,     0,     0,
      34,    35,    36,     0,    61,     0,    38,     0,    39,     0,
      40,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    41,    12,    13,    14,    15,    16,    17,    18,
      19,    20,    21,    22,    23,    24,    25,    26,    27,    28,
       0,     0,     0,     0,     0,     0,   183,   184,   185,   186,
     187,   188,   189,   190,    29,   191,    22,   192,   193,    25,
     194,   195,     0,     0,     0,    31,     0,     0,     0,     0,
     289,     0,     0,     0,     0,     0,     0,   362,    34,    35,
       0,     0,    61,     0,    38,     0,    39,     0,    40,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
      41,     0,     0,     0,     0,   196,     0,   197,     0,   198,
       0,   199,   183,   184,   185,   186,   187,   188,   189,   190,
       0,   191,    22,   192,   193,    25,   194,   195,     0,   229,
     230,   231,   232,   233,   234,   235,   236,   237,   238,     0,
     239,   240,   241,   242,     0,     0,     0,     0,     0,     0,
       0,     0,     0,   243,   244,     0,     0,     0,   245,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,   196,     0,   197,   137,   198,     0,   199,     0,     0,
       0,     0,     0,     0,     0,     0,   138
};

static const yytype_int16 yycheck[] =
{
       2,     3,    54,    88,    32,    38,    34,   206,   207,   208,
     209,   198,    63,    62,    63,     8,     9,    44,    62,    63,
     553,    29,     1,   196,   197,    59,   117,   420,   154,    31,
     565,   647,    58,     8,     8,   651,    38,     8,    16,    41,
       8,   438,    33,    33,    41,    41,    33,    25,    26,    25,
      41,    41,    43,    43,    41,    25,   105,    78,    60,    25,
     112,     8,    69,   115,    33,    44,    33,    25,    15,    25,
      25,    34,    41,    20,    41,    82,    38,    25,    25,    26,
      38,    25,    38,    36,     0,   113,    39,    80,    35,    25,
      83,    88,    88,    86,   120,    38,    75,    88,    88,   133,
      78,    88,    25,    79,    51,    80,   155,    81,    74,    79,
      81,   155,    80,   510,    77,   117,   124,    43,    74,    88,
     246,    88,   248,   156,    79,    69,    88,    74,    43,    76,
      74,    78,     8,    80,    78,    88,    36,    80,    74,    15,
      87,   757,    78,   169,    20,    92,    43,   196,   197,    25,
      26,    74,   201,   161,    25,   157,   205,   201,    78,    35,
     162,   205,    88,    41,    64,    65,    44,    38,    25,   254,
     255,   564,    15,    88,    43,    51,   210,    20,    80,    81,
      38,    38,    25,    26,   269,    85,   719,   272,   721,   724,
      33,    88,    35,   219,   220,   221,    34,    31,    74,    38,
      76,    25,    78,    74,    80,    34,    39,   298,    51,    25,
      88,    87,    46,    33,    38,    39,    92,    33,    38,    88,
      40,    41,    80,   225,    44,    77,    46,    47,    80,    49,
      50,    74,    75,    76,    25,    78,    74,    80,   290,    31,
      38,    80,    80,    81,    87,    74,   295,    38,   227,    92,
      20,   336,   785,   287,    46,    25,    31,   259,    79,     7,
       8,     9,    10,    11,    12,    13,   294,    88,    88,    64,
      65,    46,    20,   266,   323,    25,    20,    25,    26,   323,
     467,    25,    74,   285,    76,    75,    69,    35,    38,    31,
      85,    79,   465,   466,    69,    25,   298,    39,    88,    74,
      88,    76,    25,    75,    46,    79,   391,     8,    38,   394,
      25,   396,   397,    61,    88,    38,    88,    25,    60,   327,
     322,    28,   324,    38,    72,    73,   328,   329,   330,    25,
      38,    79,    74,    46,    76,    25,    84,    80,    25,   424,
      25,    25,    38,    77,    25,    88,   348,    81,    38,    25,
     352,    38,   354,    38,    38,    25,   383,    38,   360,    80,
     362,    20,    38,     3,     4,     5,    25,    88,    38,    15,
      16,    17,    18,    19,    20,    21,    22,    23,    24,    25,
      26,    27,    28,    29,    30,    31,    38,   436,    16,    25,
     439,    63,   436,    25,   445,   439,   445,    25,    26,   451,
      46,   445,    38,   488,   383,   413,    38,    25,    20,    32,
     495,    57,    79,    25,    80,    80,   465,   466,    38,    46,
      38,    88,    88,    88,    70,    71,    53,   420,    74,    32,
      76,    74,    78,   466,    80,    78,    77,    80,    20,   441,
      81,    75,   527,    25,   529,    36,    92,    81,    39,   534,
      34,     1,     2,    75,    38,     5,     6,     7,     8,     9,
      10,    11,   511,   512,   466,    75,    80,   511,   512,    93,
      94,   473,    86,    75,   476,   560,   561,   562,   563,    29,
      30,    75,    40,    41,    42,    35,    75,    81,    15,    39,
      40,    38,    81,    20,    44,    75,    75,   499,    25,    26,
     502,    81,    81,    79,    75,    81,    75,    57,    35,    38,
      81,    40,    62,    63,    79,    44,    81,    46,    47,    75,
      49,    50,     8,     9,    51,    75,    43,    44,    45,    75,
      80,    75,   581,    83,    84,    75,    86,   581,    88,   738,
      15,    16,    17,   592,    19,    20,    38,    74,   592,    76,
      77,    78,    75,    80,    75,   105,   106,    75,   586,    88,
      87,   222,   223,   224,   114,    92,    79,   117,    81,    75,
      79,   564,    81,    75,   124,    47,    48,    49,    50,    51,
      52,    53,    54,    80,    81,    80,    81,    10,    11,    92,
     789,   593,    75,   595,    75,    75,    75,    96,    67,   149,
     150,    33,    43,   153,   154,   155,    41,   609,    81,   611,
      38,   161,   697,   163,    80,    80,   701,     7,     8,     9,
      10,    11,    12,    13,   676,    37,    82,    38,   677,   678,
      20,    38,    41,   677,   678,    25,    26,    43,    32,    77,
      38,   726,    85,    46,    75,    35,   196,   197,   198,   199,
      34,   201,    92,    46,    88,   205,   211,   212,   213,   214,
     215,   216,   217,   218,   666,   667,   668,    14,    81,    34,
     672,    61,    14,    75,    36,   677,   678,   227,   228,    38,
      77,    80,    72,    73,    80,   687,    77,    68,    75,    77,
      15,    80,    38,    34,    84,    20,   246,    80,   248,    79,
      25,    26,   252,   253,   254,   255,   256,   257,   258,    34,
      35,    82,    80,   263,   264,    34,   266,    77,   268,   269,
     270,   271,   272,    80,    80,   727,    51,   729,    34,    74,
      80,    75,    75,    34,    34,    75,   286,    75,   740,    75,
      38,   291,    58,    34,    81,   295,   296,    34,   298,    74,
      38,    76,    77,    78,    38,    80,    38,    38,   760,    39,
     762,   763,    87,    39,    38,    33,    79,    92,   770,    77,
      81,    38,    38,   323,    38,   227,    75,   327,   648,   552,
     652,   655,   267,   298,   592,   653,   336,   424,   286,   791,
     291,   737,   669,   446,   409,   255,   253,   799,   664,    -1,
     533,    -1,    -1,   353,   806,    -1,    -1,   809,    -1,    -1,
     812,    -1,    -1,   815,    -1,    -1,   818,    -1,    -1,   821,
      -1,    -1,   824,    -1,    -1,   827,    -1,    -1,   830,    -1,
      -1,   833,    -1,   383,   836,    -1,    -1,   839,    -1,    -1,
      -1,   391,    -1,    -1,   394,    -1,   396,   397,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,   409,
      -1,   411,   412,   413,   414,   415,   416,   417,   418,    -1,
     420,    -1,   422,   423,   424,    -1,    -1,    -1,    -1,    84,
     430,   431,   432,   433,    -1,    -1,   436,    15,   438,   439,
      -1,    -1,    20,    -1,   444,   445,    -1,    25,    26,    -1,
      -1,    -1,    -1,    -1,    -1,    33,    -1,    35,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,   465,   466,   467,   468,    -1,
      -1,    -1,    -1,    51,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,   488,    -1,
     490,   491,   492,   493,   494,   495,    74,    75,    76,    -1,
      78,    -1,    80,   503,    -1,    -1,    -1,    -1,    -1,    87,
     510,   511,   512,    -1,    92,    -1,   516,    -1,    -1,    -1,
      -1,   521,    -1,    -1,   524,    -1,   526,   527,   528,   529,
      -1,   531,    -1,   533,   534,    -1,   536,    -1,    -1,   539,
     540,   541,    -1,    -1,    -1,    -1,    -1,    -1,    15,    -1,
      -1,    -1,   552,    20,    -1,    -1,    -1,   557,    25,    26,
     560,   561,   562,   563,   564,    -1,    -1,    -1,    35,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,   581,    -1,    -1,    51,   585,    -1,    -1,    -1,    -1,
      -1,    -1,   592,    -1,    -1,    15,    -1,    -1,    -1,   254,
      20,   256,   257,    -1,    -1,    25,    26,    74,   263,    76,
     610,    78,    -1,    80,    -1,    35,    -1,    -1,    -1,   619,
      87,    -1,    -1,    90,    -1,    92,    -1,    -1,    -1,    -1,
      15,    51,    -1,    -1,    -1,    20,    -1,    -1,    -1,    -1,
      25,    26,   642,   643,   644,   645,   646,    -1,   648,    -1,
      35,    -1,   652,   653,    74,    75,    76,    -1,    78,    -1,
      80,    -1,   662,    -1,   664,   665,    51,    87,    -1,    -1,
      -1,    -1,    92,    -1,    -1,    -1,    -1,   677,   678,    -1,
      -1,   336,    -1,    -1,    -1,    -1,    -1,    -1,   688,    74,
      -1,    76,    -1,    78,    -1,    80,    -1,   697,   698,    -1,
      -1,   701,    87,   703,    -1,    90,    -1,    92,    -1,   709,
     710,   711,   712,   713,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,   723,    -1,    -1,   726,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,   737,    -1,    -1,
      -1,   741,   742,    -1,   744,    -1,    -1,   747,   748,    -1,
     750,    -1,    -1,    -1,   409,    -1,   411,   412,    -1,   414,
     415,   416,   417,   418,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,   771,    -1,    -1,    -1,   430,   431,   432,   433,    -1,
      -1,    -1,   782,    -1,   784,    15,    -1,    -1,    -1,    -1,
      20,    -1,   792,   793,   794,    25,    26,    -1,    -1,    -1,
     800,    -1,    -1,    -1,    -1,    35,    -1,   807,    -1,    -1,
     810,    -1,    -1,   813,    -1,    -1,   816,    -1,    -1,   819,
      -1,    51,   822,    -1,    -1,   825,    -1,    -1,   828,    -1,
      -1,   831,    -1,   488,   834,   490,   491,   492,   493,   494,
      -1,    -1,    -1,    -1,    74,    -1,    76,    -1,    78,    -1,
      80,    -1,    -1,    -1,    -1,    -1,    -1,    87,    -1,    -1,
      -1,   516,    92,    -1,    -1,    -1,   521,    -1,    -1,   524,
      -1,    -1,   527,   528,    -1,    -1,    -1,    -1,    -1,   534,
      -1,   536,    -1,    -1,   539,   540,   541,     6,     7,    -1,
       9,    10,    11,    12,    13,    -1,    15,    16,    17,    18,
      19,    20,    21,    22,    23,    24,    25,    26,    27,    28,
      29,    30,    31,    -1,    -1,    -1,    -1,    -1,    -1,    15,
      16,    17,    18,    19,    20,    21,    22,    46,    24,    25,
      26,    27,    28,    29,    30,    -1,    -1,    56,    57,    -1,
      59,    -1,    61,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      46,    70,    71,    72,    -1,    74,    -1,    76,    -1,    78,
      -1,    80,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    92,    -1,    -1,    95,    -1,    74,    -1,
      76,    -1,    78,    -1,    80,    -1,    -1,   642,   643,   644,
     645,   646,    -1,    -1,    -1,    -1,    -1,    -1,    -1,     9,
      10,    11,    12,    13,    -1,    15,    16,    17,    18,    19,
      20,    21,    22,    23,    24,    25,    26,    27,    28,    29,
      30,    31,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    46,    -1,    -1,    -1,
      -1,    -1,    -1,   698,    -1,    -1,    56,    57,   703,    59,
      -1,    61,    -1,    -1,   709,   710,   711,   712,   713,    -1,
      70,    71,    72,    -1,    74,    -1,    76,    -1,    78,    -1,
      80,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    92,    -1,    -1,    95,    -1,   742,    -1,   744,
      -1,     8,   747,   748,    -1,   750,    -1,    -1,    15,    16,
      17,    18,    19,    20,    21,    22,    -1,    24,    25,    26,
      27,    28,    29,    30,    -1,    -1,    33,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,   782,    -1,   784,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,   793,   794,
      15,    16,    17,    18,    19,    20,    21,    22,    23,    24,
      25,    26,    27,    28,    29,    30,    31,    74,    -1,    76,
      -1,    78,    -1,    80,    -1,    40,    41,    42,    43,    44,
      45,    46,    47,    48,    49,    50,    51,    52,    53,    54,
      55,    56,    57,    -1,    59,    -1,    61,    -1,    -1,    64,
      65,    66,    -1,    -1,    69,    70,    71,    72,    -1,    74,
      -1,    76,    -1,    78,    -1,    80,    -1,    -1,    83,    84,
      85,    -1,    -1,    -1,    -1,    -1,    -1,    92,    -1,    -1,
      -1,    -1,    97,    15,    16,    17,    18,    19,    20,    21,
      22,    23,    24,    25,    26,    27,    28,    29,    30,    31,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    40,    41,
      42,    43,    44,    45,    46,    47,    48,    49,    50,    51,
      52,    53,    54,    55,    56,    57,    -1,    59,    -1,    61,
      -1,    -1,    64,    65,    66,    -1,    -1,    69,    70,    71,
      72,    -1,    74,    -1,    76,    -1,    78,    -1,    80,    -1,
      -1,    83,    84,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      92,    15,    16,    17,    18,    19,    20,    21,    22,    23,
      24,    25,    26,    27,    28,    29,    30,    31,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    40,    41,    42,    43,
      44,    45,    46,    47,    48,    49,    50,    51,    52,    53,
      54,    55,    56,    57,    -1,    59,    -1,    61,    -1,    -1,
      64,    65,    66,    -1,    -1,    69,    70,    71,    72,    -1,
      74,    -1,    76,    -1,    78,    -1,    80,    -1,    -1,    83,
      84,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    92,    15,
      16,    17,    18,    19,    20,    21,    22,    23,    24,    25,
      26,    27,    28,    29,    30,    31,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    42,    -1,    -1,    -1,
      46,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    55,
      56,    57,    -1,    59,    -1,    61,    -1,    -1,    -1,    -1,
      66,    -1,    -1,    -1,    70,    71,    72,    73,    74,    -1,
      76,    -1,    78,    79,    80,    -1,    -1,    83,    84,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    92,    15,    16,    17,
      18,    19,    20,    21,    22,    23,    24,    25,    26,    27,
      28,    29,    30,    31,    -1,    -1,    34,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    42,    -1,    -1,    -1,    46,    -1,
      -1,    -1,    -1,    -1,    -1,    15,    -1,    55,    56,    57,
      20,    59,    -1,    61,    -1,    25,    26,    -1,    66,    -1,
      -1,    -1,    70,    71,    72,    35,    74,    -1,    76,    -1,
      78,    -1,    80,    -1,    -1,    83,    84,    -1,    -1,    -1,
      -1,    51,    -1,    -1,    92,    15,    16,    17,    18,    19,
      20,    21,    22,    23,    24,    25,    26,    27,    28,    29,
      30,    31,    -1,    -1,    74,    -1,    76,    -1,    78,    -1,
      80,    -1,    42,    -1,    -1,    -1,    46,    87,    -1,    -1,
      -1,    -1,    92,    15,    -1,    55,    56,    57,    20,    59,
      -1,    61,    -1,    25,    26,    -1,    66,    -1,    -1,    -1,
      70,    71,    72,    35,    74,    -1,    76,    77,    78,    -1,
      80,    -1,    -1,    83,    84,    -1,    -1,    -1,    -1,    51,
      -1,    -1,    92,    15,    16,    17,    18,    19,    20,    21,
      22,    23,    24,    25,    26,    27,    28,    29,    30,    31,
      -1,    -1,    74,    -1,    76,    -1,    78,    -1,    80,    -1,
      42,    -1,    -1,    -1,    46,    87,    -1,    -1,    -1,    -1,
      92,    15,    -1,    55,    56,    57,    20,    59,    -1,    61,
      -1,    25,    26,    -1,    66,    -1,    -1,    -1,    70,    71,
      72,    35,    74,    -1,    76,    77,    78,    -1,    80,    -1,
      -1,    83,    84,    -1,    -1,    -1,    -1,    51,    -1,    -1,
      92,    15,    16,    17,    18,    19,    20,    21,    22,    23,
      24,    25,    26,    27,    28,    29,    30,    31,    -1,    -1,
      74,    -1,    76,    -1,    78,    -1,    80,    -1,    42,    -1,
      -1,    -1,    46,    87,    -1,    -1,    -1,    -1,    92,    -1,
      -1,    55,    56,    57,    -1,    59,    -1,    61,    -1,    -1,
      -1,    -1,    66,    -1,    -1,    -1,    70,    71,    72,    -1,
      74,    -1,    76,    -1,    78,    -1,    80,    -1,    -1,    83,
      84,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    92,    15,
      16,    17,    18,    19,    20,    21,    22,    23,    24,    25,
      26,    27,    28,    29,    30,    31,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    42,    -1,    -1,    -1,
      46,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    55,
      56,    57,    -1,    59,    -1,    61,    -1,    -1,    -1,    -1,
      66,    -1,    -1,    -1,    70,    71,    72,    -1,    74,    -1,
      76,    -1,    78,    -1,    80,    -1,    -1,    83,    84,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    92,    15,    16,    17,
      18,    19,    20,    21,    22,    23,    24,    25,    26,    27,
      28,    29,    30,    31,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    42,    -1,    -1,    -1,    46,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    55,    56,    57,
      -1,    59,    -1,    61,    -1,    -1,    -1,    -1,    66,    -1,
      -1,    -1,    70,    71,    72,    -1,    74,    -1,    76,    -1,
      78,    -1,    80,    -1,    -1,    83,    84,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    92,    15,    16,    17,    18,    19,
      20,    21,    22,    23,    24,    25,    26,    27,    28,    29,
      30,    31,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    42,    -1,    -1,    -1,    46,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    56,    57,    -1,    59,
      -1,    61,    -1,    -1,    -1,    -1,    66,    -1,    -1,    -1,
      70,    71,    72,    -1,    74,    75,    76,    -1,    78,    -1,
      80,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    92,    15,    16,    17,    18,    19,    20,    21,
      22,    23,    24,    25,    26,    27,    28,    29,    30,    31,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      42,    -1,    -1,    -1,    46,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    55,    56,    57,    -1,    59,    -1,    61,
      -1,    -1,    -1,    -1,    66,    -1,    -1,    -1,    70,    71,
      72,    -1,    74,    -1,    76,    -1,    78,    -1,    80,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      92,    15,    16,    17,    18,    19,    20,    21,    22,    23,
      24,    25,    26,    27,    28,    29,    30,    31,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    42,    -1,
      -1,    -1,    46,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    56,    57,    -1,    59,    -1,    61,    -1,    -1,
      -1,    -1,    66,    -1,    -1,    -1,    70,    71,    72,    -1,
      74,    -1,    76,    -1,    78,    -1,    80,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    92,    15,
      16,    17,    18,    19,    20,    21,    22,    23,    24,    25,
      26,    27,    28,    29,    30,    31,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    42,    -1,    -1,    -1,
      46,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      56,    57,    -1,    59,    -1,    61,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    70,    71,    72,    -1,    74,    75,
      76,    -1,    78,    -1,    80,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    92,    15,    16,    17,
      18,    19,    20,    21,    22,    23,    24,    25,    26,    27,
      28,    29,    30,    31,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    42,    -1,    -1,    -1,    46,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    56,    57,
      -1,    59,    -1,    61,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    70,    71,    72,    -1,    74,    -1,    76,    -1,
      78,    -1,    80,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    92,    15,    16,    17,    18,    19,
      20,    21,    22,    23,    24,    25,    26,    27,    28,    29,
      30,    31,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    46,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    56,    57,    -1,    59,
      -1,    61,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      70,    71,    72,    -1,    74,    -1,    76,    -1,    78,    -1,
      80,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    92,    15,    16,    17,    18,    19,    20,    21,
      22,    23,    24,    25,    26,    27,    28,    29,    30,    31,
      -1,    -1,    -1,    -1,    -1,    -1,    15,    16,    17,    18,
      19,    20,    21,    22,    46,    24,    25,    26,    27,    28,
      29,    30,    -1,    -1,    -1,    57,    -1,    -1,    -1,    -1,
      62,    -1,    -1,    -1,    -1,    -1,    -1,    46,    70,    71,
      -1,    -1,    74,    -1,    76,    -1,    78,    -1,    80,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      92,    -1,    -1,    -1,    -1,    74,    -1,    76,    -1,    78,
      -1,    80,    15,    16,    17,    18,    19,    20,    21,    22,
      -1,    24,    25,    26,    27,    28,    29,    30,    -1,    40,
      41,    42,    43,    44,    45,    46,    47,    48,    49,    -1,
      51,    52,    53,    54,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    64,    65,    -1,    -1,    -1,    69,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    74,    -1,    76,    85,    78,    -1,    80,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    97
};

/* YYSTOS[STATE-NUM] -- The symbol kind of the accessing symbol of
   state STATE-NUM.  */
static const yytype_uint8 yystos[] =
{
       0,     3,     4,     5,    99,     6,     7,     9,    10,    11,
      12,    13,    15,    16,    17,    18,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,    29,    30,    31,    46,
      56,    57,    59,    61,    70,    71,    72,    74,    76,    78,
      80,    92,    95,   100,   101,   102,   103,   104,   106,   107,
     109,   114,   119,   129,   137,   145,   159,   185,    42,    55,
      66,    74,    83,    84,   123,   124,   125,   126,   127,   128,
     129,   185,   123,   185,     0,   185,   185,   176,   185,    74,
     118,   119,   185,   118,    74,   168,   185,   168,   185,     7,
       8,     9,    10,    11,    12,    13,    20,    26,    35,    61,
      72,    73,    84,   158,   185,    74,    78,   130,   131,   151,
     185,   123,   137,   146,    78,   137,   185,    78,    40,    41,
      42,    43,    44,    45,    46,    47,    48,    49,    50,    51,
      52,    53,    54,    55,    64,    65,    69,    85,    97,   120,
     123,   162,   123,   162,   157,   158,    20,   185,   123,    93,
      94,   105,   102,    39,    39,    60,    74,    76,   159,    28,
      31,    46,    38,   185,   127,   125,   123,    40,    41,    42,
      43,    44,    45,    47,    48,    49,    51,    52,    53,    54,
      64,    65,    69,    15,    16,    17,    18,    19,    20,    21,
      22,    24,    26,    27,    29,    30,    74,    76,    78,    80,
     145,   149,   150,   152,   185,   149,    36,    64,    65,    85,
      69,    47,    48,    49,    50,    51,    52,    53,    54,    40,
      41,    42,    43,    44,    45,    38,   100,     8,    46,    40,
      41,    42,    43,    44,    45,    46,    47,    48,    49,    51,
      52,    53,    54,    64,    65,    69,    38,   119,    38,    15,
      20,    26,    35,    51,    74,    76,    78,    80,    87,    92,
     169,   170,   174,   185,    32,   117,   118,   185,    32,    74,
      78,    80,   122,   173,   174,   177,   179,   180,   185,   152,
     153,   154,   155,   156,   185,    69,    82,    38,    63,    62,
     137,   138,   139,   185,    38,    74,    78,   123,   132,   133,
     151,   185,    75,    75,    75,    75,    75,    75,    75,    75,
      75,    75,    75,    75,    75,    75,    75,    75,    75,    75,
      75,    75,    81,    80,    86,    77,    79,    81,    38,    38,
      38,    80,    92,   185,   185,    96,    74,   163,   164,   165,
     166,   167,   168,   173,   163,   152,   162,    29,    34,   123,
     158,   123,    38,   185,    67,   153,   153,   155,    20,   185,
      46,   152,    46,   124,   124,   124,   124,   125,   126,   126,
     126,   126,   126,   126,   126,   126,   127,   127,   127,   128,
     128,   128,   123,   101,   185,   163,   163,   185,   176,    33,
      75,   172,   173,   174,    34,    77,   172,    74,   174,   181,
     185,   174,   182,   183,   184,   185,   185,   123,    75,    81,
      38,    40,    44,    46,    47,    49,    50,    88,   171,   174,
     185,     8,    80,   120,   185,   173,   185,   185,     8,   173,
      41,    33,    43,    41,    75,    81,    81,    79,    81,    38,
     123,    69,   131,   125,    80,    80,   147,   148,    79,   139,
      37,   137,    15,    16,    17,    18,    19,    20,    21,    22,
      24,    26,    27,    29,    30,    74,    76,    78,    80,   145,
     185,   185,    82,    73,    79,   133,    38,   123,   135,   136,
     152,    77,   123,    79,   158,   123,   123,   123,    74,   174,
      33,    41,    88,    43,    41,    32,    75,    77,   123,    34,
      77,   123,    38,   185,   123,    75,    81,    77,    81,    79,
      81,    38,    38,    80,   123,   123,    46,    53,    75,    75,
     173,    43,   173,    77,    43,    79,    81,    34,    41,    44,
      80,    81,    80,    81,    34,    74,    46,    92,   170,    74,
      78,    80,   174,   174,   158,   174,   174,   174,    90,   174,
     174,   117,    14,   112,   113,   110,   111,   121,   185,   185,
     122,    81,    34,    34,    14,   115,   116,   174,   174,   174,
     174,    75,   152,    79,   156,   152,   123,    20,   160,   161,
     185,   149,   148,   140,   141,   142,    69,    20,   185,   123,
     123,    77,    80,    36,    77,    38,    80,    80,   174,   174,
      90,   174,   174,   174,   173,    77,    77,   123,   123,    38,
     185,    68,    75,    77,    79,   152,   152,   174,   174,    80,
     174,   185,   173,   174,   174,   173,   185,   184,   185,   173,
     174,    15,    16,    17,    19,    20,   174,   174,   174,   185,
     174,   185,    38,    36,    39,    36,    39,     8,    80,   107,
     113,     8,    81,    33,   185,     8,   173,   178,   173,   108,
     117,   116,    34,    80,    81,    34,    38,     8,    33,    80,
      16,    26,    78,   143,   144,   185,   137,    38,    38,    80,
      79,    82,   135,   123,   123,    77,   123,    38,   185,   123,
      80,    80,    75,    20,   175,   185,    79,    34,    43,    80,
      80,    34,    80,    41,    75,    75,    75,    75,    75,    43,
      43,    34,    41,    34,   174,   174,   174,   174,   174,   112,
     110,   112,   111,   121,   115,    75,    81,    38,   185,    58,
     161,   185,   123,   123,   123,   141,   123,    34,    81,   123,
      38,   185,    38,    34,    38,   173,   174,    38,    39,   173,
      39,   174,   174,   174,   174,   174,   174,     8,   173,   123,
      38,   123,    38,    33,    79,   144,   185,   124,   134,   123,
      38,   185,   174,    77,   174,    79,   174,   174,   174,    80,
      75,    79,    43,    80,    41,   112,   123,   123,   123,    81,
     123,    38,   185,    38,    38,   174,   174,   124,   123,    38,
     185,   174,   174,    79,    80,   123,    38,   185,   123,    38,
     185,   123,    38,   185,   123,    38,   185,   123,    38,   185,
     123,    38,   185,   123,    38,   185,   123,    38,   185,   123,
      38,   185,   123,    38,   185,   123,    38,   185,   123,    38,
     123
};

/* YYR1[RULE-NUM] -- Symbol kind of the left-hand side of rule RULE-NUM.  */
static const yytype_uint8 yyr1[] =
{
       0,    98,    99,    99,    99,    99,   100,   100,   100,   101,
     101,   101,   102,   102,   102,   102,   102,   102,   102,   102,
     102,   102,   102,   102,   102,   102,   102,   102,   102,   102,
     102,   102,   102,   102,   102,   102,   102,   102,   102,   102,
     103,   104,   105,   105,   106,   106,   107,   108,   109,   109,
     109,   109,   109,   109,   109,   109,   110,   110,   111,   112,
     112,   113,   114,   114,   114,   114,   115,   115,   116,   117,
     117,   118,   118,   119,   119,   120,   120,   120,   120,   120,
     120,   120,   120,   120,   120,   120,   120,   120,   120,   120,
     120,   120,   120,   120,   121,   121,   122,   122,   123,   123,
     123,   123,   124,   124,   124,   124,   124,   124,   125,   125,
     126,   126,   126,   126,   126,   126,   126,   126,   126,   127,
     127,   127,   127,   127,   128,   128,   128,   128,   129,   129,
     129,   129,   129,   129,   129,   129,   129,   130,   130,   131,
     132,   132,   133,   133,   134,   134,   135,   135,   136,   136,
     137,   137,   137,   137,   137,   137,   137,   137,   137,   137,
     137,   137,   137,   137,   137,   137,   137,   137,   137,   137,
     137,   137,   137,   137,   137,   137,   137,   137,   137,   137,
     137,   137,   137,   137,   137,   137,   137,   137,   137,   137,
     137,   137,   137,   137,   137,   137,   137,   137,   137,   137,
     137,   137,   137,   137,   137,   137,   137,   138,   138,   139,
     140,   140,   141,   142,   142,   143,   143,   144,   144,   144,
     145,   145,   146,   146,   147,   147,   148,   148,   149,   149,
     150,   150,   150,   150,   150,   150,   150,   150,   150,   150,
     150,   150,   150,   150,   150,   150,   150,   150,   150,   150,
     150,   150,   150,   150,   151,   151,   151,   151,   151,   152,
     153,   153,   154,   154,   155,   155,   156,   157,   157,   157,
     158,   158,   158,   158,   158,   158,   158,   158,   158,   158,
     158,   158,   158,   158,   158,   159,   159,   159,   159,   160,
     160,   161,   161,   161,   162,   162,   162,   163,   163,   163,
     164,   164,   164,   165,   165,   166,   166,   167,   167,   167,
     168,   169,   169,   170,   170,   170,   170,   170,   170,   170,
     170,   170,   170,   170,   170,   170,   170,   170,   170,   170,
     170,   170,   170,   170,   171,   171,   172,   172,   173,   173,
     173,   174,   174,   174,   174,   174,   174,   174,   174,   174,
     174,   174,   174,   174,   174,   174,   174,   174,   174,   174,
     175,   175,   176,   176,   177,   177,   178,   178,   179,   179,
     180,   180,   181,   181,   182,   182,   182,   182,   183,   183,
     184,   184,   184,   184,   184,   185
};

/* YYR2[RULE-NUM] -- Number of symbols on the right-hand side of rule RULE-NUM.  */
static const yytype_int8 yyr2[] =
{
       0,     2,     2,     4,     2,     2,     3,     4,     1,     0,
       1,     2,     1,     1,     1,     1,     1,     1,     3,     4,
       5,     6,     7,     8,     9,    10,    11,    12,    13,    14,
      15,    16,    17,    18,    19,    20,    21,    22,    23,     1,
       2,     3,     2,     2,     4,     4,     3,     3,     5,     7,
       7,     9,     3,     5,     5,     7,     1,     3,     3,     1,
       2,     2,     3,     5,     5,     7,     1,     2,     2,     1,
       3,     1,     2,     1,     3,     1,     1,     1,     1,     1,
       1,     1,     1,     1,     1,     1,     1,     1,     1,     1,
       1,     1,     1,     1,     1,     2,     1,     2,     4,     4,
       3,     1,     2,     3,     3,     3,     3,     1,     6,     1,
       3,     3,     3,     3,     3,     3,     3,     3,     1,     3,
       3,     3,     2,     1,     3,     3,     3,     1,     1,     4,
       5,     4,     3,     4,     4,     6,     3,     3,     1,     3,
       2,     1,     4,     2,     3,     1,     5,     3,     3,     1,
       4,     1,     5,     4,     5,     3,     4,     4,     6,     5,
       5,     5,     5,     3,     6,     8,     3,     4,     2,     1,
       1,     2,     6,     1,     1,     1,     1,     1,     1,     1,
       1,     1,     1,     1,     1,     1,     1,     3,     3,     3,
       3,     3,     3,     3,     3,     3,     3,     3,     3,     3,
       3,     3,     3,     3,     3,     3,     3,     2,     1,     3,
       3,     1,     4,     2,     0,     3,     1,     1,     1,     1,
       1,     2,     2,     1,     2,     1,     4,     6,     2,     1,
       1,     1,     1,     1,     1,     1,     1,     1,     1,     1,
       1,     1,     1,     1,     3,     4,     3,     5,     5,     3,
       4,     3,     4,     1,     1,     3,     4,     3,     4,     1,
       1,     0,     3,     1,     3,     1,     3,     0,     3,     5,
       1,     1,     1,     1,     1,     1,     1,     1,     1,     1,
       1,     1,     1,     1,     1,     3,     2,     2,     1,     1,
       3,     3,     5,     5,     0,     1,     3,     3,     1,     1,
       1,     3,     3,     1,     3,     3,     3,     3,     1,     1,
       3,     1,     3,     2,     3,     3,     3,     7,     9,     7,
       7,     9,     7,     5,     5,     5,     5,     7,     7,     9,
       9,     7,     7,     5,     1,     2,     2,     1,     3,     1,
       1,     1,     3,     2,     3,     7,     3,     3,     3,     3,
       3,     2,     1,     1,     4,     3,     3,     4,     1,     3,
       1,     1,     1,     3,     1,     5,     1,     3,     1,     3,
       3,     3,     5,     3,     5,     3,     3,     1,     3,     1,
       4,     4,     4,     4,     4,     1
};


enum { YYENOMEM = -2 };

#define yyerrok         (yyerrstatus = 0)
#define yyclearin       (yychar = YYEMPTY)

#define YYACCEPT        goto yyacceptlab
#define YYABORT         goto yyabortlab
#define YYERROR         goto yyerrorlab
#define YYNOMEM         goto yyexhaustedlab


#define YYRECOVERING()  (!!yyerrstatus)

#define YYBACKUP(Token, Value)                                    \
  do                                                              \
    if (yychar == YYEMPTY)                                        \
      {                                                           \
        yychar = (Token);                                         \
        yylval = (Value);                                         \
        YYPOPSTACK (yylen);                                       \
        yystate = *yyssp;                                         \
        goto yybackup;                                            \
      }                                                           \
    else                                                          \
      {                                                           \
        yyerror (YY_("syntax error: cannot back up")); \
        YYERROR;                                                  \
      }                                                           \
  while (0)

/* Backward compatibility with an undocumented macro.
   Use YYerror or YYUNDEF. */
#define YYERRCODE YYUNDEF

/* YYLLOC_DEFAULT -- Set CURRENT to span from RHS[1] to RHS[N].
   If N is 0, then set CURRENT to the empty location which ends
   the previous symbol: RHS[0] (always defined).  */

#ifndef YYLLOC_DEFAULT
# define YYLLOC_DEFAULT(Current, Rhs, N)                                \
    do                                                                  \
      if (N)                                                            \
        {                                                               \
          (Current).first_line   = YYRHSLOC (Rhs, 1).first_line;        \
          (Current).first_column = YYRHSLOC (Rhs, 1).first_column;      \
          (Current).last_line    = YYRHSLOC (Rhs, N).last_line;         \
          (Current).last_column  = YYRHSLOC (Rhs, N).last_column;       \
        }                                                               \
      else                                                              \
        {                                                               \
          (Current).first_line   = (Current).last_line   =              \
            YYRHSLOC (Rhs, 0).last_line;                                \
          (Current).first_column = (Current).last_column =              \
            YYRHSLOC (Rhs, 0).last_column;                              \
        }                                                               \
    while (0)
#endif

#define YYRHSLOC(Rhs, K) ((Rhs)[K])


/* Enable debugging if requested.  */
#if YYDEBUG

# ifndef YYFPRINTF
#  include <stdio.h> /* INFRINGES ON USER NAME SPACE */
#  define YYFPRINTF fprintf
# endif

# define YYDPRINTF(Args)                        \
do {                                            \
  if (yydebug)                                  \
    YYFPRINTF Args;                             \
} while (0)


/* YYLOCATION_PRINT -- Print the location on the stream.
   This macro was not mandated originally: define only if we know
   we won't break user code: when these are the locations we know.  */

# ifndef YYLOCATION_PRINT

#  if defined YY_LOCATION_PRINT

   /* Temporary convenience wrapper in case some people defined the
      undocumented and private YY_LOCATION_PRINT macros.  */
#   define YYLOCATION_PRINT(File, Loc)  YY_LOCATION_PRINT(File, *(Loc))

#  elif defined YYLTYPE_IS_TRIVIAL && YYLTYPE_IS_TRIVIAL

/* Print *YYLOCP on YYO.  Private, do not rely on its existence. */

YY_ATTRIBUTE_UNUSED
static int
yy_location_print_ (FILE *yyo, YYLTYPE const * const yylocp)
{
  int res = 0;
  int end_col = 0 != yylocp->last_column ? yylocp->last_column - 1 : 0;
  if (0 <= yylocp->first_line)
    {
      res += YYFPRINTF (yyo, "%d", yylocp->first_line);
      if (0 <= yylocp->first_column)
        res += YYFPRINTF (yyo, ".%d", yylocp->first_column);
    }
  if (0 <= yylocp->last_line)
    {
      if (yylocp->first_line < yylocp->last_line)
        {
          res += YYFPRINTF (yyo, "-%d", yylocp->last_line);
          if (0 <= end_col)
            res += YYFPRINTF (yyo, ".%d", end_col);
        }
      else if (0 <= end_col && yylocp->first_column < end_col)
        res += YYFPRINTF (yyo, "-%d", end_col);
    }
  return res;
}

#   define YYLOCATION_PRINT  yy_location_print_

    /* Temporary convenience wrapper in case some people defined the
       undocumented and private YY_LOCATION_PRINT macros.  */
#   define YY_LOCATION_PRINT(File, Loc)  YYLOCATION_PRINT(File, &(Loc))

#  else

#   define YYLOCATION_PRINT(File, Loc) ((void) 0)
    /* Temporary convenience wrapper in case some people defined the
       undocumented and private YY_LOCATION_PRINT macros.  */
#   define YY_LOCATION_PRINT  YYLOCATION_PRINT

#  endif
# endif /* !defined YYLOCATION_PRINT */


# define YY_SYMBOL_PRINT(Title, Kind, Value, Location)                    \
do {                                                                      \
  if (yydebug)                                                            \
    {                                                                     \
      YYFPRINTF (stderr, "%s ", Title);                                   \
      yy_symbol_print (stderr,                                            \
                  Kind, Value, Location); \
      YYFPRINTF (stderr, "\n");                                           \
    }                                                                     \
} while (0)


/*-----------------------------------.
| Print this symbol's value on YYO.  |
`-----------------------------------*/

static void
yy_symbol_value_print (FILE *yyo,
                       yysymbol_kind_t yykind, YYSTYPE const * const yyvaluep, YYLTYPE const * const yylocationp)
{
  FILE *yyoutput = yyo;
  YY_USE (yyoutput);
  YY_USE (yylocationp);
  if (!yyvaluep)
    return;
  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  YY_USE (yykind);
  YY_IGNORE_MAYBE_UNINITIALIZED_END
}


/*---------------------------.
| Print this symbol on YYO.  |
`---------------------------*/

static void
yy_symbol_print (FILE *yyo,
                 yysymbol_kind_t yykind, YYSTYPE const * const yyvaluep, YYLTYPE const * const yylocationp)
{
  YYFPRINTF (yyo, "%s %s (",
             yykind < YYNTOKENS ? "token" : "nterm", yysymbol_name (yykind));

  YYLOCATION_PRINT (yyo, yylocationp);
  YYFPRINTF (yyo, ": ");
  yy_symbol_value_print (yyo, yykind, yyvaluep, yylocationp);
  YYFPRINTF (yyo, ")");
}

/*------------------------------------------------------------------.
| yy_stack_print -- Print the state stack from its BOTTOM up to its |
| TOP (included).                                                   |
`------------------------------------------------------------------*/

static void
yy_stack_print (yy_state_t *yybottom, yy_state_t *yytop)
{
  YYFPRINTF (stderr, "Stack now");
  for (; yybottom <= yytop; yybottom++)
    {
      int yybot = *yybottom;
      YYFPRINTF (stderr, " %d", yybot);
    }
  YYFPRINTF (stderr, "\n");
}

# define YY_STACK_PRINT(Bottom, Top)                            \
do {                                                            \
  if (yydebug)                                                  \
    yy_stack_print ((Bottom), (Top));                           \
} while (0)


/*------------------------------------------------.
| Report that the YYRULE is going to be reduced.  |
`------------------------------------------------*/

static void
yy_reduce_print (yy_state_t *yyssp, YYSTYPE *yyvsp, YYLTYPE *yylsp,
                 int yyrule)
{
  int yylno = yyrline[yyrule];
  int yynrhs = yyr2[yyrule];
  int yyi;
  YYFPRINTF (stderr, "Reducing stack by rule %d (line %d):\n",
             yyrule - 1, yylno);
  /* The symbols being reduced.  */
  for (yyi = 0; yyi < yynrhs; yyi++)
    {
      YYFPRINTF (stderr, "   $%d = ", yyi + 1);
      yy_symbol_print (stderr,
                       YY_ACCESSING_SYMBOL (+yyssp[yyi + 1 - yynrhs]),
                       &yyvsp[(yyi + 1) - (yynrhs)],
                       &(yylsp[(yyi + 1) - (yynrhs)]));
      YYFPRINTF (stderr, "\n");
    }
}

# define YY_REDUCE_PRINT(Rule)          \
do {                                    \
  if (yydebug)                          \
    yy_reduce_print (yyssp, yyvsp, yylsp, Rule); \
} while (0)

/* Nonzero means print parse trace.  It is left uninitialized so that
   multiple parsers can coexist.  */
int yydebug;
#else /* !YYDEBUG */
# define YYDPRINTF(Args) ((void) 0)
# define YY_SYMBOL_PRINT(Title, Kind, Value, Location)
# define YY_STACK_PRINT(Bottom, Top)
# define YY_REDUCE_PRINT(Rule)
#endif /* !YYDEBUG */


/* YYINITDEPTH -- initial size of the parser's stacks.  */
#ifndef YYINITDEPTH
# define YYINITDEPTH 200
#endif

/* YYMAXDEPTH -- maximum size the stacks can grow to (effective only
   if the built-in stack extension method is used).

   Do not make this value too large; the results are undefined if
   YYSTACK_ALLOC_MAXIMUM < YYSTACK_BYTES (YYMAXDEPTH)
   evaluated with infinite-precision integer arithmetic.  */

#ifndef YYMAXDEPTH
# define YYMAXDEPTH 10000
#endif


/* Context of a parse error.  */
typedef struct
{
  yy_state_t *yyssp;
  yysymbol_kind_t yytoken;
  YYLTYPE *yylloc;
} yypcontext_t;

/* Put in YYARG at most YYARGN of the expected tokens given the
   current YYCTX, and return the number of tokens stored in YYARG.  If
   YYARG is null, return the number of expected tokens (guaranteed to
   be less than YYNTOKENS).  Return YYENOMEM on memory exhaustion.
   Return 0 if there are more than YYARGN expected tokens, yet fill
   YYARG up to YYARGN. */
static int
yypcontext_expected_tokens (const yypcontext_t *yyctx,
                            yysymbol_kind_t yyarg[], int yyargn)
{
  /* Actual size of YYARG. */
  int yycount = 0;
  int yyn = yypact[+*yyctx->yyssp];
  if (!yypact_value_is_default (yyn))
    {
      /* Start YYX at -YYN if negative to avoid negative indexes in
         YYCHECK.  In other words, skip the first -YYN actions for
         this state because they are default actions.  */
      int yyxbegin = yyn < 0 ? -yyn : 0;
      /* Stay within bounds of both yycheck and yytname.  */
      int yychecklim = YYLAST - yyn + 1;
      int yyxend = yychecklim < YYNTOKENS ? yychecklim : YYNTOKENS;
      int yyx;
      for (yyx = yyxbegin; yyx < yyxend; ++yyx)
        if (yycheck[yyx + yyn] == yyx && yyx != YYSYMBOL_YYerror
            && !yytable_value_is_error (yytable[yyx + yyn]))
          {
            if (!yyarg)
              ++yycount;
            else if (yycount == yyargn)
              return 0;
            else
              yyarg[yycount++] = YY_CAST (yysymbol_kind_t, yyx);
          }
    }
  if (yyarg && yycount == 0 && 0 < yyargn)
    yyarg[0] = YYSYMBOL_YYEMPTY;
  return yycount;
}




#ifndef yystrlen
# if defined __GLIBC__ && defined _STRING_H
#  define yystrlen(S) (YY_CAST (YYPTRDIFF_T, strlen (S)))
# else
/* Return the length of YYSTR.  */
static YYPTRDIFF_T
yystrlen (const char *yystr)
{
  YYPTRDIFF_T yylen;
  for (yylen = 0; yystr[yylen]; yylen++)
    continue;
  return yylen;
}
# endif
#endif

#ifndef yystpcpy
# if defined __GLIBC__ && defined _STRING_H && defined _GNU_SOURCE
#  define yystpcpy stpcpy
# else
/* Copy YYSRC to YYDEST, returning the address of the terminating '\0' in
   YYDEST.  */
static char *
yystpcpy (char *yydest, const char *yysrc)
{
  char *yyd = yydest;
  const char *yys = yysrc;

  while ((*yyd++ = *yys++) != '\0')
    continue;

  return yyd - 1;
}
# endif
#endif

#ifndef yytnamerr
/* Copy to YYRES the contents of YYSTR after stripping away unnecessary
   quotes and backslashes, so that it's suitable for yyerror.  The
   heuristic is that double-quoting is unnecessary unless the string
   contains an apostrophe, a comma, or backslash (other than
   backslash-backslash).  YYSTR is taken from yytname.  If YYRES is
   null, do not copy; instead, return the length of what the result
   would have been.  */
static YYPTRDIFF_T
yytnamerr (char *yyres, const char *yystr)
{
  if (*yystr == '"')
    {
      YYPTRDIFF_T yyn = 0;
      char const *yyp = yystr;
      for (;;)
        switch (*++yyp)
          {
          case '\'':
          case ',':
            goto do_not_strip_quotes;

          case '\\':
            if (*++yyp != '\\')
              goto do_not_strip_quotes;
            else
              goto append;

          append:
          default:
            if (yyres)
              yyres[yyn] = *yyp;
            yyn++;
            break;

          case '"':
            if (yyres)
              yyres[yyn] = '\0';
            return yyn;
          }
    do_not_strip_quotes: ;
    }

  if (yyres)
    return yystpcpy (yyres, yystr) - yyres;
  else
    return yystrlen (yystr);
}
#endif


static int
yy_syntax_error_arguments (const yypcontext_t *yyctx,
                           yysymbol_kind_t yyarg[], int yyargn)
{
  /* Actual size of YYARG. */
  int yycount = 0;
  /* There are many possibilities here to consider:
     - If this state is a consistent state with a default action, then
       the only way this function was invoked is if the default action
       is an error action.  In that case, don't check for expected
       tokens because there are none.
     - The only way there can be no lookahead present (in yychar) is if
       this state is a consistent state with a default action.  Thus,
       detecting the absence of a lookahead is sufficient to determine
       that there is no unexpected or expected token to report.  In that
       case, just report a simple "syntax error".
     - Don't assume there isn't a lookahead just because this state is a
       consistent state with a default action.  There might have been a
       previous inconsistent state, consistent state with a non-default
       action, or user semantic action that manipulated yychar.
     - Of course, the expected token list depends on states to have
       correct lookahead information, and it depends on the parser not
       to perform extra reductions after fetching a lookahead from the
       scanner and before detecting a syntax error.  Thus, state merging
       (from LALR or IELR) and default reductions corrupt the expected
       token list.  However, the list is correct for canonical LR with
       one exception: it will still contain any token that will not be
       accepted due to an error action in a later state.
  */
  if (yyctx->yytoken != YYSYMBOL_YYEMPTY)
    {
      int yyn;
      if (yyarg)
        yyarg[yycount] = yyctx->yytoken;
      ++yycount;
      yyn = yypcontext_expected_tokens (yyctx,
                                        yyarg ? yyarg + 1 : yyarg, yyargn - 1);
      if (yyn == YYENOMEM)
        return YYENOMEM;
      else
        yycount += yyn;
    }
  return yycount;
}

/* Copy into *YYMSG, which is of size *YYMSG_ALLOC, an error message
   about the unexpected token YYTOKEN for the state stack whose top is
   YYSSP.

   Return 0 if *YYMSG was successfully written.  Return -1 if *YYMSG is
   not large enough to hold the message.  In that case, also set
   *YYMSG_ALLOC to the required number of bytes.  Return YYENOMEM if the
   required number of bytes is too large to store.  */
static int
yysyntax_error (YYPTRDIFF_T *yymsg_alloc, char **yymsg,
                const yypcontext_t *yyctx)
{
  enum { YYARGS_MAX = 5 };
  /* Internationalized format string. */
  const char *yyformat = YY_NULLPTR;
  /* Arguments of yyformat: reported tokens (one for the "unexpected",
     one per "expected"). */
  yysymbol_kind_t yyarg[YYARGS_MAX];
  /* Cumulated lengths of YYARG.  */
  YYPTRDIFF_T yysize = 0;

  /* Actual size of YYARG. */
  int yycount = yy_syntax_error_arguments (yyctx, yyarg, YYARGS_MAX);
  if (yycount == YYENOMEM)
    return YYENOMEM;

  switch (yycount)
    {
#define YYCASE_(N, S)                       \
      case N:                               \
        yyformat = S;                       \
        break
    default: /* Avoid compiler warnings. */
      YYCASE_(0, YY_("syntax error"));
      YYCASE_(1, YY_("syntax error, unexpected %s"));
      YYCASE_(2, YY_("syntax error, unexpected %s, expecting %s"));
      YYCASE_(3, YY_("syntax error, unexpected %s, expecting %s or %s"));
      YYCASE_(4, YY_("syntax error, unexpected %s, expecting %s or %s or %s"));
      YYCASE_(5, YY_("syntax error, unexpected %s, expecting %s or %s or %s or %s"));
#undef YYCASE_
    }

  /* Compute error message size.  Don't count the "%s"s, but reserve
     room for the terminator.  */
  yysize = yystrlen (yyformat) - 2 * yycount + 1;
  {
    int yyi;
    for (yyi = 0; yyi < yycount; ++yyi)
      {
        YYPTRDIFF_T yysize1
          = yysize + yytnamerr (YY_NULLPTR, yytname[yyarg[yyi]]);
        if (yysize <= yysize1 && yysize1 <= YYSTACK_ALLOC_MAXIMUM)
          yysize = yysize1;
        else
          return YYENOMEM;
      }
  }

  if (*yymsg_alloc < yysize)
    {
      *yymsg_alloc = 2 * yysize;
      if (! (yysize <= *yymsg_alloc
             && *yymsg_alloc <= YYSTACK_ALLOC_MAXIMUM))
        *yymsg_alloc = YYSTACK_ALLOC_MAXIMUM;
      return -1;
    }

  /* Avoid sprintf, as that infringes on the user's name space.
     Don't have undefined behavior even if the translation
     produced a string with the wrong number of "%s"s.  */
  {
    char *yyp = *yymsg;
    int yyi = 0;
    while ((*yyp = *yyformat) != '\0')
      if (*yyp == '%' && yyformat[1] == 's' && yyi < yycount)
        {
          yyp += yytnamerr (yyp, yytname[yyarg[yyi++]]);
          yyformat += 2;
        }
      else
        {
          ++yyp;
          ++yyformat;
        }
  }
  return 0;
}


/*-----------------------------------------------.
| Release the memory associated to this symbol.  |
`-----------------------------------------------*/

static void
yydestruct (const char *yymsg,
            yysymbol_kind_t yykind, YYSTYPE *yyvaluep, YYLTYPE *yylocationp)
{
  YY_USE (yyvaluep);
  YY_USE (yylocationp);
  if (!yymsg)
    yymsg = "Deleting";
  YY_SYMBOL_PRINT (yymsg, yykind, yyvaluep, yylocationp);

  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  switch (yykind)
    {
    case YYSYMBOL_module: /* module  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).module); }
#line 2722 "hexpr.parse.C"
        break;

    case YYSYMBOL_def: /* def  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2728 "hexpr.parse.C"
        break;

    case YYSYMBOL_importdef: /* importdef  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2734 "hexpr.parse.C"
        break;

    case YYSYMBOL_pragmadef: /* pragmadef  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2740 "hexpr.parse.C"
        break;

    case YYSYMBOL_pragmaty: /* pragmaty  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2746 "hexpr.parse.C"
        break;

    case YYSYMBOL_tydef: /* tydef  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2752 "hexpr.parse.C"
        break;

    case YYSYMBOL_vartybind: /* vartybind  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mvtydef); }
#line 2758 "hexpr.parse.C"
        break;

    case YYSYMBOL_vardef: /* vardef  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mvdef); }
#line 2764 "hexpr.parse.C"
        break;

    case YYSYMBOL_classdef: /* classdef  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2770 "hexpr.parse.C"
        break;

    case YYSYMBOL_cmember: /* cmember  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mvtydef); }
#line 2776 "hexpr.parse.C"
        break;

    case YYSYMBOL_instdef: /* instdef  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mdef); }
#line 2782 "hexpr.parse.C"
        break;

    case YYSYMBOL_imember: /* imember  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).mvdef); }
#line 2788 "hexpr.parse.C"
        break;

    case YYSYMBOL_l0expr: /* l0expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2794 "hexpr.parse.C"
        break;

    case YYSYMBOL_lhexpr: /* lhexpr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2800 "hexpr.parse.C"
        break;

    case YYSYMBOL_l1expr: /* l1expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2806 "hexpr.parse.C"
        break;

    case YYSYMBOL_l2expr: /* l2expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2812 "hexpr.parse.C"
        break;

    case YYSYMBOL_l3expr: /* l3expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2818 "hexpr.parse.C"
        break;

    case YYSYMBOL_l4expr: /* l4expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2824 "hexpr.parse.C"
        break;

    case YYSYMBOL_l5expr: /* l5expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2830 "hexpr.parse.C"
        break;

    case YYSYMBOL_cselection: /* cselection  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).cselection); }
#line 2836 "hexpr.parse.C"
        break;

    case YYSYMBOL_l6expr: /* l6expr  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).exp); }
#line 2842 "hexpr.parse.C"
        break;

    case YYSYMBOL_pvalue: /* pvalue  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).pvalue); }
#line 2848 "hexpr.parse.C"
        break;

    case YYSYMBOL_refutablep: /* refutablep  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).pattern); }
#line 2854 "hexpr.parse.C"
        break;

    case YYSYMBOL_irrefutablep: /* irrefutablep  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).pattern); }
#line 2860 "hexpr.parse.C"
        break;

    case YYSYMBOL_pattern: /* pattern  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).pattern); }
#line 2866 "hexpr.parse.C"
        break;

    case YYSYMBOL_qtype: /* qtype  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).qualtype); }
#line 2872 "hexpr.parse.C"
        break;

    case YYSYMBOL_tpred: /* tpred  */
#line 621 "hexpr.y"
            { delete ((*yyvaluep).tconstraint); }
#line 2878 "hexpr.parse.C"
        break;

      default:
        break;
    }
  YY_IGNORE_MAYBE_UNINITIALIZED_END
}


/* Lookahead token kind.  */
int yychar;

/* The semantic value of the lookahead symbol.  */
YYSTYPE yylval;
/* Location data for the lookahead symbol.  */
YYLTYPE yylloc
# if defined YYLTYPE_IS_TRIVIAL && YYLTYPE_IS_TRIVIAL
  = { 1, 1, 1, 1 }
# endif
;
/* Number of syntax errors so far.  */
int yynerrs;




/*----------.
| yyparse.  |
`----------*/

int
yyparse (void)
{
    yy_state_fast_t yystate = 0;
    /* Number of tokens to shift before error messages enabled.  */
    int yyerrstatus = 0;

    /* Refer to the stacks through separate pointers, to allow yyoverflow
       to reallocate them elsewhere.  */

    /* Their size.  */
    YYPTRDIFF_T yystacksize = YYINITDEPTH;

    /* The state stack: array, bottom, top.  */
    yy_state_t yyssa[YYINITDEPTH];
    yy_state_t *yyss = yyssa;
    yy_state_t *yyssp = yyss;

    /* The semantic value stack: array, bottom, top.  */
    YYSTYPE yyvsa[YYINITDEPTH];
    YYSTYPE *yyvs = yyvsa;
    YYSTYPE *yyvsp = yyvs;

    /* The location stack: array, bottom, top.  */
    YYLTYPE yylsa[YYINITDEPTH];
    YYLTYPE *yyls = yylsa;
    YYLTYPE *yylsp = yyls;

  int yyn;
  /* The return value of yyparse.  */
  int yyresult;
  /* Lookahead symbol kind.  */
  yysymbol_kind_t yytoken = YYSYMBOL_YYEMPTY;
  /* The variables used to return semantic value and location from the
     action routines.  */
  YYSTYPE yyval;
  YYLTYPE yyloc;

  /* The locations where the error started and ended.  */
  YYLTYPE yyerror_range[3];

  /* Buffer for error messages, and its allocated size.  */
  char yymsgbuf[128];
  char *yymsg = yymsgbuf;
  YYPTRDIFF_T yymsg_alloc = sizeof yymsgbuf;

#define YYPOPSTACK(N)   (yyvsp -= (N), yyssp -= (N), yylsp -= (N))

  /* The number of symbols on the RHS of the reduced rule.
     Keep to zero when no symbol should be popped.  */
  int yylen = 0;

  YYDPRINTF ((stderr, "Starting parse\n"));

  yychar = YYEMPTY; /* Cause a token to be read.  */

  yylsp[0] = yylloc;
  goto yysetstate;


/*------------------------------------------------------------.
| yynewstate -- push a new state, which is found in yystate.  |
`------------------------------------------------------------*/
yynewstate:
  /* In all cases, when you get here, the value and location stacks
     have just been pushed.  So pushing a state here evens the stacks.  */
  yyssp++;


/*--------------------------------------------------------------------.
| yysetstate -- set current state (the top of the stack) to yystate.  |
`--------------------------------------------------------------------*/
yysetstate:
  YYDPRINTF ((stderr, "Entering state %d\n", yystate));
  YY_ASSERT (0 <= yystate && yystate < YYNSTATES);
  YY_IGNORE_USELESS_CAST_BEGIN
  *yyssp = YY_CAST (yy_state_t, yystate);
  YY_IGNORE_USELESS_CAST_END
  YY_STACK_PRINT (yyss, yyssp);

  if (yyss + yystacksize - 1 <= yyssp)
#if !defined yyoverflow && !defined YYSTACK_RELOCATE
    YYNOMEM;
#else
    {
      /* Get the current used size of the three stacks, in elements.  */
      YYPTRDIFF_T yysize = yyssp - yyss + 1;

# if defined yyoverflow
      {
        /* Give user a chance to reallocate the stack.  Use copies of
           these so that the &'s don't force the real ones into
           memory.  */
        yy_state_t *yyss1 = yyss;
        YYSTYPE *yyvs1 = yyvs;
        YYLTYPE *yyls1 = yyls;

        /* Each stack pointer address is followed by the size of the
           data in use in that stack, in bytes.  This used to be a
           conditional around just the two extra args, but that might
           be undefined if yyoverflow is a macro.  */
        yyoverflow (YY_("memory exhausted"),
                    &yyss1, yysize * YYSIZEOF (*yyssp),
                    &yyvs1, yysize * YYSIZEOF (*yyvsp),
                    &yyls1, yysize * YYSIZEOF (*yylsp),
                    &yystacksize);
        yyss = yyss1;
        yyvs = yyvs1;
        yyls = yyls1;
      }
# else /* defined YYSTACK_RELOCATE */
      /* Extend the stack our own way.  */
      if (YYMAXDEPTH <= yystacksize)
        YYNOMEM;
      yystacksize *= 2;
      if (YYMAXDEPTH < yystacksize)
        yystacksize = YYMAXDEPTH;

      {
        yy_state_t *yyss1 = yyss;
        union yyalloc *yyptr =
          YY_CAST (union yyalloc *,
                   YYSTACK_ALLOC (YY_CAST (YYSIZE_T, YYSTACK_BYTES (yystacksize))));
        if (! yyptr)
          YYNOMEM;
        YYSTACK_RELOCATE (yyss_alloc, yyss);
        YYSTACK_RELOCATE (yyvs_alloc, yyvs);
        YYSTACK_RELOCATE (yyls_alloc, yyls);
#  undef YYSTACK_RELOCATE
        if (yyss1 != yyssa)
          YYSTACK_FREE (yyss1);
      }
# endif

      yyssp = yyss + yysize - 1;
      yyvsp = yyvs + yysize - 1;
      yylsp = yyls + yysize - 1;

      YY_IGNORE_USELESS_CAST_BEGIN
      YYDPRINTF ((stderr, "Stack size increased to %ld\n",
                  YY_CAST (long, yystacksize)));
      YY_IGNORE_USELESS_CAST_END

      if (yyss + yystacksize - 1 <= yyssp)
        YYABORT;
    }
#endif /* !defined yyoverflow && !defined YYSTACK_RELOCATE */


  if (yystate == YYFINAL)
    YYACCEPT;

  goto yybackup;


/*-----------.
| yybackup.  |
`-----------*/
yybackup:
  /* Do appropriate processing given the current state.  Read a
     lookahead token if we need one and don't already have one.  */

  /* First try to decide what to do without reference to lookahead token.  */
  yyn = yypact[yystate];
  if (yypact_value_is_default (yyn))
    goto yydefault;

  /* Not known => get a lookahead token if don't already have one.  */

  /* YYCHAR is either empty, or end-of-input, or a valid lookahead.  */
  if (yychar == YYEMPTY)
    {
      YYDPRINTF ((stderr, "Reading a token\n"));
      yychar = yylex ();
    }

  if (yychar <= YYEOF)
    {
      yychar = YYEOF;
      yytoken = YYSYMBOL_YYEOF;
      YYDPRINTF ((stderr, "Now at end of input.\n"));
    }
  else if (yychar == YYerror)
    {
      /* The scanner already issued an error message, process directly
         to error recovery.  But do not keep the error token as
         lookahead, it is too special and may lead us to an endless
         loop in error recovery. */
      yychar = YYUNDEF;
      yytoken = YYSYMBOL_YYerror;
      yyerror_range[1] = yylloc;
      goto yyerrlab1;
    }
  else
    {
      yytoken = YYTRANSLATE (yychar);
      YY_SYMBOL_PRINT ("Next token is", yytoken, &yylval, &yylloc);
    }

  /* If the proper action on seeing token YYTOKEN is to reduce or to
     detect an error, take that action.  */
  yyn += yytoken;
  if (yyn < 0 || YYLAST < yyn || yycheck[yyn] != yytoken)
    goto yydefault;
  yyn = yytable[yyn];
  if (yyn <= 0)
    {
      if (yytable_value_is_error (yyn))
        goto yyerrlab;
      yyn = -yyn;
      goto yyreduce;
    }

  /* Count tokens shifted since error; after three, turn off error
     status.  */
  if (yyerrstatus)
    yyerrstatus--;

  /* Shift the lookahead token.  */
  YY_SYMBOL_PRINT ("Shifting", yytoken, &yylval, &yylloc);
  yystate = yyn;
  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  *++yyvsp = yylval;
  YY_IGNORE_MAYBE_UNINITIALIZED_END
  *++yylsp = yylloc;

  /* Discard the shifted token.  */
  yychar = YYEMPTY;
  goto yynewstate;


/*-----------------------------------------------------------.
| yydefault -- do the default action for the current state.  |
`-----------------------------------------------------------*/
yydefault:
  yyn = yydefact[yystate];
  if (yyn == 0)
    goto yyerrlab;
  goto yyreduce;


/*-----------------------------.
| yyreduce -- do a reduction.  |
`-----------------------------*/
yyreduce:
  /* yyn is the number of a rule to reduce with.  */
  yylen = yyr2[yyn];

  /* If YYLEN is nonzero, implement the default value of the action:
     '$$ = $1'.

     Otherwise, the following line sets YYVAL to garbage.
     This behavior is undocumented and Bison
     users should not rely upon it.  Assigning to YYVAL
     unconditionally makes the parser a bit smaller, and it avoids a
     GCC warning that YYVAL may be used uninitialized.  */
  yyval = yyvsp[1-yylen];

  /* Default location. */
  YYLLOC_DEFAULT (yyloc, (yylsp - yylen), yylen);
  yyerror_range[1] = yyloc;
  YY_REDUCE_PRINT (yyn);
  try {
  switch (yyn)
    {
  case 2: /* s: "domodule" module  */
#line 641 "hexpr.y"
                            { yyParsedModule = (yyvsp[0].module);                     }
#line 3176 "hexpr.parse.C"
    break;

  case 3: /* s: "dodefn" id "=" l0expr  */
#line 642 "hexpr.y"
                            { yyParsedVar    = *(yyvsp[-2].string); yyParsedExpr = (yyvsp[0].exp); }
#line 3182 "hexpr.parse.C"
    break;

  case 4: /* s: "dodefn" l0expr  */
#line 643 "hexpr.y"
                            { yyParsedVar    = "";  yyParsedExpr = (yyvsp[0].exp); }
#line 3188 "hexpr.parse.C"
    break;

  case 5: /* s: "doexpr" l0expr  */
#line 644 "hexpr.y"
                            { yyParsedExpr   = (yyvsp[0].exp);                     }
#line 3194 "hexpr.parse.C"
    break;

  case 6: /* module: "option" id module  */
#line 647 "hexpr.y"
                                 { (yyval.module) = (yyvsp[0].module); (yyval.module)->setOption(*(yyvsp[-1].string), m((yylsp[-2]))); }
#line 3200 "hexpr.parse.C"
    break;

  case 7: /* module: "module" id "where" defs  */
#line 648 "hexpr.y"
                                 { (yyval.module) = new Module(*(yyvsp[-2].string), *(yyvsp[0].mdefs)); }
#line 3206 "hexpr.parse.C"
    break;

  case 8: /* module: defs  */
#line 649 "hexpr.y"
                                 { (yyval.module) = new Module(freshName(), *(yyvsp[0].mdefs)); }
#line 3212 "hexpr.parse.C"
    break;

  case 9: /* defs: %empty  */
#line 651 "hexpr.y"
                    { (yyval.mdefs) = autorelease(new ModuleDefs()); }
#line 3218 "hexpr.parse.C"
    break;

  case 10: /* defs: def  */
#line 652 "hexpr.y"
                    { (yyval.mdefs) = autorelease(new ModuleDefs()); (yyval.mdefs)->push_back(ModuleDefPtr((yyvsp[0].mdef))); }
#line 3224 "hexpr.parse.C"
    break;

  case 11: /* defs: defs def  */
#line 653 "hexpr.y"
                    { (yyval.mdefs) = (yyvsp[-1].mdefs);                            (yyval.mdefs)->push_back(ModuleDefPtr((yyvsp[0].mdef))); }
#line 3230 "hexpr.parse.C"
    break;

  case 12: /* def: importdef  */
#line 655 "hexpr.y"
               { (yyval.mdef) = (yyvsp[0].mdef); }
#line 3236 "hexpr.parse.C"
    break;

  case 13: /* def: tydef  */
#line 656 "hexpr.y"
               { (yyval.mdef) = (yyvsp[0].mdef); }
#line 3242 "hexpr.parse.C"
    break;

  case 14: /* def: vartybind  */
#line 657 "hexpr.y"
               { (yyval.mdef) = (yyvsp[0].mvtydef); }
#line 3248 "hexpr.parse.C"
    break;

  case 15: /* def: classdef  */
#line 658 "hexpr.y"
               { (yyval.mdef) = (yyvsp[0].mdef); }
#line 3254 "hexpr.parse.C"
    break;

  case 16: /* def: instdef  */
#line 659 "hexpr.y"
               { (yyval.mdef) = (yyvsp[0].mdef); }
#line 3260 "hexpr.parse.C"
    break;

  case 17: /* def: pragmadef  */
#line 660 "hexpr.y"
               { (yyval.mdef) = (yyvsp[0].mdef); }
#line 3266 "hexpr.parse.C"
    break;

  case 18: /* def: id "=" l0expr  */
#line 662 "hexpr.y"
                   { (yyval.mdef) = new MVarDef(list(*(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-2]), (yylsp[0]))); }
#line 3272 "hexpr.parse.C"
    break;

  case 19: /* def: id id "=" l0expr  */
#line 663 "hexpr.y"
                      { (yyval.mdef) = new MVarDef(list(*(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-3]), (yylsp[0]))); }
#line 3278 "hexpr.parse.C"
    break;

  case 20: /* def: id id id "=" l0expr  */
#line 664 "hexpr.y"
                         { (yyval.mdef) = new MVarDef(list(*(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-4]), (yylsp[0]))); }
#line 3284 "hexpr.parse.C"
    break;

  case 21: /* def: id id id id "=" l0expr  */
#line 665 "hexpr.y"
                            { (yyval.mdef) = new MVarDef(list(*(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-5]), (yylsp[0]))); }
#line 3290 "hexpr.parse.C"
    break;

  case 22: /* def: id id id id id "=" l0expr  */
#line 666 "hexpr.y"
                               { (yyval.mdef) = new MVarDef(list(*(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-6]), (yylsp[0]))); }
#line 3296 "hexpr.parse.C"
    break;

  case 23: /* def: id id id id id id "=" l0expr  */
#line 667 "hexpr.y"
                                  { (yyval.mdef) = new MVarDef(list(*(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-7]), (yylsp[0]))); }
#line 3302 "hexpr.parse.C"
    break;

  case 24: /* def: id id id id id id id "=" l0expr  */
#line 668 "hexpr.y"
                                     { (yyval.mdef) = new MVarDef(list(*(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-8]), (yylsp[0]))); }
#line 3308 "hexpr.parse.C"
    break;

  case 25: /* def: id id id id id id id id "=" l0expr  */
#line 669 "hexpr.y"
                                        { (yyval.mdef) = new MVarDef(list(*(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-9]), (yylsp[0]))); }
#line 3314 "hexpr.parse.C"
    break;

  case 26: /* def: id id id id id id id id id "=" l0expr  */
#line 670 "hexpr.y"
                                           { (yyval.mdef) = new MVarDef(list(*(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-10]), (yylsp[0]))); }
#line 3320 "hexpr.parse.C"
    break;

  case 27: /* def: id id id id id id id id id id "=" l0expr  */
#line 671 "hexpr.y"
                                              { (yyval.mdef) = new MVarDef(list(*(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-11]), (yylsp[0]))); }
#line 3326 "hexpr.parse.C"
    break;

  case 28: /* def: id id id id id id id id id id id "=" l0expr  */
#line 672 "hexpr.y"
                                                 { (yyval.mdef) = new MVarDef(list(*(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-12]), (yylsp[0]))); }
#line 3332 "hexpr.parse.C"
    break;

  case 29: /* def: id id id id id id id id id id id id "=" l0expr  */
#line 673 "hexpr.y"
                                                    { (yyval.mdef) = new MVarDef(list(*(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-13]), (yylsp[0]))); }
#line 3338 "hexpr.parse.C"
    break;

  case 30: /* def: id id id id id id id id id id id id id "=" l0expr  */
#line 674 "hexpr.y"
                                                       { (yyval.mdef) = new MVarDef(list(*(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-14]), (yylsp[0]))); }
#line 3344 "hexpr.parse.C"
    break;

  case 31: /* def: id id id id id id id id id id id id id id "=" l0expr  */
#line 675 "hexpr.y"
                                                          { (yyval.mdef) = new MVarDef(list(*(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-15]), (yylsp[0]))); }
#line 3350 "hexpr.parse.C"
    break;

  case 32: /* def: id id id id id id id id id id id id id id id "=" l0expr  */
#line 676 "hexpr.y"
                                                             { (yyval.mdef) = new MVarDef(list(*(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-16]), (yylsp[0]))); }
#line 3356 "hexpr.parse.C"
    break;

  case 33: /* def: id id id id id id id id id id id id id id id id "=" l0expr  */
#line 677 "hexpr.y"
                                                                { (yyval.mdef) = new MVarDef(list(*(yyvsp[-17].string), *(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-17]), (yylsp[0]))); }
#line 3362 "hexpr.parse.C"
    break;

  case 34: /* def: id id id id id id id id id id id id id id id id id "=" l0expr  */
#line 678 "hexpr.y"
                                                                   { (yyval.mdef) = new MVarDef(list(*(yyvsp[-18].string), *(yyvsp[-17].string), *(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-18]), (yylsp[0]))); }
#line 3368 "hexpr.parse.C"
    break;

  case 35: /* def: id id id id id id id id id id id id id id id id id id "=" l0expr  */
#line 679 "hexpr.y"
                                                                      { (yyval.mdef) = new MVarDef(list(*(yyvsp[-19].string), *(yyvsp[-18].string), *(yyvsp[-17].string), *(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-19]), (yylsp[0]))); }
#line 3374 "hexpr.parse.C"
    break;

  case 36: /* def: id id id id id id id id id id id id id id id id id id id "=" l0expr  */
#line 680 "hexpr.y"
                                                                         { (yyval.mdef) = new MVarDef(list(*(yyvsp[-20].string), *(yyvsp[-19].string), *(yyvsp[-18].string), *(yyvsp[-17].string), *(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-20]), (yylsp[0]))); }
#line 3380 "hexpr.parse.C"
    break;

  case 37: /* def: id id id id id id id id id id id id id id id id id id id id "=" l0expr  */
#line 681 "hexpr.y"
                                                                            { (yyval.mdef) = new MVarDef(list(*(yyvsp[-21].string), *(yyvsp[-20].string), *(yyvsp[-19].string), *(yyvsp[-18].string), *(yyvsp[-17].string), *(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-21]), (yylsp[0]))); }
#line 3386 "hexpr.parse.C"
    break;

  case 38: /* def: id id id id id id id id id id id id id id id id id id id id id "=" l0expr  */
#line 682 "hexpr.y"
                                                                               { (yyval.mdef) = new MVarDef(list(*(yyvsp[-22].string), *(yyvsp[-21].string), *(yyvsp[-20].string), *(yyvsp[-19].string), *(yyvsp[-18].string), *(yyvsp[-17].string), *(yyvsp[-16].string), *(yyvsp[-15].string), *(yyvsp[-14].string), *(yyvsp[-13].string), *(yyvsp[-12].string), *(yyvsp[-11].string), *(yyvsp[-10].string), *(yyvsp[-9].string), *(yyvsp[-8].string), *(yyvsp[-7].string), *(yyvsp[-6].string), *(yyvsp[-5].string), *(yyvsp[-4].string), *(yyvsp[-3].string), *(yyvsp[-2].string)), ExprPtr((yyvsp[0].exp)), m((yylsp[-22]), (yylsp[0]))); }
#line 3392 "hexpr.parse.C"
    break;

  case 39: /* def: l5expr  */
#line 685 "hexpr.y"
            { (yyval.mdef) = new MVarDef(list(freshName()), let(freshName(), ExprPtr((yyvsp[0].exp)), mktunit(m((yylsp[0]))), m((yylsp[0]))), m((yylsp[0]))); }
#line 3398 "hexpr.parse.C"
    break;

  case 40: /* importdef: "import" cppid  */
#line 688 "hexpr.y"
                          { (yyval.mdef) = new MImport(yyModulePath, *(yyvsp[0].string), m((yylsp[-1]), (yylsp[0]))); }
#line 3404 "hexpr.parse.C"
    break;

  case 41: /* pragmadef: "{-#" pragmaty "#-}"  */
#line 691 "hexpr.y"
                                { (yyval.mdef) = (yyvsp[-1].mdef); }
#line 3410 "hexpr.parse.C"
    break;

  case 42: /* pragmaty: "UNSAFE" id  */
#line 692 "hexpr.y"
                      { (yyval.mdef) = new MUnsafePragmaDef(*(yyvsp[0].string), m((yylsp[-1]), (yylsp[0]))); }
#line 3416 "hexpr.parse.C"
    break;

  case 43: /* pragmaty: "SAFE" id  */
#line 693 "hexpr.y"
                    { (yyval.mdef) = new MSafePragmaDef(*(yyvsp[0].string), m((yylsp[-1]), (yylsp[0]))); }
#line 3422 "hexpr.parse.C"
    break;

  case 44: /* tydef: "type" nameseq "=" qtype  */
#line 696 "hexpr.y"
                                { (yyval.mdef) = new MTypeDef(MTypeDef::Transparent, hobbes::select(*(yyvsp[-2].strings), 0), hobbes::select(*(yyvsp[-2].strings), 1, (int)(yyvsp[-2].strings)->size()), QualTypePtr((yyvsp[0].qualtype)), m((yylsp[-3]), (yylsp[0]))); }
#line 3428 "hexpr.parse.C"
    break;

  case 45: /* tydef: "data" nameseq "=" qtype  */
#line 697 "hexpr.y"
                                { (yyval.mdef) = new MTypeDef(MTypeDef::Opaque, hobbes::select(*(yyvsp[-2].strings), 0), hobbes::select(*(yyvsp[-2].strings), 1, (int)(yyvsp[-2].strings)->size()), QualTypePtr((yyvsp[0].qualtype)), m((yylsp[-3]), (yylsp[0]))); }
#line 3434 "hexpr.parse.C"
    break;

  case 46: /* vartybind: name "::" qtype  */
#line 700 "hexpr.y"
                           { (yyval.mvtydef) = new MVarTypeDef(*(yyvsp[-2].string), QualTypePtr((yyvsp[0].qualtype)), m((yylsp[-2]), (yylsp[0]))); }
#line 3440 "hexpr.parse.C"
    break;

  case 47: /* vardef: names "=" l0expr  */
#line 702 "hexpr.y"
                         { (yyval.mvdef) = new MVarDef(*(yyvsp[-2].strings), ExprPtr((yyvsp[0].exp)), m((yylsp[-2]), (yylsp[0]))); }
#line 3446 "hexpr.parse.C"
    break;

  case 48: /* classdef: "class" cst "=>" id names  */
#line 705 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(*(yyvsp[-3].tconstraints), *(yyvsp[-1].string), *(yyvsp[0].strings), CFunDepDefs(), MVarTypeDefs(), m((yylsp[-4]), (yylsp[0]))); wantIndent(false); }
#line 3452 "hexpr.parse.C"
    break;

  case 49: /* classdef: "class" cst "=>" id names "|" fundeps  */
#line 706 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(*(yyvsp[-5].tconstraints), *(yyvsp[-3].string), *(yyvsp[-2].strings), *(yyvsp[0].fundeps),           MVarTypeDefs(), m((yylsp[-6]), (yylsp[0]))); wantIndent(false); }
#line 3458 "hexpr.parse.C"
    break;

  case 50: /* classdef: "class" cst "=>" id names "where" cmembers  */
#line 707 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(*(yyvsp[-5].tconstraints), *(yyvsp[-3].string), *(yyvsp[-2].strings), CFunDepDefs(), *(yyvsp[0].mvtydefs), m((yylsp[-6]), (yylsp[0])));            wantIndent(false); }
#line 3464 "hexpr.parse.C"
    break;

  case 51: /* classdef: "class" cst "=>" id names "|" fundeps "where" cmembers  */
#line 708 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(*(yyvsp[-7].tconstraints), *(yyvsp[-5].string), *(yyvsp[-4].strings), *(yyvsp[-2].fundeps),           *(yyvsp[0].mvtydefs), m((yylsp[-8]), (yylsp[0])));            wantIndent(false); }
#line 3470 "hexpr.parse.C"
    break;

  case 52: /* classdef: "class" id names  */
#line 709 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(Constraints(), *(yyvsp[-1].string), *(yyvsp[0].strings), CFunDepDefs(), MVarTypeDefs(), m((yylsp[-2]), (yylsp[0]))); wantIndent(false); }
#line 3476 "hexpr.parse.C"
    break;

  case 53: /* classdef: "class" id names "|" fundeps  */
#line 710 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(Constraints(), *(yyvsp[-3].string), *(yyvsp[-2].strings), *(yyvsp[0].fundeps),           MVarTypeDefs(), m((yylsp[-4]), (yylsp[0]))); wantIndent(false); }
#line 3482 "hexpr.parse.C"
    break;

  case 54: /* classdef: "class" id names "where" cmembers  */
#line 711 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(Constraints(), *(yyvsp[-3].string), *(yyvsp[-2].strings), CFunDepDefs(), *(yyvsp[0].mvtydefs), m((yylsp[-4]), (yylsp[0])));            wantIndent(false); }
#line 3488 "hexpr.parse.C"
    break;

  case 55: /* classdef: "class" id names "|" fundeps "where" cmembers  */
#line 712 "hexpr.y"
                                                                 { (yyval.mdef) = new ClassDef(Constraints(), *(yyvsp[-5].string), *(yyvsp[-4].strings), *(yyvsp[-2].fundeps),           *(yyvsp[0].mvtydefs), m((yylsp[-6]), (yylsp[0])));            wantIndent(false); }
#line 3494 "hexpr.parse.C"
    break;

  case 56: /* fundeps: fundep  */
#line 714 "hexpr.y"
                            { (yyval.fundeps) = autorelease(new CFunDepDefs()); (yyval.fundeps)->push_back(*(yyvsp[0].fundep)); }
#line 3500 "hexpr.parse.C"
    break;

  case 57: /* fundeps: fundeps "," fundep  */
#line 715 "hexpr.y"
                            { (yyval.fundeps) = (yyvsp[-2].fundeps);                             (yyval.fundeps)->push_back(*(yyvsp[0].fundep)); }
#line 3506 "hexpr.parse.C"
    break;

  case 58: /* fundep: idseq "->" idseq  */
#line 717 "hexpr.y"
                         { (yyval.fundep) = autorelease(new CFunDepDef(*(yyvsp[-2].strings), *(yyvsp[0].strings))); }
#line 3512 "hexpr.parse.C"
    break;

  case 59: /* cmembers: cmember  */
#line 719 "hexpr.y"
                           { (yyval.mvtydefs) = autorelease(new MVarTypeDefs()); (yyval.mvtydefs)->push_back(MVarTypeDefPtr((yyvsp[0].mvtydef))); }
#line 3518 "hexpr.parse.C"
    break;

  case 60: /* cmembers: cmembers cmember  */
#line 720 "hexpr.y"
                           { (yyval.mvtydefs) = (yyvsp[-1].mvtydefs);                              (yyval.mvtydefs)->push_back(MVarTypeDefPtr((yyvsp[0].mvtydef))); }
#line 3524 "hexpr.parse.C"
    break;

  case 61: /* cmember: "indent" vartybind  */
#line 722 "hexpr.y"
                            { (yyval.mvtydef) = (yyvsp[0].mvtydef); }
#line 3530 "hexpr.parse.C"
    break;

  case 62: /* instdef: "instance" id types  */
#line 725 "hexpr.y"
                                                       { (yyval.mdef) = new InstanceDef(Constraints(), *(yyvsp[-1].string), *(yyvsp[0].mtypes), MVarDefs(), m((yylsp[-2]), (yylsp[0]))); wantIndent(false); }
#line 3536 "hexpr.parse.C"
    break;

  case 63: /* instdef: "instance" cst "=>" id types  */
#line 726 "hexpr.y"
                                                       { (yyval.mdef) = new InstanceDef(*(yyvsp[-3].tconstraints),           *(yyvsp[-1].string), *(yyvsp[0].mtypes), MVarDefs(), m((yylsp[-4]), (yylsp[0]))); wantIndent(false); }
#line 3542 "hexpr.parse.C"
    break;

  case 64: /* instdef: "instance" id types "where" imembers  */
#line 727 "hexpr.y"
                                                       { (yyval.mdef) = new InstanceDef(Constraints(), *(yyvsp[-3].string), *(yyvsp[-2].mtypes), *(yyvsp[0].mvdefs), m((yylsp[-4]), (yylsp[0])));        wantIndent(false); }
#line 3548 "hexpr.parse.C"
    break;

  case 65: /* instdef: "instance" cst "=>" id types "where" imembers  */
#line 728 "hexpr.y"
                                                       { (yyval.mdef) = new InstanceDef(*(yyvsp[-5].tconstraints),           *(yyvsp[-3].string), *(yyvsp[-2].mtypes), *(yyvsp[0].mvdefs), m((yylsp[-6]), (yylsp[0])));        wantIndent(false); }
#line 3554 "hexpr.parse.C"
    break;

  case 66: /* imembers: imember  */
#line 730 "hexpr.y"
                           { (yyval.mvdefs) = autorelease(new MVarDefs()); (yyval.mvdefs)->push_back(MVarDefPtr((yyvsp[0].mvdef))); }
#line 3560 "hexpr.parse.C"
    break;

  case 67: /* imembers: imembers imember  */
#line 731 "hexpr.y"
                           { (yyval.mvdefs) = (yyvsp[-1].mvdefs);                          (yyval.mvdefs)->push_back(MVarDefPtr((yyvsp[0].mvdef))); }
#line 3566 "hexpr.parse.C"
    break;

  case 68: /* imember: "indent" vardef  */
#line 733 "hexpr.y"
                         { (yyval.mvdef) = (yyvsp[0].mvdef); }
#line 3572 "hexpr.parse.C"
    break;

  case 69: /* names: nameseq  */
#line 736 "hexpr.y"
               { (yyval.strings) = (yyvsp[0].strings); }
#line 3578 "hexpr.parse.C"
    break;

  case 70: /* names: id opname id  */
#line 738 "hexpr.y"
                    { (yyval.strings) = autorelease(new str::seq()); (yyval.strings)->push_back(*(yyvsp[-1].string)); (yyval.strings)->push_back(*(yyvsp[-2].string)); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 3584 "hexpr.parse.C"
    break;

  case 71: /* nameseq: name  */
#line 740 "hexpr.y"
                      { (yyval.strings) = autorelease(new str::seq()); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 3590 "hexpr.parse.C"
    break;

  case 72: /* nameseq: nameseq name  */
#line 741 "hexpr.y"
                      { (yyval.strings) = (yyvsp[-1].strings);                          (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 3596 "hexpr.parse.C"
    break;

  case 73: /* name: id  */
#line 743 "hexpr.y"
         { (yyval.string) = (yyvsp[0].string); }
#line 3602 "hexpr.parse.C"
    break;

  case 74: /* name: "(" opname ")"  */
#line 745 "hexpr.y"
                     { (yyval.string) = (yyvsp[-1].string); }
#line 3608 "hexpr.parse.C"
    break;

  case 75: /* opname: "and"  */
#line 747 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("and")); }
#line 3614 "hexpr.parse.C"
    break;

  case 76: /* opname: "or"  */
#line 748 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("or")); }
#line 3620 "hexpr.parse.C"
    break;

  case 77: /* opname: "o"  */
#line 749 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("compose")); }
#line 3626 "hexpr.parse.C"
    break;

  case 78: /* opname: "."  */
#line 750 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("compose")); }
#line 3632 "hexpr.parse.C"
    break;

  case 79: /* opname: "~"  */
#line 751 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("~")); }
#line 3638 "hexpr.parse.C"
    break;

  case 80: /* opname: "=~"  */
#line 752 "hexpr.y"
               { (yyval.string) = autorelease(new std::string("=~")); }
#line 3644 "hexpr.parse.C"
    break;

  case 81: /* opname: "==="  */
#line 753 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("===")); }
#line 3650 "hexpr.parse.C"
    break;

  case 82: /* opname: "=="  */
#line 754 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("==")); }
#line 3656 "hexpr.parse.C"
    break;

  case 83: /* opname: "<"  */
#line 755 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("<")); }
#line 3662 "hexpr.parse.C"
    break;

  case 84: /* opname: "<="  */
#line 756 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("<=")); }
#line 3668 "hexpr.parse.C"
    break;

  case 85: /* opname: ">"  */
#line 757 "hexpr.y"
              { (yyval.string) = autorelease(new std::string(">")); }
#line 3674 "hexpr.parse.C"
    break;

  case 86: /* opname: ">="  */
#line 758 "hexpr.y"
              { (yyval.string) = autorelease(new std::string(">=")); }
#line 3680 "hexpr.parse.C"
    break;

  case 87: /* opname: "in"  */
#line 759 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("in")); }
#line 3686 "hexpr.parse.C"
    break;

  case 88: /* opname: "++"  */
#line 760 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("append")); }
#line 3692 "hexpr.parse.C"
    break;

  case 89: /* opname: "+"  */
#line 761 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("+")); }
#line 3698 "hexpr.parse.C"
    break;

  case 90: /* opname: "-"  */
#line 762 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("-")); }
#line 3704 "hexpr.parse.C"
    break;

  case 91: /* opname: "*"  */
#line 763 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("*")); }
#line 3710 "hexpr.parse.C"
    break;

  case 92: /* opname: "/"  */
#line 764 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("/")); }
#line 3716 "hexpr.parse.C"
    break;

  case 93: /* opname: "%"  */
#line 765 "hexpr.y"
              { (yyval.string) = autorelease(new std::string("%")); }
#line 3722 "hexpr.parse.C"
    break;

  case 94: /* idseq: id  */
#line 767 "hexpr.y"
                { (yyval.strings) = autorelease(new str::seq()); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 3728 "hexpr.parse.C"
    break;

  case 95: /* idseq: idseq id  */
#line 768 "hexpr.y"
                { (yyval.strings) = (yyvsp[-1].strings);                          (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 3734 "hexpr.parse.C"
    break;

  case 96: /* types: l0mtype  */
#line 770 "hexpr.y"
                     { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 3740 "hexpr.parse.C"
    break;

  case 97: /* types: types l0mtype  */
#line 771 "hexpr.y"
                     { (yyval.mtypes) = (yyvsp[-1].mtypes);                           (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 3746 "hexpr.parse.C"
    break;

  case 98: /* l0expr: "\\" patterns "." l0expr  */
#line 774 "hexpr.y"
                                 { (yyval.exp) = makePatternFn(*(yyvsp[-2].patterns), ExprPtr((yyvsp[0].exp)), m((yylsp[-3]), (yylsp[0]))); }
#line 3752 "hexpr.parse.C"
    break;

  case 99: /* l0expr: "fn" patterns "." l0expr  */
#line 775 "hexpr.y"
                                 { (yyval.exp) = makePatternFn(*(yyvsp[-2].patterns), ExprPtr((yyvsp[0].exp)), m((yylsp[-3]), (yylsp[0]))); }
#line 3758 "hexpr.parse.C"
    break;

  case 100: /* l0expr: lhexpr "<-" lhexpr  */
#line 776 "hexpr.y"
                                 { (yyval.exp) = new Assign(ExprPtr((yyvsp[-2].exp)), ExprPtr((yyvsp[0].exp)), m((yylsp[-2]), (yylsp[0]))); }
#line 3764 "hexpr.parse.C"
    break;

  case 101: /* l0expr: lhexpr  */
#line 777 "hexpr.y"
                                 { (yyval.exp) = (yyvsp[0].exp); }
#line 3770 "hexpr.parse.C"
    break;

  case 102: /* lhexpr: "!" l1expr  */
#line 779 "hexpr.y"
                                 { (yyval.exp) = TAPP1(var("not",m((yylsp[-1]))), (yyvsp[0].exp), m((yylsp[-1]),(yylsp[0]))); }
#line 3776 "hexpr.parse.C"
    break;

  case 103: /* lhexpr: lhexpr "and" lhexpr  */
#line 780 "hexpr.y"
                                 { (yyval.exp) = TAPP2(var("and",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3782 "hexpr.parse.C"
    break;

  case 104: /* lhexpr: lhexpr "or" lhexpr  */
#line 781 "hexpr.y"
                                 { (yyval.exp) = TAPP2(var("or",m((yylsp[-1]))),  (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3788 "hexpr.parse.C"
    break;

  case 105: /* lhexpr: lhexpr "o" lhexpr  */
#line 782 "hexpr.y"
                                 { (yyval.exp) = TAPP2(var("compose",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3794 "hexpr.parse.C"
    break;

  case 106: /* lhexpr: l1expr "in" l1expr  */
#line 783 "hexpr.y"
                                 { (yyval.exp) = TAPP2(var("in",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3800 "hexpr.parse.C"
    break;

  case 107: /* lhexpr: l1expr  */
#line 784 "hexpr.y"
                                 { (yyval.exp) = (yyvsp[0].exp); }
#line 3806 "hexpr.parse.C"
    break;

  case 108: /* l1expr: "if" l0expr "then" l0expr "else" l0expr  */
#line 786 "hexpr.y"
                                                { (yyval.exp) = TAPP3(var("if",m((yylsp[-5]))), (yyvsp[-4].exp), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-5]), (yylsp[0]))); }
#line 3812 "hexpr.parse.C"
    break;

  case 109: /* l1expr: l2expr  */
#line 787 "hexpr.y"
                                                { (yyval.exp) = (yyvsp[0].exp); }
#line 3818 "hexpr.parse.C"
    break;

  case 110: /* l2expr: l2expr "~" l2expr  */
#line 789 "hexpr.y"
                            { (yyval.exp) = TAPP2(var("~",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3824 "hexpr.parse.C"
    break;

  case 111: /* l2expr: l2expr "===" l2expr  */
#line 790 "hexpr.y"
                            { (yyval.exp) = TAPP2(var("===",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3830 "hexpr.parse.C"
    break;

  case 112: /* l2expr: l2expr "==" l2expr  */
#line 791 "hexpr.y"
                            { (yyval.exp) = TAPP2(var("==",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3836 "hexpr.parse.C"
    break;

  case 113: /* l2expr: l2expr "!=" l2expr  */
#line 792 "hexpr.y"
                            { (yyval.exp) = TAPP1(var("not",m((yylsp[-1]))), TAPP2(var("==",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))), m((yylsp[-2]),(yylsp[0]))); }
#line 3842 "hexpr.parse.C"
    break;

  case 114: /* l2expr: l2expr "<" l2expr  */
#line 793 "hexpr.y"
                            { (yyval.exp) = TAPP2(var("<",m((yylsp[-1]))),  (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3848 "hexpr.parse.C"
    break;

  case 115: /* l2expr: l2expr "<=" l2expr  */
#line 794 "hexpr.y"
                            { (yyval.exp) = TAPP2(var("<=",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3854 "hexpr.parse.C"
    break;

  case 116: /* l2expr: l2expr ">" l2expr  */
#line 795 "hexpr.y"
                            { (yyval.exp) = TAPP2(var(">",m((yylsp[-1]))),  (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3860 "hexpr.parse.C"
    break;

  case 117: /* l2expr: l2expr ">=" l2expr  */
#line 796 "hexpr.y"
                            { (yyval.exp) = TAPP2(var(">=",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3866 "hexpr.parse.C"
    break;

  case 118: /* l2expr: l3expr  */
#line 797 "hexpr.y"
                            { (yyval.exp) = (yyvsp[0].exp); }
#line 3872 "hexpr.parse.C"
    break;

  case 119: /* l3expr: l3expr "+" l3expr  */
#line 799 "hexpr.y"
                           { (yyval.exp) = TAPP2(var("+",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3878 "hexpr.parse.C"
    break;

  case 120: /* l3expr: l3expr "-" l3expr  */
#line 800 "hexpr.y"
                           { (yyval.exp) = TAPP2(var("-",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3884 "hexpr.parse.C"
    break;

  case 121: /* l3expr: l3expr "++" l3expr  */
#line 801 "hexpr.y"
                           { (yyval.exp) = TAPP2(var("append",m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]),(yylsp[0]))); }
#line 3890 "hexpr.parse.C"
    break;

  case 122: /* l3expr: "-" l3expr  */
#line 802 "hexpr.y"
                           { (yyval.exp) = TAPP1(var("neg",m((yylsp[-1]))), ExprPtr((yyvsp[0].exp)), m((yylsp[-1]),(yylsp[0]))); }
#line 3896 "hexpr.parse.C"
    break;

  case 123: /* l3expr: l4expr  */
#line 803 "hexpr.y"
                           { (yyval.exp) = (yyvsp[0].exp); }
#line 3902 "hexpr.parse.C"
    break;

  case 124: /* l4expr: l4expr "*" l4expr  */
#line 805 "hexpr.y"
                          { (yyval.exp) = TAPP2(var("*", m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]), (yylsp[0]))); }
#line 3908 "hexpr.parse.C"
    break;

  case 125: /* l4expr: l4expr "/" l4expr  */
#line 806 "hexpr.y"
                          { (yyval.exp) = TAPP2(var("/", m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]), (yylsp[0]))); }
#line 3914 "hexpr.parse.C"
    break;

  case 126: /* l4expr: l4expr "%" l4expr  */
#line 807 "hexpr.y"
                          { (yyval.exp) = TAPP2(var("%", m((yylsp[-1]))), (yyvsp[-2].exp), (yyvsp[0].exp), m((yylsp[-2]), (yylsp[0]))); }
#line 3920 "hexpr.parse.C"
    break;

  case 127: /* l4expr: l5expr  */
#line 808 "hexpr.y"
                          { (yyval.exp) = (yyvsp[0].exp); }
#line 3926 "hexpr.parse.C"
    break;

  case 128: /* l5expr: l6expr  */
#line 810 "hexpr.y"
               { (yyval.exp) = (yyvsp[0].exp); }
#line 3932 "hexpr.parse.C"
    break;

  case 129: /* l5expr: "let" letbindings "in" l0expr  */
#line 813 "hexpr.y"
                                      { (yyval.exp) = compileNestedLetMatch(*(yyvsp[-2].letbindings), ExprPtr((yyvsp[0].exp)), m((yylsp[-3]),(yylsp[0]))); }
#line 3938 "hexpr.parse.C"
    break;

  case 130: /* l5expr: "let" letbindings ";" "in" l0expr  */
#line 814 "hexpr.y"
                                          { (yyval.exp) = compileNestedLetMatch(*(yyvsp[-3].letbindings), ExprPtr((yyvsp[0].exp)), m((yylsp[-4]),(yylsp[0]))); }
#line 3944 "hexpr.parse.C"
    break;

  case 131: /* l5expr: "match" l6exprs "with" patternexps  */
#line 817 "hexpr.y"
                                           { (yyval.exp) = compileMatch(yyParseCC, *(yyvsp[-2].exps), normPatternRules(*(yyvsp[0].patternexps), m((yylsp[-3]),(yylsp[0]))), m((yylsp[-3]),(yylsp[0])))->clone(); }
#line 3950 "hexpr.parse.C"
    break;

  case 132: /* l5expr: l6expr "matches" pattern  */
#line 820 "hexpr.y"
                                 { (yyval.exp) = compileMatchTest(yyParseCC, ExprPtr((yyvsp[-2].exp)), PatternPtr((yyvsp[0].pattern)), m((yylsp[-2]),(yylsp[0])))->clone(); }
#line 3956 "hexpr.parse.C"
    break;

  case 133: /* l5expr: "parse" "{" prules "}"  */
#line 823 "hexpr.y"
                               {
        try {
          (yyval.exp) = makeParser(yyParseCC, *(yyvsp[-1].prules), m((yylsp[-3]),(yylsp[0])))->clone();
        } catch (hobbes::compile_table_failure& ctf) {
          std::ostringstream ss;
          ss << ctf.what() << std::endl;
          ctf.print(ss);
          throw annotated_error(m((yylsp[-3]),(yylsp[0])), ss.str());
        }
      }
#line 3971 "hexpr.parse.C"
    break;

  case 134: /* l5expr: "do" "{" dobindings "}"  */
#line 835 "hexpr.y"
                                                { (yyval.exp) = compileNestedLetMatch(*(yyvsp[-1].letbindings), ExprPtr(new Unit(m((yylsp[-3]),(yylsp[0])))), m((yylsp[-3]),(yylsp[0]))); }
#line 3977 "hexpr.parse.C"
    break;

  case 135: /* l5expr: "do" "{" dobindings "return" l0expr "}"  */
#line 836 "hexpr.y"
                                                { (yyval.exp) = compileNestedLetMatch(*(yyvsp[-3].letbindings), ExprPtr((yyvsp[-1].exp)), m((yylsp[-5]),(yylsp[0]))); }
#line 3983 "hexpr.parse.C"
    break;

  case 136: /* l5expr: l6expr "::" qtype  */
#line 839 "hexpr.y"
                                { (yyval.exp) = new Assump(ExprPtr((yyvsp[-2].exp)), QualTypePtr((yyvsp[0].qualtype)), m((yylsp[-2]),(yylsp[0]))); }
#line 3989 "hexpr.parse.C"
    break;

  case 137: /* letbindings: letbindings ";" letbinding  */
#line 841 "hexpr.y"
                                        { (yyvsp[-2].letbindings)->push_back(*(yyvsp[0].letbinding)); (yyval.letbindings) = (yyvsp[-2].letbindings); }
#line 3995 "hexpr.parse.C"
    break;

  case 138: /* letbindings: letbinding  */
#line 842 "hexpr.y"
                                        { (yyval.letbindings) = autorelease(new LetBindings()); (yyval.letbindings)->push_back(*(yyvsp[0].letbinding)); }
#line 4001 "hexpr.parse.C"
    break;

  case 139: /* letbinding: irrefutablep "=" l1expr  */
#line 844 "hexpr.y"
                                    { (yyval.letbinding) = autorelease(new LetBinding(PatternPtr((yyvsp[-2].pattern)), ExprPtr((yyvsp[0].exp)))); }
#line 4007 "hexpr.parse.C"
    break;

  case 140: /* dobindings: dobindings dobinding  */
#line 846 "hexpr.y"
                                 { (yyval.letbindings) = (yyvsp[-1].letbindings); (yyval.letbindings)->push_back(*(yyvsp[0].letbinding)); }
#line 4013 "hexpr.parse.C"
    break;

  case 141: /* dobindings: dobinding  */
#line 847 "hexpr.y"
                                 { (yyval.letbindings) = autorelease(new LetBindings()); (yyval.letbindings)->push_back(*(yyvsp[0].letbinding)); }
#line 4019 "hexpr.parse.C"
    break;

  case 142: /* dobinding: irrefutablep "=" l0expr ";"  */
#line 849 "hexpr.y"
                                       { (yyval.letbinding) = autorelease(new LetBinding(PatternPtr((yyvsp[-3].pattern)), ExprPtr((yyvsp[-1].exp)))); }
#line 4025 "hexpr.parse.C"
    break;

  case 143: /* dobinding: l0expr ";"  */
#line 850 "hexpr.y"
                                       { (yyval.letbinding) = autorelease(new LetBinding(PatternPtr(new MatchAny("_",m((yylsp[-1])))), ExprPtr((yyvsp[-1].exp)))); }
#line 4031 "hexpr.parse.C"
    break;

  case 144: /* cselconds: cselconds "," lhexpr  */
#line 852 "hexpr.y"
                                { (yyval.exps) = (yyvsp[-2].exps); (yyval.exps)->push_back(ExprPtr((yyvsp[0].exp))); }
#line 4037 "hexpr.parse.C"
    break;

  case 145: /* cselconds: lhexpr  */
#line 853 "hexpr.y"
                                { (yyval.exps) = autorelease(new Exprs()); (yyval.exps)->push_back(ExprPtr((yyvsp[0].exp))); }
#line 4043 "hexpr.parse.C"
    break;

  case 146: /* cselection: pattern "<-" l0expr "," cselconds  */
#line 855 "hexpr.y"
                                              { (yyval.cselection) = new CSelection(); (yyval.cselection)->pat = PatternPtr((yyvsp[-4].pattern)); (yyval.cselection)->seq = ExprPtr((yyvsp[-2].exp)); (yyval.cselection)->conds = *(yyvsp[0].exps); }
#line 4049 "hexpr.parse.C"
    break;

  case 147: /* cselection: pattern "<-" l0expr  */
#line 856 "hexpr.y"
                                              { (yyval.cselection) = new CSelection(); (yyval.cselection)->pat = PatternPtr((yyvsp[-2].pattern)); (yyval.cselection)->seq = ExprPtr((yyvsp[0].exp)); }
#line 4055 "hexpr.parse.C"
    break;

  case 148: /* cselections: cselections "|" cselection  */
#line 858 "hexpr.y"
                                        { (yyval.cselections) = (yyvsp[-2].cselections); (yyval.cselections)->push_back(CSelectionPtr((yyvsp[0].cselection))); }
#line 4061 "hexpr.parse.C"
    break;

  case 149: /* cselections: cselection  */
#line 859 "hexpr.y"
                                        { (yyval.cselections) = autorelease(new CSelections()); (yyval.cselections)->push_back(CSelectionPtr((yyvsp[0].cselection))); }
#line 4067 "hexpr.parse.C"
    break;

  case 150: /* l6expr: l6expr "(" cargs ")"  */
#line 862 "hexpr.y"
                                { (yyval.exp) = new App(ExprPtr((yyvsp[-3].exp)), *(yyvsp[-1].exps), m((yylsp[-3]), (yylsp[0]))); }
#line 4073 "hexpr.parse.C"
    break;

  case 151: /* l6expr: id  */
#line 863 "hexpr.y"
                                { (yyval.exp) = varCtorFn(*(yyvsp[0].string), m((yylsp[0]))); }
#line 4079 "hexpr.parse.C"
    break;

  case 152: /* l6expr: "[" l0expr ".." l0expr "]"  */
#line 866 "hexpr.y"
                                                          { (yyval.exp) = new App(var("range", m((yylsp[-2]))), list(ExprPtr((yyvsp[-3].exp)), ExprPtr((yyvsp[-1].exp))), m((yylsp[-4]), (yylsp[0]))); }
#line 4085 "hexpr.parse.C"
    break;

  case 153: /* l6expr: "[" l0expr ".." "]"  */
#line 867 "hexpr.y"
                                                          { (yyval.exp) = new App(var("iterateS", m((yylsp[-1]))), list(ExprPtr((yyvsp[-2].exp)), fn(str::strings(".x"), fncall(var("+", m((yylsp[-1]))), list(var(".x", m((yylsp[-1]))), ExprPtr(new Int(1, m((yylsp[-1]))))), m((yylsp[-1]))), m((yylsp[-1])))), m((yylsp[-3]), (yylsp[0]))); }
#line 4091 "hexpr.parse.C"
    break;

  case 154: /* l6expr: "[" l0expr "|" cselections "]"  */
#line 868 "hexpr.y"
                                                          { (yyval.exp) = desugarComprehension(yyParseCC, ExprPtr((yyvsp[-3].exp)), *(yyvsp[-1].cselections), m((yylsp[-4]), (yylsp[0]))); }
#line 4097 "hexpr.parse.C"
    break;

  case 155: /* l6expr: "[" cargs "]"  */
#line 869 "hexpr.y"
                                                          { (yyval.exp) = new MkArray(*(yyvsp[-1].exps), m((yylsp[-2]), (yylsp[0]))); }
#line 4103 "hexpr.parse.C"
    break;

  case 156: /* l6expr: l6expr "[" "timeV" "]"  */
#line 870 "hexpr.y"
                                                          { (yyval.exp) = maybeArraySliceWithTime(ExprPtr((yyvsp[-3].exp)), *(yyvsp[-1].string), m((yylsp[-3]), (yylsp[0]))); }
#line 4109 "hexpr.parse.C"
    break;

  case 157: /* l6expr: l6expr "[" l0expr "]"  */
#line 871 "hexpr.y"
                                                          { (yyval.exp) = mkAIndex(ExprPtr((yyvsp[-3].exp)), ExprPtr((yyvsp[-1].exp)), m((yylsp[-3]), (yylsp[0]))); }
#line 4115 "hexpr.parse.C"
    break;

  case 158: /* l6expr: l6expr "[" l0expr ":" l0expr "]"  */
#line 872 "hexpr.y"
                                                          { (yyval.exp) = new App(var("slice", m((yylsp[-2]))), list(ExprPtr((yyvsp[-5].exp)), ExprPtr((yyvsp[-3].exp)), ExprPtr((yyvsp[-1].exp))), m((yylsp[-5]), (yylsp[0]))); }
#line 4121 "hexpr.parse.C"
    break;

  case 159: /* l6expr: l6expr "[" l0expr ":" "]"  */
#line 873 "hexpr.y"
                                                          { std::string vn = freshName(); (yyval.exp) = new Let(vn, ExprPtr((yyvsp[-4].exp)), fncall(var("slice",m((yylsp[-1]))), list(var(vn,m((yylsp[-4]))), ExprPtr((yyvsp[-2].exp)), fncall(var("size",m((yylsp[-1]))), list(var(vn,m((yylsp[-4])))),m((yylsp[-4])))),m((yylsp[-4]),(yylsp[0]))), m((yylsp[-4]), (yylsp[0]))); }
#line 4127 "hexpr.parse.C"
    break;

  case 160: /* l6expr: l6expr "[" ":" l0expr "]"  */
#line 874 "hexpr.y"
                                                          { std::string vn = freshName(); (yyval.exp) = new Let(vn, ExprPtr((yyvsp[-4].exp)), fncall(var("slice",m((yylsp[-2]))), list(var(vn,m((yylsp[-4]))), fncall(var("size",m((yylsp[-2]))), list(var(vn,m((yylsp[-2])))),m((yylsp[-4]))), ExprPtr((yyvsp[-1].exp))), m((yylsp[-4]),(yylsp[0]))), m((yylsp[-4]), (yylsp[0]))); }
#line 4133 "hexpr.parse.C"
    break;

  case 161: /* l6expr: "|" id "=" l0expr "|"  */
#line 877 "hexpr.y"
                                                              { (yyval.exp) = new MkVariant(*(yyvsp[-3].string), ExprPtr((yyvsp[-1].exp)), m((yylsp[-4]), (yylsp[0]))); }
#line 4139 "hexpr.parse.C"
    break;

  case 162: /* l6expr: "|" "intV" "=" l0expr "|"  */
#line 878 "hexpr.y"
                                                              { (yyval.exp) = new MkVariant(".f" + str::from((yyvsp[-3].intv)), ExprPtr((yyvsp[-1].exp)), m((yylsp[-4]), (yylsp[0]))); }
#line 4145 "hexpr.parse.C"
    break;

  case 163: /* l6expr: "|" id "|"  */
#line 879 "hexpr.y"
                                                              { (yyval.exp) = new MkVariant(*(yyvsp[-1].string), ExprPtr(new Unit(m((yylsp[-1])))), m((yylsp[-2]), (yylsp[0]))); }
#line 4151 "hexpr.parse.C"
    break;

  case 164: /* l6expr: "case" l0expr "of" "|" varfields "|"  */
#line 880 "hexpr.y"
                                                              { (yyval.exp) = new Case(ExprPtr((yyvsp[-4].exp)), *(yyvsp[-1].vfields), m((yylsp[-5]), (yylsp[0]))); }
#line 4157 "hexpr.parse.C"
    break;

  case 165: /* l6expr: "case" l0expr "of" "|" varfields "|" "default" l0expr  */
#line 881 "hexpr.y"
                                                              { (yyval.exp) = new Case(ExprPtr((yyvsp[-6].exp)), *(yyvsp[-3].vfields), ExprPtr((yyvsp[0].exp)), m((yylsp[-7]), (yylsp[0]))); }
#line 4163 "hexpr.parse.C"
    break;

  case 166: /* l6expr: "{" recfields "}"  */
#line 884 "hexpr.y"
                              { if ((yyvsp[-1].rfields)->size() > 0) { (yyval.exp) = new MkRecord(*(yyvsp[-1].rfields), m((yylsp[-2]), (yylsp[0]))); } else { (yyval.exp) = new Unit(m((yylsp[-2]), (yylsp[0]))); } }
#line 4169 "hexpr.parse.C"
    break;

  case 167: /* l6expr: "{" recfields "," "}"  */
#line 885 "hexpr.y"
                              { if ((yyvsp[-2].rfields)->size() > 0) { (yyval.exp) = new MkRecord(*(yyvsp[-2].rfields), m((yylsp[-3]), (yylsp[0]))); } else { (yyval.exp) = new Unit(m((yylsp[-3]), (yylsp[0]))); } }
#line 4175 "hexpr.parse.C"
    break;

  case 168: /* l6expr: l6expr recfieldpath  */
#line 886 "hexpr.y"
                              { (yyval.exp) = makeProjSeq((yyvsp[-1].exp), *(yyvsp[0].strings), m((yylsp[-1]), (yylsp[0]))); }
#line 4181 "hexpr.parse.C"
    break;

  case 169: /* l6expr: recfieldpath  */
#line 889 "hexpr.y"
                     { (yyval.exp) = new Fn(str::strings("x"), proj(var("x", m((yylsp[0]))), *(yyvsp[0].strings), m((yylsp[0]))), m((yylsp[0]))); }
#line 4187 "hexpr.parse.C"
    break;

  case 170: /* l6expr: "regexV"  */
#line 892 "hexpr.y"
                 { (yyval.exp) = compileRegexFn(yyParseCC, std::string((yyvsp[0].string)->begin() + 1, (yyvsp[0].string)->end() - 1), m((yylsp[0])))->clone(); }
#line 4193 "hexpr.parse.C"
    break;

  case 171: /* l6expr: "pack" l6expr  */
#line 895 "hexpr.y"
                                           { (yyval.exp) = new Pack(ExprPtr((yyvsp[0].exp)), m((yylsp[-1]), (yylsp[0]))); }
#line 4199 "hexpr.parse.C"
    break;

  case 172: /* l6expr: "unpack" id "=" l6expr "in" l6expr  */
#line 896 "hexpr.y"
                                           { std::string vn = *(yyvsp[-4].string); ExprPtr p((yyvsp[-2].exp)); ExprPtr e = hideBoundName(&vn, ExprPtr((yyvsp[0].exp))); (yyval.exp) = new Unpack(vn, p, e, m((yylsp[-5]), (yylsp[0]))); }
#line 4205 "hexpr.parse.C"
    break;

  case 173: /* l6expr: "boolV"  */
#line 899 "hexpr.y"
                    { (yyval.exp) = new Bool((yyvsp[0].boolv), m((yylsp[0]))); }
#line 4211 "hexpr.parse.C"
    break;

  case 174: /* l6expr: "charV"  */
#line 900 "hexpr.y"
                    { (yyval.exp) = new Char(str::readCharDef(*(yyvsp[0].string)), m((yylsp[0]))); }
#line 4217 "hexpr.parse.C"
    break;

  case 175: /* l6expr: "byteV"  */
#line 901 "hexpr.y"
                    { (yyval.exp) = new Byte(str::dehex(*(yyvsp[0].string)), m((yylsp[0]))); }
#line 4223 "hexpr.parse.C"
    break;

  case 176: /* l6expr: "bytesV"  */
#line 902 "hexpr.y"
                    { (yyval.exp) = mkarray(str::dehexs(*(yyvsp[0].string)), m((yylsp[0]))); }
#line 4229 "hexpr.parse.C"
    break;

  case 177: /* l6expr: "shortV"  */
#line 903 "hexpr.y"
                    { (yyval.exp) = new Short((yyvsp[0].shortv), m((yylsp[0]))); }
#line 4235 "hexpr.parse.C"
    break;

  case 178: /* l6expr: "intV"  */
#line 904 "hexpr.y"
                    { (yyval.exp) = new Int((yyvsp[0].intv), m((yylsp[0]))); }
#line 4241 "hexpr.parse.C"
    break;

  case 179: /* l6expr: "longV"  */
#line 905 "hexpr.y"
                    { (yyval.exp) = new Long((yyvsp[0].longv), m((yylsp[0]))); }
#line 4247 "hexpr.parse.C"
    break;

  case 180: /* l6expr: "int128V"  */
#line 906 "hexpr.y"
                    { (yyval.exp) = new Int128((yyvsp[0].int128v), m((yylsp[0]))); }
#line 4253 "hexpr.parse.C"
    break;

  case 181: /* l6expr: "floatV"  */
#line 907 "hexpr.y"
                    { (yyval.exp) = new Float((yyvsp[0].floatv), m((yylsp[0]))); }
#line 4259 "hexpr.parse.C"
    break;

  case 182: /* l6expr: "doubleV"  */
#line 908 "hexpr.y"
                    { (yyval.exp) = new Double((yyvsp[0].doublev), m((yylsp[0]))); }
#line 4265 "hexpr.parse.C"
    break;

  case 183: /* l6expr: "stringV"  */
#line 909 "hexpr.y"
                    { (yyval.exp) = mkarray(str::unescape(str::trimq(*(yyvsp[0].string))), m((yylsp[0]))); }
#line 4271 "hexpr.parse.C"
    break;

  case 184: /* l6expr: tsseq  */
#line 910 "hexpr.y"
                    { (yyval.exp) = mkTimespanExpr(*(yyvsp[0].strings), m((yylsp[0])))->clone(); }
#line 4277 "hexpr.parse.C"
    break;

  case 185: /* l6expr: "timeV"  */
#line 911 "hexpr.y"
                    { (yyval.exp) = mkTimeExpr(*(yyvsp[0].string), m((yylsp[0])))->clone(); }
#line 4283 "hexpr.parse.C"
    break;

  case 186: /* l6expr: "dateTimeV"  */
#line 912 "hexpr.y"
                    { (yyval.exp) = mkDateTimeExpr(*(yyvsp[0].string), m((yylsp[0])))->clone(); }
#line 4289 "hexpr.parse.C"
    break;

  case 187: /* l6expr: "(" cargs ")"  */
#line 915 "hexpr.y"
                      { (yyval.exp) = pickNestedExp((yyvsp[-1].exps), m((yylsp[-2]),(yylsp[0]))); }
#line 4295 "hexpr.parse.C"
    break;

  case 188: /* l6expr: "(" "++" ")"  */
#line 918 "hexpr.y"
                      { (yyval.exp) = new Var("append", m((yylsp[-1]))); }
#line 4301 "hexpr.parse.C"
    break;

  case 189: /* l6expr: "(" "+" ")"  */
#line 919 "hexpr.y"
                      { (yyval.exp) = new Var("+",      m((yylsp[-1]))); }
#line 4307 "hexpr.parse.C"
    break;

  case 190: /* l6expr: "(" "-" ")"  */
#line 920 "hexpr.y"
                      { (yyval.exp) = new Var("-",      m((yylsp[-1]))); }
#line 4313 "hexpr.parse.C"
    break;

  case 191: /* l6expr: "(" "*" ")"  */
#line 921 "hexpr.y"
                      { (yyval.exp) = new Var("*",      m((yylsp[-1]))); }
#line 4319 "hexpr.parse.C"
    break;

  case 192: /* l6expr: "(" "/" ")"  */
#line 922 "hexpr.y"
                      { (yyval.exp) = new Var("/",      m((yylsp[-1]))); }
#line 4325 "hexpr.parse.C"
    break;

  case 193: /* l6expr: "(" "%" ")"  */
#line 923 "hexpr.y"
                      { (yyval.exp) = new Var("%",      m((yylsp[-1]))); }
#line 4331 "hexpr.parse.C"
    break;

  case 194: /* l6expr: "(" "~" ")"  */
#line 924 "hexpr.y"
                      { (yyval.exp) = new Var("~",      m((yylsp[-1]))); }
#line 4337 "hexpr.parse.C"
    break;

  case 195: /* l6expr: "(" "===" ")"  */
#line 925 "hexpr.y"
                      { (yyval.exp) = new Var("===",    m((yylsp[-1]))); }
#line 4343 "hexpr.parse.C"
    break;

  case 196: /* l6expr: "(" "==" ")"  */
#line 926 "hexpr.y"
                      { (yyval.exp) = new Var("==",     m((yylsp[-1]))); }
#line 4349 "hexpr.parse.C"
    break;

  case 197: /* l6expr: "(" "!=" ")"  */
#line 927 "hexpr.y"
                      { (yyval.exp) = new Var("!=",     m((yylsp[-1]))); }
#line 4355 "hexpr.parse.C"
    break;

  case 198: /* l6expr: "(" "<" ")"  */
#line 928 "hexpr.y"
                      { (yyval.exp) = new Var("<",      m((yylsp[-1]))); }
#line 4361 "hexpr.parse.C"
    break;

  case 199: /* l6expr: "(" ">" ")"  */
#line 929 "hexpr.y"
                      { (yyval.exp) = new Var(">",      m((yylsp[-1]))); }
#line 4367 "hexpr.parse.C"
    break;

  case 200: /* l6expr: "(" ">=" ")"  */
#line 930 "hexpr.y"
                      { (yyval.exp) = new Var(">=",     m((yylsp[-1]))); }
#line 4373 "hexpr.parse.C"
    break;

  case 201: /* l6expr: "(" "<=" ")"  */
#line 931 "hexpr.y"
                      { (yyval.exp) = new Var("<=",     m((yylsp[-1]))); }
#line 4379 "hexpr.parse.C"
    break;

  case 202: /* l6expr: "(" "and" ")"  */
#line 932 "hexpr.y"
                      { (yyval.exp) = new Var("and",    m((yylsp[-1]))); }
#line 4385 "hexpr.parse.C"
    break;

  case 203: /* l6expr: "(" "or" ")"  */
#line 933 "hexpr.y"
                      { (yyval.exp) = new Var("or",     m((yylsp[-1]))); }
#line 4391 "hexpr.parse.C"
    break;

  case 204: /* l6expr: "(" "in" ")"  */
#line 934 "hexpr.y"
                      { (yyval.exp) = new Var("in",     m((yylsp[-1]))); }
#line 4397 "hexpr.parse.C"
    break;

  case 205: /* l6expr: "(" "!" ")"  */
#line 935 "hexpr.y"
                      { (yyval.exp) = new Var("not",    m((yylsp[-1]))); }
#line 4403 "hexpr.parse.C"
    break;

  case 206: /* l6expr: "`" l0expr "`"  */
#line 938 "hexpr.y"
                       { (yyval.exp) = new Assump(fncall(var("unsafeCast", m((yylsp[-1]))), list(mktunit(m((yylsp[-1])))), m((yylsp[-1]))), qualtype(quotedExprType((yyvsp[-1].exp))), m((yylsp[-1]))); }
#line 4409 "hexpr.parse.C"
    break;

  case 207: /* prules: prules prule  */
#line 940 "hexpr.y"
                     { (yyval.prules) = (yyvsp[-1].prules); (yyval.prules)->push_back(*(yyvsp[0].prule)); }
#line 4415 "hexpr.parse.C"
    break;

  case 208: /* prules: prule  */
#line 941 "hexpr.y"
                     { (yyval.prules) = autorelease(new Grammar()); (yyval.prules)->push_back(*(yyvsp[0].prule)); }
#line 4421 "hexpr.parse.C"
    break;

  case 209: /* prule: id ":=" prdefs  */
#line 943 "hexpr.y"
                      { (yyval.prule) = autorelease(new Grammar::value_type(*(yyvsp[-2].string), *(yyvsp[0].prdefs))); }
#line 4427 "hexpr.parse.C"
    break;

  case 210: /* prdefs: prdefs "|" prdef  */
#line 945 "hexpr.y"
                         { (yyval.prdefs) = (yyvsp[-2].prdefs); (yyval.prdefs)->push_back(*(yyvsp[0].prdef)); }
#line 4433 "hexpr.parse.C"
    break;

  case 211: /* prdefs: prdef  */
#line 946 "hexpr.y"
                         { (yyval.prdefs) = autorelease(new GrammarRules()); (yyval.prdefs)->push_back(*(yyvsp[0].prdef)); }
#line 4439 "hexpr.parse.C"
    break;

  case 212: /* prdef: pbelems "{" l0expr "}"  */
#line 948 "hexpr.y"
                              { (yyval.prdef) = autorelease(new GrammarRule(*(yyvsp[-3].pbelems), ExprPtr((yyvsp[-1].exp)))); }
#line 4445 "hexpr.parse.C"
    break;

  case 213: /* pbelems: pbelems pbelem  */
#line 950 "hexpr.y"
                        { (yyval.pbelems) = (yyvsp[-1].pbelems); (yyval.pbelems)->push_back(*(yyvsp[0].pbelem)); }
#line 4451 "hexpr.parse.C"
    break;

  case 214: /* pbelems: %empty  */
#line 951 "hexpr.y"
                        { (yyval.pbelems) = autorelease(new BoundGrammarValues()); }
#line 4457 "hexpr.parse.C"
    break;

  case 215: /* pbelem: id ":" pvalue  */
#line 953 "hexpr.y"
                      { (yyval.pbelem) = autorelease(new BoundGrammarValue(*(yyvsp[-2].string), GrammarValuePtr((yyvsp[0].pvalue)))); }
#line 4463 "hexpr.parse.C"
    break;

  case 216: /* pbelem: pvalue  */
#line 954 "hexpr.y"
                      { (yyval.pbelem) = autorelease(new BoundGrammarValue("_", GrammarValuePtr((yyvsp[0].pvalue)))); }
#line 4469 "hexpr.parse.C"
    break;

  case 217: /* pvalue: id  */
#line 956 "hexpr.y"
                      { (yyval.pvalue) = new GSymRef(*(yyvsp[0].string), m((yylsp[0]))); }
#line 4475 "hexpr.parse.C"
    break;

  case 218: /* pvalue: "stringV"  */
#line 957 "hexpr.y"
                      { (yyval.pvalue) = new GStr(str::unescape(str::trimq(*(yyvsp[0].string))), m((yylsp[0]))); }
#line 4481 "hexpr.parse.C"
    break;

  case 219: /* pvalue: "charV"  */
#line 958 "hexpr.y"
                      { (yyval.pvalue) = new GStr(std::string(1, str::readCharDef(*(yyvsp[0].string))), m((yylsp[0]))); }
#line 4487 "hexpr.parse.C"
    break;

  case 220: /* tsseq: "timespanV"  */
#line 960 "hexpr.y"
                         { (yyval.strings) = autorelease(new str::seq()); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 4493 "hexpr.parse.C"
    break;

  case 221: /* tsseq: tsseq "timespanV"  */
#line 961 "hexpr.y"
                         { (yyval.strings) = (yyvsp[-1].strings); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 4499 "hexpr.parse.C"
    break;

  case 222: /* l6exprs: l6exprs l6expr  */
#line 963 "hexpr.y"
                        { (yyval.exps) = (yyvsp[-1].exps); (yyval.exps)->push_back(ExprPtr((yyvsp[0].exp))); }
#line 4505 "hexpr.parse.C"
    break;

  case 223: /* l6exprs: l6expr  */
#line 964 "hexpr.y"
                        { (yyval.exps) = autorelease(new Exprs()); (yyval.exps)->push_back(ExprPtr((yyvsp[0].exp))); }
#line 4511 "hexpr.parse.C"
    break;

  case 224: /* patternexps: patternexps patternexp  */
#line 966 "hexpr.y"
                                    { (yyval.patternexps) = (yyvsp[-1].patternexps); (yyval.patternexps)->push_back(*(yyvsp[0].patternexp)); }
#line 4517 "hexpr.parse.C"
    break;

  case 225: /* patternexps: patternexp  */
#line 967 "hexpr.y"
                                    { (yyval.patternexps) = autorelease(new PatternRows()); (yyval.patternexps)->push_back(*(yyvsp[0].patternexp)); }
#line 4523 "hexpr.parse.C"
    break;

  case 226: /* patternexp: "|" patterns "->" l0expr  */
#line 969 "hexpr.y"
                                                    { (yyval.patternexp) = autorelease(new PatternRow(*(yyvsp[-2].patterns), ExprPtr((yyvsp[0].exp)))); }
#line 4529 "hexpr.parse.C"
    break;

  case 227: /* patternexp: "|" patterns "where" l0expr "->" l0expr  */
#line 970 "hexpr.y"
                                                    { (yyval.patternexp) = autorelease(new PatternRow(*(yyvsp[-4].patterns), ExprPtr((yyvsp[-2].exp)), ExprPtr((yyvsp[0].exp)))); }
#line 4535 "hexpr.parse.C"
    break;

  case 228: /* patterns: patterns pattern  */
#line 973 "hexpr.y"
                           { (yyval.patterns) = (yyvsp[-1].patterns); (yyval.patterns)->push_back(PatternPtr((yyvsp[0].pattern))); }
#line 4541 "hexpr.parse.C"
    break;

  case 229: /* patterns: pattern  */
#line 974 "hexpr.y"
                           { (yyval.patterns) = autorelease(new Patterns()); (yyval.patterns)->push_back(PatternPtr((yyvsp[0].pattern))); }
#line 4547 "hexpr.parse.C"
    break;

  case 230: /* refutablep: "boolV"  */
#line 976 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Bool((yyvsp[0].boolv), m((yylsp[0])))), m((yylsp[0]))); }
#line 4553 "hexpr.parse.C"
    break;

  case 231: /* refutablep: "charV"  */
#line 977 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Char(str::readCharDef(*(yyvsp[0].string)), m((yylsp[0])))), m((yylsp[0]))); }
#line 4559 "hexpr.parse.C"
    break;

  case 232: /* refutablep: "byteV"  */
#line 978 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Byte(str::dehex(*(yyvsp[0].string)), m((yylsp[0])))), m((yylsp[0]))); }
#line 4565 "hexpr.parse.C"
    break;

  case 233: /* refutablep: "shortV"  */
#line 979 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Short((yyvsp[0].shortv), m((yylsp[0])))), m((yylsp[0]))); }
#line 4571 "hexpr.parse.C"
    break;

  case 234: /* refutablep: "intV"  */
#line 980 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Int((yyvsp[0].intv), m((yylsp[0])))), m((yylsp[0]))); }
#line 4577 "hexpr.parse.C"
    break;

  case 235: /* refutablep: "longV"  */
#line 981 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Long((yyvsp[0].longv), m((yylsp[0])))), m((yylsp[0]))); }
#line 4583 "hexpr.parse.C"
    break;

  case 236: /* refutablep: "int128V"  */
#line 982 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Int128((yyvsp[0].int128v), m((yylsp[0])))), m((yylsp[0]))); }
#line 4589 "hexpr.parse.C"
    break;

  case 237: /* refutablep: "doubleV"  */
#line 983 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(PrimitivePtr(new Double((yyvsp[0].doublev), m((yylsp[0])))), m((yylsp[0]))); }
#line 4595 "hexpr.parse.C"
    break;

  case 238: /* refutablep: "bytesV"  */
#line 984 "hexpr.y"
                                       { (yyval.pattern) = mkpatarray(str::dehexs(*(yyvsp[0].string)), m((yylsp[0]))); }
#line 4601 "hexpr.parse.C"
    break;

  case 239: /* refutablep: "stringV"  */
#line 985 "hexpr.y"
                                       { (yyval.pattern) = mkpatarray(str::unescape(str::trimq(*(yyvsp[0].string))), m((yylsp[0]))); }
#line 4607 "hexpr.parse.C"
    break;

  case 240: /* refutablep: tsseq  */
#line 986 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(mkTimespanPrim(*(yyvsp[0].strings), m((yylsp[0]))), mkTimespanExpr(*(yyvsp[0].strings), m((yylsp[0]))), m((yylsp[0]))); }
#line 4613 "hexpr.parse.C"
    break;

  case 241: /* refutablep: "timeV"  */
#line 987 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(mkTimePrim(*(yyvsp[0].string), m((yylsp[0]))), mkTimeExpr(*(yyvsp[0].string), m((yylsp[0]))), m((yylsp[0]))); }
#line 4619 "hexpr.parse.C"
    break;

  case 242: /* refutablep: "dateTimeV"  */
#line 988 "hexpr.y"
                                       { (yyval.pattern) = new MatchLiteral(mkDateTimePrim(*(yyvsp[0].string), m((yylsp[0]))), mkDateTimeExpr(*(yyvsp[0].string), m((yylsp[0]))), m((yylsp[0]))); }
#line 4625 "hexpr.parse.C"
    break;

  case 243: /* refutablep: "regexV"  */
#line 989 "hexpr.y"
                                       { (yyval.pattern) = new MatchRegex(std::string((yyvsp[0].string)->begin() + 1, (yyvsp[0].string)->end() - 1), m((yylsp[0]))); }
#line 4631 "hexpr.parse.C"
    break;

  case 244: /* refutablep: "[" patternseq "]"  */
#line 990 "hexpr.y"
                                       { (yyval.pattern) = new MatchArray(*(yyvsp[-1].patterns), m((yylsp[-2]),(yylsp[0]))); }
#line 4637 "hexpr.parse.C"
    break;

  case 245: /* refutablep: "[" patternseq "," "]"  */
#line 991 "hexpr.y"
                                       { (yyval.pattern) = new MatchArray(*(yyvsp[-2].patterns), m((yylsp[-3]),(yylsp[0]))); }
#line 4643 "hexpr.parse.C"
    break;

  case 246: /* refutablep: "|" id "|"  */
#line 992 "hexpr.y"
                                       { (yyval.pattern) = new MatchVariant(*(yyvsp[-1].string), PatternPtr(new MatchLiteral(PrimitivePtr(new Unit(m((yylsp[-1])))), m((yylsp[-1])))), m((yylsp[-2]),(yylsp[0]))); }
#line 4649 "hexpr.parse.C"
    break;

  case 247: /* refutablep: "|" id "=" pattern "|"  */
#line 993 "hexpr.y"
                                       { (yyval.pattern) = new MatchVariant(*(yyvsp[-3].string), PatternPtr((yyvsp[-1].pattern)), m((yylsp[-4]),(yylsp[0]))); }
#line 4655 "hexpr.parse.C"
    break;

  case 248: /* refutablep: "|" "intV" "=" pattern "|"  */
#line 994 "hexpr.y"
                                       { (yyval.pattern) = new MatchVariant(".f" + str::from((yyvsp[-3].intv)), PatternPtr((yyvsp[-1].pattern)), m((yylsp[-4]),(yylsp[0]))); }
#line 4661 "hexpr.parse.C"
    break;

  case 249: /* refutablep: "(" patternseq ")"  */
#line 995 "hexpr.y"
                                       { (yyval.pattern) = pickNestedPat((yyvsp[-1].patterns), m((yylsp[-2]),(yylsp[0]))); }
#line 4667 "hexpr.parse.C"
    break;

  case 250: /* refutablep: "(" patternseq "," ")"  */
#line 996 "hexpr.y"
                                       { (yyval.pattern) = pickNestedPat((yyvsp[-2].patterns), m((yylsp[-3]),(yylsp[0]))); }
#line 4673 "hexpr.parse.C"
    break;

  case 251: /* refutablep: "{" recpatfields "}"  */
#line 997 "hexpr.y"
                                       { (yyval.pattern) = new MatchRecord(*(yyvsp[-1].recpatfields), m((yylsp[-2]),(yylsp[0]))); }
#line 4679 "hexpr.parse.C"
    break;

  case 252: /* refutablep: "{" recpatfields "," "}"  */
#line 998 "hexpr.y"
                                       { (yyval.pattern) = new MatchRecord(*(yyvsp[-2].recpatfields), m((yylsp[-3]),(yylsp[0]))); }
#line 4685 "hexpr.parse.C"
    break;

  case 253: /* refutablep: id  */
#line 999 "hexpr.y"
                                       { (yyval.pattern) = patVarCtorFn(*(yyvsp[0].string), m((yylsp[0]))); }
#line 4691 "hexpr.parse.C"
    break;

  case 254: /* irrefutablep: id  */
#line 1001 "hexpr.y"
                                       { (yyval.pattern) = new MatchAny(*(yyvsp[0].string), m((yylsp[0]))); }
#line 4697 "hexpr.parse.C"
    break;

  case 255: /* irrefutablep: "(" patternseq ")"  */
#line 1002 "hexpr.y"
                                       { (yyval.pattern) = pickNestedPat((yyvsp[-1].patterns), m((yylsp[-2]),(yylsp[0]))); }
#line 4703 "hexpr.parse.C"
    break;

  case 256: /* irrefutablep: "(" patternseq "," ")"  */
#line 1003 "hexpr.y"
                                       { (yyval.pattern) = pickNestedPat((yyvsp[-2].patterns), m((yylsp[-3]),(yylsp[0]))); }
#line 4709 "hexpr.parse.C"
    break;

  case 257: /* irrefutablep: "{" recpatfields "}"  */
#line 1004 "hexpr.y"
                                       { (yyval.pattern) = new MatchRecord(*(yyvsp[-1].recpatfields), m((yylsp[-2]),(yylsp[0]))); }
#line 4715 "hexpr.parse.C"
    break;

  case 258: /* irrefutablep: "{" recpatfields "," "}"  */
#line 1005 "hexpr.y"
                                       { (yyval.pattern) = new MatchRecord(*(yyvsp[-2].recpatfields), m((yylsp[-3]),(yylsp[0]))); }
#line 4721 "hexpr.parse.C"
    break;

  case 259: /* pattern: refutablep  */
#line 1007 "hexpr.y"
                    { (yyval.pattern) = (yyvsp[0].pattern); }
#line 4727 "hexpr.parse.C"
    break;

  case 260: /* patternseq: patternseqn  */
#line 1009 "hexpr.y"
                          { (yyval.patterns) = (yyvsp[0].patterns); }
#line 4733 "hexpr.parse.C"
    break;

  case 261: /* patternseq: %empty  */
#line 1010 "hexpr.y"
                          { (yyval.patterns) = autorelease(new Patterns()); }
#line 4739 "hexpr.parse.C"
    break;

  case 262: /* patternseqn: patternseqn "," pattern  */
#line 1012 "hexpr.y"
                                     { (yyval.patterns) = (yyvsp[-2].patterns); (yyval.patterns)->push_back(PatternPtr((yyvsp[0].pattern))); }
#line 4745 "hexpr.parse.C"
    break;

  case 263: /* patternseqn: pattern  */
#line 1013 "hexpr.y"
                                     { (yyval.patterns) = autorelease(new Patterns()); (yyval.patterns)->push_back(PatternPtr((yyvsp[0].pattern))); }
#line 4751 "hexpr.parse.C"
    break;

  case 264: /* recpatfields: recpatfields "," recpatfield  */
#line 1015 "hexpr.y"
                                           { (yyval.recpatfields) = (yyvsp[-2].recpatfields); (yyval.recpatfields)->push_back(*(yyvsp[0].recpatfield)); }
#line 4757 "hexpr.parse.C"
    break;

  case 265: /* recpatfields: recpatfield  */
#line 1016 "hexpr.y"
                                           { (yyval.recpatfields) = autorelease(new MatchRecord::Fields()); (yyval.recpatfields)->push_back(*(yyvsp[0].recpatfield)); }
#line 4763 "hexpr.parse.C"
    break;

  case 266: /* recpatfield: id "=" pattern  */
#line 1018 "hexpr.y"
                            { (yyval.recpatfield) = autorelease(new MatchRecord::Field(*(yyvsp[-2].string), PatternPtr((yyvsp[0].pattern)))); }
#line 4769 "hexpr.parse.C"
    break;

  case 267: /* recfields: %empty  */
#line 1020 "hexpr.y"
                                                 { (yyval.rfields) = autorelease(new MkRecord::FieldDefs()); }
#line 4775 "hexpr.parse.C"
    break;

  case 268: /* recfields: recfieldname "=" l0expr  */
#line 1021 "hexpr.y"
                                                 { (yyval.rfields) = autorelease(new MkRecord::FieldDefs()); (yyval.rfields)->push_back(MkRecord::FieldDef(*(yyvsp[-2].string), ExprPtr((yyvsp[0].exp)))); }
#line 4781 "hexpr.parse.C"
    break;

  case 269: /* recfields: recfields "," recfieldname "=" l0expr  */
#line 1022 "hexpr.y"
                                                 { (yyval.rfields) = (yyvsp[-4].rfields);                                     (yyval.rfields)->push_back(MkRecord::FieldDef(*(yyvsp[-2].string), ExprPtr((yyvsp[0].exp)))); }
#line 4787 "hexpr.parse.C"
    break;

  case 270: /* recfieldname: id  */
#line 1024 "hexpr.y"
                         { (yyval.string) = (yyvsp[0].string); }
#line 4793 "hexpr.parse.C"
    break;

  case 271: /* recfieldname: "data"  */
#line 1025 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("data")); }
#line 4799 "hexpr.parse.C"
    break;

  case 272: /* recfieldname: "type"  */
#line 1026 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("type")); }
#line 4805 "hexpr.parse.C"
    break;

  case 273: /* recfieldname: "where"  */
#line 1027 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("where")); }
#line 4811 "hexpr.parse.C"
    break;

  case 274: /* recfieldname: "class"  */
#line 1028 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("class")); wantIndent(false); }
#line 4817 "hexpr.parse.C"
    break;

  case 275: /* recfieldname: "instance"  */
#line 1029 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("instance")); wantIndent(false); }
#line 4823 "hexpr.parse.C"
    break;

  case 276: /* recfieldname: "exists"  */
#line 1030 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("exists")); }
#line 4829 "hexpr.parse.C"
    break;

  case 277: /* recfieldname: "import"  */
#line 1031 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("import")); }
#line 4835 "hexpr.parse.C"
    break;

  case 278: /* recfieldname: "module"  */
#line 1032 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("module")); }
#line 4841 "hexpr.parse.C"
    break;

  case 279: /* recfieldname: "parse"  */
#line 1033 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("parse")); }
#line 4847 "hexpr.parse.C"
    break;

  case 280: /* recfieldname: "do"  */
#line 1034 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("do")); }
#line 4853 "hexpr.parse.C"
    break;

  case 281: /* recfieldname: "return"  */
#line 1035 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("return")); }
#line 4859 "hexpr.parse.C"
    break;

  case 282: /* recfieldname: "fn"  */
#line 1036 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string("fn")); }
#line 4865 "hexpr.parse.C"
    break;

  case 283: /* recfieldname: "intV"  */
#line 1037 "hexpr.y"
                         { (yyval.string) = autorelease(new std::string(".f" + str::from((yyvsp[0].intv)))); }
#line 4871 "hexpr.parse.C"
    break;

  case 284: /* recfieldname: "stringV"  */
#line 1038 "hexpr.y"
                         { std::string stringField = str::unescape(str::trimq(*(yyvsp[0].string)));
                           if (stringField.size() > 0 && stringField[0] == '.' ) {
                             throw annotated_error(m((yylsp[0])), "Cannot define record string label with leading '.'");
                           }
                           (yyval.string) = autorelease(new std::string(str::unescape(str::trimq(*(yyvsp[0].string))))); }
#line 4881 "hexpr.parse.C"
    break;

  case 285: /* recfieldpath: recfieldpath "." recfieldname  */
#line 1044 "hexpr.y"
                                            { (yyval.strings) = (yyvsp[-2].strings); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 4887 "hexpr.parse.C"
    break;

  case 286: /* recfieldpath: recfieldpath "tupSection"  */
#line 1045 "hexpr.y"
                                            { (yyval.strings) = (yyvsp[-1].strings); str::seq x = tupSectionFields(*(yyvsp[0].string)); (yyval.strings)->insert((yyval.strings)->end(), x.begin(), x.end()); }
#line 4893 "hexpr.parse.C"
    break;

  case 287: /* recfieldpath: "." recfieldname  */
#line 1046 "hexpr.y"
                                            { (yyval.strings) = autorelease(new str::seq()); (yyval.strings)->push_back(*(yyvsp[0].string)); }
#line 4899 "hexpr.parse.C"
    break;

  case 288: /* recfieldpath: "tupSection"  */
#line 1047 "hexpr.y"
                                            { (yyval.strings) = autorelease(new str::seq()); *(yyval.strings) = tupSectionFields(*(yyvsp[0].string)); }
#line 4905 "hexpr.parse.C"
    break;

  case 289: /* varfields: varbind  */
#line 1049 "hexpr.y"
                                 { (yyval.vfields) = autorelease(new Case::Bindings()); (yyval.vfields)->push_back(*(yyvsp[0].vbind)); }
#line 4911 "hexpr.parse.C"
    break;

  case 290: /* varfields: varfields "," varbind  */
#line 1050 "hexpr.y"
                                 { (yyval.vfields) = (yyvsp[-2].vfields); (yyval.vfields)->push_back(*(yyvsp[0].vbind)); }
#line 4917 "hexpr.parse.C"
    break;

  case 291: /* varbind: id "=" l0expr  */
#line 1052 "hexpr.y"
                                  { std::string vn = *(yyvsp[-2].string); ExprPtr e = hideBoundName(&vn, ExprPtr((yyvsp[0].exp))); (yyval.vbind) = autorelease(new Case::Binding(*(yyvsp[-2].string), vn, e)); }
#line 4923 "hexpr.parse.C"
    break;

  case 292: /* varbind: id ":" id "=" l0expr  */
#line 1053 "hexpr.y"
                                  { std::string vn = *(yyvsp[-2].string); ExprPtr e = hideBoundName(&vn, ExprPtr((yyvsp[0].exp))); (yyval.vbind) = autorelease(new Case::Binding(*(yyvsp[-4].string), vn, e)); }
#line 4929 "hexpr.parse.C"
    break;

  case 293: /* varbind: "intV" ":" id "=" l0expr  */
#line 1054 "hexpr.y"
                                  { std::string vn = *(yyvsp[-2].string); ExprPtr e = hideBoundName(&vn, ExprPtr((yyvsp[0].exp))); (yyval.vbind) = autorelease(new Case::Binding(".f" + str::from((yyvsp[-4].intv)), vn, e)); }
#line 4935 "hexpr.parse.C"
    break;

  case 294: /* cargs: %empty  */
#line 1056 "hexpr.y"
                        { (yyval.exps) = autorelease(new Exprs()); }
#line 4941 "hexpr.parse.C"
    break;

  case 295: /* cargs: l0expr  */
#line 1057 "hexpr.y"
                        { (yyval.exps) = autorelease(new Exprs()); (yyval.exps)->push_back(ExprPtr((yyvsp[0].exp))); }
#line 4947 "hexpr.parse.C"
    break;

  case 296: /* cargs: cargs "," l0expr  */
#line 1058 "hexpr.y"
                        { (yyvsp[-2].exps)->push_back(ExprPtr((yyvsp[0].exp))); (yyval.exps) = (yyvsp[-2].exps); }
#line 4953 "hexpr.parse.C"
    break;

  case 297: /* qtype: cst "=>" l0mtype  */
#line 1060 "hexpr.y"
                         { (yyval.qualtype) = new QualType(*(yyvsp[-2].tconstraints), *(yyvsp[0].mtype)); }
#line 4959 "hexpr.parse.C"
    break;

  case 298: /* qtype: l0mtype  */
#line 1061 "hexpr.y"
                         { (yyval.qualtype) = new QualType(Constraints(), *(yyvsp[0].mtype)); }
#line 4965 "hexpr.parse.C"
    break;

  case 299: /* qtype: pal0mtype  */
#line 1062 "hexpr.y"
                         { (yyval.qualtype) = new QualType(Constraints(), *(yyvsp[0].mtype)); }
#line 4971 "hexpr.parse.C"
    break;

  case 300: /* pal1mtype: cst  */
#line 1067 "hexpr.y"
                               { try { (yyval.mtype) = autorelease(new MonoTypePtr(tyAppFromConstraints(*(yyvsp[0].tconstraints)))); } catch (std::exception& ex) { throw annotated_error(m((yylsp[0])), ex.what()); } }
#line 4977 "hexpr.parse.C"
    break;

  case 301: /* pal1mtype: pal1mtype "@" l1mtype  */
#line 1068 "hexpr.y"
                                 { (yyval.mtype) = autorelease(new MonoTypePtr(fileRefTy(*(yyvsp[-2].mtype), *(yyvsp[0].mtype)))); }
#line 4983 "hexpr.parse.C"
    break;

  case 302: /* pal1mtype: pal1mtype "@" "?"  */
#line 1069 "hexpr.y"
                                 { (yyval.mtype) = autorelease(new MonoTypePtr(boundedFileRefTy(*(yyvsp[-2].mtype)))); }
#line 4989 "hexpr.parse.C"
    break;

  case 303: /* pamtuplist: pal1mtype  */
#line 1071 "hexpr.y"
                                   { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 4995 "hexpr.parse.C"
    break;

  case 304: /* pamtuplist: pamtuplist "*" l1mtype  */
#line 1072 "hexpr.y"
                                   { (yyval.mtypes) = (yyvsp[-2].mtypes); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5001 "hexpr.parse.C"
    break;

  case 305: /* pamsumlist: pal1mtype "+" l1mtype  */
#line 1074 "hexpr.y"
                                   { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[-2].mtype)); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5007 "hexpr.parse.C"
    break;

  case 306: /* pamsumlist: pamsumlist "+" l1mtype  */
#line 1075 "hexpr.y"
                                   { (yyval.mtypes) = (yyvsp[-2].mtypes); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5013 "hexpr.parse.C"
    break;

  case 307: /* pal0mtype: pal1mtype "->" l1mtype  */
#line 1077 "hexpr.y"
                                  { (yyval.mtype) = autorelease(new MonoTypePtr(Func::make(tuplety(list(*(yyvsp[-2].mtype))), *(yyvsp[0].mtype)))); }
#line 5019 "hexpr.parse.C"
    break;

  case 308: /* pal0mtype: pamtuplist  */
#line 1078 "hexpr.y"
                                  { (yyval.mtype) = autorelease(new MonoTypePtr(makeTupleType(*(yyvsp[0].mtypes)))); }
#line 5025 "hexpr.parse.C"
    break;

  case 309: /* pal0mtype: pamsumlist  */
#line 1079 "hexpr.y"
                                  { (yyval.mtype) = autorelease(new MonoTypePtr(makeSumType(*(yyvsp[0].mtypes)))); }
#line 5031 "hexpr.parse.C"
    break;

  case 310: /* cst: "(" tpreds ")"  */
#line 1082 "hexpr.y"
                    { (yyval.tconstraints) = (yyvsp[-1].tconstraints); }
#line 5037 "hexpr.parse.C"
    break;

  case 311: /* tpreds: tpred  */
#line 1084 "hexpr.y"
                         { (yyval.tconstraints) = autorelease(new Constraints()); (yyval.tconstraints)->push_back(ConstraintPtr((yyvsp[0].tconstraint))); }
#line 5043 "hexpr.parse.C"
    break;

  case 312: /* tpreds: tpreds "," tpred  */
#line 1085 "hexpr.y"
                         { (yyvsp[-2].tconstraints)->push_back(ConstraintPtr((yyvsp[0].tconstraint))); (yyval.tconstraints) = (yyvsp[-2].tconstraints); }
#line 5049 "hexpr.parse.C"
    break;

  case 313: /* tpred: id l1mtargl  */
#line 1087 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(*(yyvsp[-1].string), *(yyvsp[0].mtypes)); }
#line 5055 "hexpr.parse.C"
    break;

  case 314: /* tpred: l1mtype "==" l1mtype  */
#line 1088 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(EqualTypes::constraintName(), list(*(yyvsp[-2].mtype), *(yyvsp[0].mtype))); }
#line 5061 "hexpr.parse.C"
    break;

  case 315: /* tpred: l1mtype "!=" l1mtype  */
#line 1089 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(NotEqualTypes::constraintName(), list(*(yyvsp[-2].mtype), *(yyvsp[0].mtype))); }
#line 5067 "hexpr.parse.C"
    break;

  case 316: /* tpred: l1mtype "~" l1mtype  */
#line 1090 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(FixIsoRecur::constraintName(), list(*(yyvsp[-2].mtype), *(yyvsp[0].mtype))); }
#line 5073 "hexpr.parse.C"
    break;

  case 317: /* tpred: l1mtype "=" "{" l1mtype "*" l1mtype "}"  */
#line 1091 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(RecordDeconstructor::constraintName(), list(tlong(1), tlong(0), *(yyvsp[-6].mtype), freshTypeVar(),  *(yyvsp[-3].mtype), *(yyvsp[-1].mtype))); }
#line 5079 "hexpr.parse.C"
    break;

  case 318: /* tpred: l1mtype "=" "{" id ":" l1mtype "*" l1mtype "}"  */
#line 1092 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(RecordDeconstructor::constraintName(), list(tlong(1), tlong(0), *(yyvsp[-8].mtype), TVar::make(*(yyvsp[-5].string)), *(yyvsp[-3].mtype), *(yyvsp[-1].mtype))); }
#line 5085 "hexpr.parse.C"
    break;

  case 319: /* tpred: l1mtype "=" "(" l1mtype "*" l1mtype ")"  */
#line 1093 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(RecordDeconstructor::constraintName(), list(tlong(1), tlong(1), *(yyvsp[-6].mtype), freshTypeVar(),  *(yyvsp[-3].mtype), *(yyvsp[-1].mtype))); }
#line 5091 "hexpr.parse.C"
    break;

  case 320: /* tpred: "{" l1mtype "*" l1mtype "}" "=" l1mtype  */
#line 1094 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(RecordDeconstructor::constraintName(), list(tlong(0), tlong(0), *(yyvsp[0].mtype), freshTypeVar(),  *(yyvsp[-5].mtype), *(yyvsp[-3].mtype))); }
#line 5097 "hexpr.parse.C"
    break;

  case 321: /* tpred: "{" id ":" l1mtype "*" l1mtype "}" "=" l1mtype  */
#line 1095 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(RecordDeconstructor::constraintName(), list(tlong(0), tlong(0), *(yyvsp[0].mtype), TVar::make(*(yyvsp[-7].string)), *(yyvsp[-5].mtype), *(yyvsp[-3].mtype))); }
#line 5103 "hexpr.parse.C"
    break;

  case 322: /* tpred: "(" l1mtype "*" l1mtype ")" "=" l1mtype  */
#line 1096 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(RecordDeconstructor::constraintName(), list(tlong(0), tlong(1), *(yyvsp[0].mtype), freshTypeVar(),  *(yyvsp[-5].mtype), *(yyvsp[-3].mtype))); }
#line 5109 "hexpr.parse.C"
    break;

  case 323: /* tpred: l1mtype "." recfieldname "::" l1mtype  */
#line 1098 "hexpr.y"
                                                      { (yyval.tconstraint) = HasField::newConstraint(HasField::Read,  *(yyvsp[-4].mtype), TString::make(*(yyvsp[-2].string)), *(yyvsp[0].mtype)); }
#line 5115 "hexpr.parse.C"
    break;

  case 324: /* tpred: l1mtype "." recfieldname "<-" l1mtype  */
#line 1099 "hexpr.y"
                                                      { (yyval.tconstraint) = HasField::newConstraint(HasField::Write, *(yyvsp[-4].mtype), TString::make(*(yyvsp[-2].string)), *(yyvsp[0].mtype)); }
#line 5121 "hexpr.parse.C"
    break;

  case 325: /* tpred: l1mtype "/" l1mtype "::" l1mtype  */
#line 1100 "hexpr.y"
                                                      { (yyval.tconstraint) = HasField::newConstraint(HasField::Read,  *(yyvsp[-4].mtype), *(yyvsp[-2].mtype),                *(yyvsp[0].mtype)); }
#line 5127 "hexpr.parse.C"
    break;

  case 326: /* tpred: l1mtype "/" l1mtype "<-" l1mtype  */
#line 1101 "hexpr.y"
                                                      { (yyval.tconstraint) = HasField::newConstraint(HasField::Write, *(yyvsp[-4].mtype), *(yyvsp[-2].mtype),                *(yyvsp[0].mtype)); }
#line 5133 "hexpr.parse.C"
    break;

  case 327: /* tpred: l1mtype "=" "|" l1mtype "+" l1mtype "|"  */
#line 1103 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(VariantDeconstructor::constraintName(), list(tlong(1), *(yyvsp[-6].mtype), freshTypeVar(),  *(yyvsp[-3].mtype), *(yyvsp[-1].mtype))); }
#line 5139 "hexpr.parse.C"
    break;

  case 328: /* tpred: "|" l1mtype "+" l1mtype "|" "=" l1mtype  */
#line 1104 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(VariantDeconstructor::constraintName(), list(tlong(0), *(yyvsp[0].mtype), freshTypeVar(),  *(yyvsp[-5].mtype), *(yyvsp[-3].mtype))); }
#line 5145 "hexpr.parse.C"
    break;

  case 329: /* tpred: l1mtype "=" "|" id ":" l1mtype "+" l1mtype "|"  */
#line 1105 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(VariantDeconstructor::constraintName(), list(tlong(1), *(yyvsp[-8].mtype), TVar::make(*(yyvsp[-5].string)), *(yyvsp[-3].mtype), *(yyvsp[-1].mtype))); }
#line 5151 "hexpr.parse.C"
    break;

  case 330: /* tpred: "|" id ":" l1mtype "+" l1mtype "|" "=" l1mtype  */
#line 1106 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(VariantDeconstructor::constraintName(), list(tlong(0), *(yyvsp[0].mtype), TVar::make(*(yyvsp[-7].string)), *(yyvsp[-5].mtype), *(yyvsp[-3].mtype))); }
#line 5157 "hexpr.parse.C"
    break;

  case 331: /* tpred: "|" id ":" l0mtype "|" "::" l1mtype  */
#line 1108 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(CtorVerifier::constraintName(), list(*(yyvsp[0].mtype), TString::make(*(yyvsp[-5].string)), *(yyvsp[-3].mtype))); }
#line 5163 "hexpr.parse.C"
    break;

  case 332: /* tpred: "|" l1mtype "/" l0mtype "|" "::" l1mtype  */
#line 1109 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(CtorVerifier::constraintName(), list(*(yyvsp[0].mtype), *(yyvsp[-5].mtype),                *(yyvsp[-3].mtype))); }
#line 5169 "hexpr.parse.C"
    break;

  case 333: /* tpred: l1mtype "++" l1mtype "=" l1mtype  */
#line 1110 "hexpr.y"
                                                      { (yyval.tconstraint) = new Constraint(AppendsToUnqualifier::constraintName(), list(*(yyvsp[-4].mtype), *(yyvsp[-2].mtype), *(yyvsp[0].mtype))); }
#line 5175 "hexpr.parse.C"
    break;

  case 334: /* l1mtargl: l1mtype  */
#line 1112 "hexpr.y"
                           { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5181 "hexpr.parse.C"
    break;

  case 335: /* l1mtargl: l1mtargl l1mtype  */
#line 1113 "hexpr.y"
                           { (yyvsp[-1].mtypes)->push_back(*(yyvsp[0].mtype)); (yyval.mtypes) = (yyvsp[-1].mtypes); }
#line 5187 "hexpr.parse.C"
    break;

  case 336: /* ltmtype: ltmtype l0mtype  */
#line 1115 "hexpr.y"
                          { (yyval.mtypes) = (yyvsp[-1].mtypes); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5193 "hexpr.parse.C"
    break;

  case 337: /* ltmtype: l0mtype  */
#line 1116 "hexpr.y"
                          { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5199 "hexpr.parse.C"
    break;

  case 338: /* l0mtype: l0mtargl "->" l1mtype  */
#line 1118 "hexpr.y"
                               { (yyval.mtype) = autorelease(new MonoTypePtr(Func::make(tuplety(*(yyvsp[-2].mtypes)), *(yyvsp[0].mtype)))); }
#line 5205 "hexpr.parse.C"
    break;

  case 339: /* l0mtype: mtuplist  */
#line 1119 "hexpr.y"
                               { (yyval.mtype) = autorelease(new MonoTypePtr(makeTupleType(*(yyvsp[0].mtypes)))); }
#line 5211 "hexpr.parse.C"
    break;

  case 340: /* l0mtype: msumlist  */
#line 1120 "hexpr.y"
                               { (yyval.mtype) = autorelease(new MonoTypePtr(makeSumType(*(yyvsp[0].mtypes)))); }
#line 5217 "hexpr.parse.C"
    break;

  case 341: /* l1mtype: id  */
#line 1122 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(monoTypeByName(*(yyvsp[0].string)))); }
#line 5223 "hexpr.parse.C"
    break;

  case 342: /* l1mtype: "<" cppid ">"  */
#line 1123 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(OpaquePtr::make(str::replace<char>(*(yyvsp[-1].string), ".", "::"), 0, false))); }
#line 5229 "hexpr.parse.C"
    break;

  case 343: /* l1mtype: "[" "]"  */
#line 1124 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(Prim::make("[]"))); }
#line 5235 "hexpr.parse.C"
    break;

  case 344: /* l1mtype: "[" ltmtype "]"  */
#line 1125 "hexpr.y"
                                           { try { (yyval.mtype) = autorelease(new MonoTypePtr(Array::make(withoutTypeAliases(accumTApp(*(yyvsp[-1].mtypes)))))); } catch (std::exception& ex) { throw annotated_error(m((yylsp[-1])), ex.what()); } }
#line 5241 "hexpr.parse.C"
    break;

  case 345: /* l1mtype: "[" ":" l0mtype "|" tyind ":" "]"  */
#line 1126 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(FixedArray::make(*(yyvsp[-4].mtype), *(yyvsp[-2].mtype)))); }
#line 5247 "hexpr.parse.C"
    break;

  case 346: /* l1mtype: "(" "->" ")"  */
#line 1127 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(Prim::make("->"))); }
#line 5253 "hexpr.parse.C"
    break;

  case 347: /* l1mtype: "(" ltmtype ")"  */
#line 1128 "hexpr.y"
                                           { try { (yyval.mtype) = autorelease(new MonoTypePtr(clone(withoutTypeAliases(accumTApp(*(yyvsp[-1].mtypes)))))); } catch (std::exception& ex) { throw annotated_error(m((yylsp[-1])), ex.what()); } }
#line 5259 "hexpr.parse.C"
    break;

  case 348: /* l1mtype: "{" mreclist "}"  */
#line 1129 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(makeRecType(*(yyvsp[-1].mreclist)))); }
#line 5265 "hexpr.parse.C"
    break;

  case 349: /* l1mtype: "|" mvarlist "|"  */
#line 1130 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(makeVarType(*(yyvsp[-1].mvarlist)))); }
#line 5271 "hexpr.parse.C"
    break;

  case 350: /* l1mtype: "|" mpvarlist "|"  */
#line 1131 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(makePVarType(*(yyvsp[-1].mvarlist), m((yylsp[-1]))))); }
#line 5277 "hexpr.parse.C"
    break;

  case 351: /* l1mtype: "(" ")"  */
#line 1132 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(Prim::make("unit"))); }
#line 5283 "hexpr.parse.C"
    break;

  case 352: /* l1mtype: "intV"  */
#line 1133 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(((yyvsp[0].intv) == 0) ? Prim::make("void") : TLong::make((yyvsp[0].intv)))); }
#line 5289 "hexpr.parse.C"
    break;

  case 353: /* l1mtype: "boolV"  */
#line 1134 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr((yyvsp[0].boolv) ? TLong::make(1) : TLong::make(0))); }
#line 5295 "hexpr.parse.C"
    break;

  case 354: /* l1mtype: "exists" id "." l1mtype  */
#line 1135 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(Exists::make(*(yyvsp[-2].string), *(yyvsp[0].mtype)))); }
#line 5301 "hexpr.parse.C"
    break;

  case 355: /* l1mtype: l1mtype "@" l1mtype  */
#line 1136 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(fileRefTy(*(yyvsp[-2].mtype), *(yyvsp[0].mtype)))); }
#line 5307 "hexpr.parse.C"
    break;

  case 356: /* l1mtype: l1mtype "@" "?"  */
#line 1137 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(boundedFileRefTy(*(yyvsp[-2].mtype)))); }
#line 5313 "hexpr.parse.C"
    break;

  case 357: /* l1mtype: "^" id "." l1mtype  */
#line 1138 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(Recursive::make(*(yyvsp[-2].string), *(yyvsp[0].mtype)))); }
#line 5319 "hexpr.parse.C"
    break;

  case 358: /* l1mtype: "stringV"  */
#line 1139 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(TString::make(str::unescape(str::trimq(*(yyvsp[0].string)))))); }
#line 5325 "hexpr.parse.C"
    break;

  case 359: /* l1mtype: "`" l0expr "`"  */
#line 1140 "hexpr.y"
                                           { (yyval.mtype) = autorelease(new MonoTypePtr(quotedExprType((yyvsp[-1].exp)))); }
#line 5331 "hexpr.parse.C"
    break;

  case 360: /* tyind: id  */
#line 1142 "hexpr.y"
              { (yyval.mtype) = autorelease(new MonoTypePtr(TVar::make(*(yyvsp[0].string)))); }
#line 5337 "hexpr.parse.C"
    break;

  case 361: /* tyind: "intV"  */
#line 1143 "hexpr.y"
              { (yyval.mtype) = autorelease(new MonoTypePtr(TLong::make((yyvsp[0].intv)))); }
#line 5343 "hexpr.parse.C"
    break;

  case 362: /* cppid: id  */
#line 1145 "hexpr.y"
                    { (yyval.string) = (yyvsp[0].string); }
#line 5349 "hexpr.parse.C"
    break;

  case 363: /* cppid: cppid "." id  */
#line 1146 "hexpr.y"
                    { (yyval.string) = (yyvsp[-2].string); *(yyval.string) += "."; *(yyval.string) += *(yyvsp[0].string); }
#line 5355 "hexpr.parse.C"
    break;

  case 364: /* l0mtargl: l1mtype  */
#line 1148 "hexpr.y"
                                        { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5361 "hexpr.parse.C"
    break;

  case 365: /* l0mtargl: "(" l0mtype "," l0mtarglt ")"  */
#line 1149 "hexpr.y"
                                        { (yyvsp[-1].mtypes)->insert((yyvsp[-1].mtypes)->begin(), *(yyvsp[-3].mtype)); (yyval.mtypes) = (yyvsp[-1].mtypes); }
#line 5367 "hexpr.parse.C"
    break;

  case 366: /* l0mtarglt: l0mtype  */
#line 1151 "hexpr.y"
                                 { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5373 "hexpr.parse.C"
    break;

  case 367: /* l0mtarglt: l0mtarglt "," l0mtype  */
#line 1152 "hexpr.y"
                                 { (yyvsp[-2].mtypes)->push_back(*(yyvsp[0].mtype)); (yyval.mtypes) = (yyvsp[-2].mtypes); }
#line 5379 "hexpr.parse.C"
    break;

  case 368: /* mtuplist: l1mtype  */
#line 1154 "hexpr.y"
                               { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5385 "hexpr.parse.C"
    break;

  case 369: /* mtuplist: mtuplist "*" l1mtype  */
#line 1155 "hexpr.y"
                               { (yyval.mtypes) = (yyvsp[-2].mtypes); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5391 "hexpr.parse.C"
    break;

  case 370: /* msumlist: l1mtype "+" l1mtype  */
#line 1157 "hexpr.y"
                               { (yyval.mtypes) = autorelease(new MonoTypes()); (yyval.mtypes)->push_back(*(yyvsp[-2].mtype)); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5397 "hexpr.parse.C"
    break;

  case 371: /* msumlist: msumlist "+" l1mtype  */
#line 1158 "hexpr.y"
                               { (yyval.mtypes) = (yyvsp[-2].mtypes); (yyval.mtypes)->push_back(*(yyvsp[0].mtype)); }
#line 5403 "hexpr.parse.C"
    break;

  case 372: /* mreclist: mreclist "," id ":" l0mtype  */
#line 1160 "hexpr.y"
                                      { (yyval.mreclist) = (yyvsp[-4].mreclist);                                 (yyval.mreclist)->push_back(Record::Member(*(yyvsp[-2].string), *(yyvsp[0].mtype))); }
#line 5409 "hexpr.parse.C"
    break;

  case 373: /* mreclist: id ":" l0mtype  */
#line 1161 "hexpr.y"
                                      { (yyval.mreclist) = autorelease(new Record::Members()); (yyval.mreclist)->push_back(Record::Member(*(yyvsp[-2].string), *(yyvsp[0].mtype))); }
#line 5415 "hexpr.parse.C"
    break;

  case 374: /* mvarlist: mvarlist "," id ":" l0mtype  */
#line 1163 "hexpr.y"
                                      { (yyval.mvarlist) = (yyvsp[-4].mvarlist);                                  (yyval.mvarlist)->push_back(Variant::Member(*(yyvsp[-2].string), *(yyvsp[0].mtype),                0)); }
#line 5421 "hexpr.parse.C"
    break;

  case 375: /* mvarlist: mvarlist "," id  */
#line 1164 "hexpr.y"
                                      { (yyval.mvarlist) = (yyvsp[-2].mvarlist);                                  (yyval.mvarlist)->push_back(Variant::Member(*(yyvsp[0].string), Prim::make("unit"), 0)); }
#line 5427 "hexpr.parse.C"
    break;

  case 376: /* mvarlist: id ":" l0mtype  */
#line 1165 "hexpr.y"
                                      { (yyval.mvarlist) = autorelease(new Variant::Members()); (yyval.mvarlist)->push_back(Variant::Member(*(yyvsp[-2].string), *(yyvsp[0].mtype),                0)); }
#line 5433 "hexpr.parse.C"
    break;

  case 377: /* mvarlist: id  */
#line 1166 "hexpr.y"
                                      { (yyval.mvarlist) = autorelease(new Variant::Members()); (yyval.mvarlist)->push_back(Variant::Member(*(yyvsp[0].string), Prim::make("unit"), 0)); }
#line 5439 "hexpr.parse.C"
    break;

  case 378: /* mpvarlist: mpvarlist "," mpvar  */
#line 1168 "hexpr.y"
                               { (yyval.mvarlist) = (yyvsp[-2].mvarlist);                                  (yyval.mvarlist)->push_back(*(yyvsp[0].mpvar)); }
#line 5445 "hexpr.parse.C"
    break;

  case 379: /* mpvarlist: mpvar  */
#line 1169 "hexpr.y"
                               { (yyval.mvarlist) = autorelease(new Variant::Members()); (yyval.mvarlist)->push_back(*(yyvsp[0].mpvar)); }
#line 5451 "hexpr.parse.C"
    break;

  case 380: /* mpvar: id "(" "intV" ")"  */
#line 1171 "hexpr.y"
                           { (yyval.mpvar) = autorelease(new Variant::Member(*(yyvsp[-3].string), Prim::make("unit"), (yyvsp[-1].intv))); }
#line 5457 "hexpr.parse.C"
    break;

  case 381: /* mpvar: id "(" "shortV" ")"  */
#line 1172 "hexpr.y"
                           { (yyval.mpvar) = autorelease(new Variant::Member(*(yyvsp[-3].string), Prim::make("unit"), (yyvsp[-1].shortv))); }
#line 5463 "hexpr.parse.C"
    break;

  case 382: /* mpvar: id "(" "boolV" ")"  */
#line 1173 "hexpr.y"
                           { (yyval.mpvar) = autorelease(new Variant::Member(*(yyvsp[-3].string), Prim::make("unit"), (yyvsp[-1].boolv))); }
#line 5469 "hexpr.parse.C"
    break;

  case 383: /* mpvar: id "(" "byteV" ")"  */
#line 1174 "hexpr.y"
                           { (yyval.mpvar) = autorelease(new Variant::Member(*(yyvsp[-3].string), Prim::make("unit"), str::dehex(*(yyvsp[-1].string)))); }
#line 5475 "hexpr.parse.C"
    break;

  case 384: /* mpvar: id "(" "charV" ")"  */
#line 1175 "hexpr.y"
                           { (yyval.mpvar) = autorelease(new Variant::Member(*(yyvsp[-3].string), Prim::make("unit"), str::readCharDef(*(yyvsp[-1].string)))); }
#line 5481 "hexpr.parse.C"
    break;


#line 5485 "hexpr.parse.C"

      default: break;
    }
  } catch (...) {
    yyParseThrown = std::current_exception();
    YYABORT;
  }
  /* User semantic actions sometimes alter yychar, and that requires
     that yytoken be updated with the new translation.  We take the
     approach of translating immediately before every use of yytoken.
     One alternative is translating here after every semantic action,
     but that translation would be missed if the semantic action invokes
     YYABORT, YYACCEPT, or YYERROR immediately after altering yychar or
     if it invokes YYBACKUP.  In the case of YYABORT or YYACCEPT, an
     incorrect destructor might then be invoked immediately.  In the
     case of YYERROR or YYBACKUP, subsequent parser actions might lead
     to an incorrect destructor call or verbose syntax error message
     before the lookahead is translated.  */
  YY_SYMBOL_PRINT ("-> $$ =", YY_CAST (yysymbol_kind_t, yyr1[yyn]), &yyval, &yyloc);

  YYPOPSTACK (yylen);
  yylen = 0;

  *++yyvsp = yyval;
  *++yylsp = yyloc;

  /* Now 'shift' the result of the reduction.  Determine what state
     that goes to, based on the state we popped back to and the rule
     number reduced by.  */
  {
    const int yylhs = yyr1[yyn] - YYNTOKENS;
    const int yyi = yypgoto[yylhs] + *yyssp;
    yystate = (0 <= yyi && yyi <= YYLAST && yycheck[yyi] == *yyssp
               ? yytable[yyi]
               : yydefgoto[yylhs]);
  }

  goto yynewstate;


/*--------------------------------------.
| yyerrlab -- here on detecting error.  |
`--------------------------------------*/
yyerrlab:
  /* Make sure we have latest lookahead translation.  See comments at
     user semantic actions for why this is necessary.  */
  yytoken = yychar == YYEMPTY ? YYSYMBOL_YYEMPTY : YYTRANSLATE (yychar);
  /* If not already recovering from an error, report this error.  */
  if (!yyerrstatus)
    {
      ++yynerrs;
      {
        yypcontext_t yyctx
          = {yyssp, yytoken, &yylloc};
        char const *yymsgp = YY_("syntax error");
        int yysyntax_error_status;
        yysyntax_error_status = yysyntax_error (&yymsg_alloc, &yymsg, &yyctx);
        if (yysyntax_error_status == 0)
          yymsgp = yymsg;
        else if (yysyntax_error_status == -1)
          {
            if (yymsg != yymsgbuf)
              YYSTACK_FREE (yymsg);
            yymsg = YY_CAST (char *,
                             YYSTACK_ALLOC (YY_CAST (YYSIZE_T, yymsg_alloc)));
            if (yymsg)
              {
                yysyntax_error_status
                  = yysyntax_error (&yymsg_alloc, &yymsg, &yyctx);
                yymsgp = yymsg;
              }
            else
              {
                yymsg = yymsgbuf;
                yymsg_alloc = sizeof yymsgbuf;
                yysyntax_error_status = YYENOMEM;
              }
          }
        yyerror (yymsgp);
        if (yysyntax_error_status == YYENOMEM)
          YYNOMEM;
      }
    }

  yyerror_range[1] = yylloc;
  if (yyerrstatus == 3)
    {
      /* If just tried and failed to reuse lookahead token after an
         error, discard it.  */

      if (yychar <= YYEOF)
        {
          /* Return failure if at end of input.  */
          if (yychar == YYEOF)
            YYABORT;
        }
      else
        {
          yydestruct ("Error: discarding",
                      yytoken, &yylval, &yylloc);
          yychar = YYEMPTY;
        }
    }

  /* Else will try to reuse lookahead token after shifting the error
     token.  */
  goto yyerrlab1;


/*---------------------------------------------------.
| yyerrorlab -- error raised explicitly by YYERROR.  |
`---------------------------------------------------*/
yyerrorlab:
  /* Pacify compilers when the user code never invokes YYERROR and the
     label yyerrorlab therefore never appears in user code.  */
  if (0)
    YYERROR;
  ++yynerrs;

  /* Do not reclaim the symbols of the rule whose action triggered
     this YYERROR.  */
  YYPOPSTACK (yylen);
  yylen = 0;
  YY_STACK_PRINT (yyss, yyssp);
  yystate = *yyssp;
  goto yyerrlab1;


/*-------------------------------------------------------------.
| yyerrlab1 -- common code for both syntax error and YYERROR.  |
`-------------------------------------------------------------*/
yyerrlab1:
  yyerrstatus = 3;      /* Each real token shifted decrements this.  */

  /* Pop stack until we find a state that shifts the error token.  */
  for (;;)
    {
      yyn = yypact[yystate];
      if (!yypact_value_is_default (yyn))
        {
          yyn += YYSYMBOL_YYerror;
          if (0 <= yyn && yyn <= YYLAST && yycheck[yyn] == YYSYMBOL_YYerror)
            {
              yyn = yytable[yyn];
              if (0 < yyn)
                break;
            }
        }

      /* Pop the current state because it cannot handle the error token.  */
      if (yyssp == yyss)
        YYABORT;

      yyerror_range[1] = *yylsp;
      yydestruct ("Error: popping",
                  YY_ACCESSING_SYMBOL (yystate), yyvsp, yylsp);
      YYPOPSTACK (1);
      yystate = *yyssp;
      YY_STACK_PRINT (yyss, yyssp);
    }

  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  *++yyvsp = yylval;
  YY_IGNORE_MAYBE_UNINITIALIZED_END

  yyerror_range[2] = yylloc;
  ++yylsp;
  YYLLOC_DEFAULT (*yylsp, yyerror_range, 2);

  /* Shift the error token.  */
  YY_SYMBOL_PRINT ("Shifting", YY_ACCESSING_SYMBOL (yyn), yyvsp, yylsp);

  yystate = yyn;
  goto yynewstate;


/*-------------------------------------.
| yyacceptlab -- YYACCEPT comes here.  |
`-------------------------------------*/
yyacceptlab:
  yyresult = 0;
  goto yyreturnlab;


/*-----------------------------------.
| yyabortlab -- YYABORT comes here.  |
`-----------------------------------*/
yyabortlab:
  yyresult = 1;
  goto yyreturnlab;


/*-----------------------------------------------------------.
| yyexhaustedlab -- YYNOMEM (memory exhaustion) comes here.  |
`-----------------------------------------------------------*/
yyexhaustedlab:
  yyerror (YY_("memory exhausted"));
  yyresult = 2;
  goto yyreturnlab;


/*----------------------------------------------------------.
| yyreturnlab -- parsing is finished, clean up and return.  |
`----------------------------------------------------------*/
yyreturnlab:
  if (yychar != YYEMPTY)
    {
      /* Make sure we have latest lookahead translation.  See comments at
         user semantic actions for why this is necessary.  */
      yytoken = YYTRANSLATE (yychar);
      yydestruct ("Cleanup: discarding lookahead",
                  yytoken, &yylval, &yylloc);
    }
  /* Do not reclaim the symbols of the rule whose action triggered
     this YYABORT or YYACCEPT.  */
  YYPOPSTACK (yylen);
  YY_STACK_PRINT (yyss, yyssp);
  while (yyssp != yyss)
    {
      yydestruct ("Cleanup: popping",
                  YY_ACCESSING_SYMBOL (+*yyssp), yyvsp, yylsp);
      YYPOPSTACK (1);
    }
#ifndef yyoverflow
 // false positive https://gcc.gnu.org/bugzilla/show_bug.cgi?id=98753
  if (yyss != yyssa)
    YYSTACK_FREE (yyss == yyssa ? nullptr : yyss);
#endif
  if (yymsg != yymsgbuf)
    YYSTACK_FREE (yymsg);
  return yyresult;
}

#line 1179 "hexpr.y"

#pragma GCC diagnostic pop

