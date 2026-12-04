{
module Parser where
import Lexer
}

%name parser
%tokentype { Token }
%error { parseError }

%token
    num       { TokNum $$ }
    bool      { TokBool $$ }
    var       { TokVar $$ }
    '+'       { TokSum }
    '-'       { TokSub }
    '*'       { TokMult }
    '/'       { TokDiv }
    '=='      { TokEqual }
    '!='      { TokNotEqual }
    '<'       { TokLess }
    '>'       { TokGreater }
    '<='      { TokLessEq }
    '>='      { TokGreaterEq }
    '&&'      { TokAnd }
    '||'      { TokOr }
    '!'       { TokNot }
    if        { TokIf }
    then      { TokThen }
    else      { TokElse }
    let       { TokLet }
    in        { TokIn }
    '='       { TokAssign }
    '\\'      { TokLambda }
    ':'       { TokColon }
    '->'      { TokArrow }
    Int       { TokTInt }
    Bool      { TokTBool }
    nil       { TokNil }
    '::'      { TokCons }
    head      { TokHead }
    tail      { TokTail }
    isEmpty   { TokIsEmpty }
    '['       { TokOpenBracket }
    ']'       { TokCloseBracket }
    ','       { TokComma }
    '('       { TokOpenPar }
    ')'       { TokClosePar }

-- Precedência: da mais fraca (em cima) para a mais forte (embaixo)
%right '||'
%right '&&'
%nonassoc '==' '!=' '<' '>' '<=' '>='
%right '::'
%left '+' '-'
%left '*' '/'
%right '!'

%%

-- Expressões que se estendem o máximo possível para a direita
Exp : '\\' var ':' TypeAtom '->' Exp   { Lam $2 $4 $6 }
    | let var '=' Exp in Exp           { Let $2 $4 $6 }
    | if Exp then Exp else Exp         { If $2 $4 $6 }
    | OpExp                            { $1 }

-- Operadores
OpExp : OpExp '||' OpExp   { Or $1 $3 }
      | OpExp '&&' OpExp   { And $1 $3 }
      | OpExp '==' OpExp   { Equal $1 $3 }
      | OpExp '!=' OpExp   { NotEqual $1 $3 }
      | OpExp '<' OpExp    { Less $1 $3 }
      | OpExp '>' OpExp    { Greater $1 $3 }
      | OpExp '<=' OpExp   { LessEq $1 $3 }
      | OpExp '>=' OpExp   { GreaterEq $1 $3 }
      | OpExp '::' OpExp   { Cons $1 $3 }
      | OpExp '+' OpExp    { Sum $1 $3 }
      | OpExp '-' OpExp    { Sub $1 $3 }
      | OpExp '*' OpExp    { Mult $1 $3 }
      | OpExp '/' OpExp    { Div $1 $3 }
      | '!' OpExp          { Not $2 }
      | AppExp             { $1 }

-- Aplicação por justaposição, associativa à esquerda: f a b = (f a) b
AppExp : AppExp Atom       { App $1 $2 }
       | head Atom         { Head $2 }
       | tail Atom         { Tail $2 }
       | isEmpty Atom      { IsEmpty $2 }
       | Atom              { $1 }

Atom : num                 { Num $1 }
     | bool                { Boolean $1 }
     | var                 { Var $1 }
     | nil TypeAtom        { Nil $2 }
     | '[' Elements ']'    { $2 }
     | '(' Exp ')'         { $2 }

-- [e1, e2, e3] é açúcar sintático para e1 :: e2 :: e3 :: fim
Elements : Exp                 { Cons $1 ListEnd }
         | Exp ',' Elements    { Cons $1 $3 }

-- Tipos: a seta é associativa à direita
Type : TypeAtom              { $1 }
     | TypeAtom '->' Type    { TFun $1 $3 }

TypeAtom : Int               { TInt }
         | Bool              { TBool }
         | '[' Type ']'      { TList $2 }
         | '(' Type ')'      { $2 }

{
parseError :: [Token] -> a
parseError [] = error "Erro sintático: fim inesperado do programa"
parseError (t : _) = error ("Erro sintático no token " ++ show t)
}
