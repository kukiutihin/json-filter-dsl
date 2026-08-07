module Ast where

import Data.Text (Text)

type File = [Decl]
data Decl
  = DeclBinding Out Binding
  | DeclType TypeDeclaration
  deriving (Show, Eq)

type Out = Bool

data Binding = Binding Identifier Params Expr
  deriving (Show, Eq)

type Identifier = Text
type Params = [Identifier]

data Expr
  = Conv Expr Expr -- f |> g
  | BinOp BinOp Expr Expr -- a + b
  | UnOp UnOp Expr -- !a
  | Dot Expr Label -- st.field
  | Call Identifier Args -- f(x)
  | Anno Identifier Types -- f @ Type
  | Ident Identifier
  | Literal Literal
  | ParenExpr Expr
  deriving (Show, Eq)

data Label
  = IdentLabel Identifier
  | StrLitLabel StrLit
  deriving (Show, Eq)

type Args = [Expr]
type Types = [Type]
type StrLit = Text

data BinOp
  = And -- (&&)
  | Or -- (||)
  | Eq -- (==)
  | NEq -- (!=)
  | Lt -- (<)
  | Le -- (<=)
  | Gt -- (>)
  | Ge -- (>=)
  | Add -- (+)
  | Rem -- (%)
  | Div -- (/)
  | Sub -- (-)
  | Mult -- (*)
  | Concat -- (++)
  deriving (Show, Eq)

data UnOp = Negate
  deriving (Show, Eq)

data Literal
  = FloatL Float
  | IntL Int
  | StrL StrLit
  | TrueL
  | FalseL
  deriving (Show, Eq)

data TypeDeclaration
  = RecordType Identifier RecordT -- type Id = {field: Type}
  | EnumType Identifier EnumT -- type Id = Ctor Type
  deriving (Show, Eq)

data RecordT = RecordT Fields
  deriving (Show, Eq)

type Fields = [Field]

data Field = Field Identifier Type
  deriving (Show, Eq)

data Primitive
  = IntT
  | FloatT
  | StrT
  | ArrayT Type
  | BoolT
  deriving (Show, Eq)

data EnumT = EnumT Ctors
  deriving (Show, Eq)

type Ctors = [Ctor]

data Ctor = Ctor Identifier (Maybe StrLit)
  deriving (Show, Eq)

data Type
  = Prim Primitive
  | UserDefined Identifier
  deriving (Show, Eq)
