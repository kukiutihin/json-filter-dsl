module Ast where

import Data.Text (Text)

type File = [Decl]
data Decl
  = DeclBinding Out Binding
  | DeclType TypeDeclaration
  deriving (Show)

type Out = Bool

data Binding = Binding Identifier Params Expr
  deriving (Show)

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
  deriving (Show)

data Label
  = IdentLabel Identifier
  | StrLitLabel StrLit
  deriving (Show)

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
  deriving (Show)

data UnOp = Negate
  deriving (Show)

data Literal
  = FloatL Float
  | IntL Int
  | StrL StrLit
  | TrueL
  | FalseL
  deriving (Show)

data TypeDeclaration
  = RecordType Identifier RecordT -- type Id = {field: Type}
  | EnumType Identifier EnumT -- type Id = Ctor Type
  deriving (Show)

data RecordT = RecordT Fields
  deriving (Show)

type Fields = [Field]

data Field = Field Identifier Type
  deriving (Show)

data Primitive
  = IntT
  | FloatT
  | StrT
  | ArrayT Type
  | BoolT
  deriving (Show)

data EnumT = EnumT Ctors
  deriving (Show)

type Ctors = [Ctor]

data Ctor = Ctor Identifier (Maybe StrLit)
  deriving (Show)

data Type
  = Prim Primitive
  | UserDefined Identifier
  deriving (Show)
