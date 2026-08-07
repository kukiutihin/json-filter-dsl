module ParserSpec (parserSpec) where

import Ast
import Parser (binOp, decl, expr, literal, unop)
import Test.Hspec (Spec, context, describe, it)
import Test.Hspec.Megaparsec (shouldFailOn, shouldParse)
import Text.Megaparsec (parse)

literalSpec :: Spec
literalSpec = describe "literal" $ do
  it "parses integers" $ do
    parse literal "" "42" `shouldParse` IntL 42
    parse literal "" "0" `shouldParse` IntL 0

  it "parses floats" $ do
    parse literal "" "3.14" `shouldParse` FloatL 3.14
    parse literal "" "0.001" `shouldParse` FloatL 0.001

  it "parses strings" $ do
    parse literal "" "\"hello world\"" `shouldParse` StrL "hello world"
    parse literal "" "\"\"" `shouldParse` StrL ""

  it "parses booleans" $ do
    parse literal "" "True" `shouldParse` TrueL
    parse literal "" "False" `shouldParse` FalseL

  it "fails on unquoted strings (reads as identifier)" $ do
    parse literal "" `shouldFailOn` "hello"

unOpSpec :: Spec
unOpSpec = describe "unop" $ do
  it "parses logical negation" $ do
    parse unop "" "!" `shouldParse` Negate

  it "fails on undefined unary operators like minus" $ do
    parse unop "" `shouldFailOn` "-"

binOpSpec :: Spec
binOpSpec = describe "binOp" $ do
  it "parses logical operators" $ do
    parse binOp "" "&&" `shouldParse` And
    parse binOp "" "||" `shouldParse` Or

  it "parses equality operators" $ do
    parse binOp "" "==" `shouldParse` Eq
    parse binOp "" "!=" `shouldParse` NEq

  it "parses arithmetic operators" $ do
    parse binOp "" "+" `shouldParse` Add
    parse binOp "" "-" `shouldParse` Sub
    parse binOp "" "*" `shouldParse` Mult
    parse binOp "" "/" `shouldParse` Div
    parse binOp "" "%" `shouldParse` Rem

  it "parses concatenation" $ do
    parse binOp "" "++" `shouldParse` Concat

  it "parses comparison operators" $ do
    parse binOp "" ">=" `shouldParse` Ge
    parse binOp "" ">" `shouldParse` Gt
    parse binOp "" "<=" `shouldParse` Le
    parse binOp "" "<" `shouldParse` Lt

declSpec :: Spec
declSpec = describe "decl" $ do
  context "declBinding" $ do
    it "parses correct binding" $ do
      parse decl "" "x = 4" `shouldParse` (DeclBinding False $ Binding "x" [] (Literal $ IntL 4))

    it "parses correct binding without args with parens" $ do
      parse decl "" "x() = 4"
        `shouldParse` (DeclBinding False $ Binding "x" [] (Literal $ IntL 4))

    it "parses correct binding with args" $ do
      parse decl "" "x(a, b) = a + b"
        `shouldParse` (DeclBinding False $ Binding "x" ["a", "b"] (BinOp Add (Ident "a") (Ident "b")))

    it "parses correct binding with out modifier" $ do
      parse decl "" "out x(a, b) = a + b"
        `shouldParse` (DeclBinding True $ Binding "x" ["a", "b"] (BinOp Add (Ident "a") (Ident "b")))

    it "fails on traling comma" $ do
      parse decl ""
        `shouldFailOn` "x(a,) = 4"

  context "declType" $ do
    it "parses correct recordType without fields" $ do
      parse decl "" "type Some = {}"
        `shouldParse` (DeclType $ RecordType "Some" $ RecordT [])

    it "parses correct recordType with fields" $ do
      parse decl "" "type Some = {x: Int, y: Str}"
        `shouldParse` (DeclType $ RecordType "Some" $ RecordT [Field "x" $ Prim IntT, Field "y" $ Prim StrT])

    it "parses correct recordType with user-defined typed field" $ do
      parse decl "" "type Some = {x: Skib}"
        `shouldParse` (DeclType $ RecordType "Some" $ RecordT [Field "x" $ UserDefined "Skib"])

    it "parses correct enumType with empty Ctors" $ do
      parse decl "" "type Some = Skib | Skolem"
        `shouldParse` (DeclType $ EnumType "Some" $ EnumT [Ctor "Skib" Nothing, Ctor "Skolem" Nothing])

    it "parses correct enumType with tagged Ctor" $ do
      parse decl "" "type Some = Skib(\"NotSkib\")"
        `shouldParse` (DeclType $ EnumType "Some" $ EnumT [Ctor "Skib" $ Just "NotSkib"])

    it "fails if type keyword missing" $ do
      parse decl "" `shouldFailOn` "Some = Skib"
      parse decl "" `shouldFailOn` "Some = {x: Int}"

    it "fails on first lower" $ do
      parse decl "" `shouldFailOn` "some = Skib"
      parse decl "" `shouldFailOn` "some = {x: Int}"

    it "fails on first lower in ctor" $ do
      parse decl "" `shouldFailOn` "Some = skib"

    it "fails on empty right side" $ do
      parse decl "" `shouldFailOn` "Some = "

exprSpec :: Spec
exprSpec = describe "expr" $ do
  context "Atoms and base expressions" $ do
    it "parses identifiers" $ do
      parse expr "" "myVar" `shouldParse` Ident "myVar"

    it "parses literals" $ do
      parse expr "" "42" `shouldParse` Literal (IntL 42)
      parse expr "" "\"skib\"" `shouldParse` Literal (StrL "skib")

    it "parses parenthesized expressions" $ do
      parse expr "" "(x)" `shouldParse` ParenExpr (Ident "x")

  context "function calls" $ do
    it "parses empty argument list" $ do
      parse expr "" "foo()" `shouldParse` Call "foo" []

    it "parses multiple arguments" $ do
      parse expr "" "foo(x, 1)"
        `shouldParse` Call "foo" [Ident "x", Literal (IntL 1)]

  context "type annotations" $ do
    it "parses single type annotation" $ do
      parse expr "" "x @ Int"
        `shouldParse` Anno "x" [Prim IntT]

    it "parses multiple types in parens" $ do
      parse expr "" "x @ (Int, Str)"
        `shouldParse` Anno "x" [Prim IntT, Prim StrT]

  context "unary operations" $ do
    it "parses negation" $ do
      parse expr "" "!x" `shouldParse` UnOp Negate (Ident "x")

    it "binds unary negation tighter than binary ops" $ do
      parse expr "" "!x && y"
        `shouldParse` BinOp And (UnOp Negate (Ident "x")) (Ident "y")

  context "binary operations and precedence (Pratt Parser)" $ do
    it "parses simple binary operations" $ do
      parse expr "" "a + b"
        `shouldParse` BinOp Add (Ident "a") (Ident "b")

    it "respects precedence: equality binds tighter than logical" $ do
      parse expr "" "a && b == c"
        `shouldParse` BinOp And (Ident "a") (BinOp Eq (Ident "b") (Ident "c"))

    it "respects precedence: math binds tighter than comparisons" $ do
      parse expr "" "a < b + c"
        `shouldParse` BinOp Lt (Ident "a") (BinOp Add (Ident "b") (Ident "c"))

    it "" $ do
      parse expr "" "a + b * c"
        `shouldParse` BinOp Add (Ident "a") (BinOp Mult (Ident "b") (Ident "c"))

parserSpec :: Spec
parserSpec = do
  describe "parser" $ do
    declSpec
    unOpSpec
    binOpSpec
    literalSpec
    exprSpec
