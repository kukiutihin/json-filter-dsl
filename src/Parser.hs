{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Parser
where

import Ast
import Control.Applicative (Alternative, liftA3)
import Control.Monad (void)
import Data.Int (Int8)
import Data.Maybe (fromMaybe)
import Data.Text (Text, pack)
import Data.Void (Void)
import Text.Megaparsec (MonadParsec (eof, label, lookAhead, try), Parsec, choice, many, manyTill, sepBy, sepBy1, (<?>), (<|>))
import Text.Megaparsec.Char (alphaNumChar, char, lowerChar, space, space1, string, upperChar)
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void Text

file :: Parser File
file = sc *> many decl <* eof

decl :: Parser Decl
decl =
  label "top level declaration (type or variable)" $
    lexeme $
      DeclType
        <$> declType
          <|> (liftA2 DeclBinding isOut declBinding)

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "--") (L.skipBlockComment "-#" "#-")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

lchar :: Char -> Parser Char
lchar = lexeme . char

isOut :: Parser Out
isOut = lexeme $ string "out" *> return True <|> return False

-- (a..z_){a..zA..Z0..9_}
lowercase :: Parser Identifier
lowercase = label "identifier" $ lexeme $ do
  first <- lowerChar <|> char '_'
  rest <- many (alphaNumChar <|> char '_')
  return $ pack (first : rest)

-- (A..Z){a..zA..Z0..9}
capital :: Parser Identifier
capital = label "identifier" $ lexeme $ do
  first <- upperChar
  rest <- many alphaNumChar
  return $ pack (first : rest)

-- type Ident = (RecordType | EnumType)
declType :: Parser TypeDeclaration
declType = do
  void $ lexeme (string "type" <* space)
  id' <- capital
  void $ lexeme (char '=')
  RecordType id' <$> recordType <|> (EnumType id' <$> enumType)

-- '{'fields'}'
recordType :: Parser RecordT
recordType = RecordT <$> (lchar '{' *> fields <* lchar '}')

-- [field {, field}]
fields :: Parser Fields
fields = sepBy field (lchar ',')

-- ident: Type
field :: Parser Field
field = label "field declaration" $ liftA2 Field (lowercase <* lchar ':') typ

typ :: Parser Type
typ = label "type" $ Prim <$> prim <|> (UserDefined <$> capital)

prim :: Parser Primitive
prim =
  lexeme $
    choice
      [ IntT <$ string "Int"
      , FloatT <$ string "Float"
      , StrT <$ string "Str"
      , ArrayT <$> array
      , BoolT <$ string "Bool"
      ]

-- [Type], where type can be another array type
array :: Parser Type
array = lchar '[' *> typ <* lchar ']'

enumType :: Parser EnumT
enumType = EnumT <$> ctors

-- Ctor{|Ctor}
ctors :: Parser Ctors
ctors = sepBy1 ctor (lchar '|')

-- Ident | Ident(strLit)
ctor :: Parser Ctor
ctor = lexeme $ liftA2 Ctor capital description
 where
  description = optional $ lchar '(' *> (lexeme strLit <?> "description") <* lchar ')'

optional :: (Alternative f) => f a -> f (Maybe a)
optional f = Just <$> f <|> (pure Nothing)

maybeToList :: Maybe [a] -> [a]
maybeToList = fromMaybe []

-- (ident | ident(params)) = expr
declBinding :: Parser Binding
declBinding =
  liftA3
    Binding
    lowercase
    (maybeToList <$> optional parenParams)
    (lexeme (char '=') *> expr)
 where
  parenParams = lchar '(' *> params <* lchar ')'

-- [ident{,ident}]
params :: Parser Params
params = label "parameter" $ sepBy lowercase (lchar ',')

-- ".."
strLit :: Parser StrLit
strLit = char '"' *> (pack <$> manyTill L.charLiteral (char '"'))

literal :: Parser Literal
literal =
  choice
    [ FloatL <$> try L.float
    , IntL <$> L.decimal
    , StrL <$> strLit
    , TrueL <$ (string "True")
    , FalseL <$ (string "False")
    ]

-- Ident({args})
call :: Parser Expr
call = liftA2 Call lowercase (lchar '(' *> args <* lchar ')')

-- [expr{,expr}]
args :: Parser Args
args = sepBy expr (lchar ',')

unop :: Parser UnOp
unop = Negate <$ char '!'

-- T | (T{,T})
types :: Parser Types
types = (: []) <$> typ <|> parenTypes
 where
  parenTypes = label "type list" $ char '(' *> (sepBy1 typ $ lchar ',') <* char ')'

expr :: Parser Expr
expr = exprBp 0

infxPower :: BinOp -> (Int8, Int8)
infxPower = \case
  Or -> (1, 2)
  Concat -> (1, 2)
  And -> (3, 4)
  Eq -> (5, 6)
  NEq -> (5, 6)
  Lt -> (7, 8)
  Le -> (7, 8)
  Gt -> (7, 8)
  Ge -> (7, 8)
  Add -> (9, 10)
  Sub -> (9, 10)
  Rem -> (9, 10)
  Div -> (11, 12)
  Mult -> (11, 12)

prefxPower :: UnOp -> ((), Int8)
prefxPower = \case
  Negate -> ((), 14)

binOp :: Parser BinOp
binOp =
  lexeme $
    choice
      [ And <$ string "&&"
      , Or <$ string "||"
      , Eq <$ string "=="
      , Le <$ (try $ string "<=")
      , Lt <$ string "<"
      , Ge <$ (try $ string ">=")
      , Gt <$ string ">"
      , Concat <$ (try $ string "++")
      , Add <$ string "+"
      , Rem <$ string "%"
      , Div <$ string "/"
      , Sub <$ string "-"
      , Mult <$ string "*"
      , NEq <$ (try $ string "!=")
      ]

exprBp :: Int8 -> Parser Expr
exprBp minBp = do
  lhs <-
    lexeme $
      choice
        [ Literal <$> try literal
        , try call
        , try $ liftA2 Anno lowercase (lchar '@' *> types) -- var @ SomeType or var @ [ST1, ST2]
        , ParenExpr <$> (char '(' *> expr <* char ')')
        , Ident <$> lowercase
        , do
            op <- unop
            let ((), rBp) = prefxPower op
            (UnOp op) <$> exprBp rBp
        ]
  go lhs
 where
  go lhs = do
    op' <- optional $ lookAhead binOp
    case op' of
      Nothing -> return lhs
      Just op -> do
        let (lBp, rBp) = infxPower op
        if lBp < minBp
          then return lhs
          else do
            _ <- binOp
            rhs <- exprBp rBp
            go $ BinOp op lhs rhs
