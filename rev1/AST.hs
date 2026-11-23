module AST where

type Id = String
type Variable = String

type Decllist = [Decl]
type IntExp = DoubleExp

data Program = Program [Decl] [Asig] Comm deriving (Show, Eq)

data Decl = DeclConector Id
          | DeclEslinga  Id
          | DeclCarga    Id
            deriving (Show, Eq)

data Asig = Asig Id Tipo deriving (Show, Eq)

data Tipo = Gancho    DoubleExp
          | Grillete  DoubleExp
          | Percha    DoubleExp
          | Cadena    DoubleExp
          | Sintetica DoubleExp
          | TipoExpr  DoubleExp
            deriving (Show, Eq)

data Comm = Connect Variable [Rama]
          | Draw
          | Skip
          | Let Variable IntExp
          | Each [Variable] Tipo
          | Seq Comm Comm
          | Cond BoolExp Comm Comm
          | Repeat Comm BoolExp
          deriving (Show, Eq)

data Rama = R Enlace Variable [Rama]
          | Rc Variable Variable
          deriving (Show, Eq)

data Enlace = En Variable
            | SinEslinga
            deriving (Show, Eq)

data BoolExp = BTrue
             | BFalse
             | Eq DoubleExp DoubleExp
             | Lt DoubleExp DoubleExp
             | Gt DoubleExp DoubleExp
             | And BoolExp BoolExp
             | Or BoolExp BoolExp
             | Not BoolExp
             deriving (Show, Eq)

data DoubleExp = Const Double
            | Var Variable
            | UMinus DoubleExp
            | Plus DoubleExp DoubleExp
            | Minus DoubleExp DoubleExp
            | Times DoubleExp DoubleExp
            | Div DoubleExp DoubleExp
            deriving (Show, Eq)