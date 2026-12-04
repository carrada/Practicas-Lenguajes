import Data.List

--Integrantes:
-- Cristopher Emiliano Carrada Rodriguez
--

type ID = String
data Expr = Num Int | Var ID | Bool Bool
            | Sum Expr Expr | Prod Expr Expr
            | Suc Expr | Pred Expr
            | Not Expr | IsZero Expr
            | If Expr Expr Expr
            | Lt Expr Expr | Gt Expr Expr | Eq Expr Expr
            | Let ID Expr Expr
            | Fun ID Expr | App Expr Expr
            deriving (Eq, Show)


type IDt = Int

data Type = X IDt | Nat | TBool | Arrow Type Type deriving (Eq, Show)

type Ctxt = [( ID , Type ) ]

type Constraint = [( Type , Type ) ]


-- Tipos con Restriccion

tvar :: Type -> [IDt]
tvar (X n)         = [n]
tvar Nat           = []
tvar TBool          = []
tvar (Arrow t1 t2) = tvar t1 `union` tvar t2
{-
fresh :: [Type] -> Type

rest :: [Type] -> Expr -> ([Type], Ctxt, Type, Constraint)
rest xs (Num n) =
rest xs (Bool b) =
rest xs (Var id) =
rest xs (Sum e1 e2) =
rest xs (Prod e1 e2) =
rest xs (Lt e1 e2) =
rest xs (Gt e1 e2) =
rest xs (Eq e1 e2) =
rest xs (Suc e) =
rest xs (Pred e) =
rest xs (Not e) =
rest xs (IsZero e) =
rest xs (If e1 e2 e3) =
rest xs (Let var e1 e2) =
rest xs (Fun arg e) =
rest xs (App e1 e2) =

-- Algoritmo de Unificacion

type Substitution = [(IDt , Type)]


subst :: Substitution -> Type -> Type

comp :: Substitution -> Substitution -> Substitution

unif :: Constraint -> Substitution

-}

-- Inferencia de tipos

infer :: Expr -> ( Ctxt , Type )
infer e = (nub [(x, subst mu tx) | (x, tx) <- ctxt], subst mu t)
  where
    (_, ctxt, t, cnst) = rest [] e
    mu = unif cnst
