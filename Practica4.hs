import Data.List

--Integrantes:
-- Emilio Bocanegra Paniagua
-- Juan Diego Hernández Becerril
-- Carrada Rodriguez Cristopher Emiliano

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
tvar (X n) = [n]
tvar Nat = []
tvar TBool = []
tvar (Arrow t1 t2) = tvar t1 `union` tvar t2

fresh :: [Type] -> Type
fresh xs = X (head [n | n <- [0..], n `notElem` used])
    where
        used = concatMap tvar xs

-- Funcion auxiliar para calcular S_nm entre dos contextos
joinCtxt :: Ctxt -> Ctxt -> Constraint
joinCtxt g1 g2 = [(t1, t2) | (x, t1) <- g1, (y, t2) <- g2, x == y]

rest :: [Type] -> Expr -> ([Type], Ctxt, Type, Constraint)
rest xs (Num _) = (xs, [], Nat, [])
rest xs (Bool _) = (xs, [], TBool, [])
rest xs (Var v) = (xs ++ [x], [(v, x)], x, [])
  where
    x = fresh xs

rest xs (Sum e1 e2) = (xs2, g1 ++ g2, Nat, r1 ++ r2 ++ s12 ++ [(t1, Nat), (t2, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    s12 = joinCtxt g1 g2

rest xs (Prod e1 e2) = (xs2, g1 ++ g2, Nat, r1 ++ r2 ++ s12 ++ [(t1, Nat), (t2, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    s12 = joinCtxt g1 g2

rest xs (Lt e1 e2) = (xs2, g1 ++ g2, TBool, r1 ++ r2 ++ s12 ++ [(t1, Nat), (t2, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    s12 = joinCtxt g1 g2

rest xs (Gt e1 e2) = (xs2, g1 ++ g2, TBool, r1 ++ r2 ++ s12 ++ [(t1, Nat), (t2, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    s12 = joinCtxt g1 g2

rest xs (Eq e1 e2) = (xs2, g1 ++ g2, TBool, r1 ++ r2 ++ s12 ++ [(t1, Nat), (t2, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    s12 = joinCtxt g1 g2

rest xs (Suc e) = (xs1, g1, Nat, r1 ++ [(t1, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e

rest xs (Pred e) = (xs1, g1, Nat, r1 ++ [(t1, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e

rest xs (Not e) = (xs1, g1, TBool, r1 ++ [(t1, TBool)])
  where
    (xs1, g1, t1, r1) = rest xs e

rest xs (IsZero e) = (xs1, g1, TBool, r1 ++ [(t1, Nat)])
  where
    (xs1, g1, t1, r1) = rest xs e

rest xs (If e1 e2 e3) = (xs3, g1 ++ g2 ++ g3, t2, r1 ++ r2 ++ r3 ++ s12 ++ s23 ++ s13 ++ [(t1, TBool), (t2, t3)])
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    (xs3, g3, t3, r3) = rest xs2 e3
    s12 = joinCtxt g1 g2
    s23 = joinCtxt g2 g3
    s13 = joinCtxt g1 g3

rest xs (Let var e1 e2) = (xs2, g1 ++ g2', t2, r1 ++ r2 ++ s12 ++ rVar)
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    g2'  = filter (\(y, _) -> y /= var) g2
    s12  = joinCtxt g1 g2'
    rVar = [(t1, t) | (y, t) <- g2, y == var]

rest xs (Fun arg e) =
  case lookup arg g of
    Just t1 -> (xs1, g', Arrow t1 t2, r)
    Nothing -> let t1 = fresh xs1 in (xs1 ++ [t1], g', Arrow t1 t2, r)
  where
    (xs1, g, t2, r) = rest xs e
    g' = filter (\(y, _) -> y /= arg) g

rest xs (App e1 e2) = (xs2 ++ [x], g1 ++ g2, x, [(t1, Arrow t2 x)] ++ s12 ++ r1 ++ r2)
  where
    (xs1, g1, t1, r1) = rest xs e1
    (xs2, g2, t2, r2) = rest xs1 e2
    x = fresh xs2
    s12 = joinCtxt g1 g2


-- Algoritmo de Unificacion

type Substitution = [(IDt , Type)]

subst :: Substitution -> Type -> Type
subst s (X n) = case lookup n s of
                  Just t  -> t
                  Nothing -> X n
subst _ Nat           = Nat
subst _ TBool         = TBool
subst s (Arrow t1 t2) = Arrow (subst s t1) (subst s t2)

comp :: Substitution -> Substitution -> Substitution
comp s1 s2 = [(x, subst s2 t) | (x, t) <- s1, subst s2 t /= X x]
             ++ [(y, t) | (y, t) <- s2, y `notElem` dom1]
  where
    dom1 = map fst s1

unif :: Constraint -> Substitution
unif [] = []
unif ((t1, t2):r)
  | t1 == t2 = unif r
unif ((X n, t):r)
  | n `elem` tvar t = error "Fail: no es posible satisfacer todas las restricciones"
  | otherwise       = comp s (unif [(subst s a, subst s b) | (a, b) <- r])
  where
    s = [(n, t)]
unif ((t, X n):r) = unif ((X n, t):r)
unif ((Arrow s1 s2, Arrow t1 t2):r) = unif ((s1, t1):(s2, t2):r)
unif _ = error "Fail: no es posible satisfacer todas las restricciones"

-- Inferencia de tipos

infer :: Expr -> (Ctxt, Type)
infer e = length mu `seq` (nub [(x, subst mu tx) | (x, tx) <- ctxt], subst mu t)
  where
    (_, ctxt, t, cnst) = rest [] e
    mu = unif cnst
