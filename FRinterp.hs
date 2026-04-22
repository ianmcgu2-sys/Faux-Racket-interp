type Environment = [(String, Val)]

data Val = Closure Environment String Exp 
         | Num Int
        deriving Show

data Exp = Fun String Exp
         | App Exp Exp
         | With (String, Exp) Exp 
         | Var String
         | Lit Int
         | Bin Op Exp Exp
        deriving Show

data Op  = Add | Mult deriving Show


interp :: Exp -> Val
interp = interp' []


interp' :: Environment -> Exp -> Val
interp' env (Fun par bdy)         = Closure env par bdy
interp' env (With (var, exp) bdy) = interp' env (App (Fun var bdy) exp)
interp' env (App fn arg)          = interp' ((par, pval):fenv) fbdy
  where 
    pval = interp' env arg 
    Closure fenv par fbdy = interp' env fn
interp' env (Bin op x y)          = Num ((opTrans op) x' y')
  where
    Num x' = interp' env x
    Num y' = interp' env y
interp' env (Var x) = findVal env x
interp' env (Lit x) = Num x