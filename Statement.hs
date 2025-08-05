module Statement(T, parse, toString, fromString, exec,shw,shwmulti) where
import Prelude hiding (return, fail)

import Parser hiding (T)
import qualified Dictionary
import qualified Expr
type T = Statement
data Statement =
    Assignment String Expr.T
    | Skip
    | Begin [Statement]
    | If Expr.T Statement Statement
    | While Expr.T Statement
    | Read String
    | Write Expr.T
    | Repeat Statement Expr.T
    deriving Show

repeatStatement = 
    (accept "repeat" -# parse #- require "until") # Expr.parse #- require ";">-> buildRepeat
buildRepeat (statement,expr) = Repeat statement expr

assignment = word #- accept ":=" # Expr.parse #- require ";" >-> buildAss
buildAss (v, e) = Assignment v e

ifStatement = (accept "if") -# Expr.parse # (require "then" -# parse ) # (require "else" -# parse) >-> buildIf
buildIf((cond,statement1),statement2) = If cond statement1 statement2

skipStatement = accept "skip;" >-> buildSkip
buildSkip _= Skip

beginStatement = accept "begin" -# iter parse #-require "end" >-> buildBegin
buildBegin a = Begin a

whileStatement = accept "while" -# Expr.parse #- require "do" # parse >-> buildWhile
buildWhile (expr,stuff) = While expr stuff

readStatement = accept "read" -# word #- require ";" >-> buildRead
buildRead a = Read a 

writeStatement = accept "write" -# Expr.parse #- require ";" >-> buildWrite
buildWrite a = Write a

-- exec :: [T] -> Dictionary.T String Integer -> [Integer] -> Int -> [Integer]
-- exec (Repeat statement expr:stmts) dict _ input = exec statement

exec :: [T] -> Dictionary.T String Integer -> [Integer] -> [Integer]
exec [] _ _ = []
exec (Repeat statement cond:stmts) dict input = 
    if (Expr.value cond dict)<1 then exec (statement:Repeat statement cond:stmts) dict input
    else exec (statement:stmts) dict input
    -- exec (statement:While cond statement:stmts) dict input

exec (Assignment var expr: stmts) dict input =
    exec stmts newdict input 
    where 
        newdict = Dictionary.insert(var,val) dict
        val = Expr.value expr dict

exec (If cond thenStmts elseStmts: stmts) dict input = 
    if (Expr.value cond dict)>0 
    then exec (thenStmts: stmts) dict input
    else exec (elseStmts: stmts) dict input
exec (While cond thenStmts: stmts) dict input =
    if (Expr.value cond dict) >0
        then exec (thenStmts: While cond thenStmts: stmts) dict input
        else exec (stmts) dict input
exec (Skip: stmts) dict input = exec (stmts) dict input
-- exec (Begin (x):stmts) dict input = exec (stmts) dict input
-- exec (Begin (x:xs): stmts) dict input = exec (x: Begin (xs): stmts) dict input
exec (Begin stmtList:stmts) dict input = exec (stmtList ++ stmts) dict input

exec (Read var:stmts) dict (i:input) = 
    exec stmts newdict input
    where newdict = Dictionary.insert (var, i) dict

exec (Write expr:stmts) dict input =
    Expr.value expr dict : exec stmts dict input

-- ToString function in Expr.hs
-- shw :: Int -> Expr -> String
-- shw prec (Num n) = show n
-- shw prec (Var v) = v
-- shw prec (Add t u) = parens (prec>5) (shw 5 t ++ "+" ++ shw 5 u)
-- shw prec (Sub t u) = parens (prec>5) (shw 5 t ++ "-" ++ shw 6 u)
-- shw prec (Mul t u) = parens (prec>6) (shw 6 t ++ "*" ++ shw 6 u)
-- shw prec (Div t u) = parens (prec>6) (shw 6 t ++ "/" ++ shw 7 u)


--   Assignment String Expr.T
--     | Skip
--     | Begin [Statement]
--     | If Expr.T Statement Statement
--     | While Expr.T Statement
--     | Read String
--     | Write Expr.T
--     deriving Show
-- indent :: Int -> String -> String
-- indent _ str = str
-- indent 1 str = "   " ++ str
-- indent 2 str = "      " ++ str
shwmulti :: [Statement] -> String
shwmulti [] = ""
shwmulti (x:xs) = shw x ++ shwmulti xs
    
shw :: Statement -> String
shw (Repeat statement expr) = "repeat \n" ++ shw statement ++ "\nuntil " ++ Expr.toString expr ++";\n"
shw (Assignment str expr) =str ++" := "++ Expr.toString expr ++"\n"
shw (Skip) =  "skip;\n"
shw (Begin statements) = "begin\n" ++ (shwmulti statements) ++ "end"
shw (If expr statement1 statement2) = 
    "if " ++ Expr.toString expr ++ " then \n" ++ (shw statement1) ++ "else\n" ++ (shw statement2)
shw (While expr statement) = "while " ++ Expr.toString expr ++ " do\n" ++ shw statement ++"\n"
shw (Read str) = "read " ++ str ++";\n"
shw (Write expr) = "write " ++ Expr.toString expr ++ ";\n"


instance Parse Statement where
  parse = repeatStatement ! assignment ! ifStatement ! skipStatement ! 
    beginStatement ! whileStatement ! readStatement ! writeStatement
  toString = shw
