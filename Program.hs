module Program(Q, parse, fromString, toString, exec) where
import Parser hiding (T)
import qualified Statement
import qualified Dictionary
import Prelude hiding (return, fail)

newtype Q = Program [Statement.T] deriving Show

-- newtype MyProgram = Test [Statement.T]
parseProgram = iter Statement.parse >-> buildProgram
buildProgram stmts = Program stmts


shwP :: Q -> String
shwP (Program prog) = Statement.shwmulti prog
instance Parse Q where
  parse = parseProgram
  toString = shwP

exec :: Q -> [Integer] -> [Integer]
exec (Program prog) input = Statement.exec prog dict input
  where dict = Dictionary.empty




-- --   Assignment String Expr.T
-- --     | Skip
-- --     | Begin [Statement]
-- --     | If Expr.T Statement Statement
-- --     | While Expr.T Statement
-- --     | Read String
-- --     | Write Expr.T
-- --     deriving Show
-- shwmulti :: [Statement] -> String
-- shwmulti [] = ""
-- shwmulti (x:xs) = shw x ++ shwmulti xs
-- shw :: Statement -> String
-- shw (Assignment str expr) = show str ++ Expr.shw 0 expr ++"\n"
-- shw (Skip) =  "skip;\n"
-- shw (Begin statements) = "begin\n" ++ shwmulti statements ++ "end\n"
-- shw (If expr statement1 statement2) = 
--     "if" ++ Expr.shw 0 expr ++ "then \n" ++ shw statement1 ++ "else\n" ++ shw statement2 ++"\n"
-- shw (While expr statement) = "while" ++ Expr.shw 0 expr ++ "do\n" ++ shw statement ++"\n"
-- shw (Read str) = "read" ++ show str ++";\n"
-- shw (Write expr) = "write" ++ Expr.shw 0 expr ++ ";\n"
             

-- exec (x:xs) dict input= 
  -- exec = error "sda"
-- exec = error "Program.exec not implemented"
-- exec (Program prog) input = Statement.exec prog dict input
--     where dict = Dictionary.empty