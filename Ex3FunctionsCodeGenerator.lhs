> module Ex3FunctionsCodeGenerator where
> import Ex3FunctionsTypes
> import Data.List ((\\))

-----------------------------------------------------------
Solution for Compilers exercise 3

Paul Kelly  Imperial College London  2009
-----------------------------------------------------------

Fill in the gaps...

Part (1): translate function declaration

> transFunction (Defun fname paramname body)
>  = [Define fname] ++
>    transExp body (allRegs \\ [paramReg]) ++
>    [Ret]

Part (2): saving registers

> saveRegs regsNotInUse
>  = map (\r -> Mov (Reg r) Push) regsInUse
>  where 
>       regsInUse = allRegs \\ regsNotInUse

Part (3): translate expression (ie function body, perhaps including
function calls)

> transExp :: Exp -> [Register] -> [Instr]
> 
> transExp (Const x) (dst:rest) = [Mov (ImmNum x)(Reg dst)]
>
> transExp (Var str) (dst: rest) = [Mov (Reg paramReg)(Reg dst)]
>
> transExp (Plus e1 e2) r@(r1:r2:rest) = 
>   transExp e1 r ++ 
>   transExp e2 (r2:rest) ++ 
>   [Add (Reg r2) (Reg r1)]
>
> transExp (Minus e1 e2) r@(r1:r2:rest)
>   | weight e1 > weight e2 =
>        transExp e1 r ++ 
>        transExp e2 (r2:rest) ++ 
>        [Sub (Reg r2) (Reg r1)]
>   | otherwise = 
>        transExp e2 (r2:r1:rest) ++
>        transExp e1 (r1: rest) ++
>        [Sub (Reg r2) (Reg r1)]
>
> transExp (Apply fname e) regs@(r:rs) = 
>   saveRegs regs ++
>   transExp e regs ++ 
>   [Mov (Reg r) (Reg paramReg)] ++
>   [Jsr fname] ++
>   [Mov (Reg resultReg) (Reg r)] ++   
>   restoreRegs regs
>
> weight :: Exp -> Int
> weight (Const _) = 1
> weight (Var _) = 1
> weight (Plus e1 e2) = weight e1 + weight e2
> weight (Minus e1 e2) = max (weight e1) (weight e2) + 1
> weight (Apply _ e) = weight e 
>
> restoreRegs regsNotInUse
>  = foldr (\r acc -> acc ++ [Mov Pop (Reg r)]) [] regsInUse
>   where
>       regsInUse = allRegs \\ regsNotInUse
