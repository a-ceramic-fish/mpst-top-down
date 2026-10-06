import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map
import System.Environment
import System.Exit

-- Global Type Syntax
data Global varType roleType labelType = End 
                                       | RecVar varType
                                       | Rec varType (Global varType roleType labelType)
                                       | Comm roleType roleType [(labelType, Global varType roleType labelType)]
                                       | Par (Global varType roleType labelType) (Global varType roleType labelType)
    deriving (Eq, Show, Ord)
    
data NiceString = N String
    deriving (Eq, Ord)

instance Show NiceString where
    show (N xs) = xs

complexity :: Global v r l -> Int
complexity = complexity' id

complexity' :: (Int -> Int) -> Global v r l -> Int
complexity' cont End = cont 1
complexity' cont (RecVar _) = cont 1
complexity' cont (Rec _ g) = complexity' cont g
complexity' cont (Comm _ _ []) = cont 1
complexity' cont (Comm l r ((_,g):xs)) = complexity' (\n -> complexity' (\m -> cont (m+n)) (Comm l r xs)) g
complexity' cont (Par l r) = complexity' (\n -> complexity' (\m -> cont (n+m)) r) l

-- For substitute g1 g2 t, we assert that the free variables of g2 are not bound where t occurs in g1
substitute :: (Eq v) => Global v r l -> Global v r l -> v -> Global v r l
substitute End _ _ = End
substitute (RecVar t1) g2 t2 = if t1 == t2 then g2 else RecVar t1
substitute (Rec t1 g1) g2 t2 = if t1 == t2 then Rec t1 g1 else (Rec t1 (substitute g1 g2 t2))
substitute (Comm p q xs) g2 t2 = Comm p q [(l,substitute g g2 t2) | (l,g) <- xs]

unfold :: (Eq v) => Global v r l -> Global v r l
unfold (Rec t g) = unfold (substitute g (Rec t g) t)
unfold g = g

-- interlace' g1 g2 f produces a global type with no parallel composition where the head alternates between g1 and g2,
-- assuming that RecVar (g1',g2') is bound to a type with the semantics of Par g1 g2
-- and that g1 g2 are closed and have no parallel composition
interlace' :: (Ord v, Ord r, Ord l) => Global v r l ->
             Global v r l ->
             Set (Global v r l, Global v r l) ->
             (Global (Global v r l, Global v r l) r l, Set (Global v r l, Global v r l))
interlace' g1 g2 f = if Set.member (g1,g2) f then (RecVar (g1,g2), Set.singleton (g1,g2))
                    else let g1' = unfold g1 in case g1' of
                        End -> let g2' = unfold g2 in
                                   if g2' == End then (End, Set.empty)
                                   else interlace' g2 g1 f
                        Comm p q xs -> let f' = Set.insert (g1,g2) f
                                           xss = map (\(l,(g,ts))->((l,g),ts)) (map (\(l,g) -> (l,interlace' g2 g f')) xs)
                                           ys = map fst xss
                                           ts = Set.unions (map snd xss) in
                                       if Set.member (g1,g2) ts then 
                                           (Rec (g1,g2) (Comm p q ys), Set.delete (g1, g2) ts)
                                       else (Comm p q ys, ts)
                                       
-- enumerates recursive variables in order of appearence and replaces them with integers
enumerateRecVar :: (Ord v) => Global v r l -> Global Int r l
enumerateRecVar g = enumerateRecVar' g Map.empty 0

enumerateRecVar' :: (Ord v) => Global v r l -> Map v Int -> Int -> Global Int r l
enumerateRecVar' End _ _ = End
enumerateRecVar' (RecVar t) m _ = RecVar (m Map.! t)
enumerateRecVar' (Rec t g) m n = let q = Map.lookup t m in case q of
                                    Just t' -> Rec t' (enumerateRecVar' g m n)
                                    Nothing -> Rec n (enumerateRecVar' g (Map.insert t n m) (n+1))
enumerateRecVar' (Comm p q xs) m n = Comm p q (map (\(l,g)->(l, enumerateRecVar' g m n )) xs)
enumerateRecVar' (Par l r) m n = Par (enumerateRecVar' l m n) (enumerateRecVar' r m n)

interlace :: (Ord v, Ord r, Ord l) => Global v r l ->
             Global v r l ->
             Global Int r l
interlace g1 g2 = enumerateRecVar(fst(interlace' g1 g2 Set.empty))

-- serialises a global type by acting recursivelty and interlacing parallel compositions
serial :: (Ord v, Ord r, Ord l) => Global v r l -> Global Int r l
serial g = serial' (enumerateRecVar g)

serial' :: (Ord r, Ord l) => Global Int r l -> Global Int r l
serial' End = End
serial' (RecVar n) = RecVar n
serial' (Rec n g) = Rec n (serial' g)
serial' (Comm p q xs) = Comm p q (map (\(l,g)->(l,serial' g)) xs)
serial' (Par l r) = interlace (serial' l) (serial' r)

-- converts global types to our latex representation

indentSize = 4

toLatex :: (Show v, Show r, Show l) => Global v r l -> String
toLatex g = toLatex' g 0

toLatex' :: (Show v, Show r, Show l) => Global v r l -> Int -> String
toLatex' End n = spaces n ++ "\\gtEnd"
toLatex' (RecVar t) n = let str = show t in spaces n ++ "\\gtRecVar"++(if length str == 0 then "" else ("[" ++ str ++ "]"))
toLatex' (Rec t g) n = let str = show t in 
                            spaces n ++ "\\gtRec{\\gtRecVar"++
                            (if length str == 0 then ""
                            else ("[" ++ str ++ "]"))
                            ++ "}\n" ++
                            spaces n ++"{\n" ++ toLatex' g (n+1) ++ "\n" ++ spaces n ++ "}"
toLatex' (Par l r) n = spaces n ++ "\\gtPar{\n"++ toLatex' l (n+1) ++ "\n" ++ spaces n ++ "}\n"++spaces n ++"{\n" ++ toLatex' r (n+1) ++ "\n"++spaces n++"}"
toLatex' (Comm p q xs) n | length xs == 1 = spaces n ++ "\\gtCommSingle{\\roleFmt{" ++ show p ++ "}}{\\roleFmt{" ++ show q ++ "}}{"++ show (fst (head xs))++"}{}\n"++spaces n++"{\n"++toLatex' (snd (head xs)) (n+1)++"\n"++ spaces n ++"}"
                        | length xs > 1  = spaces n ++ "\\gtCommRaw{\\roleFmt{" ++ show p ++ "}}{\\roleFmt{" ++ show q ++ "}}\n"++spaces n ++"{\n"++spaces n++"\\begin{array}{l}\n" ++ toLatexChoices xs (n+1)++ "\n"++spaces n ++ "\\end{array}\n"++spaces n++"}"

toLatexChoices :: (Show v, Show r, Show l) => [(l, Global v r l)] -> Int -> String
toLatexChoices [(label, g)] n = spaces n ++ "\\gtCommChoice{" ++ show label ++ "}{}\n"++spaces n++"{\n" ++ toLatex' g (n+1) ++ "\n"++spaces n++"}"
toLatexChoices ((label, g):xs) n = spaces n ++ "\\gtCommChoice{" ++ show label ++ "}{}\n"++spaces n ++"{\n" ++ toLatex' g (n+1) ++ "\n"++spaces n++"}\n"++spaces n ++"\\\\\n" ++ toLatexChoices xs n

spaces :: Int -> String
spaces n = take (4*n) (repeat ' ')

-- example of interlacing difficult case

basicG :: Int -> Global Int Int NiceString
basicG n = Rec 0 (Comm (2*n) (2*n+1) [(N "loop",RecVar 0),(N "stop",End)])

interBad' :: r -> r -> Int -> Int -> Global Int r (Int,Int)
interBad' p q b 0 = RecVar 0
interBad' p q b n = let g = interBad' p q b (n-1) in Comm p q [((i,n),g) | i <- [1..b]]

interBad :: r -> r -> Int -> Int -> Global Int r (Int, Int)
interBad p q b n = Rec 0 (interBad' p q b n)

-- takes an integer > 0 and two distinct primes
interBadCompare :: Int -> Int -> Int -> String
interBadCompare b p q | b > 0 = let   g1 = interBad 'a' 'b' b p
                                      g2 = interBad 'c' 'd' b q
                                      g3 = interlace g1 g2
                                      n1 = floor (fromIntegral (b^(p+1)-1) / fromIntegral (b-1))
                                      n2 = floor (fromIntegral (b^(q+1)-1) / fromIntegral (b-1))
                                      n3 = floor (fromIntegral (b^(2*p*q+1)-1) / fromIntegral (b-1))
                                      c1 = complexity g1
                                      c2 = complexity g2
                                      c3 = complexity g3
                                  in
                                      "The predicted sizes and the actual size of G_" ++
                                      show p ++
                                      ", G_"++
                                      show q ++
                                      ", and inter(G_" ++
                                      show p ++
                                      ", G_"++
                                      show q ++
                                      ", \\emptyset) are " ++
                                      show (n1,n2,n3,c1,c2,c3)