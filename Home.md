#
* -- binomial coefficients recc ?
* -- bin search left most right most ?
* -- fibs with fix combinator

# Haskell compiler
* https://www.aosabook.org/en/ghc.html
* https://gitlab.haskell.org/ghc/ghc/-/wikis/home
* https://www.aosabook.org/en/llvm.html
* https://www.youtube.com/results?search_query=stack+based+machine
* https://www.youtube.com/watch?v=uR_VzYxvbxg&t=2643s
* https://www.youtube.com/c/DmitrySoshnikov-education/playlists
* https://www.youtube.com/watch?v=bhhE2DxbrJM&t=176s

# Type Level Programming
* https://lexi-lambda.github.io/blog/2021/03/25/an-introduction-to-typeclass-metaprogramming/
* https://www.youtube.com/watch?v=VAvuxX_nLiQ&list=PLNLIbsKl8RYmu_NaSvpvj74MPy8qZSNd8&index=16

# Parsing with Haskell

* https://www.youtube.com/watch?v=l28-vOAMKrQ&list=PLd7QXkfmSY7ZLJBy3RpX_ZXjeHg4lvOge&index=12
* https://www.youtube.com/playlist?list=PLNLIbsKl8RYmu_NaSvpvj74MPy8qZSNd8
* https://www.youtube.com/watch?v=Cy4jNMNWMFg
* https://www.youtube.com/watch?v=LeoDCiu_GB0
* https://www.youtube.com/watch?v=N9RUqGYuGfw&t=3851s
* https://www.youtube.com/watch?v=dDtZLm7HIJs
* https://www.youtube.com/playlist?list=PLF1Z-APd9zK5uFc8FKr_di9bfsYv8-lbc
* https://www.youtube.com/watch?v=PJGz-8jDeIs&list=PLF1Z-APd9zK5uFc8FKr_di9bfsYv8-lbc&index=13
* https://www.youtube.com/watch?v=jWS7AMBXGkU&list=PLF1Z-APd9zK5uFc8FKr_di9bfsYv8-lbc&index=18&t=76s

# Concurrency
- http://www.dabeaz.com/coroutines/
- http://www.dabeaz.com/finalgenerator/index.html

# Control flow 
- Continuation-passing style: https://en.wikipedia.org/wiki/Continuation-passing_style
- Direct style: https://en.wikipedia.org/wiki/Direct_style
- if, else, while, etc...
- pattern matching: https://en.wikipedia.org/wiki/Pattern_matching
- Control flow graph: https://en.wikipedia.org/wiki/Control_flow_graph
- try/except/finally (In the Python world, using exceptions for flow control is common and normal.)
- monads

# Functional Programming
In a functional program, input flows through a set of functions. Each function operates on its input and produces some output. Functional style discourages functions with side effects that modify internal state or make other changes that aren’t visible in the function’s return value. Functions that have no side effects at all are called purely functional. Avoiding side effects means not using data structures that get updated as a program runs; every function’s output must only depend on its input.
https://docs.python.org/2/howto/functional.html

# Monads
monad - It's a specific way of chaining operations together.

So the bind function is like a semicolon; it separates the steps in a process. The bind function's job is to take the output from the previous step, and feed it into the next step.

A monad is a datatype that has two operations: »= (aka bind) and return (aka unit). return takes an arbitrary value and creates an instance of the monad with it. »= takes an instance of the monad and maps a function over it.

You can make a monad where calculations can be paused, so you can pause your program, go in and tinker with internal state data, and then resume it.

So, a monad is simply a control flow construct. A better phrase to replace monad would be 'control type'.

f you're using an imperative language, and you write some expressions in order, the code ALWAYS runs exactly in that order.

And in the simple case, when you use a monad, it feels the same — you define a list of expressions that happen in order. Except that, depending on which monad you use, your code might run in order (like in IO monad), in parallel over several items at once (like in the List monad), it might halt partway through (like in the Maybe monad), it might pause partway through to be resumed later (like in a Resumption monad), it might rewind and start from the beginning (like in a Transaction monad), or it might rewind partway to try other options (like in a Logic monad).

And because monads are polymorphic, it's possible to run the same code in different monads, depending on your needs.

Plus, in some cases, it's possible to combine monads together (with monad transformers) to get multiple features at the same time.

A monad is a way of combining computations together that share a common context. It is like building a network of pipes. When constructing the network, there is no data flowing through it. But when I have finished piecing all the bits together with 'bind' and 'return' then I invoke something like runMyMonad monad data and the data flows through the pipes.

In practice, monad is a custom implementation of function composition operator that takes care of side effects and incompatible input and return values (for chaining).


```haskell
import Control.Monad

import qualified Data.Vector.Mutable as MV
import qualified Data.Vector as V
import Control.Monad
import Debug.Trace

-- preprocessing O(n*log n) | sparse table | ranges size power of 2
-- query O(1)

-- a is init array
-- f [i,k] = min ( a[i,i+2^k] )
-- f [i,k] = min (f [i,k-1], f [i+2^(k-1),k-1])
-- m (l,r) = min (f (l,k'), f (r-2^k'+1,k')) where k' = log (r-l)

--prep :: [Int] -> IO (MV.IOVector Int)
indx l i k = k*l+i

prep l = do 
          v <- MV.new $ (length l)*(mk+1)          
          forM ps (act v)
          return v
          --print mvec
          v1 <- V.freeze v
          --print v1
          return v1
         where 
            act v (k,i) | k == 0 = do MV.write v (ind i k) (iv V.! (ind i 0))
                        | otherwise = do
                                        p1 <- MV.read v (ind i (k-1)) 
                                        p2 <- MV.read v (ind i' (k-1))
                                        MV.write v (ind i k) (min p1 p2)
                                        where
                                          i' = i + 2^(k-1)

            mk = log2 (length l)
            ps = do {k <- [0..mk];i <- [0..(length l)-1];return (k,i)}
            iv = V.fromList l
            ind = indx (length l)
            


log2 :: Int -> Int
log2 n = floor ( logBase 2 (fromIntegral n))

rmq :: (V.Vector Int) -> Int -> Int -> Int -> IO Int
rmq v arr_l l r = do
                --print "start ex wpv"
                --v <- wpv
                --print "done"
                --print "start log calc"
                let k' = log2 (r-l+1)
                let i' = (r-2^k'+1)
                --print "done"
                let mp1 = v V.! (indx arr_l l k')
                let mp2 = v V.! (indx arr_l i' k')
                return $ min mp1 mp2
               --where 
                  --i' = (r-2^k'+1)
                  --k' = log2 (r-l+1)
           

```


