module Core.List exposing (..)

-- Trusted MicroElm source, not a stock Elm application module.
type List a
    = Nil
    | Cons a (List a)


infix right 5 (::) = cons


cons : a -> List a -> List a
cons head tail =
    Cons head tail
