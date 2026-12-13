module MicroElm.Decimal exposing (bits)

import Wasm.Core.Bytes exposing (Word64)


{-| Convert a grammar-checked decimal literal without using the host's Float
parser. Keep the coefficient exact until the single binary64 rounding step.
-}
bits : String -> Word64
bits literal =
    let
        negative =
            String.startsWith "-" literal

        magnitude =
            if negative then
                String.dropLeft 1 literal

            else
                literal

        ( mantissa, exponent ) =
            case String.split "e" (String.replace "E" "e" magnitude) of
                value :: power :: _ ->
                    ( value, readExponent power )

                _ ->
                    ( magnitude, 0 )

        ( digits, places ) =
            case String.split "." mantissa of
                whole :: fraction :: _ ->
                    ( whole ++ fraction, String.length fraction )

                _ ->
                    ( mantissa, 0 )

        significant =
            stripZeros (String.toList digits)

        order =
            List.length significant + exponent - places - 1

        sign =
            if negative then
                2147483648

            else
                0
    in
    if List.isEmpty significant || order < -324 then
        { high = sign, low = 0 }

    else if order > 308 then
        { high = sign + 2146435072, low = 0 }

    else
        let
            -- Every binary64 rounding midpoint is an odd integer of at most
            -- 54 bits times a power of two (at least -1075). Its terminating
            -- decimal has fewer than 800 significant digits. Beyond that,
            -- only whether the remaining digits are nonzero matters.
            kept =
                List.take 800 significant

            sticky =
                List.any (\c -> c /= '0') (List.drop 800 significant)

            scale =
                order + 1 - List.length kept

            coefficient =
                List.foldl (\c acc -> multiplyAdd 10 (Char.toCode c - 48) acc) [] kept

            -- 10^scale = 5^scale * 2^scale. For negative powers, instead
            -- shift the numerator before dividing by 10, retaining a guard
            -- bit even for the smallest subnormal.
            ( limbs, shift, remainder ) =
                if scale < 0 then
                    let
                        padding =
                            (0 - scale + 3) // 4 + 4
                    in
                    divideDecimal (0 - scale) (List.reverse coefficient ++ List.repeat padding 0) False
                        |> (\( quotient, rest ) -> ( List.reverse quotient, 0 - 16 * padding, rest ))

                else
                    ( timesFive scale coefficient, scale, False )
        in
        pack sign shift (sticky || remainder) (List.foldl prependBits [] limbs)


stripZeros : List Char -> List Char
stripZeros chars =
    case chars of
        '0' :: rest ->
            stripZeros rest

        _ ->
            chars


readExponent : String -> Int
readExponent text =
    let
        step c n =
            if Char.isDigit c && n < 100000000 then
                n * 10 + Char.toCode c - 48

            else
                n

        value =
            String.foldl step 0 text
    in
    if String.startsWith "-" text then
        0 - value

    else
        value


-- Base 65536 keeps every product and division below signed 32-bit limits
-- in both stock Elm's (//) and the self-hosted compiler.
multiplyAdd : Int -> Int -> List Int -> List Int
multiplyAdd factor carry limbs =
    case limbs of
        [] ->
            if carry == 0 then
                []

            else
                [ carry ]

        x :: xs ->
            let
                value =
                    x * factor + carry
            in
            remainderBy 65536 value :: multiplyAdd factor (value // 65536) xs


timesFive : Int -> List Int -> List Int
timesFive n limbs =
    if n >= 6 then
        timesFive (n - 6) (multiplyAdd 15625 0 limbs)

    else if n > 0 then
        timesFive (n - 1) (multiplyAdd 5 0 limbs)

    else
        limbs


-- Long division reads most significant limbs first. Discard leading zeros.
divideDecimal : Int -> List Int -> Bool -> ( List Int, Bool )
divideDecimal places limbs sticky =
    if places == 0 then
        ( limbs, sticky )

    else
        let
            ( width, divisor ) =
                if places >= 4 then
                    ( 4, 10000 )

                else
                    ( 1, 10 )

            step x ( acc, carry ) =
                let
                    n =
                        carry * 65536 + x

                    q =
                        n // divisor
                in
                if q == 0 && List.isEmpty acc then
                    ( acc, n )

                else
                    ( q :: acc, remainderBy divisor n )

            ( reversed, rest ) =
                List.foldl step ( [], 0 ) limbs
        in
        divideDecimal (places - width) (List.reverse reversed) (sticky || rest /= 0)


prependBits : Int -> List Int -> List Int
prependBits limb tail =
    let
        loop n value acc =
            if n == 0 then
                acc

            else
                loop (n - 1) (value // 2) (remainderBy 2 value :: acc)
    in
    loop 16 limb tail


pack : Int -> Int -> Bool -> List Int -> Word64
pack sign shift sticky binary =
    case binary of
        0 :: rest ->
            pack sign shift sticky rest

        _ ->
            let
                biased =
                    List.length binary + shift + 1022

                -- For normals, including the leading one adds one to the
                -- exponent field. For subnormals it is a fraction bit.
                aligned =
                    List.repeat (max 0 (1 - biased)) 0 ++ binary ++ List.repeat 54 0

                accumulate bit n =
                    n * 2 + bit

                upper =
                    sign + max 0 (biased - 1) * 1048576 + List.foldl accumulate 0 (List.take 21 aligned)

                lower =
                    List.foldl accumulate 0 (List.take 32 (List.drop 21 aligned))

                up =
                    case List.drop 53 aligned of
                        1 :: remaining ->
                            sticky || remainderBy 2 lower == 1 || List.any (\bit -> bit == 1) remaining

                        _ ->
                            False
            in
            if biased >= 2047 then
                { high = sign + 2146435072, low = 0 }

            else if up && lower == 4294967295 then
                { high = upper + 1, low = 0 }

            else if up then
                { high = upper, low = lower + 1 }

            else
                { high = upper, low = lower }
