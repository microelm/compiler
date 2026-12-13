// Each standalone module exposes a zero-argument Bool. Keep one feature per probe.
module.exports = [
    ['2. Numbers', [
        ['Division', 'floor (3 / 2) == 1'],
        ['Decimal literals', 'floor 1.25 == 1'],
        ['Scientific notation', 'floor 2.5e2 == 250'],
        ['Float arithmetic', 'floor (double (toFloat 3)) == 6', 'double : Float -> Float\ndouble x = x + x'],
        ['Float ordering', 'toFloat 1 < toFloat 2'],
        ['Float equality', 'toFloat 1 == toFloat 1'],
        ['Numeric polymorphism', 'double 2 == 4 && floor (double (toFloat 3)) == 6', 'double : number -> number\ndouble x = x + x'],
        ['Exponentiation', '2 ^ 3 == 8'],
        ['Unary minus', 'opposite 3 == -3', 'opposite : Int -> Int\nopposite x = -x'],
    ]],
    ['3. Type inference', [
        ['Inferred export result', '2 > 1', '', false],
        ['Standalone local lambda', 'let\n        inc = \\x -> x + 1\n    in\n    inc 2 == 3'],
        ['Local polymorphic annotation', 'let\n        ident : a -> a\n        ident x = x\n    in\n    ident True && ident 1 == 1'],
        ['Annotated mutual recursion', 'even 4', 'even : Int -> Bool\neven n = if n == 0 then True else odd (n - 1)\nodd : Int -> Bool\nodd n = if n == 0 then False else even (n - 1)'],
        ['Inferred mutual recursion', 'even 4', 'even n = if n == 0 then True else odd (n - 1)\nodd n = if n == 0 then False else even (n - 1)'],
    ]],
    ['4. Structural polymorphism', [
        ['Open record read', 'get { x = 1, y = True } == 1', 'get : { r | x : Int } -> Int\nget m = m.x'],
        ['Open record update', '(inc { x = 1, y = True }).y', 'inc : { r | x : Int } -> { r | x : Int }\ninc m = { m | x = m.x + 1 }'],
        ['Open record pattern', 'get { x = 1, y = True } == 1', 'get : { r | x : Int } -> Int\nget { x } = x'],
        ['Inferred row', 'get { x = 1 } + get { x = 2, y = True } == 3', 'get m = m.x'],
        ['Appendable constraint', 'cat "a" "b" == "ab" && cat [ 1 ] [ 2 ] == [ 1, 2 ]', 'cat : appendable -> appendable -> appendable\ncat x y = x ++ y'],
    ]],
    ['5. Syntax and application', [
        ['Tuple destructuring', 'let\n        ( a, b ) = ( 1, 2 )\n    in\n    a + b == 3'],
        ['Calling a returned function', 'choose True 42 == 42', 'choose : Bool -> (Int -> Int)\nchoose yes = if yes then identity else (\\x -> x + 1)'],
        ['Equality operator as a value', '((==) 1) 1'],
        ['Multiline arithmetic', '1\n        + 2 == 3'],
        ['Ignored let binding', 'let\n        _ = 1\n    in\n    True'],
    ]],
    ['6. Pure core APIs', [
        ['String.fromInt', 'String.fromInt 42 == "42"'],
        ['String.toInt', 'String.toInt "42" == Just 42'],
        ['List.sum', 'List.sum [ 1, 2 ] == 3'],
        ['List.map with a constructor', 'List.map Just [ 1 ] == [ Just 1 ]'],
        ['Basics.round', 'round (toFloat 3) == 3'],
    ]],
];
