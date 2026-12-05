module Wording exposing (Face(..), Member(..), classWords, faceText, setHeading, setMembers, setPattern, signalWords, visibleSpaces)

import Track exposing (CharClass(..), Light(..), Signal, Watch(..))


type Face
    = Quoted String
    | Words String


type Member
    = Single Face
    | Span Face Face


type alias Atom =
    { face : Face, code : Maybe Int, joins : Bool }


{-| One item typed into a character set: the text it becomes in the regular
expression, and what it stands for.
-}
type alias Piece =
    { source : String, atom : Atom }


classWords : CharClass -> String
classWords c =
    case c of
        Digit ->
            "0-9"

        WordChar ->
            "alphanumeric_"

        Whitespace ->
            "whitespace"

        AnyChar ->
            "any"


signalWords : Signal -> String
signalWords g =
    case ( g.light, g.watch ) of
        ( Green, Ahead ) ->
            "followed by"

        ( Red, Ahead ) ->
            "not followed by"

        ( Green, Behind ) ->
            "preceded by"

        ( Red, Behind ) ->
            "not preceded by"


faceText : Face -> String
faceText face =
    case face of
        Quoted str ->
            "“" ++ visibleSpaces str ++ "”"

        Words str ->
            str


visibleSpaces : String -> String
visibleSpaces =
    String.replace " " "·"


setHeading : Bool -> String
setHeading negated =
    if negated then
        "None of:"

    else
        "One of:"


{-| What goes between the brackets of the regular expression for the characters
typed into a set. Characters that would break the set or change its meaning
(`]`, a leading `^`, a lone `\`, a backwards range such as `z-a`) are escaped,
so whatever is typed means just those characters. Ranges (`a-z`) and escapes
(`\d`, `\n` …) still work.
-}
setPattern : String -> String
setPattern =
    pieces >> List.map .source >> String.concat


{-| The items of a set, the way JavaScript reads `setPattern` without the `u` flag.
-}
setMembers : { chars : String, negated : Bool } -> List Member
setMembers set =
    members (List.map .atom (pieces set.chars))


members : List Atom -> List Member
members list =
    case list of
        first :: dash :: last :: rest ->
            if dash.joins then
                case ( first.code, last.code ) of
                    ( Just _, Just _ ) ->
                        Span first.face last.face :: members rest

                    _ ->
                        Single first.face :: Single dash.face :: Single last.face :: members rest

            else
                Single first.face :: members (dash :: last :: rest)

        first :: rest ->
            Single first.face :: members rest

        [] ->
            []


pieces : String -> List Piece
pieces chars =
    fixRanges (read True (String.toList chars))


read : Bool -> List Char -> List Piece
read first chars =
    case chars of
        [] ->
            []

        '\\' :: rest ->
            case escape rest of
                Just ( atom, more ) ->
                    { source = "\\" ++ String.fromList (List.take (List.length rest - List.length more) rest), atom = atom }
                        :: read False more

                Nothing ->
                    escaped '\\' :: read False rest

        ']' :: rest ->
            escaped ']' :: read False rest

        '^' :: rest ->
            (if first then
                escaped '^'

             else
                plain '^'
            )
                :: read False rest

        c :: rest ->
            plain c :: read False rest


plain : Char -> Piece
plain c =
    let
        atom =
            literal c
    in
    { source = String.fromChar c, atom = { atom | joins = c == '-' } }


escaped : Char -> Piece
escaped c =
    { source = "\\" ++ String.fromChar c, atom = literal c }


{-| A hyphen between two characters in the wrong order would make the whole
expression invalid, so it is kept as a plain hyphen instead.
-}
fixRanges : List Piece -> List Piece
fixRanges list =
    case list of
        first :: dash :: last :: rest ->
            if dash.atom.joins then
                case ( first.atom.code, last.atom.code ) of
                    ( Just lo, Just hi ) ->
                        if lo > hi then
                            first :: escaped '-' :: fixRanges (last :: rest)

                        else
                            first :: dash :: last :: fixRanges rest

                    _ ->
                        first :: dash :: last :: fixRanges rest

            else
                first :: fixRanges (dash :: last :: rest)

        _ ->
            list


literal : Char -> Atom
literal c =
    { face = Quoted (String.fromChar c), code = Just (Char.toCode c), joins = False }


escape : List Char -> Maybe ( Atom, List Char )
escape chars =
    let
        class name rest =
            Just ( { face = Words name, code = Nothing, joins = False }, rest )

        coded name code rest =
            Just ( { face = Words name, code = Just code, joins = False }, rest )

        control name code =
            coded (name ++ " (0x" ++ hexByte code ++ ")") code

        numbered prefix count rest fallback =
            let
                digits =
                    List.take count rest
            in
            if List.length digits == count && List.all Char.isHexDigit digits then
                coded (prefix ++ String.toUpper (String.fromList digits)) (hexValue digits) (List.drop count rest)

            else
                Just ( literal fallback, rest )
    in
    case chars of
        [] ->
            Nothing

        'd' :: rest ->
            class (classWords Digit) rest

        'D' :: rest ->
            class ("not " ++ classWords Digit) rest

        'w' :: rest ->
            class (classWords WordChar) rest

        'W' :: rest ->
            class ("not " ++ classWords WordChar) rest

        's' :: rest ->
            class (classWords Whitespace) rest

        'S' :: rest ->
            class ("not " ++ classWords Whitespace) rest

        'b' :: rest ->
            control "backspace" 8 rest

        't' :: rest ->
            control "tab" 9 rest

        'n' :: rest ->
            control "line feed" 10 rest

        'v' :: rest ->
            control "vertical tab" 11 rest

        'f' :: rest ->
            control "form feed" 12 rest

        'r' :: rest ->
            control "carriage return" 13 rest

        'c' :: letter :: rest ->
            if Char.isAlpha letter then
                let
                    upper =
                        Char.toUpper letter
                in
                control ("ctrl-" ++ String.fromChar upper) (Char.toCode upper - 64) rest

            else
                Nothing

        [ 'c' ] ->
            Nothing

        'x' :: rest ->
            numbered "0x" 2 rest 'x'

        'u' :: rest ->
            numbered "U+" 4 rest 'u'

        '0' :: rest ->
            if Maybe.map Char.isDigit (List.head rest) == Just True then
                Nothing

            else
                control "null" 0 rest

        c :: rest ->
            if Char.isDigit c then
                Nothing

            else
                Just ( literal c, rest )


hexValue : List Char -> Int
hexValue =
    List.foldl
        (\c sum ->
            let
                code =
                    Char.toCode (Char.toUpper c)
            in
            sum
                * 16
                + (if Char.isDigit c then
                    code - Char.toCode '0'

                   else
                    code - Char.toCode 'A' + 10
                  )
        )
        0


hexByte : Int -> String
hexByte n =
    let
        digit d =
            String.slice d (d + 1) "0123456789ABCDEF"
    in
    digit (n // 16) ++ digit (modBy 16 n)
