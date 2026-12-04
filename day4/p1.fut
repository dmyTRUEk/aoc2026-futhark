-- day4 part1
-- how to run: futhark c p1.fut && time python -c 'import sys; print(list(map(list, sys.stdin.buffer.read().splitlines())))' < input | ./p1


-- just like rust (almost)
def panic 't (dummy: t) : t =
    assert false dummy


-- short-circuiting find_index
def find_index 'a [n] (p: a -> bool) (xs: [n]a) : i64 =
    let i = loop i = 0 while i < n && !(p xs[i]) do i + 1
    in
    if i == n then -1 else i


type option 'a = #some a | #none

def is_none 'a (x: option a) : bool =
    match x
    case #none -> true
    case #some _ -> false

def is_some 'a (x: option a) : bool =
    match x
    case #some _ -> true
    case #none -> false

def unwrap 'a (x: option a) : a =
    match x
    case #some v -> v
    case #none -> panic <| head ([] : [0]a)


-- short-circuiting find
def find 'a [n] (p: a -> bool) (xs: [n]a) : option a =
    let i = loop i = 0 while i < n && !(p xs[i]) do
        i + 1
    in if i == n then #none else #some xs[i]


-- short-circuiting find_map
def find_map 'a (f: i64 -> option a) (n: i64) : option a =
    let (_, result) =
        loop (i, result) = (0, #none)
        while i < n && is_none result do
            (i + 1, f i)
    in result



-- short-circuiting bruteforce
def bruteforce1 't 'r [n] (f: t -> option r) (xs: [n]t) : option r =
    find_map (\i -> f xs[i]) n

def bruteforce2 't 'r (f: t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce1 (f a) xs) xs

def bruteforce3 't 'r (f: t -> t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce2 (f a) xs) xs

def bruteforce4 't 'r (f: t -> t -> t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce3 (f a) xs) xs

def bruteforce5 't 'r (f: t -> t -> t -> t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce4 (f a) xs) xs

def bruteforce6 't 'r (f: t -> t -> t -> t -> t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce5 (f a) xs) xs

def bruteforce7 't 'r (f: t -> t -> t -> t -> t -> t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce6 (f a) xs) xs

def bruteforce8 't 'r (f: t -> t -> t -> t -> t -> t -> t -> t -> option r) (xs: []t) : option r =
    bruteforce1 (\a -> bruteforce7 (f a) xs) xs


def zip_repeat 'a 'b [n][m] (short: [n]a) (long: [m]b) : [m](a, b) =
    map2 (\i x -> (short[i % n], x)) (iota m) long





-- def try_solve_barcode_with_len [n] (barcode: [n]i8) (l: i64) : option ([]u8) =
--     if l == 0 then #none else
--     #none -- todo

def try_solve_barcode_with_len [n] (barcode: [n]i8) (l: i64) : option i64 =
    let roygbv = iota (6 + 1) |> tail |> map i8.i64
    let pairs (t, r) = t == r || r == 0
    in
    match l
    case 0 -> #none
    case 1 -> bruteforce1 (\a ->
            let maybe_barcode = [a]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 2 -> bruteforce2 (\a b ->
            let maybe_barcode = [a,b]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 3 -> bruteforce3 (\a b c ->
            let maybe_barcode = [a,b,c]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 4 -> bruteforce4 (\a b c d ->
            let maybe_barcode = [a,b,c,d]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 5 -> bruteforce5 (\a b c d e ->
            let maybe_barcode = [a,b,c,d,e]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 6 -> bruteforce6 (\a b c d e f ->
            let maybe_barcode = [a,b,c,d,e,f]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 7 -> bruteforce7 (\a b c d e f g ->
            let maybe_barcode = [a,b,c,d,e,f,g]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case 8 -> bruteforce8 (\a b c d e f g h ->
            let maybe_barcode = [a,b,c,d,e,f,g,h]
            let s = zip_repeat maybe_barcode barcode |> all pairs
            in
            if s then #some (length maybe_barcode) else #none
        ) roygbv
    case _ -> panic #none


def solve_barcode [n] (barcode: [n]i8) : i64 =
    find_map (\l ->
        try_solve_barcode_with_len barcode l
    ) (n + 1)
    |> unwrap
    --- |> length


def solve [N] (barcodes: [N][]i8) : i64 =
    map (\line ->
        solve_barcode (filter (>= 0) line)
    ) barcodes
    |> i64.sum


-- convert text (ints of) bytes : ?roygbv -> 0123456
def parse [N] (textbytes: [N][]i32) : [N][]i8 =
    map (map (\c ->
            match c
            case '?' -> 0
            case 'r' -> 1
            case 'o' -> 2
            case 'y' -> 3
            case 'g' -> 4
            case 'b' -> 5
            case 'v' -> 6
            case '\0' -> -1
            case _ -> panic (-1)
    )) textbytes


def main [N] (textbytes: [N][]i32) =
    solve (parse textbytes)

