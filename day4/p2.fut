-- day4 part2
-- how to run: futhark c p2.fut && time python -c 'import sys; print(list(sys.stdin.buffer.read().replace(b"\n", b"")))' < input | ./p2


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

def first_some 'a (a: option a) (b: option a) : option a =
    match a
    case #none -> b
    case #some _ -> a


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


-- parallel short-circuiting find_map
-- def find_map_par 'a (f: i64 -> option a) (n: i64) : option a =
--     reduce first_some #none (map f (iota n))

def find_map_par_chunked 'a (chunk_size: i64) (f: i64 -> option a) (n: i64) : option a =
    let chunk_size = assert (chunk_size > 0) chunk_size
    let (_, res) =
        loop (offset, res) = (0i64, #none)
        while offset < n && is_none res do
            let len = i64.min chunk_size (n - offset)
            let res = reduce first_some #none
                (map (\i -> f (offset + i)) (iota len))
            in (offset + len, res)
    in res


-- parallel (chunked) short-circuiting find_map
def find_map_par 'a (f: i64 -> option a) (n: i64) : option a =
    find_map_par_chunked (2 ** 25) f n



def bruteforce_exact 't 'r [m] (n: i64) (f: [n]t -> option r) (xs: [m]t) : option r =
    if m == 0 then #none else
    let powers = map (\j -> m ** (n - 1 - j)) (iota n)
    let candidate i = map (\p -> xs[(i / p) % m]) powers
    in find_map_par (\i -> f (candidate i)) (m ** n)

def bruteforce 't 'r [m] (f: (n: i64) -> [n]t -> option r) (xs: [m]t) (max_len: i64) : option r =
    let (_, res) =
        loop (n, res) = (1i64, #none)
        while n <= max_len && is_none res do
            (n + 1, bruteforce_exact n (f n) xs)
    in res


def zip_repeat 'a 'b [n][m] (short: [n]a) (long: [m]b) : [m](a, b) =
    map2 (\i x -> (short[i % n], x)) (iota m) long





def solve [n] (barcode: [n]i8) : i64 =
    let roygbv = iota (6 + 1) |> tail |> map i8.i64
    let pairs (t, r) = t == r || r == 0
    in
    bruteforce (\l (maybe_barcode: [l]i8) ->
        let s = zip_repeat maybe_barcode barcode |> all pairs
        in
        if s then #some l else #none
    ) roygbv 24  -- max: 24
    |> unwrap


-- convert text (ints of) bytes : ?roygbv -> 0123456
def parse [n] (textbytes: [n]i32) : [n]i8 =
    map (\c ->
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
    ) textbytes


def main [n] (textbytes: [n]i32) =
    solve (parse textbytes)

