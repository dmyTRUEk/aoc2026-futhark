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

def fmap 'a 'b (f: a -> b) (o: option a) : option b =
    match o
    case #none -> #none
    case #some a -> #some (f a)

def bind 'a 'b (f: a -> option b) (o: option a) : option b =
    match o
    case #none -> #none
    case #some a -> f a


-- sequential short-circuiting find in array
def find 'a [n] (p: a -> bool) (xs: [n]a) : option a =
    let i =
        loop i = 0
        while i < n && !(p xs[i]) do
            i + 1
    in if i == n then #none else #some xs[i]


-- sequential short-circuiting
def find_map_index 'r (f: i64 -> option r) (n: i64) : option r =
    let (_, res) =
        loop (i, res) = (0i64, #none)
        while i < n && is_none res do
            (i + 1, f i)
    in res

-- sequential short-circuiting, same as rust's `find_map`
def find_map 't 'r [n] (f: t -> option r) (xs: [n]t) : option r =
    find_map_index (\i -> f xs[i]) n


-- helper function for `find_map_par` and `find_map_index_par`
def find_map_index_par_chunked 'r (chunk_size: i64) (f: i64 -> option r) (n: i64) : option r =
    let chunk_size = assert (chunk_size > 0) chunk_size
    let (_, res) =
        loop (offset, res) = (0i64, #none)
        while offset < n && is_none res do
            let len = i64.min chunk_size (n - offset)
            let res = reduce first_some #none
                (map (\i -> f (offset + i)) (iota len))
            in (offset + len, res)
    in res

-- parallel (chunked) short-circuiting `find_map_index`
def find_map_index_par 'r (f: i64 -> option r) (n: i64) : option r =
    find_map_index_par_chunked (2 ** 25) f n

-- parallel (not chunked) short-circuiting `find_map`
-- def find_map_par 'a (f: i64 -> option a) (n: i64) : option a =
--     reduce first_some #none (map f (iota n))

-- parallel (chunked) short-circuiting `find_map`
def find_map_par 't 'r [n] (f: t -> option r) (xs: [n]t) : option r =
    find_map_index_par (\i -> f xs[i]) n



def bruteforce_exact 't 'r [m] (n: i64) (f: [n]t -> option r) (xs: [m]t) : option r =
    if m == 0 && n > 0 then #none
    else
    let powers = map (\j -> m ** (n - 1 - j)) (iota n)
    let candidate i = map (\p -> xs[(i / p) % m]) powers
    let count = if n == 0 then 1 else m ** n
    in find_map_index_par (\i -> f (candidate i)) count

def bruteforce 't 'r (f: (n: i64) -> [n]t -> option r) (xs: []t) (lens: []i64) : option r =
    find_map (\n -> bruteforce_exact n (f n) xs) lens


def zip_repeat 'a 'b [n][m] (short: [n]a) (long: [m]b) : [m](a, b) =
    map2 (\i x -> (short[i % n], x)) (iota m) long


def get [n] 't (xs: [n]t) (i: i64) : option t =
    if i >= 0 && i < n
    then #some xs[i]
    else #none

def get_or [n] 't (xs: [n]t) (i: i64) (default: t) : t =
    if i >= 0 && i < n then xs[i] else default





def solve [n] (barcode: [n]u8) : i64 =
    let pairs l r = l == r || l == 0 || r == 0
    in
    find_map_par (\l ->
        let b = all (\x ->
            all (\y ->
                pairs barcode[x] (get_or barcode (x + l*y) 0)
            ) (iota <| n/l + 1 |> tail)
        ) (iota l)
        in
        if b then #some l else #none
    ) (tail <| iota n)
    |> unwrap


-- convert text (ints of) bytes : ?roygbv -> 0123456
def parse [n] (textbytes: [n]i32) : [n]u8 =
    map (\c ->
        match c
        case '?' -> 0
        case 'r' -> 1
        case 'o' -> 2
        case 'y' -> 3
        case 'g' -> 4
        case 'b' -> 5
        case 'v' -> 6
        case _ -> panic 78
    ) textbytes


def main [n] (textbytes: [n]i32) : i64 =
    solve (parse textbytes)

