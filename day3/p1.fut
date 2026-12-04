-- day3 part1
-- how to run: futhark c day3p1.fut && time python3 -c 'import sys; print(list(map(list, sys.stdin.buffer.read().splitlines())))' < day3.input | ./day3p1


def solve [n] (m: [n][n]u8) : i32 =
    let range_n = iota n
    in
    i32.sum (
        map (\y ->
            map (\x ->
                if m[y][x] == 0 then 0i32 else
                    i32.sum (
                        map (\t ->
                            i32.bool(
                                m[y][x+t] == 1
                                && m[y+t][x] == 1
                                && m[y+t][x+t] == 1
                            )
                        ) (i64.min (n-x) (n-y) |> iota |> tail)
                    )
            ) range_n
        ) range_n
        |> flatten
    )


-- convert text (ints of) bytes into 01s array2d
def parse [n] (textbytes: [n][n]i32) : [n][n]u8 =
    map (map (\c -> if c == '#' then 1 else 0)) textbytes


def main [n] (textbytes: [n][n]i32) : i32 =
    solve (parse textbytes)

