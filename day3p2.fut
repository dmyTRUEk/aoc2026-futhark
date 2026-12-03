-- day3 part2


def solve [n] (m: [n][n]u8) : i32 =
    let range_n = iota n
    in
    i32.sum (
        map (\y1 ->
            map (\x1 ->
                if m[y1][x1] == 0 then 0 else
                i32.sum (
                    map (\y2 ->
                        map (\x2 ->
                            if m[y2][x2] == 0 then 0 else
                            -- u = p2 - p1
                            let ux = x2 - x1
                            let uy = y2 - y1
                            -- v = ⟂ u
                            let vx = -uy
                            let vy = ux
                            -- p3 = p1 + v
                            let x3 = x1 + vx
                            let y3 = y1 + vy
                            -- p4 = p2 + v
                            let x4 = x2 + vx
                            let y4 = y2 + vy
                            in
                            if !(
                                0 <= x3 && x3 < n
                                && 0 <= y3 && y3 < n
                                && 0 <= x4 && x4 < n
                                && 0 <= y4 && y4 < n
                                -- && x3 <= x4
                            ) then 0 else
                            i32.bool(
                                m[y3][x3] == 1
                                && m[y4][x4] == 1
                            )
                        ) (range_n |> drop (x1))
                    ) (range_n |> drop (y1 + 1))
                    |> flatten
                )
            ) range_n
        ) range_n
        |> flatten
    )


-- convert text (ints of) bytes into 01s array2d
def parse [n] (textbytes: [n][n]i32) : [n][n]u8 =
    map (map (\c -> if c == '#' then 1 else 0)) textbytes


def main [n] (textbytes: [n][n]i32) =
    solve (parse textbytes)

