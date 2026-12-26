// silent: `compare` of numbers of two widths in one function (each comparison has locals of its own)
module CompareTwoWidths

let testBoth (n: int) : int =
    compare (int64 n) 5L * 10 + compare n 5
