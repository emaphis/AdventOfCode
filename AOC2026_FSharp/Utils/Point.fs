// A point struct useful in programming puzzles.

namespace AOC2025_FSharp.Utils

open System

/// A point struct  useful in programming puzzles.
[<Struct>]
type Point =
    val X: int
    val Y: int
    new(x: int, y: int) = { X = x; Y = y }

    /// Add two points.
    static member (+) (p1: Point, p2: Point) =
        Point(p1.X + p2.X, p1.Y + p2.Y)

    /// Subtract two points.
    static member (-) (p1: Point, p2: Point) =
        Point(p1.X - p2.X, p1.Y - p2.Y)

    /// Multiply a point by a scalar.
    static member (*) (p: Point, k: int) =
        Point(p.X * k, p.Y * k)

    /// Divide a point by a scalar.
    static member (/) (p: Point, k: int) =
        if k = 0 then invalidArg "k" "Division by zero is not allowed."
        Point(p.X / k, p.Y / k)

    /// Euclidean distance between two points.
    static member Distance(p1: Point, p2: Point) =
        let dx = p1.X - p2.X
        let dy = p1.Y - p2.Y
        Math.Sqrt(float (dx * dx + dy * dy))

    /// Manhattan distance between two points.
    static member ManhattanDistance(p1: Point, p2: Point) =
        Math.Abs(p1.X - p2.X) + Math.Abs(p1.Y - p2.Y)

    /// 4-way neighbors (up, down, left, right).
    member this.FourWayNeighbors() =
        [ Point(this.X, this.Y - 1)  // Up
          Point(this.X, this.Y + 1)  // Down
          Point(this.X - 1, this.Y)  // Left
          Point(this.X + 1, this.Y) ] // Right

    /// 8-way neighbors (including diagonals).
    member this.EightWayNeighbors() =
        [ for dx in -1 .. 1 do
            for dy in -1 .. 1 do
                if not (dx = 0 && dy = 0) then
                    yield Point(this.X + dx, this.Y + dy) ]

    override this.ToString() =
        sprintf "Point(%d, %d)" this.X this.Y
    

        