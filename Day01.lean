namespace Day01

-- read in a list of numbers
def readFromFile : IO (List Nat) := do
    let content ← IO.FS.readFile "inputs/01-input.txt"
    let integers : List Nat :=
        (content.splitOn "\n"
          |>.filter (fun line => !line.isEmpty)
          |>.map (fun line => line.toNat!))
    return integers

-- determine frequency of each number in the list
def buildFrequency (xs : List Nat) : Array Nat :=
  xs.foldl
    (fun acc x =>
      acc.set! x (acc[x]! + 1))
    (Array.replicate 1000 0)

-- produce pairs of non-zero tallies
def nonZeroTallies (freq : Array Nat) : List (Nat × Nat) :=
  freq.toList
    |>.mapIdx (fun i count => (i, count))
    |>.filter (fun p => p.2 != 0)

-- day 1 entry point
def solve : IO Unit := do
    IO.println "Day 1 solutions:"
    let integers ← readFromFile
    let freq := buildFrequency integers
    let pairs := nonZeroTallies freq
    let sorted := pairs.mergeSort (fun a b => a.2 > b.2)
    let product_large := sorted[0]!.1 * sorted[1]!.1 * sorted[2]!.1
    IO.println product_large
    let product_small := sorted[sorted.length - 1]!.1 * sorted[sorted.length - 2]!.1 * sorted[sorted.length - 3]!.1
    IO.println product_small

end Day01
