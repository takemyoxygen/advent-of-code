defmodule Day1 do
  def mult_top_3(freqs) do
    freqs
    |> Enum.take(3)
    |> Enum.map(&elem(&1, 0))
    |> Enum.reduce(1, fn acc, elem -> acc * elem end)
  end
end

{:ok, content} = File.read("input/day1.txt")

freqs =
  content
  |> String.split("\n", trim: true)
  |> Enum.map(&String.to_integer/1)
  |> Enum.frequencies()
  |> Map.to_list()

part1 =
  freqs
  |> Enum.sort_by(&elem(&1, 1), :desc)
  |> Day1.mult_top_3()

part2 =
  freqs
  |> Enum.sort_by(&elem(&1, 1), :asc)
  |> Day1.mult_top_3()

IO.puts("Part 1:")
IO.puts(part1)
IO.puts("\nPart 2:")
IO.puts(part2)
