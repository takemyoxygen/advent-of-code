defmodule Day3 do
  def trees(lines) do
    lines
    |> Enum.with_index()
    |> Enum.flat_map(fn {line, row} ->
      line
      |> String.graphemes()
      |> Enum.with_index()
      |> Enum.filter(fn {ch, _} ->
        case ch do
          "#" -> true
          _ -> false
        end
      end)
      |> Enum.map(fn {_, col} -> {row, col} end)
    end)
    |> MapSet.new()
  end

  def part1(trees) do
    tree_list = MapSet.to_list(trees)

    for {r1, c1} <- tree_list, {r2, c2} <- tree_list, r1 == r2 && c2 > c1 do
      {{r1, c1}, c2 - c1}
    end
    |> Enum.filter(fn {{r, c}, size} ->
      MapSet.member?(trees, {r + size, c}) && MapSet.member?(trees, {r + size, c + size})
    end)
    |> Enum.count()
  end

  def part2(trees) do
    tree_list = MapSet.to_list(trees)

    # coord, d_row, d_col
    candidates =
      for {r1, c1} <- tree_list, {r2, c2} <- tree_list, c2 > c1 && r2 >= r1 do
        {{r1, c1}, r2 - r1, c2 - c1}
      end

    candidates
    |> Enum.filter(fn {{r, c}, dr, dc} ->
      MapSet.member?(trees, {r + dc, c - dr}) && MapSet.member?(trees, {r + dr + dc, c + dc - dr})
    end)
    |> Enum.count()
  end
end

{:ok, grid} = File.read("input/day3.txt")
lines = String.split(grid, "\n", trim: true)
trees = Day3.trees(lines)

part1 = Day3.part1(trees)
part2 = Day3.part2(trees)

IO.puts("Day 3")
IO.puts("Part 1: #{part1}")
IO.puts("Part 2: #{part2}")
