defmodule Day2 do
  @pattern "roygbv"

  def distance(current_color, next_color) do
    {current_pos, _} = :binary.match(@pattern, current_color)
    {next_pos, _} = :binary.match(@pattern, next_color)

    cond do
      next_pos > current_pos -> next_pos - current_pos
      true -> next_pos + String.length(@pattern) - current_pos
    end
  end

  def part1(prog) do
    %{steps: steps} =
      prog
      |> String.graphemes()
      |> Enum.reduce(%{color: "r", steps: 0}, fn next_color,
                                                 %{color: current_color, steps: steps_so_far} ->
        %{:color => next_color, :steps => steps_so_far + distance(current_color, next_color)}
      end)

    steps
  end

  def consume_remaining(_, remaining, distance) when map_size(remaining) == 0, do: distance

  def consume_remaining(current, remaining, distance) do
    with_distances =
      remaining
      |> Map.to_list()
      |> Enum.map(fn {color, count} -> {color, distance(current, color), count} end)

    {next_color, dist_to_next, count} = Enum.max_by(with_distances, &elem(&1, 1))

    consume_remaining(
      next_color,
      Map.delete(remaining, next_color),
      distance + dist_to_next + (count - 1) * String.length(@pattern)
    )
  end

  def part2(prog) do
    freqs = prog |> String.graphemes() |> Enum.frequencies()

    consume_remaining("r", freqs, 0)
  end
end

{:ok, prog} = File.read("input/day2.txt")
part1 = Day2.part1(prog)
part2 = Day2.part2(prog)
IO.puts("Day 2")
IO.puts("Part 1: #{part1}")
IO.puts("Part 2: #{part2}")
