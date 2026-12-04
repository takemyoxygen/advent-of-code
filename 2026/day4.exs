defmodule Day4 do
  def prefix_matches(prefix, str, pos) do
    str_slice = Enum.slice(str, pos, Enum.count(prefix))

    substr_match =
      Enum.zip(str_slice, prefix)
      |> Enum.reduce_while({:match, []}, fn {s, p}, {:match, matched} ->
        case {s, p} do
          {"?", x} -> {:cont, {:match, [x | matched]}}
          {x, "?"} -> {:cont, {:match, [x | matched]}}
          {x, x} -> {:cont, {:match, [x | matched]}}
          _ -> {:halt, :no_match}
        end
      end)
      |> then(fn
        :no_match -> :no_match
        {:match, matched} -> {:match, Enum.reverse(matched)}
      end)

    case {substr_match, Enum.count(str_slice), Enum.count(prefix)} do
      {{:match, _}, slice_cnt, prefix_cnt} when slice_cnt < prefix_cnt -> {:match, prefix}
      {res, _, _} -> res
    end
  end

  def matches(pattern, str, pos \\ 0) do
    if pos >= Enum.count(str) do
      {:match, pattern}
    else
      case prefix_matches(pattern, str, pos) do
        :no_match ->
          :no_match

        {:match, matched} ->
          matches(matched, str, pos + Enum.count(pattern))
      end
    end
  end

  def instr(barcode) do
    graphemes = String.graphemes(barcode)

    Range.new(1, String.length(barcode))
    |> Stream.map(fn pattern_size ->
      pattern = Enum.take(graphemes, pattern_size)
      matches(pattern, graphemes)
    end)
    |> Enum.find(:no_match, &match?({:match, _}, &1))
  end
end

codes = File.read!("input/day4.txt") |> String.split("\n", trim: true)

part1 =
  codes
  |> Enum.map(fn code ->
    {:match, matched} = Day4.instr(code)
    Enum.count(matched)
  end)
  |> Enum.sum()

{:match, matched} = Enum.join(codes) |> Day4.instr()
part2 = matched |> Enum.count()

IO.puts("Day 4")
IO.puts("Part 1: #{part1}")
IO.puts("Part 2: #{part2}")
