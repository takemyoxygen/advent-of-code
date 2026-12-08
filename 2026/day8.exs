defmodule Day8 do
  def sizes_by_round(original_length, target_length) do
    Stream.unfold(
      {original_length, 0, :cont},
      fn
        {_, _, :halt} ->
          nil

        {size, rounds, :cont} ->
          acc =
            case size >= target_length do
              true ->
                {-1, -1, :halt}

              false ->
                next_rounds = rounds + 1
                {size + next_rounds, next_rounds, :cont}
            end

          {size, acc}
      end
    )
  end

  def lookup_original_index(_, 0, index), do: index

  def lookup_original_index(sizes_by_round, round, index) do
    size = elem(sizes_by_round, round)
    # IO.inspect(%{round: round, index: index, size: size})

    idx_in_prev_round =
      cond do
        index < size - round ->
          index

        true ->
          idx_in_appended = index - (size - round)
          idx_in_origin_slice = round - idx_in_appended - 1

          # IO.inspect(%{
          #   idx_in_appended: idx_in_appended,
          #   idx_in_origin_slice: idx_in_origin_slice
          # })

          round - 1 + idx_in_origin_slice
      end

    lookup_original_index(sizes_by_round, round - 1, idx_in_prev_round)
  end

  def slice(original_string, start, size) do
    sizes_by_round =
      sizes_by_round(String.length(original_string), start + size)
      |> Enum.to_list()
      |> List.to_tuple()

    Range.new(start - 1, start + size - 2)
    |> Enum.map(fn idx ->
      lookup_original_index(
        sizes_by_round,
        tuple_size(sizes_by_round) - 1,
        idx
      )
    end)
    |> Enum.map(fn idx -> String.at(original_string, idx) end)
    |> Enum.join()
  end
end

str = "grbnkwpq"
start = 1349
size = 16

part1 = Day8.slice(str, start, size)
part2 = Day8.slice(str, start + 100_000_000_000_000, size)
IO.puts("Day 8")
IO.puts("Part 1: #{part1}")
IO.puts("Part 2: #{part2}")
