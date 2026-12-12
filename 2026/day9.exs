defmodule Day9 do
  @connections %{
    "-" => MapSet.new([{0, -1}, {0, 1}]),
    "|" => MapSet.new([{-1, 0}, {1, 0}]),
    "F" => MapSet.new([{1, 0}, {0, 1}]),
    "L" => MapSet.new([{0, 1}, {-1, 0}]),
    "J" => MapSet.new([{0, -1}, {-1, 0}]),
    "7" => MapSet.new([{0, -1}, {1, 0}])
  }

  @conn_to_char Map.new(@connections, fn {char, deltas} -> {deltas, char} end)

  def parse_grid(input) do
    lines =
      input
      |> String.split("\n", trim: true)

    grid =
      lines
      |> Enum.with_index()
      |> Enum.flat_map(fn {line, row} ->
        line
        |> String.graphemes()
        |> Enum.with_index()
        |> Enum.map(fn {char, col} -> {{row, col}, char} end)
      end)
      |> Map.new()

    dims = {Enum.count(lines), lines |> List.first!() |> String.length()}

    {grid, dims}
  end

  def neighbors({row, col}, grid) do
    [{row + 1, col}, {row - 1, col}, {row, col + 1}, {row, col - 1}]
    |> Enum.filter(&Map.has_key?(grid, &1))
  end

  def damaged(grid) do
    grid
    |> Enum.filter(&match?({_, "."}, &1))
    |> Enum.map(&elem(&1, 0))
    |> MapSet.new()
  end

  def delta({ar, ac}, {br, bc}) do
    {ar - br, ac - bc}
  end

  def expects_connected(grid, {row, col} = pos) do
    result =
      case Map.get(grid, pos) do
        "." ->
          :unknown

        "#" ->
          :unknown

        ch ->
          Map.fetch!(@connections, ch)
          |> Enum.map(fn {dr, dc} -> {row + dr, col + dc} end)
      end

    cond do
      match?(:unknown, result) -> nil
      Enum.all?(result, &Map.has_key?(grid, &1)) -> nil
      true -> raise("Unexpected value at #{inspect(pos)}: #{Map.get(grid, pos)}")
    end

    result
  end

  def can_be_connected(grid, pos, neighbor) do
    # assuming value at pos is "."
    case Map.fetch!(grid, neighbor) do
      "#" ->
        :no

      "." ->
        :maybe

      _ ->
        case expects_connected(grid, neighbor) |> Enum.member?(pos) do
          true -> :yes
          false -> :no
        end
    end
  end

  def try_connect(grid, pos) do
    candidates =
      neighbors(pos, grid)
      |> Enum.group_by(fn n -> can_be_connected(grid, pos, n) end, fn n -> n end)

    to_connect =
      case candidates do
        %{yes: [y1, y2] = ys} ->
          ys

        %{maybe: [m1, m2] = ms} ->
          if Map.has_key?(candidates, :yes) do
            :unknown
          else
            ms
          end

        %{yes: [y], maybe: [m]} ->
          [y, m]

        _ ->
          :unknown
      end

    char =
      case to_connect do
        :unknown ->
          :unknown

        cs ->
          cs
          |> Enum.map(fn c -> delta(c, pos) end)
          |> MapSet.new()
          |> then(&Map.fetch!(@conn_to_char, &1))
      end

    {pos, char}
  end

  def loop(grid, damaged) do
    damaged
    |> Enum.map(&try_connect(grid, &1))
    |> Enum.filter(fn
      {_, :unknown} -> false
      _ -> true
    end)
    |> Map.new()
  end

  def loop_until(grid, damaged) do
    case loop(grid, damaged) do
      m when map_size(m) == 0 ->
        grid

      m ->
        {grid, damaged} =
          Enum.reduce(m, {grid, damaged}, fn {pos, char}, {grid, damaged} ->
            {Map.put(grid, pos, char), MapSet.delete(damaged, pos)}
          end)

        loop_until(grid, damaged)
    end
  end

  def print(grid, {rows, cols}) do
    for row <- 0..(rows - 1) do
      line =
        for(
          col <- 0..(cols - 1),
          do: Map.fetch!(grid, {row, col})
        )
        |> Enum.join()

      IO.puts(line)
    end
  end

  def time_to_print({row, col}, val) do
    base =
      case val do
        "." ->
          0

        "#" ->
          0

        "|" ->
          2

        "-" ->
          3

        "F" ->
          5

        "7" ->
          7

        "L" ->
          11

        "J" ->
          13
      end

    positional = 1 + row + 1000 * col
    base * positional
  end

  def print_cost(grid) do
    grid
    |> Enum.sum_by(fn {pos, val} -> time_to_print(pos, val) end)
  end
end

input = File.read!("input/day9.txt")
{grid, dims} = Day9.parse_grid(input)
damaged = Day9.damaged(grid)

IO.puts("Original:")
Day9.print(grid, dims)

# grid1 = Map.merge(grid, Day9.loop(grid, damaged))
# IO.puts("\nAfter 1 round:")
# Day9.print(grid1, dims)

final = Day9.loop_until(grid, damaged)
IO.puts("\nFinal:")
Day9.print(final, dims)

Day9.print_cost(final) |> IO.inspect()
