defmodule Day7 do
  def parse_2d(val) do
    [x, y] =
      val
      |> String.split(",")
      |> Enum.map(&String.to_integer/1)

    {x, y}
  end

  def parse_line(line) do
    case String.split(line, " ") do
      [x, "is", "at", coord] -> {x, {:coord, parse_2d(coord)}}
      [x, "is", offset, "from", y] -> {x, {:relative, y, parse_2d(offset)}}
      [z, "is", "between", x, "and", y] -> {z, {:between, x, y}}
    end
  end

  def instructions(lines) do
    lines
    |> Enum.map(&parse_line/1)
    |> Enum.group_by(&elem(&1, 0), &elem(&1, 1))
  end

  def resolve_coord(memo, _, {:coord, coord}), do: {:found, coord, memo}

  def resolve_coord(memo, f, {:relative, r, {dx, dy}}) do
    with({:found, {r_x, r_y}, memo} <- f.(r, memo)) do
      {:found, {r_x + dx, r_y + dy}, memo}
    end
  end

  def resolve_coord(memo, f, {:between, a, b}) do
    with {:found, {ax, ay}, memo} <- f.(a, memo),
         {:found, {bx, by}, memo} <- f.(b, memo) do
      {:found, {div(ax + bx, 2), div(ay + by, 2)}, memo}
    end
  end

  def resolve_coord(memo, f, {:after, a, b}) do
    with {:found, {ax, ay}, memo} <- f.(a, memo),
         {:found, {bx, by}, memo} <- f.(b, memo) do
      dx = bx - ax
      dy = by - ay

      {:found, {bx + dx, by + dy}, memo}
    end
  end

  def part1(instructions, target, memo, resolving \\ MapSet.new()) do
    case {MapSet.member?(resolving, target), Map.get(memo, target)} do
      {true, _} ->
        {:not_found, memo, {target, resolving}}

      {false, nil} ->
        next_resolving = MapSet.put(resolving, target)

        result =
          instructions
          |> Map.get(target, [])
          |> Enum.reduce_while({:not_found, memo, target}, fn instr, {:not_found, memo, _} ->
            case resolve_coord(
                   memo,
                   &part1(instructions, &1, &2, next_resolving),
                   instr
                 ) do
              {:found, _, _} = result -> {:halt, result}
              {:not_found, _, _} = result -> {:cont, result}
            end
          end)

        case result do
          {:found, location, memo} -> {:found, location, Map.put(memo, target, location)}
          x -> x
        end

      {false, coord} ->
        {:found, coord, memo}
    end
  end

  def part2_system(lines) do
    instructions = lines |> Enum.map(&parse_line/1)

    variables =
      instructions
      |> Enum.reduce(
        MapSet.new(),
        fn {x, instr}, vars ->
          vars = MapSet.put(vars, x)

          case instr do
            {:coord, _} -> vars
            {:between, y, z} -> vars |> MapSet.put(y) |> MapSet.put(z)
            {:relative, y, _} -> MapSet.put(vars, y)
          end
        end
      )
      |> Enum.with_index()
      |> Map.new()

    {a_overrides, b} =
      instructions
      |> Enum.with_index()
      |> Enum.reduce({Map.new(), []}, fn {{x, instr}, row}, {a, b} ->
        # :coord X = A
        x_idx = Map.fetch!(variables, x)
        a = Map.put(a, {row, x_idx}, 1)

        case instr do
          {:coord, coord} ->
            {a, [coord | b]}

          {:between, y, z} ->
            nil
            # x = (y + z) / 2 => x - 1/2 * y - 1/2 * z = 0
            y_idx = Map.fetch!(variables, y)
            z_idx = Map.fetch!(variables, z)
            {a |> Map.put({row, y_idx}, -0.5) |> Map.put({row, z_idx}, -0.5), [{0, 0} | b]}

          {:relative, y, d} ->
            # x = y + d => x - y = d
            y_idx = Map.fetch!(variables, y)
            {Map.put(a, {row, y_idx}, -1), [d | b]}
        end
      end)

    b = Enum.reverse(b)

    a_and_b =
      for row <- 0..(Enum.count(instructions) - 1) do
        a_row = for col <- 0..(Enum.count(variables) - 1), do: Map.get(a_overrides, {row, col}, 0)
        {a, b} = Enum.at(b, row)
        Enum.concat(a_row, [a, b])
      end

    {variables, a_and_b}
  end
end

lines = File.read!("input/day7.txt") |> String.split("\n", trim: true)
# instructions = Day7.instructions(lines)
# {:found, {x, y}, _} = Day7.part1(instructions, "SHOVEL", Map.new())
# IO.puts("Part 1: #{x},#{y}")

{variables, mtrx} = Day7.part2_system(lines)

File.write(
  "input/day7-mtrx.txt",
  Enum.map(mtrx, fn row ->
    [Enum.join(row, " "), "\n"]
  end)
)

# paste content of "input/day7-mtrx.txt" to https://tooltaffy.com/matrix-calculator
# choose operatoin "Row Reduce A" and save the result to "input/day7-mtrx-solved.txt"

var_by_idx = Map.new(variables, fn {var, idx} -> {idx, var} end)

File.read!("input/day7-mtrx-solved.txt")
|> String.split("\n", trim: true)
|> Enum.map(fn line ->
  nums = String.split(line, "\t") |> Enum.map(fn f -> Float.parse(f) |> elem(0) end)
  [x, y] = Enum.drop(nums, Enum.count(nums) - 2)
  a = Enum.take(nums, Enum.count(nums) - 2)

  if Enum.count(a, fn x -> x > 0 end) > 1 do
    nil
  else
    variable_idx = Enum.find_index(a, fn x -> x == 1.0 end)
    variable = Map.fetch!(var_by_idx, variable_idx)
    {variable, {trunc(x), trunc(y)}}
  end
end)
|> Enum.filter(fn x -> not is_nil(x) end)
|> Enum.filter(fn {k, _} -> Enum.member?(["X", "SHOVEL"], k) end)
|> IO.inspect()
