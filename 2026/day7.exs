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

  def explode({x, instr} = original) do
    extra =
      case instr do
        {:coord, _} -> []
        {:relative, y, {dx, dy}} -> [{y, {:relative, x, {-dx, -dy}}}]
        {:between, a, b} -> [{b, {:after, a, x}}, {a, {:after, b, x}}]
      end

    [original | extra]
  end

  def instructions(lines) do
    lines
    |> Enum.map(&parse_line/1)
    |> Enum.flat_map(&explode/1)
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
    IO.puts("Resolving #{target}")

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

  def iter_round(instructions, known) do
    found_this_round =
      instructions
      |> Enum.filter(fn {x, _} -> not Map.has_key?(known, x) end)
      |> Enum.map(fn {rem, instrs} ->
        result =
          Enum.reduce_while(instrs, {:not_found, known, rem}, fn instr, {:not_found, memo, _} ->
            case resolve_coord(
                   memo,
                   fn x, memo ->
                     case Map.get(memo, x) do
                       nil -> {:not_found, memo, x}
                       pos -> {:found, pos, memo}
                     end
                   end,
                   instr
                 ) do
              {:found, _, _} = result -> {:halt, result}
              {:not_found, _, _} = result -> {:cont, result}
            end
          end)

        {rem, result}
      end)
      |> Enum.filter(&match?({_, {:found, _, _}}, &1))
      |> Enum.map(fn {x, {:found, pos, _}} -> {x, pos} end)

    IO.puts("Found this round #{Enum.count(found_this_round)}")

    found_this_round
  end

  def iter_forever(instructions, target, known \\ nil) do
    known =
      case known do
        nil ->
          instructions
          |> Enum.filter(&match?({_, {:coord, _}}, &1))
          |> Enum.filter(fn {x, {:coord, coord}} -> {x, coord} end)
          |> Map.new()

        known ->
          known
      end

    case Map.get(known, target) do
      nil ->
        case iter_round(instructions, known) do
          [] ->
            {:not_found, known}

          found ->
            next_known = found |> Enum.reduce(known, fn {k, v}, acc -> Map.put(acc, k, v) end)
            iter_forever(instructions, target, next_known)
        end

      found ->
        {:found, found}
    end
  end
end

lines = File.read!("input/day7.txt") |> String.split("\n", trim: true)
instructions = Day7.instructions(lines)
Map.get(instructions, "VWGP") |> IO.inspect()
{:not_found, known} = Day7.iter_forever(instructions, "X") |> IO.inspect()

instructions
|> Map.keys()
|> Enum.filter(fn x -> not Map.has_key?(known, x) end)
|> Enum.take(30)
|> IO.inspect()

# {:found, {x, y}, _} = Day7.part1(instructions, "SHOVEL", Map.new())
# IO.puts("Part 1: #{x},#{y}")

# {:found, coord, _} = Day7.part1(instructions, "PVKRKB", Map.new())
Map.keys(instructions) |> Enum.count() |> IO.inspect()
# IO.inspect(coord)
