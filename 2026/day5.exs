defmodule Day5 do
  def append(num, dig) do
    num * 10 + dig
  end

  def mult(num, dig) do
    num * dig
  end

  def backspace(num) do
    div(num, 10)
  end

  def divide(num, dig) do
    div(num, dig)
  end

  def oct(num) do
    num |> Integer.to_string(8) |> String.to_integer()
  end

  def replace(num, dig, replacement) do
    num |> Integer.to_string() |> String.replace(dig, replacement) |> String.to_integer()
  end

  def press_button(displayed, button) do
    case button do
      ["[", "o", "c", "t", "]"] -> oct(displayed)
      ["[", "b", "k", "s", "p", "]"] -> backspace(displayed)
      ["[", digit, "]"] -> append(displayed, String.to_integer(digit))
      ["[", digit, "-", ">", with, "]"] -> replace(displayed, digit, with)
      ["[", "*", digit, "]"] -> mult(displayed, String.to_integer(digit))
      ["[", "/", digit, "]"] -> divide(displayed, String.to_integer(digit))
    end
  end

  def bfs(buttons, queue, visited, limit) do
    case :queue.out(queue) do
      {:empty, _} ->
        visited

      {{:value, {num, steps}}, remaining} ->
        cond do
          not is_nil(limit) and steps > limit ->
            visited

          num > 9999 or MapSet.member?(visited, num) ->
            bfs(buttons, remaining, visited, limit)

          true ->
            next_queue =
              buttons
              |> Enum.map(fn btn -> press_button(num, btn) end)
              |> Enum.reduce(remaining, fn num, q -> :queue.in({num, steps + 1}, q) end)

            bfs(buttons, next_queue, MapSet.put(visited, num), limit)
        end
    end
  end

  def part1(buttons) do
    queue = :queue.from_list([{0, 0}])
    bfs(buttons, queue, MapSet.new(), 3) |> Enum.sum()
  end

  def part2(buttons) do
    queue = :queue.from_list([{0, 0}])
    bfs(buttons, queue, MapSet.new(), nil) |> Enum.sum()
  end
end

input = "[1->9] [*7] [oct] [0->9] [3] [bksp] [*9] [/2] [6]"
buttons = String.split(input, " ", trim: true) |> Enum.map(&String.graphemes/1)
IO.puts("Day 5")
IO.puts("Part 1: #{Day5.part1(buttons)}")
IO.puts("Part 2: #{Day5.part2(buttons)}")
