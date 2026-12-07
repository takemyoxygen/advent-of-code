defmodule Day6 do
  def parse_line(line) do
    [light, connected] = String.split(line, "-")

    {String.to_integer(light),
     connected
     |> String.split(",")
     |> Enum.map(&String.to_integer/1)}
  end

  def adjacency(lines) do
    lines
    |> Enum.map(&parse_line/1)
    |> Enum.flat_map(fn {light, connected} ->
      connected |> Enum.flat_map(fn conn -> [{light, conn}, {conn, light}] end)
    end)
    |> Enum.group_by(&elem(&1, 0), &elem(&1, 1))
    |> Map.new(fn {key, values} -> {key, MapSet.new(values)} end)
  end

  def bfs(queue, paths, adj) do
    case :queue.out(queue) do
      {:empty, _} ->
        paths

      {{:value, {node, steps}}, remaining} ->
        case Map.get(paths, node) do
          prev_steps when not is_nil(prev_steps) and prev_steps <= steps ->
            bfs(remaining, paths, adj)

          _ ->
            adj
            |> Map.get(node, MapSet.new())
            |> Enum.reduce(remaining, fn a, q -> :queue.in({a, steps + 1}, q) end)
            |> bfs(Map.put(paths, node, steps), adj)
        end
    end
  end

  def paths_from(node, adj) do
    queue = :queue.from_list([{node, 0}])
    bfs(queue, Map.new(), adj)
  end

  def part1(adj) do
    corners =
      adj
      |> Enum.filter(fn {_, conn} -> MapSet.size(conn) == 2 end)
      |> Enum.map(&elem(&1, 0))

    # middle point has the same distance from all corners, so bfs from each corner and intersect (node, path)
    # to find common element
    [{middle, _}] =
      corners
      |> Enum.map(&paths_from(&1, adj))
      |> Enum.map(&MapSet.new/1)
      |> Enum.reduce(&MapSet.intersection/2)
      |> MapSet.to_list()

    middle
  end

  def dist({a1, b1}, {a2, b2}) do
    abs(a1 - a2) + abs(b1 - b2)
  end

  def candidates({r, c}, radius) do
    Range.new(0, radius)
    |> Enum.map(fn dr -> {dr, radius - dr} end)
    |> Enum.flat_map(fn {dr, dc} -> [{dr, dc}, {-dr, dc}, {dr, -dc}, {-dr, -dc}] end)
    |> Enum.map(fn {dr, dc} -> {r + dr, c + dc} end)
    |> MapSet.new()
  end

  def find_possible_locations(adj, known_locations, node) do
    known_distances =
      Day6.paths_from(node, adj)
      |> Map.filter(fn {k, _} -> Map.has_key?(known_locations, k) end)

    known_distances
    |> Enum.map(fn {key, dist} ->
      location = Map.get(known_locations, key)
      candidates(location, dist)
    end)
    |> Enum.reduce(&MapSet.intersection/2)
  end

  def find_location_impl(adj, known_locations, remaining, target) do
    precise_location =
      remaining
      |> Stream.map(fn node -> {node, find_possible_locations(adj, known_locations, node)} end)
      |> Enum.find(fn {_, locs} -> MapSet.size(locs) == 1 end)

    case precise_location do
      nil ->
        raise("Couldn't find precise location")

      {node, locs} when node == target ->
        MapSet.to_list(locs) |> List.first!()

      {node, locs} ->
        loc = MapSet.to_list(locs) |> List.first!()
        # IO.inspect(%{node: node, loc: loc})
        next_known_locations = Map.put(known_locations, node, loc)
        next_remaining = MapSet.delete(remaining, node)
        find_location_impl(adj, next_known_locations, next_remaining, target)
    end
  end

  def part2(adj, known_locations, target) do
    remaining =
      adj
      |> Map.keys()
      |> Enum.filter(fn key -> not Map.has_key?(known_locations, key) end)
      |> MapSet.new()

    find_location_impl(adj, known_locations, remaining, target)
  end
end

lines = File.read!("input/day6.txt") |> String.split("\n", trim: true)
adj = Day6.adjacency(lines)

IO.puts("Day 6")
IO.puts("Part 1: #{Day6.part1(adj)}")

known_locations = Map.new([{1, {47, 30}}, {2, {29, 59}}, {3, {56, 35}}])
{r, c} = Day6.part2(adj, known_locations, 2026)
IO.puts("Part 2: #{r},#{c}")
