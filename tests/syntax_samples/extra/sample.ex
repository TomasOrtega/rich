defmodule Greeter do
  @moduledoc "Greets people."
  import Enum, only: [map: 2]

  def greet(name) when is_binary(name) do
    name
    |> String.upcase()
    |> then(&"Hello, #{&1}!")
  end

  defp count(list), do: length(list) + 1
end

case Greeter.greet("world") do
  {:ok, msg} -> IO.puts(msg)
  _ -> raise ArgumentError, message: ~s(bad)
end
x = if true and not false, do: __MODULE__, else: nil
