defmodule Leex.Util.OrdDict do
  @moduledoc false

  def new(), do: :orddict.new()
  def store(dict, key, value), do: :orddict.store(key, value, dict)
end
