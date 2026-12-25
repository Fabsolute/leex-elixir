defmodule Leex.DfaState do
  @moduledoc false

  defstruct no: nil, nfa: [], trans: [], accept: :noaccept
end
