defmodule LeexTest.Basic do
  use Leex

  "INT" <~ "[0-9]+"
  "ATOM" <~ ":[a-z_]+"
  "WHITESPACE" <~ "[\s\t\n\r]"

  "{INT}" ~> {:token, {:int, token_line, String.to_integer(token_val)}}
  "{ATOM}" ~> {:token, {:atom, token_line, to_atom(token_val)}}
  "\\[" ~> {:token, {:"[", token_line}}
  "\\]" ~> {:token, {:"]", token_line}}
  "," ~> {:token, {:",", token_line}}
  "{WHITESPACE}+" ~> :skip_token

  def to_atom(<<?:, string::binary>>), do: String.to_atom(string)
end

defmodule LeexTest.Closures do
  use Leex

  "a*b" ~> {:token, {:a_star_b, token_val}}
  "c?d" ~> {:token, {:c_opt_d, token_val}}
  "(ef|gh)+i" ~> {:token, {:alt_plus_i, token_val, token_len}}
  "j.k" ~> {:token, {:dot, token_val}}
  "[^l]m" ~> {:token, {:neg_class, token_val}}
  "\\x41\\x{42}\\103" ~> {:token, {:escapes, token_val}}
  " " ~> :skip_token
end

defmodule LeexTest.NestedDefs do
  use Leex

  "D" <~ "[0-9]"
  "NUM" <~ "{D}+"
  "FLOAT" <~ "{NUM}\\.{NUM}"

  "{FLOAT}" ~> {:token, {:float, token_val}}
  "{NUM}" ~> {:token, {:int, token_val}}
  " " ~> :skip_token
end

defmodule LeexTest.Actions do
  use Leex

  "end" ~> {:end_token, {:end, token_line}}
  "push" ~> {:token, {:pushed, token_line}, "x"}
  "x" ~> {:token, {:x, token_line}}
  "skip" ~> {:skip_token, "end"}
  "err" ~> {:error, "custom failure"}
  "\n" ~> :skip_token
  "w+" ~> {:token, {:w, token_val}}
end

defmodule LeexTest.Longest do
  use Leex

  "ab" ~> {:token, {:short, token_val}}
  "abc+d" ~> {:token, {:long, token_val}}
  "a" ~> {:token, {:a, token_val}}
  "b" ~> {:token, {:b, token_val}}
  "c" ~> {:token, {:c, token_val}}
end

defmodule LeexTest.Unicode do
  use Leex

  "é" ~> {:token, {:e, token_val}}
  "é+x" ~> {:token, {:ex, token_val, token_len}}
  "[a-zç]+" ~> {:token, {:word, token_val, token_len}}
  "\\x{20AC}" ~> {:token, {:euro, token_val}}
  "." ~> {:token, {:any, token_val}}
  "\n" ~> :skip_token
end

defmodule LeexTest do
  use ExUnit.Case, async: true

  alias LeexTest.{Actions, Basic, Closures, Longest, NestedDefs, Unicode}

  describe "string/1,2" do
    test "tokenizes the README example" do
      assert Basic.string("[1, :foo_bar,\n 22]") ==
               {:ok,
                [
                  {:"[", 1},
                  {:int, 1, 1},
                  {:",", 1},
                  {:atom, 1, :foo_bar},
                  {:",", 1},
                  {:int, 2, 22},
                  {:"]", 2}
                ], 2}
    end

    test "accepts an empty string" do
      assert Basic.string("") == {:ok, [], 1}
    end

    test "starts counting lines at the given line" do
      assert Basic.string("1\n2", 10) == {:ok, [{:int, 10, 1}, {:int, 11, 2}], 11}
    end

    test "reports illegal characters with the line of the token start" do
      assert Basic.string("1\n 2 ?") == {:error, {2, Basic, {:illegal, "?"}}, 2}
    end

    test "format_error/1" do
      assert Basic.format_error({:illegal, "?"}) == ~s(illegal characters "?")
      assert Basic.format_error({:user, "boom"}) == "boom"
    end
  end

  describe "regex operators" do
    test "kleene star (regression: state numbering)" do
      assert Closures.string("b aab aaab") ==
               {:ok, [a_star_b: "b", a_star_b: "aab", a_star_b: "aaab"], 1}
    end

    test "optional" do
      assert Closures.string("d cd") == {:ok, [c_opt_d: "d", c_opt_d: "cd"], 1}
    end

    test "alternation inside a plus closure" do
      assert Closures.string("efi efghi") ==
               {:ok, [{:alt_plus_i, "efi", 3}, {:alt_plus_i, "efghi", 5}], 1}
    end

    test "dot does not match a newline" do
      assert Closures.string("jxk") == {:ok, [dot: "jxk"], 1}
      assert {:error, {1, Closures, {:illegal, _}}, _} = Closures.string("j\nk")
    end

    test "negated character class" do
      assert Closures.string("xm") == {:ok, [neg_class: "xm"], 1}
      assert {:error, _, _} = Closures.string("lm")
    end

    test "octal and hex escapes" do
      assert Closures.string("ABC") == {:ok, [escapes: "ABC"], 1}
    end
  end

  describe "definitions" do
    test "definitions can refer to earlier definitions (regression)" do
      assert NestedDefs.string("12 3.45 6") ==
               {:ok, [int: "12", float: "3.45", int: "6"], 1}
    end
  end

  describe "matching" do
    test "longest match wins, then the earliest rule" do
      assert Longest.string("abccd") == {:ok, [long: "abccd"], 1}
      assert Longest.string("ab") == {:ok, [short: "ab"], 1}
    end

    test "backtracks to the last accepting state" do
      # "abc" is not a complete "abc+d", so only "ab" is taken, then "c".
      assert Longest.string("abc") == {:ok, [short: "ab", c: "c"], 1}
    end
  end

  describe "actions" do
    test "push back characters" do
      assert Actions.string("push") == {:ok, [{:pushed, 1}, {:x, 1}], 1}
    end

    test "skip_token with push back" do
      assert Actions.string("skip") == {:ok, [{:end, 1}], 1}
    end

    test "user errors" do
      assert Actions.string("err") == {:error, {1, Actions, {:user, "custom failure"}}, 1}
    end

    test "end_token stops tokens/2 and keeps the rest of the input" do
      assert Actions.tokens([], "w\nend ww") ==
               {:done, {:ok, [{:w, "w"}, {:end, 2}], 2}, " ww"}
    end
  end

  describe "continuations" do
    test "token/2 returns one token and the rest" do
      assert Basic.token([], "12 34") == {:done, {:ok, {:int, 1, 12}, 1}, " 34"}
    end

    test "token/2 asks for more input and finishes at :eof" do
      assert {:more, cont} = Basic.token([], "12")
      assert {:done, {:ok, {:int, 1, 12}, 1}, :eof} = Basic.token(cont, :eof)
    end

    test "token/2 joins a token split over chunks" do
      assert {:more, cont} = Basic.token([], "1")
      assert {:more, cont} = Basic.token(cont, "2")
      assert {:done, {:ok, {:int, 1, 123}, 1}, " "} = Basic.token(cont, "3 ")
    end

    test "token/2 returns :eof at the end of the input" do
      assert {:more, cont} = Basic.token([], "")
      assert Basic.token(cont, :eof) == {:done, {:eof, 1}, :eof}
    end

    test "token/2 reports illegal characters" do
      assert Basic.token([], "?1") == {:done, {:error, {1, Basic, {:illegal, "?"}}, 1}, "?1"}
    end

    test "tokens/2 collects all tokens (regression: used to loop forever)" do
      assert {:more, cont} = Basic.tokens([], "12 34\n5")

      assert Basic.tokens(cont, :eof) ==
               {:done, {:ok, [{:int, 1, 12}, {:int, 1, 34}, {:int, 2, 5}], 2}, :eof}
    end

    test "tokens/2 joins chunks" do
      assert {:more, cont} = Basic.tokens([], "12 3")
      assert {:more, cont} = Basic.tokens(cont, "4")

      assert {:done, {:ok, [{:int, 1, 12}, {:int, 1, 345}], 1}, :eof} ==
               Basic.tokens(cont, "5") |> then(fn {:more, c} -> Basic.tokens(c, :eof) end)
    end

    test "tokens/2 returns :eof when there are no tokens" do
      assert {:more, cont} = Basic.tokens([], "  \n ")
      assert Basic.tokens(cont, :eof) == {:done, {:eof, 2}, :eof}
    end

    test "tokens/2 skips the rest of the input after an error" do
      assert {:more, cont} = Basic.tokens([], "12 ? 34")

      assert Basic.tokens(cont, :eof) ==
               {:done, {:error, {1, Basic, {:illegal, "?"}}, 1}, :eof}
    end
  end

  describe "unicode" do
    test "multibyte literals and token_len count characters" do
      assert Unicode.string("éééx") == {:ok, [{:ex, "éééx", 4}], 1}
    end

    test "backtracking cuts on character boundaries (regression)" do
      assert Unicode.string("éé") == {:ok, [e: "é", e: "é"], 1}
    end

    test "character classes with multibyte members" do
      assert Unicode.string("façade") == {:ok, [{:word, "façade", 6}], 1}
    end

    test "codepoints above 255" do
      assert Unicode.string("€") == {:ok, [euro: "€"], 1}
    end

    test "dot matches one codepoint" do
      assert Unicode.string("ü") == {:ok, [any: "ü"], 1}
    end
  end

  describe "compile errors" do
    test "invalid regexps raise CompileError" do
      assert_raise CompileError, ~r/invalid rule "\(a"/, fn ->
        Code.compile_string("""
        defmodule LeexTest.Bad do
          use Leex
          "(a" ~> :skip_token
        end
        """)
      end
    end
  end
end
