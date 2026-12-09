FPP specification, section 3: Lexical Elements
==============================================

Section 3.1 Reserved words: every keyword is reserved, and seconds is no keyword

  $ cat > t.fpp <<EOF
  > constant entry = 1
  > EOF
  $ ofpp check t.fpp
  ✗ t.fpp:1:10: syntax error
  
  ✗ 1/1 file failed
  [1]

  $ cat > t.fpp <<'EOF'
  > constant $entry = 1
  > constant $size = 2
  > constant $on = 3
  > constant $block = 4
  > constant $get = 5
  > constant $template = 6
  > constant seconds = 7
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.3 Identifiers: escaped keywords with $ prefix

  $ cat > t.fpp <<'EOF'
  > constant $type = 42
  > constant $state = 100
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.3 Escaped keywords in port params and struct fields

  $ cat > t.fpp <<'EOF'
  > port HttpConnect($port: U16, $type: string)
  > struct Config { $port: U16, $type: string }
  > type FwSizeStoreType = U16
  > constant FW_FIXED_LENGTH_STRING_SIZE = 80
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.5 Comments: hash comments

  $ cat > t.fpp <<EOF
  > # This is a comment
  > constant x = 42 # inline comment
  > # Another comment
  > enum Color { Red, Green, Blue }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.7 Explicit line continuations: backslash before newline

  $ cat > t.fpp <<EOF
  > constant long_name = \
  >   42 + \
  >   58
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.2 Integer literals: decimal and hex

  $ cat > t.fpp <<EOF
  > constant dec = 42
  > constant hex1 = 0xFF
  > constant hex2 = 0X1A
  > constant neg = -42
  > constant zero = 0
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.2 Float literals

  $ cat > t.fpp <<EOF
  > constant pi = 3.14159
  > constant small = .001
  > constant whole = 42.
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.2 String literals: single-line and multiline

  $ cat > t.fpp <<EOF
  > constant greeting = "hello world"
  > constant escaped = "line1\nline2\ttab"
  > passive component Doc { }
  > instance doc: Doc base id 0x100 {
  >   phase 1 """
  >     multi
  >     line
  >     init
  >   """
  > }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 3.2 Boolean literals

  $ cat > t.fpp <<EOF
  > constant flag = true
  > constant other = false
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 4 Element sequences: semicolons as optional separators

  $ cat > t.fpp <<EOF
  > constant a = 1; constant b = 2
  > enum Color { Red, Green, Blue }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp
