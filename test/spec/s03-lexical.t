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

Section 3.2 Float literals: C-style exponents, with or without a fraction

  $ cat > t.fpp <<EOF
  > constant a = 1e3
  > constant b = 1.5E-2
  > constant c = 6.02E23
  > constant d = 1e-10
  > constant e = 1.e5
  > constant f = .5e1
  > constant g = 1E+3
  > constant h = 01e03
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

An exponent marker needs digits, and a float literal cannot run into a
letter or an underscore: fpp-check rejects each of these at its start

  $ for lit in 1e 1e+ 1E- 1.5e 1.e 1.5x 1e3x 1.5e3_ 1e+3e; do
  >   echo "constant a = $lit" > t.fpp
  >   ofpp check t.fpp 2>&1 | head -1
  > done
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number
  ✗ t.fpp:1:14: invalid literal number

  $ cat > t.fpp <<EOF
  > passive component C {
  >   param P: F32 default 1.5id 3
  > }
  > EOF
  $ ofpp check t.fpp
  ✗ t.fpp:2:24: invalid literal number
  
  ✗ 1/1 file failed
  [1]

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
