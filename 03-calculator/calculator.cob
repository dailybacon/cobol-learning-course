       IDENTIFICATION DIVISION.
       PROGRAM-ID. CALCULATOR.
       AUTHOR. LEARNER.

      *> ============================================
      *> LESSON 3: Arithmetic and Conditionals
      *> ============================================
      *> This program takes two numbers and performs
      *> addition, subtraction, multiplication, and
      *> division.
      *>
      *> NEW CONCEPTS:
      *>   - Numeric variables with decimals:
      *>     PIC 9(5)V99 = 5 whole digits, 2 decimal
      *>     (V marks the implied decimal point)
      *>
      *>   - Arithmetic statements:
      *>     ADD A TO B        (B = B + A)
      *>     SUBTRACT A FROM B (B = B - A)
      *>     MULTIPLY A BY B   (B = B * A)
      *>     DIVIDE A INTO B   (B = B / A)
      *>     COMPUTE C = A + B (like normal math)
      *>
      *>   - Edited picture for display:
      *>     PIC Z(5)9.99 = suppress leading zeros,
      *>     show decimal point
      *>
      *>   - IF / ELSE / END-IF conditionals
      *>
      *> TO COMPILE AND RUN:
      *>   cobc -x calculator.cob -o calculator
      *>   ./calculator
      *> ============================================

       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *>     TODO: declare numeric variables (PIC 9(5)V99) and an
      *>           edited display field (PIC Z(5)9.99)

       PROCEDURE DIVISION.
      *>     TODO: ACCEPT two numbers, then COMPUTE and DISPLAY the
      *>           sum, difference, product, and quotient
      *>           (guard against divide-by-zero with IF/ELSE)
           STOP RUN.
