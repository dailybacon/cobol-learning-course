       IDENTIFICATION DIVISION.
       PROGRAM-ID. HELLO-WORLD.
       AUTHOR. LEARNER.

      *> ============================================
      *> LESSON 1: Program Structure & DISPLAY
      *> ============================================
      *> Every COBOL program needs at minimum an
      *> IDENTIFICATION DIVISION (names the program)
      *> and a PROCEDURE DIVISION (the actual code).
      *>
      *> NEW CONCEPTS:
      *>   - IDENTIFICATION DIVISION / PROGRAM-ID
      *>   - PROCEDURE DIVISION
      *>   - DISPLAY "..."  prints a line
      *>   - STOP RUN       ends the program
      *>
      *> YOUR TASK:
      *>   Display "Hello, World!" and then
      *>   "Welcome to COBOL!" on two lines.
      *>
      *> TO COMPILE AND RUN:
      *>   cobc -x hello.cob -o hello
      *>   ./hello
      *> ============================================

       PROCEDURE DIVISION.
      *>     TODO: write your DISPLAY statements here
           STOP RUN.
