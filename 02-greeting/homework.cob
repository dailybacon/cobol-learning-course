       IDENTIFICATION DIVISION.
       PROGRAM-ID. HOMEWORK-02.
       AUTHOR. LESLIE.

      *> ============================================
      *> HOMEWORK 2: Variables & User Input
      *> ============================================
      *> ASSIGNMENT:
      *>   Build a "Mad Libs" style story generator.
      *>   Ask the user for several words, then
      *>   plug them into a short story.
      *>
      *>   Example interaction:
      *>
      *>   Enter an animal: dog
      *>   Enter a color: purple
      *>   Enter a food: pizza
      *>   Enter a number: 42
      *>   Enter a verb (past tense): danced
      *>
      *>   --- YOUR STORY ---
      *>   Once upon a time, a purple dog
      *>   danced all the way to the store.
      *>   It bought 42 slices of pizza
      *>   and lived happily ever after.
      *>
      *> REQUIREMENTS:
      *>   1. Declare at least 5 variables in
      *>      WORKING-STORAGE SECTION.
      *>   2. Use PIC X(n) for text variables.
      *>   3. Use PIC 9(n) for the number.
      *>   4. Use ACCEPT to read each input.
      *>   5. Use DISPLAY to show the story,
      *>      mixing literals and variables.
      *>
      *> HINTS:
      *>   - PIC X(15) holds up to 15 characters.
      *>   - You can combine text and variables:
      *>     DISPLAY "The " WS-COLOR " " WS-ANIMAL.
      *>
      *> TO COMPILE AND RUN:
      *>   cobc -x homework.cob -o homework
      *>   ./homework
      *> ============================================

       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *>     TODO: declare at least 5 variables for your story

       PROCEDURE DIVISION.
      *>     TODO: ACCEPT each word, then DISPLAY the story
           STOP RUN.
