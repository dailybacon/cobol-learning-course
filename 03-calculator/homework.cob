       IDENTIFICATION DIVISION.
       PROGRAM-ID. HOMEWORK-03.
       AUTHOR. LESLIE.

      *> ============================================
      *> HOMEWORK 3: Arithmetic & Conditionals
      *> ============================================
      *> ASSIGNMENT:
      *>   Build a tip calculator for a restaurant.
      *>
      *>   1. Ask for the bill amount.
      *>   2. Ask how many people are splitting it.
      *>   3. Calculate and display:
      *>      - 15% tip, 20% tip, and 25% tip
      *>      - Total with each tip amount
      *>      - Per-person cost for each tip level
      *>   4. If the bill is over $100, display
      *>      "Thanks for the generous visit!"
      *>      If under $20, display
      *>      "Quick bite today!"
      *>
      *>   Example output:
      *>
      *>   Bill amount: 80.00
      *>   Number of people: 4
      *>
      *>   --- Tip Breakdown ---
      *>   15% tip:  $12.00  Total:  $92.00
      *>   20% tip:  $16.00  Total:  $96.00
      *>   25% tip:  $20.00  Total: $100.00
      *>
      *>   --- Per Person ---
      *>   At 15%: $23.00 each
      *>   At 20%: $24.00 each
      *>   At 25%: $25.00 each
      *>
      *> REQUIREMENTS:
      *>   1. Use COMPUTE for the calculations.
      *>   2. Use PIC 9(n)V99 for money amounts.
      *>   3. Use an edited PIC for display
      *>      (e.g., PIC $Z(4)9.99).
      *>   4. Use IF/ELSE for the message.
      *>   5. Handle division (people splitting).
      *>
      *> TO COMPILE AND RUN:
      *>   cobc -x homework.cob -o homework
      *>   ./homework
      *> ============================================

       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *>     TODO: declare money variables (PIC 9(n)V99), a people
      *>           count, and edited display fields (e.g. PIC $Z(4)9.99)

       PROCEDURE DIVISION.
      *>     TODO: ACCEPT the bill and party size, then COMPUTE and
      *>           DISPLAY the 15/20/25% tips, totals, per-person
      *>           costs, and the over-$100 / under-$20 messages
           STOP RUN.
