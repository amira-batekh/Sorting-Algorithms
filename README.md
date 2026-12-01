# Sorting Algorithms in Racket

A class project where I built and compared four ways of putting a list of numbers in order.

**Language:** Racket (the language my computer science class uses). Open the file in [DrRacket](https://racket-lang.org/) and press **Run** to check the code and run all the tests.

## What is in here

| Algorithm | What it does |
|---|---|
| **Heap sort** | Builds the numbers into a special tree shape (a "heap") where the biggest number is always on top, then pulls them off one at a time. Written two ways: one that changes the list in place, and one that uses a loop. |
| **Insertion sort** | Takes numbers one at a time and slides each into its right spot, like sorting playing cards in your hand. |
| **Quick sort** | Picks one number, puts everything smaller on one side and everything bigger on the other, then repeats on each side. Written three ways. |
| **Radix sort** | Sorts by looking at one digit place at a time and dropping numbers into buckets, so it never has to compare two numbers directly. |

There is also a small **empirical study** section: it runs the sorters on lists of growing sizes and times them, so you can see which one is actually fastest in practice.

## Numbers

- ~1,500 lines of code
- 75 built-in tests that check the answers are correct

## Notes

This is schoolwork written while learning the language, so the comments explain my thinking as I went.
