# Code Coverage Criteria

When we write tests for a codebase, it is common to wonder how good is the test-suite.
One way to measure it is through *code coverage*.
That is: how much how the code base is covered by the tests
Most of the time, this notion is not precise.
Most tools measuring code coverage can give you a percentage of the coverage, without a clear definition.

Yet there exists some precise definitions for various ways of measuring code coverage.
They are called *code coverage criteria*.

## Function Coverage (FC)

The easiest one is called *function coverage*. It measure the percentage of the functions of your programs that are called by the test-suite. For instance, if your whole code base has only two functions, and in your test-suite, only one of them gets execution, then it means you have a function coverage of 50%.

This criterion is equivalent to measuring vertices coverage on the program's call graph.

## Function Call Coverage (FCC)

This criterion slightly differs from the previous one.
Instead of measuring how many functions are covered, it measures how many function calls are covered.

This criterion is equivalent to measuring edges coverage on the program's call graph.

## Statement Coverage (SC)

This criterion measure the percentage of instructions of your program that are executed.

It is roughly equivalent to measuring vertices coverage on the control flow graph of the program.

## Decision Coverage (DC)

This criterion measure the percentage of decisions covered for you test-suite. For instance, if you have some code looking like the following:

```c
if (p && q) {
  // ...
}
```

When the conditional is reached, there are two possible decisions : ```c p && q``` is true, or ```c p && q``` is false.
Both must be executed once to get full coverage according to DC.

It is equivalent to measuring edges coverage on the control flow graph of the program.

## Condition Coverage (CC)

This criterion measures if, for each conditional, each atomic boolean proposition has been tried with al possible values.
That is, for the following program:

```c
if (p && q) {
  // ...
}
```

The code must be executed in a situation where ```c p``` is true, one where ```c p``` is false, one where ```q``` is true, and one where ```q``` is false.

Note that DC does not imply CC and that CC does not imply DC!

## Multiple Condition Coverage (MCC)

Let's re-use our previous example:

```c
if (p && q) {
  // ...
}
```

Here, in order to get full MCC coverage, one needs to execute the code with all possible value combination for boolean atomic propositions.
That is :

1. ```p == false``` and ```q == false```;
1. ```p == false``` and ```q == true```;
1. ```p == true``` and ```q == false```;
1. ```p == true``` and ```q == true```.

This criteria implies CC.
It also usually implies DC, to the notable exception of cases where the condition is always true or always false: for instance ```c if (x && !x)``````.
