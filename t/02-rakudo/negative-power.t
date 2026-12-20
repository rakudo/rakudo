use Test;

# https://github.com/rakudo/rakudo/issues/3641
# A negative base to a negative odd power must produce a normalized
# Rational, i.e. one with a positive denominator.

plan 14;

{
    my $x = -3;
    is-deeply $x ** -1, -1/3, 'negative Int ** -1 is negative';
    is-deeply $x ** -3, -1/27, 'negative Int ** -3 is negative';
    is-deeply $x ** -2, 1/9, 'negative Int ** -2 is positive';
    is-deeply 3 ** -1, 1/3, 'positive Int ** -1 is positive';
    is-deeply ($x ** -1).nude, (-1, 3), 'sign is on the numerator';
    is-deeply abs($x ** -1), 1/3, 'abs of a negative reciprocal is positive';
    is-deeply ($x ** -1).sign, -1, 'sign of a negative reciprocal is negative';
}
{
    my $r = -2/3;
    is-deeply $r ** -1, -3/2, 'negative Rat ** -1 is negative';
    is-deeply $r ** -3, -27/8, 'negative Rat ** -3 is negative';
    is-deeply $r ** -2, 9/4, 'negative Rat ** -2 is positive';
    is (-5.0) ** -1, -0.2, 'negative Rat ** -1 is the right negative Rat';
    is-deeply FatRat.new(-2, 3) ** -1, FatRat.new(-3, 2),
      'negative FatRat ** -1 is normalized and stays a FatRat';
}
{
    my $x = -3;
    is-deeply $x ** -99, -(3 ** -99),
      'a denominator that outgrows a Rat becomes a Num';
    fails-like { $x ** -9999 }, X::Numeric::Underflow,
      'negative Int to a large negative power underflows';
}

# vim: expandtab shiftwidth=4
