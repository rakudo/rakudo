use Test;

plan 3;

class C {
    has $.ok;
    multi method new(Int $i) { self.bless: :ok($i) }
    multi method new(Str $s) { self.bless: :ok($s) }
}

throws-like { C.new(7.0) }, X::Constructor::Positional,
    type => C,
    message => rx/ 'Available new candidates' / & rx/ 'Int $i' / & rx/ 'Str $s' /,
    'X::Constructor::Positional lists the new candidates';

throws-like 'Mu.new(1)', X::Constructor::Positional,
    type => Mu,
    message => rx/ 'Default constructor for \'Mu\' only takes named arguments' /,
    'default constructor message is unchanged without custom candidates';

is C.new(:ok(5)).ok, 5, 'default named construction still works';
