use Test;

plan 5;

package Foo {
    class Bar::Baz { }
    package Deep::Nested::Leaf { }
}

is Foo::Bar.^name, 'Foo::Bar',
    'intermediate package of nested multipart class keeps enclosing prefix';
is Foo::Bar::Baz.^name, 'Foo::Bar::Baz',
    'leaf class of nested multipart class keeps full name';
ok Foo::Bar::.EXISTS-KEY('Baz'),
    'leaf class is installed under the intermediate package';
is Foo::Deep.^name, 'Foo::Deep',
    'intermediate package of nested multipart package keeps enclosing prefix';
is Foo::Deep::Nested::Leaf.^name, 'Foo::Deep::Nested::Leaf',
    'leaf package of nested multipart package keeps full name';
