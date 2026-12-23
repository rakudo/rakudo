# Anything doing RakuAST::Meta is capable of producing a meta-object. Note
# that meta-object is used in a very general sense: it's any object that
# models a program element that still exists until runtime. The meta-object
# of a class is actually its type object, not its HOW.
# meta-object accepts optional :$resolver and :$context. Nodes whose
# PRODUCE-META-OBJECT needs them (Package, Class, Role) get full compile
# time composition when both are passed; the bare call falls back to a
# degraded compose where accessors are generated at runtime. The cache is
# shared between both paths, so the first call wins.
role RakuAST::Meta
  does RakuAST::CompileTimeValue
{
    has Mu  $!cached-meta-object;
    has int $!meta-object-produced;

    method meta-object(:$resolver, :$context) {
        unless $!meta-object-produced {
            # A stubbed meta-object comes first, so the full one can refer
            # to it.
            self.stubbed-meta-object(:$resolver, :$context)
              if nqp::istype(self, RakuAST::StubbyMeta);
            my $obj := nqp::isconcrete($resolver) && nqp::isconcrete($context)
              ?? self.PRODUCE-META-OBJECT(:$resolver, :$context)
              !! self.PRODUCE-META-OBJECT();
            nqp::bindattr(self,RakuAST::Meta,'$!cached-meta-object',$obj);
            nqp::bindattr_i(self,RakuAST::Meta,'$!meta-object-produced',1);
        }
        $!cached-meta-object
    }

    # For when the user would be fine with a stubbed meta-object but may
    # also deal with objects that don't stub and instead just have a fully
    # initialized meta-object available.
    method stubbed-meta-object(:$resolver, :$context) {
        self.meta-object(:$resolver, :$context)
    }

    method has-meta-object() { $!meta-object-produced }

    # Replace the meta-object with one made elsewhere.
    method IMPL-SET-META-OBJECT(Mu $value) {
        nqp::bindattr(self, RakuAST::Meta, '$!cached-meta-object', $value);
        nqp::bindattr_i(self,RakuAST::Meta,'$!meta-object-produced',1);
    }

    # Drop the produced meta-object so the next request makes a new one,
    # for a node mutated after its BEGIN time in a way the meta-object
    # reflects. Code already compiled against the old one keeps it. The
    # traits apply again to the one made next, since their calls are what
    # set their flags on the object.
    method IMPL-CLEAR-META-OBJECT() {
        nqp::bindattr(self,RakuAST::Meta,'$!cached-meta-object',Mu);
        nqp::bindattr_i(self,RakuAST::Meta,'$!meta-object-produced',0);
        if nqp::istype(self,RakuAST::TraitTarget) {
            for self.IMPL-TRAITS {
                $_.IMPL-CLEAR-APPLIED;
            }
        }
        Nil
    }

    method compile-time-value() { self.meta-object }
}

# Anything doing RakuAST::StubbyMeta is not only capable of producing a
# meta-object, but can also produce a stub of one. This is important for
# cases where we have circularities (for example, a class has attributes and
# needs them when it is composed, but furthermore an attribute needs to
# reference the class; in this case the attribute will just want the stubbed
# meta-object of the class.
role RakuAST::StubbyMeta
  does RakuAST::Meta
{
    has Mu  $!cached-stubbed-meta-object;
    has int $!stubbed-meta-object-produced;

    method stubbed-meta-object(:$resolver, :$context) {
        unless $!stubbed-meta-object-produced {
            my $obj := nqp::isconcrete($resolver) && nqp::isconcrete($context)
              ?? self.PRODUCE-STUBBED-META-OBJECT(:$resolver, :$context)
              !! self.PRODUCE-STUBBED-META-OBJECT;
            nqp::bindattr(self,RakuAST::StubbyMeta,
              '$!cached-stubbed-meta-object',$obj
            );
            nqp::bindattr_i(self,RakuAST::StubbyMeta,
              '$!stubbed-meta-object-produced',1
            );
        }
        $!cached-stubbed-meta-object
    }

    method has-stubbed-meta-object() { $!cached-stubbed-meta-object }

    # Replace the stubbed meta-object with one made elsewhere.
    method IMPL-SET-STUBBED-META-OBJECT(Mu $value) {
        nqp::bindattr(self,RakuAST::StubbyMeta,
          '$!cached-stubbed-meta-object',$value
        );
        nqp::bindattr_i(self,RakuAST::StubbyMeta,
          '$!stubbed-meta-object-produced',1
        );
    }

    method compile-time-value() { self.stubbed-meta-object }
}
