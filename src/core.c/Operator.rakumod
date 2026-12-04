my class X::Trait::Invalid { ... }
#-------------------------------------------------------------------------------
# A subroutine that is also an operator

my class Operator { # declared in BOOTSTRAP
    # class Operator is Sub
    #     has str                $!category;
    #     has OperatorProperties $!properties;

    # Old style prec hash, should probably be DEPRECATED
    method prec(Operator:D: |c --> Hash:D) { self.properties.prec(|c) }

    # Return the Operator object where properties need to be set
    method properties-target(Operator:D:) is implementation-detail {
        nqp::isconcrete(nqp::getattr(self,Routine,'@!dispatchees'))
          ?? self
          !! (nqp::getattr(self,Routine,'$!dispatcher') // self)
    }

    # Return the operator category of the proto of the invocant
    method category(Operator:D:) {
        nqp::getattr_s(self.properties-target,Operator,'$!category')
    }

    # Return the OperatorProperties of the proto of the invocant
    method properties(Operator:D: --> OperatorProperties) {
        nqp::getattr(self.properties-target,Operator,'$!properties')
    }

    method precedence(Operator:D:   --> Str:D) { self.properties.precedence  }
    method associative(Operator:D:  --> Str:D) { self.properties.associative }
    method thunky(Operator:D:       --> Str:D) { self.properties.thunky      }
    method iffy(Operator:D:        --> Bool:D) { self.properties.iffy.Bool   }

    method reducer(Operator:D: --> Callable:D) { self.properties.reducer }

    # Set operator properties, usually called through trait_mods
    method equiv(Operator:D: &op --> Nil) {
        nqp::bindattr(self.properties-target,Operator,'$!properties',
          &op.properties.equiv(self.associative)
        )
    }
    method tighter(Operator:D: &op --> Nil) {
        nqp::bindattr(self.properties-target,Operator,'$!properties',
          &op.properties.tighter(self.associative)
        )
    }
    method looser(Operator:D: &op --> Nil) {
        nqp::bindattr(self.properties-target,Operator,'$!properties',
          &op.properties.looser(self.associative)
        )
    }
    method assoc(Operator:D: Str:D $associative --> Nil) {
        nqp::bindattr(self.properties-target,Operator,'$!properties',
          self.properties.new(:$associative)
        )
    }

    proto method set-properties(|) {*}
    multi method set-properties(Operator:D:) {
        my str $name     = self.name;
        my str $category = OperatorProperties.category-for-name($name);
        nqp::bindattr(self.properties-target,Operator,'$!properties',
          OperatorProperties."$category"(
            OperatorProperties.sym-for-name($name)
          )
        )
    }
    multi method set-properties(Operator:D: OperatorProperties:D $properties) {
        nqp::bindattr(self.properties-target,Operator,'$!properties',
          $properties
        )
    }

    # Helper method to apply a trait by name and given operator target string
    # using information of target operator of the same category
    method apply-operator-trait(Operator:D:
      Str:D $trait, Str:D $target --> Nil
    ) is implementation-detail {
        my str $name  = self.name;
        my int $index = nqp::index($name,':');
        die "Operator given to 'is $trait' does not appear to be an operator"
          if $index < 0;

        my $fqn := '&'
          ~ nqp::substr($name,0,$index)
          ~ ($target.contains('<') || $target.contains('>')
              ?? ":«$target»"
              !! ":<$target>"
            );
        nqp::istype((my $op := ::($fqn)),Failure)
          ?? $op.throw
          !! self."$trait"($op)
    }

    method invalid($what, $subtype) is implementation-detail {
        X::Comp::Trait::Invalid.new(
          :type<is>, :subtype<tighter>, :declaring($what.^name.lc),
          :name($what.name), :reason("can only be applied to operators")
        ).throw
    }
}

multi sub trait_mod:<is>(Routine:D $r, :&equiv! --> Nil) {
    Operator.invalid($r, 'equiv');
}
multi sub trait_mod:<is>(Operator:D $o, :&equiv! --> Nil) {
    $o.equiv(&equiv)
}
multi sub trait_mod:<is>(Operator:D $o, Str:D :$equiv! --> Nil) {
    $o.apply-operator-trait('equiv', $equiv)
}

multi sub trait_mod:<is>(Routine:D $r, :&tighter! --> Nil) {
    Operator.invalid($r, 'tighter');
}
multi sub trait_mod:<is>(Operator:D $o, :&tighter! --> Nil) {
    $o.tighter(&tighter)
}
multi sub trait_mod:<is>(Operator:D $o, Str:D :$tighter! --> Nil) {
    $o.apply-operator-trait('tighter', $tighter)
}

multi sub trait_mod:<is>(Routine:D $r, :&looser! --> Nil) {
    Operator.invalid($r, 'looser');
}
multi sub trait_mod:<is>(Operator:D $o, :&looser! --> Nil) {
    $o.looser(&looser)
}
multi sub trait_mod:<is>(Operator:D $o, Str:D :$looser! --> Nil) {
    $o.apply-operator-trait('looser', $looser)
}

multi sub trait_mod:<is>(Routine:D $r, :$assoc! --> Nil) {
    Operator.invalid($r, 'assoc');
}
multi sub trait_mod:<is>(Operator:D $o, :$assoc! --> Nil) {
    $o.assoc($assoc)
}

# vim: expandtab shiftwidth=4
