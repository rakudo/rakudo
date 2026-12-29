# Some kind of type (done by all kinds of things that result in a type).
class RakuAST::Type
  is RakuAST::Term
{
    # Checks if the type is statically known to be some particular type
    # (provided as the type object, not as another RakuAST node).
    method is-known-to-be(Mu $type --> Bool) {
        nqp::isconcrete($type)
          ?? nqp::die('Expected a type object')
          !! nqp::istype(self,RakuAST::Lookup)
               && self.is-resolved
               && nqp::istype(
                    (my $resolution := self.resolution),
                    RakuAST::CompileTimeValue
                  )
               && nqp::istype($resolution.compile-time-value,$type)
    }
    method is-known-to-be-exactly(Mu $type --> Bool) {
        nqp::isconcrete($type)
          ?? nqp::die('Expected a type object')
          !! nqp::istype(self,RakuAST::Lookup)
               && self.is-resolved
               && nqp::istype(
                    (my $resolution := self.resolution),
                    RakuAST::CompileTimeValue
                  )
               && nqp::eqaddr($resolution.compile-time-value,$type)
    }

    method dba() { 'type' }
    method is-native() { False }
    method is-coercive() { False }

    method IMPL-BASE-TYPE() { self }
    method IMPL-TARGET-TYPE() { self }

    # The type to use for e.g. default values, i.e. Int on a Int:D
    # constrainted variable.  Or Foo[Int] on Foo:D[Int](Bar)
    method IMPL-VALUE-TYPE() { self }

    # Returns the value itself, unless it's a DefiniteHOW, in which case,
    # it returns its base type. Behaviour available in 6.d and later only.
    method IMPL-MAYBE-DEFINITE-HOW-BASE($v) {
        self.IMPL-LANGUAGE-REVISION >= 2
          && nqp::eqaddr($v.HOW,Metamodel::DefiniteHOW)
          ?? $v.HOW.base_type: $v
          !! $v
    }

    # If type does LanguageRevision then check what language it was created
    # with. Otherwise base decision on the current compiler.
    method IMPL-MAYBE-NOMINALIZE($v) {
        my $HOW := $v.HOW;
        (nqp::can($HOW,'language_revision')
          ?? $HOW.language_revision($v) < 3
          !! self.IMPL-LANGUAGE-REVISION < 3
        )
          ?? self.IMPL-MAYBE-DEFINITE-HOW-BASE($v)
          !! $HOW.archetypes($v).nominalizable
            ?? $HOW.nominalize($v)
            !! $v
    }

    # Like IMPL-MAYBE-NOMINALIZE, but always nominalizes coercive types so
    # the value used for a Scalar's default is the coercion's nominal target
    # rather than the coercion type itself.
    method IMPL-NOMINALIZE-FOR-DEFAULT($v) {
        my $HOW := $v.HOW;
        nqp::not_i($HOW.archetypes($v).coercive)
          && (nqp::can($HOW,'language_revision')
               ?? $HOW.language_revision($v) < 3
               !! self.IMPL-LANGUAGE-REVISION < 3
        ) ?? self.IMPL-MAYBE-DEFINITE-HOW-BASE($v)
          !! $HOW.archetypes($v).nominalizable
            ?? $HOW.nominalize($v)
            !! $v
    }
}

# A simple type name, e.g. Int, Foo::Bar, etc.
class RakuAST::Type::Simple
  is RakuAST::Type
  does RakuAST::Lookup
  does RakuAST::Meta
  does RakuAST::ParseTime
{
    has RakuAST::Name $.name;
    has Mu            $!package;
    has RakuAST::Node $!lexical;
    has str           $!ins-lexical-name;

    method new(RakuAST::Name $name) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Type::Simple,'$!name',$name);
        $obj
    }

    method from-identifier(Str $identifier) {
        self.new(RakuAST::Name.from-identifier($identifier))
    }

    method from-identifier-parts(*@identifiers) {
        self.new(RakuAST::Name.from-identifier-list(@identifiers))
    }

    method from-identifier-list(@identifiers) {
        self.new(RakuAST::Name.from-identifier-list(@identifiers))
    }

    method build-bind-exception(RakuAST::Resolver $resolver) {
        $resolver.build-exception('X::Bind::Rebind',
           :target(self.meta-object.raku), :is-type(1)
        )
    }

    method undeclared-symbol-details() {
        RakuAST::UndeclaredSymbolDescription::Type.new(self.name.canonicalize)
    }

    method return-type() {
        self.is-resolved ?? self.resolved-value !! Mu
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr(self,RakuAST::Type::Simple,
          '$!package',$resolver.current-package
        );
        my $name := $!name;
        my $resolved := $resolver.resolve-name-constant($name)
          unless $name.is-empty;

        if $resolved {
            self.set-resolution($resolved);

            my $value := $resolved.compile-time-value;

            # Resolve the first-segment lexical whenever the name is multi-part
            # and the stash walk will be needed at emit time: for generic types
            # (role instantiation will replace them) and for package stubs
            # (could be replaced later).
            if $name.is-multi-part
              && (RakuAST::IMPL::Archetypes.generic($value)
                  || nqp::istype($value.HOW, Metamodel::PackageHOW)) {
                if (my $first-part := $resolver.resolve-lexical-constant(
                     $name.first-part.name
                  )) {
                    nqp::bindattr(self,RakuAST::Type::Simple,
                      '$!lexical',$first-part
                    );
                }
            }
        }

        # A ::? name is declared on entering the package it names, so one
        # missing here is not going to be declared later.
        elsif nqp::eqat($name.canonicalize,'::?',0) {
            my $exception := $resolver.build-exception('X::NoSuchSymbol',
              :symbol($!name.canonicalize)
            );
            if nqp::can($exception, 'SET_FILE_LINE')
              && (my $origin := self.origin) {
                my $match := $origin.as-match;
                $exception.SET_FILE_LINE($match.file, $match.line);
            }
            $exception.throw;
        }
    }

    # Second chance to resolve for compiling the setting.
    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.PERFORM-PARSE($resolver, $context) unless self.is-resolved;

        if self.is-resolved {
            my $value := self.resolved-value;

            self.add-sunk-worry(
              $resolver, self.origin ?? self.origin.Str !! self.DEPARSE
            ) if self.sunk
              && nqp::not_i(nqp::eqaddr($value,Nil));

            if nqp::can($value.HOW,'archetypes')
              && $value.HOW.archetypes.generic {
                my str $candidate := '!INS_OF_' ~ $value.HOW.name($value);
                nqp::bindattr_s(self,RakuAST::Type::Simple,
                  '$!ins-lexical-name',$candidate
                ) if $resolver.resolve-lexical-constant($candidate);
            }
        }
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        self.resolved-value
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $name := $!name;

        if self.is-resolved {
            my $value := self.resolved-value;

            if RakuAST::IMPL::Archetypes.generic($value) {

                # If the resolved type is a nested package inside a parametric
                # role, prefer the `!INS_OF_<fullname>` instantiation lexical
                # that its IMPL-COMPOSE registered with the role. The role's
                # resolve_instantiations call rebinds that lexical to the
                # concretization per specialization, so method bodies that
                # reference the nested package see the specialization's copy.
                if nqp::not_i(nqp::isnull_s($!ins-lexical-name))
                  && $!ins-lexical-name {
                    QAST::Var.new(:name($!ins-lexical-name), :scope<lexical>)
                }

                # Multi-part generic names whose Type::Simple.IMPL-EXPR-QAST
                # fires before PERFORM-CHECK had a chance to stash the
                # instantiation-lexical name (happens for attribute-type
                # references that are emitted during early class/role
                # composition). The matching `!INS_OF_<fullname>` lexical
                # was declared on the enclosing role body by the time this
                # QAST actually runs. Gated via the shared filter on
                # RakuAST::Package; a parametric generic type was never
                # queued so would not have a matching `!INS_OF_*` lexical.
                elsif $name.is-multi-part
                  && RakuAST::Package.IMPL-IS-INSTANTIATION-REGISTRABLE(
                       $value
                     ) {
                    QAST::Var.new(:name('!INS_OF_' ~ $value.HOW.name($value)),
                      :scope<lexical>
                    )
                }

                # For multi-part names, canonicalize is 'S::G' but only the
                # first part is a real lexical; walk into its stash instead.
                # Also serves as the fallback for parametric multi-part
                # generics that the registrable-filter excluded above.
                elsif $name.is-multi-part && $!lexical {
                    $name.IMPL-QAST-PACKAGE-LOOKUP(
                      $context, $!package, :lexical($!lexical), :global-fallback
                    )
                }
                else {
                    QAST::Var.new(:name($name.canonicalize), :scope<lexical>)
                }
            }

            # Package stub could be replaced later, thus we need to look
            # it up at runtime.
            elsif $name.is-multi-part
              && nqp::istype($value.HOW,Metamodel::PackageHOW) {
                $name.IMPL-QAST-PACKAGE-LOOKUP(
                  $context, $!package, :lexical($!lexical), :global-fallback
                )
            }
            # We must always look up GLOBAL at runtime. Otherwise we'd e.g.
            # use the setting's GLOBAL in EVAL.
            elsif $name.canonicalize eq 'GLOBAL' {
                QAST::Op.new(:op<getcurhllsym>,
                  QAST::SVal.new(:value<GLOBAL>)
                );
            }
            else {
                $context.ensure-sc($value);
                QAST::WVal.new(:$value)
            }
        }

        # Try again at runtime
        elsif $name.is-multi-part {
            if $!lexical {
                $name.IMPL-QAST-PACKAGE-LOOKUP(
                  $context, $!package, :lexical($!lexical), :global-fallback
                )
            }
            else {
                # No other choice than to do a runtime lookup in GLOBAL
                RakuAST::Name.new(
                  RakuAST::Name::Part::Simple.new('GLOBAL'),
                  |$name.IMPL-UNWRAP-LIST($name.parts)
                ).IMPL-QAST-PACKAGE-LOOKUP($context, Mu, :global-fallback)
            }
        }

        # Just a variable access
        else {
            QAST::Var.new(:name($name.canonicalize), :scope<lexical>)
        }
    }

    method IMPL-CAN-INTERPRET() {
        self.is-resolved
          && nqp::istype(self.resolution,RakuAST::CompileTimeValue)
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.resolved-value
    }

    # This probably needs a better heuristic or be implemented as an attribute
    method is-native(--> Bool) {
        my str $name := $!name.canonicalize;
        nqp::lc($name) eq $name
    }

    method is-coercive(--> Bool) {
        my $type := self.resolved-value;
        ?$type.HOW.archetypes($type).coercive
    }

    method visit-children(Code $visitor) { $visitor($!name) }
}

# A simple type name, e.g. Int, IO::Path, etc. that should be looked up in the
# setting.
class RakuAST::Type::Setting
  is RakuAST::Type::Simple
{
    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $resolved := $resolver.resolve-name-constant-in-setting(self.name);
        self.set-resolution($resolved) if $resolved;
    }
}

class RakuAST::Type::Derived
  is RakuAST::Type
{
    has RakuAST::Type $.base-type;

    method is-coercive() { self.base-type.is-coercive }

    method IMPL-BASE-TYPE() {
        nqp::istype((my $base-type := $!base-type),RakuAST::Type::Derived)
          ?? $base-type.IMPL-BASE-TYPE
          !! $base-type
    }
}

class RakuAST::Type::Coercion
  is RakuAST::Type::Derived
  does RakuAST::Meta
  does RakuAST::BeginTime
{
    has RakuAST::Type $.constraint;

    method new(RakuAST::Type :$base-type!, Mu :$constraint) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Type::Derived,'$!base-type', $base-type);
        nqp::bindattr($obj,RakuAST::Type::Coercion,'$!constraint',
          $constraint // RakuAST::Type::Setting.from-identifier("Any")
        );
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $!constraint.to-begin-time($resolver, $context);
    }

    method is-coercive() { True }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        Metamodel::CoercionHOW.new_type(
          self.base-type.compile-time-value,
          $!constraint.meta-object,
        )
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # If either the base type or constraint is generic (e.g. `T()` inside
        # a parametric role), the pre-composed CoercionHOW wraps the
        # un-substituted generic. Emit a runtime CoercionHOW.new_type call so
        # role specialization sees the concrete type(s).
        my $base-type := self.base-type;
        if RakuAST::IMPL::Archetypes.generic($base-type.compile-time-value)
          || RakuAST::IMPL::Archetypes.generic($!constraint.compile-time-value)
        {
            $context.ensure-sc(Metamodel::CoercionHOW);
            QAST::Op.new(:op<callmethod>, :name<new_type>,
              QAST::WVal.new(:value(Metamodel::CoercionHOW)),
              $base-type.IMPL-EXPR-QAST($context),
              $!constraint.IMPL-EXPR-QAST($context),
            )
        }
        else {
            QAST::WVal.new(:value($context.ensure-sc(self.meta-object)))
        }
    }

    method IMPL-CAN-INTERPRET() {
        my $base-type := self.base-type;

        # Generic base/constraint must go through IMPL-EXPR-QAST's runtime
        # branch; interpreting would bake the un-substituted meta-object.
        nqp::istype($base-type,RakuAST::CompileTimeValue)
          && !RakuAST::IMPL::Archetypes.generic(
                $base-type.compile-time-value
             )
          && nqp::istype($!constraint,RakuAST::CompileTimeValue)
          && !RakuAST::IMPL::Archetypes.generic(
                $!constraint.compile-time-value
             )
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.meta-object
    }

    method visit-children(Code $visitor) {
        $visitor(self.base-type);
        $visitor($!constraint);
    }

    method is-simple-lexical-declaration() { False }

    method IMPL-TARGET-TYPE() {
        my $base-type := self.base-type;
        nqp::istype($base-type,RakuAST::Type::Coercion)
          ?? $base-type.IMPL-TARGET-TYPE
          !! $base-type
    }

    method IMPL-VALUE-TYPE() {
        self.IMPL-TARGET-TYPE.IMPL-VALUE-TYPE
    }
}

class RakuAST::Type::Definedness
  is RakuAST::Type::Derived
  does RakuAST::Meta
{
    has Bool $.definite;
    has Bool $.through-pragma;

    method new(
      RakuAST::Type :$base-type!,
               Bool :$definite!,
               Bool :$through-pragma
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Type::Derived, '$!base-type', $base-type);
        nqp::bindattr($obj, RakuAST::Type::Definedness, '$!definite',
          $definite ?? True !! False);
        nqp::bindattr($obj, RakuAST::Type::Definedness, '$!through-pragma',
          $through-pragma ?? True !! False);
        $obj
    }

    method name() {
        my str $name := self.base-type.name.canonicalize;
        RakuAST::Name.from-identifier:
          $!through-pragma
            ?? $name
            !! $name ~ ($!definite ?? ':D' !! ':U')
    }

    method IMPL-IMPLICIT() {
        $!through-pragma ?? ($!definite ?? ':D' !! ':U') ~ ' by pragma' !! ''
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        Metamodel::DefiniteHOW.new_type(
            :base_type(self.base-type.compile-time-value),
            :definite($!definite),
        );
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $base-type := self.base-type;

        # If the base type is generic (e.g. `T:D` inside a parametric role),
        # the pre-composed DefiniteHOW wraps the un-substituted generic. Emit
        # a runtime DefiniteHOW.new_type call that consumes the base-type's
        # lexical lookup so role specialization sees the concrete base.
        if RakuAST::IMPL::Archetypes.generic($base-type.compile-time-value) {
            $context.ensure-sc(Metamodel::DefiniteHOW);
            my $base-qast := $base-type.IMPL-EXPR-QAST($context);
            $base-qast.named('base_type');
            my $definite-qast := QAST::WVal.new(
              :value($!definite ?? True !! False)
            );
            $definite-qast.named('definite');
            QAST::Op.new(:op<callmethod>, :name<new_type>,
              QAST::WVal.new(:value(Metamodel::DefiniteHOW)),
              $base-qast,
              $definite-qast,
            )
        }
        else {
            QAST::WVal.new(:value($context.ensure-sc(self.meta-object)))
        }
    }

    method IMPL-CAN-INTERPRET() {
        # Generic base must go through IMPL-EXPR-QAST's runtime branch;
        # interpreting would bake the un-substituted meta-object. Note: the
        # cached PRODUCE-META-OBJECT result still reflects the un-substituted
        # generic, so any caller other than IMPL-EXPR-QAST/IMPL-INTERPRET
        # that pulls .meta-object on a generic-base node receives the wrong
        # thing; no such caller is hit on the role specialization paths
        # currently, but the asymmetry is intentional and bounded here.
        nqp::istype(self.base-type, RakuAST::CompileTimeValue)
        && !RakuAST::IMPL::Archetypes.generic(self.base-type.compile-time-value)
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.meta-object
    }

    method IMPL-VALUE-TYPE() { self.base-type }

    method is-simple-lexical-declaration() { False }

    method visit-children(Code $visitor) {
        $visitor(self.base-type.IMPL-VALUE-TYPE);
    }
}

# The :_ smiley.  The meta-object is the base type itself, the node
# exists so the smiley is written back.
class RakuAST::Type::AnyDefinedness
  is RakuAST::Type::Derived
  does RakuAST::Meta
{
    method new(RakuAST::Type :$base-type!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Type::Derived,'$!base-type',$base-type);
        $obj
    }

    method name() {
        RakuAST::Name.from-identifier(self.base-type.name.canonicalize ~ ':_')
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        self.base-type.compile-time-value
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        self.base-type.IMPL-EXPR-QAST($context)
    }

    method IMPL-CAN-INTERPRET() {
        self.base-type.IMPL-CAN-INTERPRET
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.base-type.IMPL-INTERPRET($ctx)
    }

    method IMPL-VALUE-TYPE() { self.base-type }
    method is-native() { self.base-type.is-native }
    method is-simple-lexical-declaration() { False }

    method visit-children(Code $visitor) {
        $visitor(self.base-type.IMPL-VALUE-TYPE);
    }
}

class RakuAST::Type::Capture
  is RakuAST::Type
  does RakuAST::Declaration
  does RakuAST::Meta
{
    has RakuAST::Name $.name;
    has str           $.smiley;

    method new(RakuAST::Name $name, str :$smiley) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Type::Capture, '$!name', $name);
        my str $written := $smiley // '';
        my constant SMILEYS := nqp::hash("D", 1, "U", 1, "_", 1, "", 1);
        nqp::die("A type capture smiley is D, U or _, not '$written'")
          unless nqp::existskey(SMILEYS,$written);
        nqp::bindattr_s($obj, RakuAST::Type::Capture, '$!smiley', $written);
        $obj
    }

    method from-identifier(Str $identifier, str $smiley?) {
        self.new(RakuAST::Name.from-identifier($identifier), :$smiley)
    }

    # The definedness the smiley asks for, Bool when neither :D nor :U
    method definite() {
        $!smiley eq 'D' ?? True !! $!smiley eq 'U' ?? False !! Bool
    }

    method lexical-name() {
        $!name.canonicalize
    }

    method generate-lookup() {
        my $lookup := RakuAST::Term::Name.new($!name);
        $lookup.set-resolution(self);
        $lookup
    }

    method default-scope() { 'my' }

    method ALLOWED-SCOPES() { ['my'] }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        Metamodel::GenericHOW.new_type(
            :name($!name.canonicalize),
        );
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        self.IMPL-LOOKUP-QAST($context)
    }

    method IMPL-QAST-DECL(RakuAST::IMPL::QASTContext $context) {
        QAST::Var.new(:name($!name.canonicalize),
          :scope<lexical>, :decl<static>
        )
    }

    method IMPL-BIND-QAST(RakuAST::IMPL::QASTContext $context, Mu $source-qast) {
        QAST::Op.new(
            :op('bind'),
            QAST::Var.new( :scope('lexical'), :name($!name.canonicalize) ),
            QAST::Op.new(:op('what'), $source-qast)
        )
    }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Var.new( :name($!name.canonicalize), :scope('lexical') )
    }

    method IMPL-CAN-INTERPRET() {
        True
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.meta-object
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
    }
}

class RakuAST::Type::Parameterized
  is RakuAST::Type::Derived
  does RakuAST::Meta
  does RakuAST::BeginTime
{
    has RakuAST::ArgList $.arglist;

    method new(
         RakuAST::Type :$base-type!,
      RakuAST::ArgList :$arglist,
      RakuAST::ArgList :$args
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Type::Derived, '$!base-type', $base-type);
        nqp::bindattr($obj, RakuAST::Type::Parameterized,
          '$!arglist',$arglist // $args // RakuAST::ArgList.new);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor(self.base-type);
        $visitor($!arglist);
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $ptype := self.IMPL-BASE-TYPE.compile-time-value;
        unless nqp::can($ptype.HOW, 'parameterize') || ($*COMPILING_CORE_SETTING // 0) == 1 {
            $resolver.build-exception('X::NotParametric', type => $ptype).throw;
        }

        my $args := $!arglist.ARGS;
        my int $fail;
        for $args -> $arg {
            if nqp::istype($arg, RakuAST::Lookup) && !$arg.is-resolved && $arg.needs-resolution {
                $resolver.add-node-unresolved-after-check-time($arg);
                $fail := 1;
            }
        }
        if $fail {
            $resolver.produce-compilation-exception.throw;
        }

    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # Force parameterization now
        self.meta-object
          if $!arglist.IMPL-HAS-ONLY-COMPILE-TIME-VALUES
          && !$resolver.have-check-time-problems;
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        # An argument that needs a heredoc awaiting its body has no value yet.
        my $heredoc := RakuAST::Heredoc.IMPL-AWAITING-IN($!arglist);
        $heredoc.IMPL-PREMATURE if nqp::isconcrete($heredoc);
        if !$!arglist.args {
            self.base-type.compile-time-value
        }
        elsif $!arglist.IMPL-HAS-ONLY-COMPILE-TIME-VALUES(:allow-generic, :allow-variable) {
            my $args  := $!arglist.IMPL-COMPILE-TIME-VALUES;
            my @pos   := nqp::atpos($args,0);
            my %named := nqp::atpos($args,1);
            my $ptype := self.IMPL-BASE-TYPE.compile-time-value;
            $ptype.HOW.parameterize($ptype, |@pos, |%named)
        }
        elsif nqp::isconcrete(self.IMPL-ARG-VALUES-NOW) {
            my $values := self.IMPL-ARG-VALUES-NOW;
            my @pos    := nqp::atpos($values,0);
            my %named  := nqp::atpos($values,1);
            my $ptype  := self.IMPL-BASE-TYPE.compile-time-value;
            $ptype.HOW.parameterize($ptype, |@pos, |%named)
        }
        elsif nqp::isconcrete($resolver) && nqp::isconcrete($context)
          && ($*COMPILING_CORE_SETTING // 0) != 1
          && nqp::can(self.IMPL-BASE-TYPE.compile-time-value.HOW, 'parameterize') {
            # Mirror legacy World.compile_time_evaluate. For arguments
            # without a compile-time value, evaluate the expression via
            # IMPL-BEGIN-TIME-EVALUATE.
            my @pos;
            my %named;
            my int $usable := 1;
            my int $sorries-before := nqp::elems(self.IMPL-UNWRAP-LIST(self.sorries));
            for $!arglist.ARGS -> $arg {
                my $expr := nqp::istype($arg,RakuAST::NamedArg)
                  ?? $arg.named-arg-value
                  !! $arg;
                my $value;
                if $expr.has-compile-time-value {
                    $value := $expr.maybe-compile-time-value;
                }
                elsif nqp::istype($expr, RakuAST::Expression) && $expr.IMPL-PRIMED {
                    # A WhateverCode argument. Compile the prime as a static
                    # block so it is one code object with an outer frame the
                    # compunit can serialize, rather than one built by running a
                    # throwaway BEGIN-time thunk. Mirrors the subset `where` path.
                    $expr.IMPL-PRIMED.IMPL-QAST-BLOCK-AHEAD-OF-UNIT($resolver,
                      $context, :blocktype<declaration_static>, :expression($expr));
                    $value := $expr.IMPL-PRIMED.meta-object;
                }
                elsif nqp::istype($expr, RakuAST::Expression) {
                    # IMPL-BEGIN-TIME-EVALUATE attaches a thunk to the
                    # expression by mutating its `$!thunks` attribute.
                    # Save and restore so this evaluation does not change
                    # later runtime emission for the same node.
                    my $saved := nqp::getattr($expr, RakuAST::Expression, '$!thunks');
                    $value := self.IMPL-BEGIN-TIME-EVALUATE($expr, $resolver, $context);
                    nqp::bindattr($expr, RakuAST::Expression, '$!thunks', $saved);
                }
                else {
                    $usable := 0;
                    last;
                }

                if nqp::istype($arg, RakuAST::NamedArg) {
                    %named{$arg.named-arg-name} := $value;
                }
                else {
                    nqp::push(@pos, $value);
                }
            }

            # IMPL-BEGIN-TIME-EVALUATE on a CheckTime traps errors as
            # add-sorry on self. A sorry delta means the loop failed.
            my int $sorries-after := nqp::elems(self.IMPL-UNWRAP-LIST(self.sorries));
            if $usable && $sorries-after == $sorries-before {
                my $ptype := self.IMPL-BASE-TYPE.compile-time-value;
                $ptype.HOW.parameterize($ptype, |@pos, |%named)
            }
            else {
                nqp::die('Cannot do compile time parameterization with these args');
            }
        }
        else {
            my $args := $!arglist.ARGS;
            if nqp::istype(nqp::atpos($args,0),RakuAST::QuotedString) {
                my int $is-only-quoted-string;
                my int $arg-count;
                for $args {
                    $is-only-quoted-string := nqp::istype($_, RakuAST::QuotedString);
                    ++$arg-count;
                    last unless $is-only-quoted-string;
                }
                if $is-only-quoted-string {
                    my @literals;
                    for $args {
                        my $literal := $_.literal-value;
                        if nqp::isconcrete($literal) {
                            @literals.push: $literal;
                        }
                    }
                    unless nqp::elems(@literals) == $arg-count {
                        nqp::die('Not all RakuAST::QuotedString objects have literal values');
                    }
                    my $ptype := self.IMPL-BASE-TYPE.compile-time-value;
                    $ptype.HOW.parameterize($ptype, |@literals);
                }
            }
            else {
                nqp::die('Cannot do compile time parameterization with these args');
            }
        }
    }

    # The values of the arguments while compiling, or null when one has none.
    # An argument naming a lexical from the outer context of an EVAL or REPL
    # line takes the value it holds, as other type syntax does.
    method IMPL-ARG-VALUES-NOW() {
        my $arglist := $!arglist;
        my @pos;
        my %named;
        for $arglist.ARGS -> $arg {
            nqp::isnull(
              my $value := self.IMPL-ARG-VALUE-NOW(
                $arglist.IMPL-ARG-COMPILE-TIME-SOURCE($arg)
              )
            ) ?? (return nqp::null)
              !! nqp::istype($arg,RakuAST::NamedArg)
                ?? nqp::bindkey(%named,$arg.named-arg-name,$value)
                !! nqp::push(@pos,$value);
        }
        [@pos, %named]
    }

    # The value of one argument while compiling, or null when it has none. A
    # comma list has the List of the values of its operands.
    method IMPL-ARG-VALUE-NOW(Mu $expr) {
        if $expr.has-compile-time-value {
            $expr.maybe-compile-time-value
        }
        elsif nqp::istype($expr, RakuAST::Term::Name) && $expr.is-resolved
          && nqp::istype($expr.resolution, RakuAST::Declaration::External) {
            my $value := $expr.resolution.maybe-compile-time-value;
            nqp::isnull($value) || !$expr.name.is-package-lookup
              ?? $value
              !! nqp::who($value)
        }
        # A ::? name has no compile time value of its own, but resolves to one
        elsif nqp::istype($expr, RakuAST::Var::Lexical::Constant)
          && $expr.is-resolved {
            $expr.resolution.maybe-compile-time-value
        }
        elsif nqp::istype($expr, RakuAST::Type::Parameterized) {
            my $inner := $expr.IMPL-ARG-VALUES-NOW;
            return nqp::null() if nqp::isnull($inner);
            my @inner-pos   := $inner[0];
            my %inner-named := $inner[1];
            my $ptype := $expr.IMPL-BASE-TYPE.compile-time-value;
            $ptype.HOW.parameterize($ptype, |@inner-pos, |%inner-named)
        }
        elsif nqp::istype($expr, RakuAST::ApplyListInfix)
          && nqp::istype($expr.infix, RakuAST::Infix)
          && $expr.infix.operator eq ',' {
            my @values;
            for self.IMPL-UNWRAP-LIST($expr.operands) {
                my $value := nqp::istype($_, RakuAST::NamedArg)
                  ?? ($_.IMPL-CAN-INTERPRET
                       ?? $_.IMPL-INTERPRET(RakuAST::IMPL::InterpContext.new)
                       !! nqp::null())
                  !! self.IMPL-ARG-VALUE-NOW(
                       $!arglist.IMPL-ARG-COMPILE-TIME-SOURCE($_));
                return nqp::null() if nqp::isnull($value);
                nqp::push(@values, $value);
            }
            my $value := nqp::create(List);
            nqp::bindattr($value, List, '$!reified', @values);
            $value
        }
        else {
            nqp::null()
        }
    }

    # A parameterization of arguments known at compile time is the one formed
    # then, unless it is generic, which is instantiated where it is reached.
    method IMPL-EVALUATES-TO-COMPILE-TIME-VALUE() {
        !$!arglist.args || $!arglist.IMPL-HAS-ONLY-COMPILE-TIME-VALUES
          && !RakuAST::IMPL::Archetypes.generic(self.meta-object) ?? True !! False
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        if !$!arglist.args {
            my $value := self.base-type.compile-time-value;
            $context.ensure-sc($value);
            QAST::WVal.new(:$value)
        }
        elsif self.IMPL-EVALUATES-TO-COMPILE-TIME-VALUE {
            my $value := self.meta-object;
            $context.ensure-sc($value);
            QAST::WVal.new(:$value)
        }
        else {
            my $ptype := self.base-type.compile-time-value;
            $context.ensure-sc($ptype);
            my $ptref := QAST::WVal.new(:value($ptype));
            $!arglist.IMPL-ADD-QAST-ARGS(
              $context,
              QAST::Op.new(:op<callmethod>, :name<parameterize>,
                QAST::Op.new(:op<how>, $ptref),
                $ptref
              )
            )
        }
    }

    method IMPL-CAN-INTERPRET() {
        nqp::istype(self.base-type, RakuAST::CompileTimeValue)
        && ($!arglist.IMPL-CAN-INTERPRET || self.IMPL-ARGS-COMPILE-TIME-OR-PRIMED)
    }

    # Whether every argument either has a compile-time value or is a primeable
    # WhateverCode, which PRODUCE-META-OBJECT can compile as a static block.
    # This lets a `does Role[* op *]` application interpret the parameterization
    # rather than run it through a BEGIN-time thunk, whose WhateverCode closure
    # would not survive precompilation. Any other argument (a runtime
    # expression, a flattening `|@a`, an unresolved variable) satisfies neither
    # branch, so the whole parameterization falls back to the thunk path
    # unchanged. Kept next to the PRODUCE-META-OBJECT loop it must agree with.
    method IMPL-ARGS-COMPILE-TIME-OR-PRIMED() {
        for $!arglist.ARGS -> $arg {
            my $expr := nqp::istype($arg, RakuAST::NamedArg)
              ?? $arg.named-arg-value
              !! $arg;
            return False
              unless $expr.has-compile-time-value
              || (nqp::istype($expr,RakuAST::Expression) && $expr.IMPL-PRIMED);
        }
        True
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        # Forward resolver/context from the interp ctx so PRODUCE-META-OBJECT
        # can evaluate arguments without compile-time values.
        self.meta-object(:resolver($ctx.resolver), :context($ctx.context))
    }

    method IMPL-VALUE-TYPE() {
        RakuAST::Type::Parameterized.new(
          base-type => self.base-type.IMPL-VALUE-TYPE,
          arglist   => $!arglist
        )
    }

    method is-simple-lexical-declaration() {
        False
    }
}

class RakuAST::Type::Enum
  is RakuAST::Type
  does RakuAST::Declaration
  does RakuAST::PackageInstaller
  does RakuAST::Meta
  does RakuAST::TraitTarget
  does RakuAST::ImplicitLookups
  does RakuAST::Doc::DeclaratorTarget
  does RakuAST::BeginTime
{
    has RakuAST::Name       $.name;
    has RakuAST::Expression $.term;
    has RakuAST::Type       $.of;
    has Mu                  $!current-package;
    # Note: Not using RakuAST::Type::Derived because we don't always know
    # the base-type ahead of time
    has Mu                  $!base-type;
    # Value names that clashed with an existing lexical, collected at BEGIN
    # time so a redeclaration worry can be reported at CHECK time.
    has Mu                  $!redeclared-values;
    # The HOW the enum is made with. It is EnumHOW unless a use statement
    # in scope supersedes `enum`. BEGIN time resolves it, before anything
    # asks for the meta-object, which is made once.
    has Mu                  $!how;

    method new(          str :$scope,
               RakuAST::Name :$name,
               RakuAST::Type :$of,
                        List :$traits,
         RakuAST::Expression :$term!,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.set-scope($scope);
        nqp::bindattr($obj, RakuAST::Type::Enum, '$!name',
          $name // RakuAST::Name.from-identifier(''));
        nqp::bindattr($obj, RakuAST::Type::Enum, '$!of', $of);
        $obj.set-traits($traits);
        nqp::bindattr($obj, RakuAST::Type::Enum, '$!term', $term);
        nqp::bindattr($obj, RakuAST::Type::Enum, '$!how', Metamodel::EnumHOW);
        $obj.set-WHY($WHY);
        $obj
    }

    method default-scope() { 'our' }

    method dba() { 'enum' }

    method lexical-name() { $!name.canonicalize }

    method generate-lookup() {
        my $lookup := RakuAST::Term::Name.new($!name);
        $lookup.set-resolution(self);
        $lookup
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor($!term);
        $visitor($!of)     if nqp::isconcrete($!of);
        $visitor(self.WHY) if nqp::isconcrete(self.WHY);
        self.visit-traits($visitor);
    }

    method is-lexical() { True }
    method is-simple-lexical-declaration() { False }

    method ALLOWED-SCOPES() { <anon my our> }

    # An enum installs its enumerated values into the enclosing scope even
    # when the enum itself is `anon`-scoped.
    method IMPL-INSTALLS-ENCLOSING-SYMBOL() { True }

    # IMPL-EXPR-QAST yields null in void context, where a sink call would
    # instead run ENUM_VALUES.
    method needs-sink-call() { False }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $qast := QAST::Op.new(:op('call'), :name('&ENUM_VALUES'), $!term.IMPL-EXPR-QAST($context));
        QAST::Want.new(
            $qast,
            'v',
            QAST::Op.new(:op('null'))
        )
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Pair'),
          RakuAST::Type::Setting.from-identifier('Stringy'),
          RakuAST::Type::Setting.from-identifier('Numeric'),
        ]
    }

    method IMPL-GENERATE-LEXICAL-DECLARATION(str $name, Mu $type-object) {
        RakuAST::VarDeclaration::Implicit::Constant.new:
            :name($name),
            :value(nqp::eqaddr($type-object, Mu) ?? self.stubbed-meta-object !! $type-object),
            :scope(self.scope);
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $how := $resolver.resolve-exporthow('enum');
        nqp::bindattr(self,RakuAST::Type::Enum,'$!how',nqp::atpos($how,0))
          if $how;
        nqp::bindattr(self,RakuAST::Type::Enum,
          '$!current-package',$resolver.current-package
        );

        my $lookups := self.get-implicit-lookups;
        my $Pair    := nqp::atpos($lookups,0).resolved-value;
        my $Stringy := nqp::atpos($lookups,1).resolved-value;
        my $Numeric := nqp::atpos($lookups,2).resolved-value;

        my $base-type;
        my int $has-base-type;
        if $!of {
            $base-type     := $!of.compile-time-value;
            $has-base-type := 1;
        }
        my @values;
        my $cur-val := nqp::box_i(-1,Int); # Boxed to support .succ

        # Must handle bootstrapping enums here
        if $*COMPILING_CORE_SETTING
          && (my $stmt := $!term.semilist.IMPL-SINGLE-EXPRESSION)
          && nqp::istype(
               (my $expression := $stmt.expression),
               RakuAST::ApplyListInfix
             )
          && $expression.infix.operator eq ',' {
            for $expression.IMPL-UNWRAP-LIST($expression.operands) {
                if nqp::istype($_,RakuAST::ColonPair::Value) {
                    nqp::die('Can only declare simple enums in setting '
                      ~ $_.dump
                    ) unless $_.IMPL-CAN-INTERPRET;

                    my $value := $_.value.IMPL-INTERPRET(
                      RakuAST::IMPL::InterpContext.new(:$resolver, :$context)
                    );
                    if $has-base-type {
                        nqp::die("Type error in enum. Got '"
                          ~ $value.HOW.name($value) ~ "'"
                          ~ " Expected: '"
                          ~ $base-type.HOW.name($base-type)
                          ~ "'"
                        ) if nqp::not_i(
                               nqp::objprimspec($base-type)
                                 || nqp::istype($value,$base-type)
                             );
                    }
                    else {
                        $base-type     := $value.WHAT;
                        $has-base-type := 1;
                    }
                    nqp::push(@values,[$_.key, $value]);
                }

                elsif nqp::istype($_,RakuAST::FatArrow) {
                    my $value := self.IMPL-BEGIN-TIME-EVALUATE(
                      $_.value, $resolver, $context
                    );
                    if $has-base-type {
                        nqp::die("Type error in enum. Got '"
                          ~ $value.HOW.name($value) ~ "'"
                          ~ " Expected: '"
                          ~ $base-type.HOW.name($base-type)
                          ~ "'"
                        ) unless nqp::istype($value,$base-type);
                    }
                    else {
                        $base-type     := $value.WHAT;
                        $has-base-type := 1;
                    }
                    nqp::push(@values,[$_.key, $value]);
                }
                else {
                    nqp::die('NYI ' ~ $_.HOW.name($_));
                }
            }
        }

        # Not bootstrapping
        else {
            my $evaluated := self.IMPL-BEGIN-TIME-EVALUATE(
              $!term, $resolver, $context
            );
            $evaluated := $evaluated.List if nqp::isconcrete($evaluated);
            if nqp::istype($evaluated,List) {
                my @items := self.IMPL-UNWRAP-LIST($evaluated);
                if nqp::elems(@items) == 0 {
                    # For empty enums, just default to Int
                    $base-type := Int;
                }
                else {
                    for @items {
                        if nqp::istype($_, $Pair) {
                            $cur-val := $_.value;
                            if $has-base-type {
                                # Should be a panic or a throw, right?
                                nqp::die(
                                  "Incorrect value type provided. Expected '"
                                  ~ $!base-type.raku
                                  ~ "' but got '"
                                  ~ $cur-val.WHAT.raku
                                  ~ "'"
                                ) unless nqp::istype($cur-val,$!base-type);
                            }
                            else {
                                $base-type     := $cur-val.WHAT;
                                $has-base-type := 1;
                            }
                            nqp::push(@values,[$_.key, $_.value]);
                        }

                        else {
                            # Any other item is a key, made a Str below, that
                            # takes the next value. Without a declared base
                            # type this is an Int enum, like the legacy frontend.
                            unless $has-base-type {
                                $base-type     := Int;
                                $has-base-type := 1;
                            }
                            nqp::push(@values, [$_, ($cur-val := $cur-val.succ)]);
                        }
                    }
                }
            }
            else {
                $base-type := Int;
            }
        }

        # Make $!base-type available, then we can produce the meta-object
        # and add and apply traits
        nqp::bindattr(self,RakuAST::Type::Enum,'$!base-type',$base-type);
        my $meta      := self.meta-object;
        my $metaHOW   := $meta.HOW;
        my str $scope := self.scope;

        my str $enumeration-kind := nqp::istype($meta,$Numeric)
          ?? nqp::istype($meta,$Stringy)
            ?? 'NumericStringyEnumeration' # allomorphs
            !! 'NumericEnumeration'
          !! nqp::istype($meta,$Stringy)
            ?? 'StringyEnumeration'
            !! '';

        self.add-trait(
          RakuAST::Trait::Does.new(
            RakuAST::Type::Simple.from-identifier(
              'Enumeration'
            ).to-begin-time($resolver, $context)
          ).to-begin-time($resolver, $context)
        );

        self.add-trait(
          RakuAST::Trait::Does.new(
            RakuAST::Type::Simple.from-identifier(
              $enumeration-kind
            ).to-begin-time($resolver, $context)
          ).to-begin-time($resolver, $context)
        ) if $enumeration-kind;

        self.IMPL-DOCUMENT-AT-BEGIN;
        self.apply-traits($resolver, $context, self);
        $metaHOW.compose($meta);

        self.IMPL-INSTALL-PACKAGE(
          $resolver, $scope, $!name, $!current-package, :meta-object(Mu)
        ) if $!name.is-installable;

        # Create type objects for each value and install into proper scop
        my %meta-stash    := $resolver.IMPL-STASH-HASH($meta);
        my %package-stash := $resolver.IMPL-STASH-HASH($!current-package);
        my int $index;
        my $last-type := Mu;
        my @redeclared;

        for @values -> $pair {
            $resolver.build-exception('X::NYI',
              feature => "Using a type object as a value for an enum"
            ).throw unless nqp::defined(my $value := nqp::atpos($pair,1));

            # An enum value's name is a string, so coerce a non-Str key.
            my $key := nqp::atpos($pair,0);
            $key := $key.Str
              unless nqp::isstr($key) || nqp::istype($key,Str);

            nqp::istype($value,$last-type)
              ?? ($last-type := $value.WHAT)
              !! $resolver.build-exception('X::Comp::TypeCheck',
                   :expected($last-type),
                   :got($value),
                   :operation(
                     'enum ' ~ $meta.HOW.name($meta) ~ "::$key definition"
                   )
                 ).throw;

            my $val-meta := nqp::rebless(nqp::clone($value),$meta);
            nqp::bindattr($val-meta,$meta,'$!key',$key);
            nqp::bindattr($val-meta,$meta,'$!value',$value);
            nqp::bindattr_i($val-meta,$meta,'$!index',$index++);
            $metaHOW.add_enum_value($meta, $context.ensure-sc($val-meta));

            # A value name that already names a different generated lexical in
            # this scope is a redeclaration, e.g. `enum Day <Mon Mon>` or
            # `enum A <X Y>; enum B <X Z>`. The merge below poisons the lexical
            # with an X::PoisonedAlias; collect the name so a worry is reported
            # as well. A name that only clashes with a nested package (e.g.
            # `class Day::Foo {}; enum Day <Mon Foo>`) is not a lexical here, so
            # it stays silent, matching the legacy frontend.
            my $existing :=
              $resolver.current-scope.find-generated-lexical($key);

            nqp::push(@redeclared,$key)
              if nqp::isconcrete($existing)
              && nqp::can($existing,'compile-time-value')
              && nqp::not_i(nqp::eqaddr(
                   nqp::decont($existing.compile-time-value),
                   nqp::decont($val-meta)
                 ));

            nqp::bindkey(%meta-stash,$key,$val-meta);
            nqp::bindkey(%package-stash,$key,$val-meta)
              unless $scope eq 'my';

            # Declare these values into the lexical scope.
            $resolver.current-scope.merge-generated-lexical-declaration(
              RakuAST::VarDeclaration::Implicit::EnumValue.new(
                scope => $scope,
                name  => $key,
                value => $val-meta
              ),
              :$resolver
            );
        }

        nqp::bindattr(self,RakuAST::Type::Enum,
          '$!redeclared-values',@redeclared
        ) if nqp::elems(@redeclared);

        $metaHOW.compose_values($meta);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-trait-sorries;
        self.add-install-worries;

        self.check-scope($resolver, 'enum');

        unless self.meta-object.HOW.enum_value_list(self.meta-object) {
            for $!term.find-nodes(RakuAST::Var::Lexical, :dontwrap) {
                my $var := $_.origin.Str;
                self.add-worry:
                    $resolver.build-exception: 'X::AdHoc', :payload(
                        "No values supplied to enum (does $var need to be declared constant?)"
                    );
            }
        }

        if nqp::isconcrete($!redeclared-values) {
            my @redeclared := $!redeclared-values;
            my int $amount := nqp::elems(@redeclared);
            my str $symbol;
            if $amount > 2 {
                @redeclared[$amount - 2] := @redeclared[$amount - 2] ~ ' and ' ~ nqp::pop(@redeclared);
                $symbol := nqp::join(', ', @redeclared);
            }
            elsif $amount > 1 {
                $symbol := nqp::join(' and ', @redeclared);
            }
            else {
                $symbol := @redeclared[0];
            }
            self.add-worry: $resolver.build-exception: 'X::Redeclaration', :$symbol;
        }
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        $!how.new_type(
            :name($!name.canonicalize(:colonpairs(0))),
            :base_type($!base-type)
        )
    }
}

class RakuAST::Type::Subset
  is RakuAST::Type
  does RakuAST::Declaration
  does RakuAST::Lookup
  does RakuAST::PackageInstaller
  does RakuAST::TraitTarget
  does RakuAST::StubbyMeta
  does RakuAST::Doc::DeclaratorTarget
  does RakuAST::BeginTime
{
    has RakuAST::Name       $.name;
    has RakuAST::Type       $.of;
    has RakuAST::Expression $.where;

    has Mu $!current-package;
    has Mu $!block;
    # The HOW the subset is made with. It is SubsetHOW unless a use
    # statement in scope supersedes `subset`. BEGIN time resolves it, before
    # anything asks for the meta-object, which is made once.
    has Mu $!how;

    method new(          str :$scope,
               RakuAST::Name :$name!,
               RakuAST::Type :$of,
         RakuAST::Expression :$where,
                        List :$traits,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.set-scope($scope);
        nqp::bindattr($obj, RakuAST::Type::Subset, '$!name', $name);
        nqp::bindattr($obj, RakuAST::Type::Subset, '$!of', $of) if $of;
        if $where {
            # The $!where attribute is for deparsing, the $!block attribute
            # is for the actual action.
            nqp::bindattr($obj, RakuAST::Type::Subset, '$!where', $where);
            nqp::bindattr($obj, RakuAST::Type::Subset, '$!block', $where);
        }
        nqp::bindattr($obj, RakuAST::Type::Subset, '$!how', Metamodel::SubsetHOW);
        $obj.set-traits($traits) if $traits;
        $obj.set-WHY($WHY);
        $obj.set-resolution($obj);
        $obj
    }

    # An of trait is applied from the trait list like any other trait.
    # The of attribute is for a type written before the declarator, as
    # in `my Int subset P`, and giving both is refused.
    method set-traits($traits) {
        my int $has-of := $!of ?? 1 !! 0;
        for self.IMPL-UNWRAP-LIST($traits) {
            if nqp::istype($_, RakuAST::Trait::Of) {
                nqp::die("Cannot declare more than one 'of' trait per subset")
                  if $has-of;
                $has-of := 1;
            }
            self.add-trait($_);
        }
    }

    method default-scope() { 'our' }

    method dba() { 'subset' }

    method lexical-name() { $!name.canonicalize }

    method generate-lookup() {
        my $lookup := RakuAST::Term::Name.new($!name);
        $lookup.set-resolution(self);
        $lookup
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor($!block) if $!block;
        # External constants break if visited with missing IMPL-QAST-DECL.
        # Adding a sensible IMPL-QAST-DECL results in lexical declarations
        # for things like Int, which will break if added more than once.
        $visitor($!of)
          if nqp::isconcrete($!of)
          && !nqp::istype($!of, RakuAST::Declaration::External::Constant);
        $visitor(self.WHY) if nqp::isconcrete(self.WHY);
        self.visit-traits($visitor);
    }

    method is-lexical() { True }
    method is-simple-lexical-declaration() { False }

    method is-coercive() {
        $!of
            ?? $!of.is-coercive
            !! False
    }

    method ALLOWED-SCOPES() { <anon my our> }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $value := self.meta-object;
        $context.ensure-sc($value);
        QAST::WVal.new( :$value )
    }

    method IMPL-GENERATE-LEXICAL-DECLARATION(str $name, Mu $type-object) {
        RakuAST::VarDeclaration::Implicit::Constant.new:
            :name($name),
            :value(nqp::eqaddr($type-object, Mu) ?? self.stubbed-meta-object !! $type-object),
            :scope(self.scope);
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $how := $resolver.resolve-exporthow('subset');
        nqp::bindattr(self, RakuAST::Type::Subset, '$!how', $how[0]) if $how;
        nqp::bindattr(self, RakuAST::Type::Subset, '$!current-package', $resolver.current-package);

        self.IMPL-DOCUMENT-AT-BEGIN;
        self.apply-traits($resolver, $context, self);

        my $block := $!block;
        if $block {
            $block := $block.IMPL-UNWRAP-WHERE-PARENS;
            nqp::bindattr(self, RakuAST::Type::Subset, '$!block', $block);
        }
        $block.IMPL-THUNK-WHERE($resolver, $context) if $block;

        # set up the meta object
        my $package := $!current-package;
        my $type    := self.stubbed-meta-object;
        if $!name.is-installable {
            $type.HOW.set_name(
              $type,
              $!name.qualified-with(
                RakuAST::Name.from-identifier-list(
                  nqp::split('::', $package.HOW.name($package))
                )
              ).canonicalize(:colonpairs(0))
            ) unless nqp::eqaddr($package, $resolver.get-global);
            # Update the Stash's name, too.
            nqp::bindattr_s($type.WHO, Stash, '$!longname', $type.HOW.name($type));
        }
        self.IMPL-INSTALL-PACKAGE(
          $resolver, self.scope, $!name, $package, :meta-object(Mu)
        );

        self.meta-object; # Finish meta-object setup so compile time type-checks will be correct
        if $block && $block.IMPL-PRIMED {
            $block.IMPL-CHECK($resolver, $context);
            $resolver.panic(Any) if $resolver.all-sorries.elems;
            # Cache QAST with expression as the BEGIN time stub wont know how to get that
            $block.IMPL-PRIMED.IMPL-QAST-BLOCK-AHEAD-OF-UNIT($resolver, $context,
                :blocktype<declaration_static>, :expression($block));
        }
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        self.add-trait-sorries;
        self.add-install-worries;

        self.check-scope($resolver, 'subset');

        # A declared subset's where is only tested. A variable or parameter
        # checks its own where, as its unnamed subset has no place to report.
        self.IMPL-CHECK-FOR-DOUBLE-CLOSURE($!where, $resolver, $context, :tested)
          if $!where && !$!name.is-empty;
    }

    method PRODUCE-STUBBED-META-OBJECT(:$resolver, :$context) {
        my %options;
        %options<refinee>    := Any;
        %options<refinement> := nqp::null;
        %options<name> := $!name.canonicalize(:colonpairs(0))
          if $!name.is-installable;
        $!how.new_type(|%options)
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $type  := self.stubbed-meta-object;
        my $block := $!block;

        $type.HOW.set_of($type, $!of.meta-object) if $!of;
        $type.HOW.set_where($type, $block.IMPL-WHERE-THUNK
            ?? $block.IMPL-WHERE-THUNK.meta-object
            !! $block.compile-time-value
        ) if $block;

        $type
    }
}
