#-------------------------------------------------------------------------------
# Everything that is termish (a term with prefixes or postfixes applied).

class RakuAST::Termish
  is RakuAST::Expression
  does RakuAST::CaptureSource { }

# Everything that is a kind of term does RakuAST::Term.
class RakuAST::Term
  is RakuAST::Termish
  does RakuAST::Contextualizable { }

# A name, which may resolve to a type or a constant, may be indirect, etc.
# Things that are known to be types will instead be compiled into some
# kind of RakuAST::Type.
class RakuAST::Term::Name
  is RakuAST::Term
  does RakuAST::Lookup
  does RakuAST::ParseTime
{
    has RakuAST::Name $.name;
    has Mu $!package;

    # Set by the optimize pass when this term resolves to a constant
    # whose lexical is bound once: the term compiles to its value. The
    # late lookup this replaces costs on every read, and a setting
    # name's lookup op keeps the surrounding frame from ever inlining.
    has int $!compile-to-value;

    method IMPL-SET-COMPILE-TO-VALUE(int $on) {
        nqp::bindattr_i(self, RakuAST::Term::Name, '$!compile-to-value', $on);
    }

    method new(RakuAST::Name $name) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Term::Name, '$!name', $name);
        $obj
    }

    method from-identifier(str $name) {
        self.new(RakuAST::Name.from-identifier($name))
    }

    # Folding must agree with IMPL-EXPR-QAST on which names may use their
    # resolution: only a leading-:: package search, and not ::GLOBAL.
    method has-compile-time-value(--> Bool) {
        ?self.is-resolved
          && ?self.resolution.has-compile-time-value
          && (!$!name.is-pseudo-package
               || ?$!name.is-package-search
                    && !$!name.without-first-part.is-global-lookup)
    }

    # A name with a trailing :: is a stash reference: evaluating it produces
    # the .WHO of the resolved package, so the compile-time value is that
    # stash, not the package itself.
    method maybe-compile-time-value() {
        my $value := self.resolved-value;
        $!name.is-package-lookup ?? nqp::who($value) !! $value
    }

    method PERFORM-PARSE(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # An indirect lookup is a runtime symbolic lookup, which consults the
        # symbols a require merged into %?REQUIRE-SYMBOLS before anything
        # visible at compile time. Resolving its constant-string form here
        # would let consumers fold the parse-time symbol instead, so it stays
        # unresolved and evaluates where it is written. In a BEGIN-time
        # context that evaluation still happens during compilation.
        return Nil if $!name.is-indirect-lookup;

        my $resolved := $resolver.resolve-name($!name);
        if $resolved {
            self.set-resolution($resolved);
        }
        elsif $!name.is-package-lookup {
            my $name := $!name.base-name;
            if $name.canonicalize {
                $resolved := $resolver.resolve-name($name);
                if $resolved {
                    self.set-resolution($resolved);
                }
            }
        }
        elsif $!name.is-package-search {
            my $parts := $!name.IMPL-UNWRAP-LIST($!name.parts);
            nqp::shift($parts); # Remove leading ::
            my $name := RakuAST::Name.new(|$parts);
            $resolved := $resolver.resolve-name($name);
            if $resolved {
                self.set-resolution($resolved);
            }
        }
        Nil
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $name := $!name;
        if $name.is-pseudo-package
            ?? nqp::istype($name.first-part, RakuAST::Name::Part::EmptyEdge) && $name.base-name.is-empty && $name.has-colonpairs
            !! ! $name.is-package-lookup && ! $name.is-indirect-lookup && ! self.is-resolved
              && ! self.IMPL-HEREDOC-REPORT($resolver)
        {
            self.add-sorry:
                $resolver.build-exception: 'X::NoSuchSymbol', :symbol($!name.canonicalize);
        }
    }

    method build-bind-exception(RakuAST::Resolver $resolver) {
        my $name   := self.name;
        my $target := $name.canonicalize;
        my $class  := 'X::Bind';
        $name.is-pseudo-package
          ?? ($target := "pseudo-package $target")
          !! ($class := 'X::Bind::Rebind');
        $resolver.build-exception: $class, :$target;
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        if $!compile-to-value {
            my $value := nqp::decont(self.resolved-value);
            $context.ensure-sc($value);
            return QAST::WVal.new( :value($value) );
        }
        if $!name.is-pseudo-package {
            if $!name.is-package-search && !$!name.is-indirect-lookup
            && (my $stripped := $!name.without-first-part).is-global-lookup {
                $stripped.IMPL-QAST-PACKAGE-LOOKUP($context, $!package);
            }
            elsif self.is-resolved && $!name.is-package-search
            && !$!name.is-indirect-lookup {
                my $lookup := self.resolution.IMPL-LOOKUP-QAST($context);
                $!name.is-package-lookup
                    ?? QAST::Op.new(:op<who>, $lookup)
                    !! $lookup;
            }
            elsif $!name.is-indirect-lookup {
                # An unresolved indirect lookup is a runtime symbolic lookup.
                # Its lookup consults %?REQUIRE-SYMBOLS, which the pseudo-stash
                # lookup below does not.
                $!name.IMPL-QAST-INDIRECT-LOOKUP($context);
            }
            else {
                $!name.IMPL-QAST-PSEUDO-PACKAGE-LOOKUP($context);
            }
        }
        elsif $!name.is-package-lookup {
            return self.is-resolved && !$!name.is-global-lookup
                ?? QAST::Op.new(:op<who>, self.resolution.IMPL-LOOKUP-QAST($context))
                !! $!name.IMPL-QAST-PACKAGE-LOOKUP(
                    $context,
                    $!package
                );
        }
        elsif $!name.is-indirect-lookup {
            return $!name.IMPL-QAST-INDIRECT-LOOKUP($context);
        }
        else {
            self.resolution.IMPL-LOOKUP-QAST($context)
        }
    }

    method IMPL-CAN-INTERPRET() {
        self.has-compile-time-value
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.maybe-compile-time-value
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
    }
}

# Core enums
class RakuAST::Term::Enum
  is RakuAST::Term::Name
{
    method IMPL-IS-CONSTANT() { True }
}

# True
class RakuAST::Term::True {
    method new() { RakuAST::Term::Enum.from-identifier("True") }
}

# False
class RakuAST::Term::False {
    method new() { RakuAST::Term::Enum.from-identifier("False") }
}

# The self term for getting the current invocant
class RakuAST::Term::Self
  is RakuAST::Term
  does RakuAST::Lookup
  does RakuAST::ParseTime
{
    has RakuAST::Var::Attribute::Public $!variable;
    has RakuAST::Package $!package;

    method new(RakuAST::Var::Attribute::Public :$variable) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Term::Self, '$!variable', $variable // RakuAST::Var::Attribute::Public);
        $obj
    }

    method PERFORM-PARSE(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $resolved := $resolver.resolve-lexical('self');
        if $resolved {
            self.set-resolution($resolved);
        }
        nqp::bindattr(self, RakuAST::Term::Self, '$!package',
            $resolver.find-attach-target('package'));
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        unless self.is-resolved {
            my $resolved := $resolver.resolve-lexical('self');
            if $resolved {
                self.set-resolution($resolved);
            }
            else {
                self.add-sorry(
                    $!variable
                        ?? $resolver.build-exception('X::Syntax::NoSelf', :variable($!variable.name))
                        !! $resolver.build-exception('X::Syntax::Self::WithoutObject')
                )
            }
        }
    }

    # The enclosing package's type as the static type of self: an upper
    # bound, since the run time invocant may be a subclass, which is how
    # the optimize pass treats a declared variable type as well. Mu
    # inside a role or another generic or parametric package, whose
    # concrete type is not known here.
    method return-type() {
        if nqp::isconcrete($!package) {
            my $type := $!package.stubbed-meta-object;
            my $how := $type.HOW;
            return $type
                if nqp::can($how, 'archetypes')
                && nqp::can($how.archetypes, 'generic')
                && !$how.archetypes.generic
                && nqp::can($how.archetypes, 'parametric')
                && !$how.archetypes.parametric;
        }
        Mu
    }

    method IMPL-IS-CONSTANT() { True }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # The lookup is the lexical `self` whether or not a resolution
        # was recorded, so emit it directly when there is none.
        self.is-resolved
            ?? self.resolution.IMPL-LOOKUP-QAST($context)
            !! QAST::Var.new( :name('self'), :scope('lexical') )
    }
}

# The term for a dotty operation on the current topic (for example in `.lc with $foo`).
class RakuAST::Term::TopicCall
  is RakuAST::Term
  does RakuAST::ImplicitLookups
{
    has RakuAST::Postfixish $.call;

    method new(RakuAST::Postfixish $call) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Term::TopicCall, '$!call', $call);
        $obj
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!call.add-colonpair($pair);
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Var::Lexical.new('$_') ]
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # Avoid worries about sink context
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $postfix-ast := $!call.IMPL-POSTFIX-QAST(
          $context,
          self.get-implicit-lookups[0].resolution.IMPL-LOOKUP-QAST($context)
        );
        nqp::istype($!call, RakuAST::Call::Methodish) && $!call.IMPL-HLLIZE-RESULT
            ?? QAST::Op.new(:op<hllize>, $postfix-ast)
            !! $postfix-ast
    }

    method can-be-bound-to() {
        $!call.can-be-bound-to
    }

    method build-bind-exception(RakuAST::Resolver $resolver) {
        $!call.build-bind-exception($resolver)
    }

    method IMPL-BIND-QAST(RakuAST::IMPL::QASTContext $context, QAST::Node $source-qast) {
        $!call.IMPL-BIND-POSTFIX-QAST(
          $context,
          self.get-implicit-lookups[0],
          $source-qast
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!call);
    }
}

# A named term that is implemented by a call to term:<foo>.
class RakuAST::Term::Named
  is RakuAST::Term
  does RakuAST::Lookup
  does RakuAST::ParseTime
{
    has str $.name;
    has RakuAST::ArgList $.arglist;

    method new(str $name) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Term::Named,'$!name', $name);
        nqp::bindattr($obj,RakuAST::Term::Named,
          '$!arglist', RakuAST::ArgList.new
        );
        $obj
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!arglist.push($pair);
        Nil
    }

    method visit-children(Code $visitor) {
        $visitor($!arglist);
    }

    method PERFORM-PARSE(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $resolved := $resolver.resolve-term($!name);
        if $resolved {
            self.set-resolution($resolved);
        }
        Nil
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # A term routine declared later in the scope is hoisted to its start,
        # so adopt it over an earlier `External` resolution.
        if self.is-resolved && nqp::istype(self.resolution, RakuAST::Declaration::External) {
            my $lexical := $resolver.resolve-term($!name);
            if $lexical && !nqp::istype($lexical, RakuAST::Declaration::External) {
                self.set-resolution($lexical);
            }
        }

        # The setting's terms have no effect beyond their result. A
        # user-defined term is a call like any other and may be made for its
        # effects.
        self.add-sunk-worry($resolver, self.origin ?? self.origin.Str !! self.DEPARSE)
            if self.sunk && self.is-resolved
            && nqp::istype(self.resolution, RakuAST::Declaration::External::Setting);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $call := QAST::Op.new( :op(self.IMPL-CALL-OP), :name(self.resolution.lexical-name) );
        $!arglist.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }
}

# The empty set term.
class RakuAST::Term::EmptySet
  is RakuAST::Term
  does RakuAST::Lookup
  does RakuAST::ParseTime
{
    method new() {
        nqp::create(self)
    }

    method PERFORM-PARSE(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $resolved := $resolver.resolve-lexical('&set');
        if $resolved {
            self.set-resolution($resolved);
        }
        Nil
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new( :op(self.IMPL-CALL-OP), :name(self.resolution.lexical-name) )
    }
}

# The rand term.
class RakuAST::Term::Rand
  is RakuAST::Term
  does RakuAST::Lookup
  does RakuAST::ParseTime
{
    method new() {
        nqp::create(self)
    }

    method PERFORM-PARSE(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $resolved := $resolver.resolve-lexical('&rand');
        if $resolved {
            self.set-resolution($resolved);
        }
        Nil
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new( :op(self.IMPL-CALL-OP), :name(self.resolution.lexical-name) )
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        True
    }
}

# The whatever (*) term.
class RakuAST::Term::Whatever
  is RakuAST::Term
  does RakuAST::BeginTime
{
    # The Whatever singleton itself, captured at PERFORM-BEGIN. Storing
    # the singleton rather than the enclosing CompUnit keeps a non
    # serializable back-reference (CompUnit -> QASTContext -> MVMContext)
    # off this AST node.
    has Mu $!whatever;

    method new() {
        nqp::create(self)
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $compunit := $resolver.find-attach-target('compunit');
        $compunit.ensure-singleton-whatever($resolver);
        nqp::bindattr(self, RakuAST::Term::Whatever, '$!whatever',
            $compunit.singleton-whatever());
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $context.ensure-sc($!whatever);
        QAST::WVal.new( :value($!whatever), :returns($!whatever) )
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        True
    }
}

# A specialized class to act as the actual lookup for the relevant RakuAST::ParameterTarget::Whatever
# This is what a Term::Whatever often -- but not always -- becomes.
class RakuAST::WhateverCode::Argument
  is RakuAST::Term
  does RakuAST::Lookup
  does RakuAST::BeginTime
{
    has RakuAST::Name $!name;
    # Set when the argument stands for a ** rather than a *
    has int $!hyper;

    method new() {
        my $obj := nqp::create(self);
        $obj
    }

    method set-hyper() {
        nqp::bindattr_i(self, RakuAST::WhateverCode::Argument, '$!hyper', 1);
    }

    method is-hyper(--> Bool) { $!hyper }

    method set-name(RakuAST::Name $name) {
        nqp::bindattr(self, RakuAST::WhateverCode::Argument, '$!name', $name);
    }

    method name() {
        $!name.canonicalize
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        nqp::die('WhateverCode::Argument did not get a name') unless $!name;
        my $resolved := $resolver.resolve-name($!name);
        if $resolved {
            self.set-resolution($resolved);
        }
        Nil
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        self.resolution.IMPL-LOOKUP-QAST($context)
    }

    method dump-markers() {
        '🔆'
    }
}

# The hyper whatever (**) term.
class RakuAST::Term::HyperWhatever
  is RakuAST::Term
  does RakuAST::BeginTime
{
    # See comment on RakuAST::Term::Whatever for why we store the
    # singleton rather than the enclosing CompUnit.
    has Mu $!whatever;

    method new() {
        nqp::create(self)
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $compunit := $resolver.find-attach-target('compunit');
        $compunit.ensure-singleton-hyper-whatever($resolver);
        nqp::bindattr(self, RakuAST::Term::HyperWhatever, '$!whatever',
            $compunit.singleton-hyper-whatever());
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $context.ensure-sc($!whatever);
        QAST::WVal.new( :value($!whatever) )
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        True
    }
}

# A capture term (`\$foo`, `\($foo, :bar)`).
class RakuAST::Term::Capture
  is RakuAST::Term
{
    has RakuAST::CaptureSource $.source;

    method new(RakuAST::CaptureSource $source) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Term::Capture, '$!source', $source);
        $obj
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $op := QAST::Op.new(:op<callmethod>, :name<from-args>,
            QAST::WVal.new(:value(Capture)),
        );
        nqp::istype($!source,RakuAST::ArgList)
          ?? $!source.IMPL-ADD-QAST-ARGS($context, $op)
          !! $op.push($!source.IMPL-TO-QAST($context));

        $op
    }

    method visit-children(Code $visitor) {
        $visitor($!source);
    }
}

# A reduction meta-operator.
class RakuAST::Term::Reduce
  is RakuAST::Term
  does RakuAST::ImplicitLookups
  does RakuAST::BeginTime
{
    has RakuAST::Infixish $.infix;
    has RakuAST::ArgList $.arglist;
    has Bool $.triangle;

    method new(
      RakuAST::Infixish :$infix!,
       RakuAST::ArgList :$arglist,
       RakuAST::ArgList :$args,
                   Bool :$triangle
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Term::Reduce,'$!infix',$infix);
        nqp::bindattr($obj,RakuAST::Term::Reduce,'$!arglist',$arglist // $args);
        nqp::bindattr($obj,RakuAST::Term::Reduce,
          '$!triangle',$triangle ?? True !! False
        );
        $obj
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        (my $reason := self.properties.not-reducible)
          ?? self.add-sorry(
               $resolver.build-exception("X::Syntax::CannotMeta",
                 meta     => "reduce",
                 operator => self.infix.operator,
                 dba      => self.properties.dba,
                 reason   => $reason
               )
             )
          !! True
    }

    method properties() { $!infix.properties }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Var::Lexical.new('&infix:<,>'),
          RakuAST::Type::Setting.from-identifier($!infix.reducer-name),
        ]
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $args := $!arglist.ARGS;
        if nqp::elems($args) == 1
            && nqp::istype((my $arg := $args[0]), RakuAST::Circumfix::Parentheses)
        {
            my $semilist := $arg.semilist;
            my $statements := $semilist.IMPL-UNWRAP-LIST($semilist.statements);
            if nqp::elems($statements) == 0 {
                return;
            }
            if $semilist.IMPL-IS-SINGLE-EXPRESSION {
                if nqp::istype($statements[0].expression, RakuAST::ApplyListInfix) && $statements[0].expression.IMPL-IS-LIST-LITERAL {
                    $args := self.IMPL-UNWRAP-LIST($statements[0].expression.operands);
                }
                else {
                    return; # No use in thunking a single argument. We'd have to evaluate it anyway.
                }
            }
        }
        $!infix.IMPL-THUNK-ARGUMENTS($resolver, $context, |$args, :meta);
    }

    method IMPL-HOP-INFIX() {
        my &reducer := self.get-implicit-lookups[1].resolved-value;
        $!triangle ?? &reducer($!infix.IMPL-HOP-INFIX, True) !! &reducer($!infix.IMPL-HOP-INFIX)
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # A reduce of a setting operator whose name the optimize pass found
        # still resolving to it forms its meta-op once at compile time: the
        # operator lookup yields the same code object at every run time
        # lookup, so the formed meta-op is a constant. This is skipped while
        # compiling a CORE setting itself, where compiler-formed closures
        # must not be serialized into the bootstrap. Anything else (lexical
        # operators, meta-infixes) makes a call to form the meta-op at run
        # time.
        my $form-meta;
        if nqp::istype($!infix, RakuAST::Infix)
            && $!infix.is-resolved
            && nqp::istype($!infix.resolution, RakuAST::Declaration::External::Setting)
            && $!infix.IMPL-HOP-CONSTANT
            && !($*COMPILING_CORE_SETTING // 0)
        {
            my $meta-op := self.IMPL-HOP-INFIX;
            $context.ensure-sc($meta-op);
            $form-meta := QAST::WVal.new( :value($meta-op) );
        }
        else {
            $form-meta := QAST::Op.new(
                :op<call>, :name($!infix.reducer-name),
                $!infix.IMPL-HOP-INFIX-QAST($context));
            if $!triangle {
                $form-meta.push(QAST::WVal.new( :value(True) ));
            }
        }

        # Invoke it with the arguments.
        if $!arglist.IMPL-IS-ONE-POS-ARG {
            # One-arg rule case, so just extract the argument
            my $arg := nqp::atpos($!arglist.ARGS,0);
            QAST::Op.new(:op<call>,
              $form-meta,
              $!arglist.first-arg.IMPL-TO-QAST($context)
            )
        }
        else {
            # Form a List of the arguments and pass it to the reducer. A
            # thunky operator's arguments were already rewritten into thunks
            # by the IMPL-THUNK-ARGUMENTS call at begin time.
            my $name := nqp::atpos(
              self.get-implicit-lookups,0
            ).resolution.lexical-name;
            my $form-list := QAST::Op.new(:op<call>, :$name);
            $!arglist.IMPL-ADD-QAST-ARGS($context, $form-list);
            QAST::Op.new(:op<call>, $form-meta, $form-list)
        }
    }

    method visit-children(Code $visitor) {
        $visitor($!infix);
        $visitor($!arglist);
    }
}

# A radix number, of the single-part form :10('foo') or the multi-part form
# :8[3,4,5].
class RakuAST::Term::RadixNumber
  is RakuAST::Term
{
    has Int $.radix;
    has RakuAST::Circumfix $.value;
    has Bool $.multi-part;

    method new(Int :$radix!, RakuAST::Circumfix :$value!, Bool :$multi-part) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Term::RadixNumber, '$!radix', $radix);
        nqp::bindattr($obj, RakuAST::Term::RadixNumber, '$!value', $value);
        nqp::bindattr($obj, RakuAST::Term::RadixNumber, '$!multi-part',
            $multi-part ?? True !! False);
        $obj
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $context.ensure-sc($!radix);
        QAST::Op.new:
            :op('call'), :name($!multi-part ?? '&UNBASE_BRACKET' !! '&UNBASE'),
            QAST::WVal.new( :value($!radix) ),
            $!value.IMPL-TO-QAST($context)
    }

    method visit-children(Code $visitor) {
        $visitor($!value);
    }
}

class RakuAST::Term::Declaration
  is RakuAST::Term
{
    has RakuAST::Declaration $.value;

    method new(RakuAST::Declaration $value) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Term::Declaration, '$!value', $value);
        $obj
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $!value.IMPL-TO-QAST($context)
    }
}
