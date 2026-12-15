#-------------------------------------------------------------------------------
# Postfixes

# Marker for all kinds of postfixish operators.
class RakuAST::Postfixish
  is RakuAST::Node
  does RakuAST::OperatorProperties
{
    has List $.colonpairs;

    method default-operator-properties() { ... }

    method set-colonpairs(List $pairs) {
        my @pairs;
        if $pairs {
            for self.IMPL-UNWRAP-LIST($pairs) {
                nqp::push(@pairs,$_);
            }
        }
        nqp::bindattr(self,RakuAST::Postfixish,'$!colonpairs',@pairs);
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!colonpairs.push: $pair;
    }

    method visit-colonpairs(Code $visitor) {
        for $!colonpairs {
            $visitor($_);
        }
    }

    method category() { 'postfix' }

    method IMPL-OPERATOR() {
        nqp::die('IMPL-OPERATOR not implemented on ' ~ self.HOW.name(self));
    }

    method IMPL-HOP-POSTFIX() { self.IMPL-OPERATOR }

    method IMPL-ADD-COLONPAIRS-TO-OP(
      RakuAST::IMPL::QASTContext $context,
                              Mu $op
    ) {
        for $!colonpairs {
            my $val-ast := $_.named-arg-value.IMPL-TO-QAST($context);
            $val-ast.named($_.named-arg-name);
            $op.push($val-ast);
        }
    }

    # %primed == 0 means do not prime
    # %primed == 1 means prime Whatever only
    # %primed == 2 means prime WhateverCode only
    # %primed == 3 means prime both Whatever and WhateverCode (default)
    method IMPL-PRIMES() { 0 }

    method can-be-used-with-hyper() { False }
}

# A lookup of a simple (non-meta) postfix operator.
class RakuAST::Postfix
  is RakuAST::Postfixish
  does RakuAST::Lookup
  does RakuAST::ParseTime
  does RakuAST::CheckTime
{
    has str $.operator;

    # Set by the optimize pass when the resolved operator's lexical is bound
    # once, so the callee lookup can be compiled as a static one the VM
    # resolves a single time.
    has int $!callstatic;

    method new(str :$operator!, List :$colonpairs) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Postfix, '$!operator', $operator);
        $obj.set-colonpairs($colonpairs);
        $obj
    }

    method default-operator-properties() {
        OperatorProperties.postfix($!operator)
    }

    method can-be-used-with-hyper() { True }

    method IMPL-RESOLVE(RakuAST::Resolver $resolver) {
        my $resolved := $resolver.resolve-postfix($!operator);
        self.set-resolution($resolved) if $resolved;
        Nil
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE($resolver)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE($resolver) unless self.is-resolved;
        True
    }

    method IMPL-SET-CALLSTATIC(int $on) {
        nqp::bindattr_i(self,RakuAST::Postfix,'$!callstatic',$on)
    }

    method IMPL-CALL-OP() { $!callstatic ?? 'callstatic' !! 'call' }

    method IMPL-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $op := QAST::Op.new(:op($!callstatic ?? 'callstatic' !! 'call'),
          :name(self.resolution.lexical-name),
          $qast
        );
        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);
        self.IMPL-SIMPLIFY-REF-ARGS($op)
    }

    method IMPL-OPERATOR() { self.resolution.compile-time-value }

    method IMPL-POSTFIX-HYPER-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        QAST::Op.new(:op<callstatic>, :name<&METAOP_HYPER_POSTFIX_ARGS>,
          $qast,
          self.resolution.IMPL-LOOKUP-QAST($context)
        )
    }

    method IMPL-PRIMES() { 3 }
}

# Base class for literal postfixes
class RakuAST::Postfix::Literal
  is RakuAST::Postfixish
  does RakuAST::Lookup
  does RakuAST::ParseTime
{
    has Mu $!value;

    # Set by the optimize pass when the resolved routine's lexical is bound
    # once, so code generation emits a static callee lookup.
    has int $!callstatic;

    method new(Mu $value) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Postfix::Literal, '$!value', $value);
        # NOTE: these can never have colonpairs
        nqp::bindattr($obj, RakuAST::Postfixish, '$!colonpairs', []);
        $obj
    }

    method IMPL-SET-CALLSTATIC(int $on) {
        nqp::bindattr_i(self,RakuAST::Postfix::Literal,'$!callstatic',$on)
    }

    method IMPL-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        $context.ensure-sc($!value);
        QAST::Op.new(:op($!callstatic ?? 'callstatic' !! 'call'),
          :name(self.resolution.lexical-name),
          $qast,
          QAST::WVal.new(:value($!value))
        )
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) { ... }

    method can-be-used-with-hyper() { False }

    method IMPL-PRIMES() { 3 }
}

# The postfix exponentiation operator (2⁴⁵).
class RakuAST::Postfix::Power
  is RakuAST::Postfix::Literal
{

    method properties() { OperatorProperties.postfix('ⁿ') }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $resolved := $resolver.resolve-postfix('ⁿ');
        self.set-resolution($resolved) if $resolved;
        Nil
    }

    # Unlike the vulgar postfix (which is really an infix `+` and which the
    # legacy frontend rejects under a hyper), the power postfix is a real
    # postfix routine that hypers element-wise (`(1,2,3)>>²` is `(1,4,9)`).
    method can-be-used-with-hyper() { True }

    method IMPL-POSTFIX-HYPER-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $value := self.power;
        $context.ensure-sc($value);
        QAST::Op.new(:op<callstatic>, :name<&METAOP_HYPER_POSTFIX_ARGS>,
          $qast,
          QAST::WVal.new(:$value),
          self.resolution.IMPL-LOOKUP-QAST($context)
        )
    }

    method power() { nqp::getattr(self,RakuAST::Postfix::Literal,'$!value') }
}

# The postfix vulgar operator (4⅔ or 4²/₃).
class RakuAST::Postfix::Vulgar
  is RakuAST::Postfix::Literal
{

    method properties() {
        OperatorProperties.postfix('+')
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Note that we're trying to resolve it here as an infix +, because
        # that's what this actually does (and there is no &postfix:<+> sub)
        my $resolved := $resolver.resolve-infix('+');
        self.set-resolution($resolved) if $resolved;
        Nil
    }

    method vulgar() { nqp::getattr(self,RakuAST::Postfix::Literal,'$!value') }
}

# An hyper operator on a postfix operator.
class RakuAST::MetaPostfix::Hyper
  is RakuAST::Postfixish
  does RakuAST::ImplicitLookups
  does RakuAST::CheckTime
{
    has RakuAST::Postfixish $.postfix;

    method new(RakuAST::Postfixish $postfix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::MetaPostfix::Hyper,'$!postfix',$postfix);
        # NOTE: can not have colonpairs specified
        nqp::bindattr($obj,RakuAST::Postfixish,'$!colonpairs',[]);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!postfix);
        self.visit-colonpairs($visitor);
    }

    method default-operator-properties() { $!postfix.properties }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception('X::AdHoc',
            :payload("Cannot hyper this postfix")
          )
        ) unless $!postfix.can-be-used-with-hyper;
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('&METAOP_HYPER_POSTFIX') ]
    }

    method IMPL-PRIMES { $!postfix.IMPL-PRIMES }

    method IMPL-CUSTOM-SHOULD-PRIME-CONDITIONS {
        $!postfix.IMPL-CUSTOM-SHOULD-PRIME-CONDITIONS
    }

    method IMPL-HOP-INFIX() {
        self.get-implicit-lookups[0].resolution.compile-time-value()(
          self.postfix.IMPL-HOP-POSTFIX
        )
    }

    method IMPL-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        $!postfix.IMPL-POSTFIX-HYPER-QAST($context, $qast)
    }
}
