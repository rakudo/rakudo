#-------------------------------------------------------------------------------
# Prefixes

# Marker for all kinds of prefixish operators.
class RakuAST::Prefixish
  is RakuAST::Node
{
    has List $.colonpairs;

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!colonpairs.push: $pair;
    }

    method visit-colonpairs(Code $visitor) {
        for $!colonpairs {
            $visitor($_);
        }
    }

    method is-pure() { True }

    method category() { 'prefix' }

    method IMPL-OPERATOR() {
        nqp::die('IMPL-OPERATOR not implemented on ' ~ self.HOW.name(self));
    }

    method IMPL-HOP-PREFIX() { self.IMPL-OPERATOR }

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

    method IMPL-PRIMES() { 3 }
}

# A lookup of a simple (non-meta) prefix operator.
class RakuAST::Prefix
  is RakuAST::Prefixish
  does RakuAST::OperatorProperties
  does RakuAST::Lookup
  does RakuAST::ParseTime
  does RakuAST::CheckTime
{
    has str $.operator;

    # Set by the optimize pass when the resolved operator's lexical is bound
    # once, so the callee lookup can be compiled as a static one the VM
    # resolves a single time.
    has int $!callstatic;

    method new(str $operator) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Prefix, '$!operator', $operator);
        nqp::bindattr($obj, RakuAST::Prefixish, '$!colonpairs', []);
        $obj
    }

    method default-operator-properties() {
        OperatorProperties.prefix($!operator)
    }

    method is-pure(--> Bool) {
        my constant NP := nqp::hash(
          '--',  1, '++', 1, '--⚛', 1, '++⚛', 1
        );
        nqp::not_i(nqp::existskey(NP,$!operator))
    }

    method IMPL-RESOLVE(RakuAST::Resolver $resolver) {
        my $resolved := $resolver.resolve-prefix($!operator);
        self.set-resolution($resolved) if $resolved;
        Nil
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE($resolver)
    }

    # Second chance to resolve operators in the setting
    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE($resolver) unless self.is-resolved;
        True
    }

    method IMPL-SET-CALLSTATIC(int $on) {
        nqp::bindattr_i(self, RakuAST::Prefix, '$!callstatic', $on)
    }

    method IMPL-CALL-OP() { $!callstatic ?? 'callstatic' !! 'call' }

    method IMPL-PREFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {

        my $op := QAST::Op.new(:op($!callstatic ?? 'callstatic' !! 'call'),
          :name(self.is-resolved || !$*COMPILING_CORE_SETTING
            ?? self.resolution.lexical-name
            !! '&prefix' ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($!operator)
          ),
          $qast
        );

        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);
        self.IMPL-SIMPLIFY-REF-ARGS($op)
    }

    method IMPL-HOP-PREFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Var.new(:name(self.resolution.lexical-name), :scope<lexical>)
    }

    method IMPL-OPERATOR() { self.resolution.compile-time-value }

    method IMPL-CAN-INTERPRET() { self.is-resolved }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.resolution.compile-time-value
    }

    method IMPL-BOOLIFIES() {
        my constant BOOLIFIERS := nqp::hash(
          '?', 0, '!', 0, 'so', 0, 'not', 0
        );
        nqp::existskey(BOOLIFIERS,$!operator)
    }
}

# prefix:<||> generates a prefix:<|> call but is treated differently
# by a surrounding postcircumfix:<[ ]> which itself turns into
# postcircumfix:<[; ]>
class RakuAST::Prefix::Multislice
  is RakuAST::Prefix
{
    method new() {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Prefix, '$!operator', '|');
        nqp::bindattr($obj, RakuAST::Prefixish, '$!colonpairs', []);
        $obj
    }
}

# The prefix hyper meta-operator.
class RakuAST::MetaPrefix::Hyper
  is RakuAST::Prefixish
  does RakuAST::ImplicitLookups
{
    has RakuAST::Prefix $.prefix;

    method new(RakuAST::Prefix $prefix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::MetaPrefix::Hyper, '$!prefix', $prefix);
        nqp::bindattr($obj, RakuAST::Prefixish, '$!colonpairs', []);
        $obj
    }

    method visit-children(Code $visitor) { $visitor($!prefix) }
    method properties() { $!prefix.properties }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('&METAOP_HYPER_PREFIX') ]
    }

    method IMPL-HOP-INFIX() {
        self.get-implicit-lookups[0].resolution.compile-time-value()(
          self.prefix.IMPL-HOP-PREFIX
        )
    }

    method IMPL-PREFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operand-qast
    ) {
        my $op := QAST::Op.new(:op<call>,
          QAST::Op.new(:op<callstatic>, :name<&METAOP_HYPER_PREFIX>,
            $!prefix.IMPL-HOP-PREFIX-QAST($context)
          ),
          $operand-qast
        );
        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);
        $op
    }
}
