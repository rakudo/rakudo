#-------------------------------------------------------------------------------
# Infix operators

# Marker for all kinds of infixish operators.
class RakuAST::Infixish
  is RakuAST::Node
  does RakuAST::ImplicitLookups
{
    method is-pure()       { True  }
    method short-circuit() { False }
    method category() { 'infix' }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        nqp::die('Cannot compile ' ~ self.HOW.name(self) ~ ' as a list infix');
    }

    # Override on infixes whose call returns a lazy producer (needs p6sink).
    method IMPL-RESULT-NEEDS-ITERATION() { False }

    # The literal operand of an application that is passed in its native
    # form, or null when none is.
    method IMPL-NATIVE-PAIRED-OPERAND(
      RakuAST::Expression  $left,
      RakuAST::Expression  $right,
                       Mu :$adverb
    ) {
        nqp::null()
    }

    # A node can implement this if it wishes to have full control of the
    # compilation of nodes. Most implement IMPL-INFIX-QAST, which gets the
    # QAST of the operands.
    method IMPL-INFIX-COMPILE(
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression  $left,
             RakuAST::Expression  $right,
           RakuAST::ColonPairish :$adverb
    ) {
        my $native-literal :=
          self.IMPL-NATIVE-PAIRED-OPERAND($left, $right, :$adverb);
        my $qast := self.IMPL-INFIX-QAST(
          $context,
          nqp::eqaddr($left,$native-literal)
            ?? $left.IMPL-TO-QAST-ARG($context)
            !! $left.IMPL-TO-QAST($context),
          nqp::eqaddr($right,$native-literal)
            ?? $right.IMPL-TO-QAST-ARG($context)
            !! $right.IMPL-TO-QAST($context)
        );
        if $adverb {
            my $val-ast := $adverb.named-arg-value.IMPL-TO-QAST($context);
            $val-ast.named($adverb.named-arg-name);
            $qast.push($val-ast);
        }
        $qast
    }

    # Just produce QAST without shortcuts like direct mapping to special
    # QAST nodes.  Needed for correct handling of thunks with meta ops.
    method IMPL-INFIX-FOR-META-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        self.IMPL-INFIX-QAST($context, $left-qast, $right-qast)
    }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) { }

    # Whether an operator with a `b` thunk calls the operand with the left
    # side, as it does a block, routine, or WhateverCode, parenthesized or not.
    # Any other operand, a regex among them, runs in a topic block.
    method IMPL-CALLS-OPERAND(RakuAST::Expression $operand) {
        my $expr := self.IMPL-UNWRAP-PARENS($operand);
        nqp::istype($expr, RakuAST::Block)
          || nqp::istype($expr, RakuAST::Routine)
            && !nqp::istype($expr, RakuAST::RegexDeclaration)
          || $expr.IMPL-PRIMED
    }

    # Whether an operand goes to the operator as it is. A value that can stand
    # in for its thunk does, and so do a list literal and the parenthesized
    # statements of such operands.
    method IMPL-OPERAND-NEEDS-NO-THUNK(
      RakuAST::Resolver $resolver,
                     Mu $operand
    ) {
        if self.IMPL-VALUE-STANDS-FOR-THUNK($resolver, $operand) {
            1
        }
        else {
            my $operands :=
              nqp::istype($operand,RakuAST::Circumfix::Parentheses)
              ?? $operand.IMPL-PLAIN-EXPRESSIONS
              !! nqp::istype($operand,RakuAST::ApplyListInfix)
                   && $operand.IMPL-IS-LIST-LITERAL
                ?? self.IMPL-UNWRAP-LIST($operand.operands)
                !! nqp::null;

            if nqp::isconcrete($operands) {
                for $operands {
                    return 0
                      unless self.IMPL-OPERAND-NEEDS-NO-THUNK($resolver,$_);
                }
                1
            }
            else {
                0
            }
        }
    }

    method IMPL-THUNK-ARGUMENT(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $expression,
                             str $type
    ) {
        $expression.IMPL-SET-PRIME-CALLED
          if $type eq 'b'
          && nqp::istype($expression, RakuAST::WhateverApplicable)
          && $expression.IMPL-PRIMED;

        unless self.IMPL-OPERAND-NEEDS-NO-THUNK($resolver, $expression) {
            # 'b', 't' and the no-thunk '.' the caller skips are the entire
            # thunky vocabulary of OperatorProperties.
            my $thunk := $type eq 'b'
              && !self.IMPL-CALLS-OPERAND($expression)
              ?? RakuAST::BlockThunk.new
              !! $type eq 't'
                ?? RakuAST::ExpressionThunk.new
                !! nqp::null;

            if nqp::isconcrete($thunk) {
                $thunk.IMPL-SET-USER-TAKES-VALUE;
                $thunk.to-begin-time($resolver, $context);
                $expression.wrap-with-thunk($thunk);
            }
        }
    }

    # %primed == 0 means do not prime
    # %primed == 1 means prime Whatever only
    # %primed == 2 means prime WhateverCode only
    # %primed == 3 means prime both Whatever and WhateverCode (default)
    method IMPL-PRIMES() { 0 }

    # What the operand at the index primes, within what IMPL-PRIMES allows.
    method IMPL-OPERAND-PRIMES(int $index) { self.IMPL-PRIMES }

    # The index of the operand a short-circuit operator tests before any
    # other, or -1 for an operator that does not take its operands in turn.
    # With $called, a meta-op calls the operator's routine.
    method IMPL-FIRST-TESTED-OPERAND(int $elems, Bool :$called) { -1 }

    method IMPL-CAN-INTERPRET-OPERANDS(@operands) {
        if self.IMPL-CAN-INTERPRET {
            my int $compile := self.IMPL-COMPILES-OPERANDS;
            for @operands {
                return False
                  unless self.IMPL-CAN-INTERPRET-OPERAND($_, :$compile);
            }
            True
        }
        else {
            False
        }
    }

    # Whether a BEGIN time evaluation of the operator may compile an operand
    # the interpreter cannot run. A short-circuit operator can return another
    # operand beside it, such as a WhateverCode, as is.
    method IMPL-COMPILES-OPERANDS() { False }

    method IMPL-OPERATOR() {
        nqp::die('IMPL-OPERATOR not implemented on ' ~ self.HOW.name(self));
    }

    method IMPL-HOP-INFIX() { self.IMPL-OPERATOR }

    # The infix with any brackets around it removed, for the checks that
    # identify an operator by its node type and name.
    method IMPL-UNBRACKETED() { self }

    # The given operator, or the meta-op a caller forms over it, as a
    # compile-time constant, or null when it cannot be one. A setting
    # operator whose name the optimize pass found still resolving to it
    # yields the same code object at every run time lookup, so the
    # value formed from it here serves every evaluation, which for a
    # meta-op spares the formation call and its closure on each one.
    # Anything else forms at run time, and so does everything while
    # compiling a CORE setting itself, where closures the compiler
    # forms must not be serialized into the bootstrap. Mirrors the
    # constant reducer in Term::Reduce.
    method IMPL-CONSTANT-HOP-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $infix
    ) {
        if nqp::istype($infix, RakuAST::Infix)
          && $infix.is-resolved
          && nqp::istype(
               $infix.resolution,
               RakuAST::Declaration::External::Setting
             )
          && $infix.IMPL-HOP-CONSTANT
          && !$*COMPILING_CORE_SETTING {
            my $meta-op := self.IMPL-HOP-INFIX;
            $context.ensure-sc($meta-op);
            QAST::WVal.new( :value($meta-op) )
        }
        else {
            nqp::null()
        }
    }

    method IMPL-APPLY-SINK-TO-OPERANDS(List $operands, Bool $is-sunk) {
        for $operands {
            $_.apply-sink($is-sunk);
        }
    }
}

# A simple (non-meta) infix operator. Some of these are just function calls,
# others need more special attention.
class RakuAST::Infix
  is RakuAST::Infixish
  does RakuAST::OperatorProperties
  does RakuAST::Lookup
  does RakuAST::ParseTime
  does RakuAST::CheckTime
{
    has str $.operator;

    # Set by the optimize pass when this smartmatch against a junction of
    # types, in a position that only tests truth, reduces to a chain of
    # type checks.
    has int $!juncmatch;
    has Mu $!juncmatch-data;
    has Mu $!juncmatch-junction;

    # Set by the optimize pass when the operator's name still resolves to
    # the setting routine it resolved to, so a meta-op formed over it can
    # be a compile-time constant.
    has int $!hop-constant;

    # Set by the optimize pass on a chaining operator whose application is
    # a chain of one link, so it compiles as a plain call. The chain op
    # serves the protocol between links, and boxes its operands for it,
    # where a call passes a native operand as it is.
    has int $!lone-link;

    # Set by the optimize pass when the resolved operator's lexical is bound
    # once, so a chaining operator's callee lookup can be compiled as a
    # static one the VM resolves a single time. A lone link compiles as a
    # call and takes its static lookup from this mark as well.
    has int $!chainstatic;

    # Set by the optimize pass when the resolved operator's lexical is bound
    # once, so an operator call that does not chain compiles its callee
    # lookup as a static one the VM resolves a single time.
    has int $!callstatic;

    # Set by the optimize pass when the operand types decide the dispatch at
    # compile time: the routine, for a multi the chosen candidate, whose
    # inline info, when it has any, is spliced in place of the operator call.
    has Mu $!ct-inline-candidate;

    # Set by the optimize pass when this smartmatch reduces to a literal
    # comparison: the literal, the setting comparison, and the guard types.
    has int $!litmatch;
    has Mu $!litmatch-data;

    # Set by the optimize pass when this smartmatch against a compile-time
    # Pair reduces to asking the topic the method the key names.
    has int $!pairmatch;
    has Mu $!pairmatch-data;

    # Set by the optimize pass when a junction operand of this comparison
    # in boolean position unfolds to a short-circuit chain. Holds its side,
    # the Junction type, the checks on the values, and whether it negates.
    has int $!junction-fold;
    has Mu $!junction-fold-junction;
    has int $!junction-fold-guard;
    has Mu $!junction-fold-type;
    has int $!junction-fold-mask;
    has Mu $!junction-fold-kinds;
    has int $!junction-fold-negated;

    # Set by the optimize pass when the smartmatch is decided outright in
    # an argument position, where the node cannot be replaced.
    has int $!smartmatch-folded;
    has Mu $!smartmatch-fold-value;

    # Set by the optimize pass on the assignment of a comma list to a plain
    # array variable, for lowering to a direct build of the list internals.
    has int $!lowered-array-init;

    # Set by the optimize pass when this smartmatch reduces to a type check:
    # the type matched against, and the Junction type for the runtime topic
    # guard, or null when the matcher is Junction itself and needs no guard.
    has int $!typematch;
    has Mu $!typematch-type;
    has Mu $!typematch-junction;

    method new(str $operator) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Infix, '$!operator', $operator);
        $obj
    }

    method default-operator-properties() {
        OperatorProperties.infix($!operator)
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        my @lookups;
        nqp::push(@lookups,RakuAST::Type::Setting.from-identifier('Match'));
        nqp::push(@lookups,RakuAST::Type::Setting.from-identifier('Nil'))
          if self.IMPL-SHORT-CIRCUIT-KIND eq 'xor';
        @lookups
    }

    method IMPL-RESOLVE(RakuAST::Resolver $resolver) {
        my $resolved := $resolver.resolve-infix($!operator);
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

    method reducer-name() { self.properties.reducer-name }

    # True if this is a built-in short-circuit operator, False if not.
    method short-circuit() {
        my str $kind := self.IMPL-SHORT-CIRCUIT-KIND;
        $kind && $kind ne 'xor' ?? True !! False
    }

    # A pure operator's sink call rides on this classification, so an impure
    # operator whose result is a lazy producer must also be listed in
    # IMPL-RESULT-NEEDS-ITERATION to keep being sunk.
    method is-pure(--> Bool) {
        my constant NP := nqp::hash(
          ':=',   1,
          '≔',    1,
          '~~',   1,
          'does', 1,
          '⚛=',   1,
          '⚛+=',  1,
          '⚛-=',  1,
          '⚛−=',  1,
          'xx',   1
        );
        nqp::not_i(nqp::existskey(NP,$!operator))
    }

    # `A xx *` returns a lazy Seq, so a sunk result must be iterated to run its
    # side effects. A finite count reifies eagerly and would run them without a
    # sink, but the count is not always known at compile time.
    method IMPL-RESULT-NEEDS-ITERATION() { $!operator eq 'xx' }

    method IMPL-OPERATOR() { self.resolution.compile-time-value }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        my constant THUNKERS := nqp::hash(
          'xx',         1,
          'andthen',    1,
          'orelse',     1,
          'notandthen', 1,
          'with',       1,
          'without',    1
        );
        if nqp::existskey(THUNKERS,$!operator) || $meta {
            my $thunky := self.properties.thunky;
            my int $i;
            for @operands {
                my $type := nqp::substr($thunky, $i, $i + 1);
                if $type && $type ne '.' {
                    self.IMPL-THUNK-ARGUMENT($resolver, $context, $_, $type);
                }
                ++$i if $i < nqp::chars($thunky) - 1;
            }
        }
    }

    method IMPL-PRIMES() {
        # Lookup of infix operators and whether either left / right side
        # will prime:
        #  0 = do not prime
        #  1 = prime Whatever only
        #  2 = prime WhateverCode only
        #  3 = prime both Whatever and WhateverCode (default)
        my constant PRIMED := nqp::hash(
          '...',   0,
          '…',     0,
          '...^',  0,
          '…^',    0,
          '^...',  0,
          '^…',    0,
          '^...^', 0,
          '^…^',   0,
          '=',     0,
          ':=',    0,
          '≔',     0,
          ':',     0,
          '~~',    1,
          '∘',     1,
          'o',     1,
          '..',    2,
          '..^',   2,
          '^..',   2,
          '^..^',  2,
          'xx',    2
        );
        # A short-circuit operator returns an operand as is or calls it with
        # the left side, so a Whatever or WhateverCode there is a value.
        self.IMPL-SHORT-CIRCUIT-KIND ?? 0 !! PRIMED{$!operator} // 3
    }

    # The short-circuit operators, by what they do with an operand. `then` is
    # the andthen family, which compiles to a call of its routine. The others
    # compile to QAST ops, whatever routine the name resolves to.
    method IMPL-SHORT-CIRCUIT-KIND() {
        my constant KIND := nqp::hash(
          '&&',         'and',
          'and',        'and',
          '||',         'or',
          'or',         'or',
          '//',         'defined-or',
          '^^',         'xor',
          'xor',        'xor',
          'andthen',    'then',
          'orelse',     'then',
          'notandthen', 'then',
        );
        KIND{$!operator} // ''
    }

    # A WhateverCode right of `!~~` is the matcher, as it is for `~~`, while
    # the left side primes as any operand does.
    method IMPL-OPERAND-PRIMES(int $index) {
        $!operator eq '!~~' && $index ?? 1 !! self.IMPL-PRIMES
    }

    # A routine declared in scope gets called in place of the setting's only
    # where the operator compiles to a call of its routine.
    method IMPL-FIRST-TESTED-OPERAND(int $elems, Bool :$called) {
        my str $kind := self.IMPL-SHORT-CIRCUIT-KIND;
        $kind
          && (!$called && $kind ne 'then'
               || self.is-resolved
                    && nqp::istype(
                         self.resolution,
                         RakuAST::Declaration::External::Setting
                       )
                 )
          ??  0
          !! -1
    }

    method IMPL-SET-JUNCTION-TYPEMATCH(Mu $data, Mu $junction) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!juncmatch', 1);
        nqp::bindattr(self, RakuAST::Infix, '$!juncmatch-data', $data);
        nqp::bindattr(self, RakuAST::Infix, '$!juncmatch-junction', $junction);
    }

    # A literal beside a native operand takes that form, so runtime
    # dispatch reaches the candidate the analysis counts on. A
    # short-circuit operator yields an operand rather than dispatching
    # on the pair, and an adverb turns into a named argument the
    # analysis declines, so both keep the boxed form.
    method IMPL-NATIVE-PAIRED-OPERAND(
      RakuAST::Expression  $left,
      RakuAST::Expression  $right,
                       Mu :$adverb
    ) {
        $adverb || self.short-circuit
          ?? nqp::null()
          !! self.IMPL-NATIVE-PAIRED-LITERAL-OF($left, $right)
    }

    method IMPL-INFIX-COMPILE(
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression  $left,
             RakuAST::Expression  $right,
           RakuAST::ColonPairish :$adverb
    ) {
        # Hash value is negation flag
        my constant OP-SMARTMATCH := nqp::hash( '~~', 0, '!~~', 1 );
        my str $op := $!operator;
        if $op eq ':=' || $op eq '≔' {
            if $left.can-be-bound-to {
                $left.IMPL-CHECKED-BIND-QAST(
                  $context, $right.IMPL-TO-QAST($context)
                )
            }
            else {
                nqp::die('Cannot compile bind to ' ~ $left.HOW.name($left));
            }
        }
        elsif $op eq '=' {
            my $left-qast := $left.IMPL-ADJUST-QAST-FOR-LVALUE(
              $left.IMPL-TO-QAST($context)
            );
            my $right-qast := $right.IMPL-TO-QAST($context);
            self.IMPL-ASSIGN-OP($left-qast, $right-qast);
        }
        elsif nqp::existskey(OP-SMARTMATCH, $op)
            && !self.IMPL-REDUCED-SMARTMATCH
            && !nqp::istype($right, RakuAST::Var)
            && !$right.IMPL-IS-CONSTANT
            && (!nqp::istype($left,RakuAST::ApplyInfix)
                  || !nqp::istype($left.infix,RakuAST::OperatorProperties)
                  || !$left.infix.properties.chain
               ) {
            self.IMPL-SMARTMATCH-QAST(
              $context, $left, $right, nqp::atkey(OP-SMARTMATCH, $op)
            )
        }
        else {
            my $native-literal :=
              self.IMPL-NATIVE-PAIRED-OPERAND($left, $right, :$adverb);
            my $left-qast := $op eq '='
              ?? $left.IMPL-ADJUST-QAST-FOR-LVALUE($left.IMPL-TO-QAST($context))
              !! nqp::eqaddr($left, $native-literal)
                ?? $left.IMPL-TO-QAST-ARG($context)
                !! $left.IMPL-TO-QAST($context);
            # A reduced smartmatch never evaluates its matcher.
            my $right-qast := self.IMPL-REDUCED-SMARTMATCH
              ?? nqp::null()
              !! nqp::eqaddr($right, $native-literal)
                ?? $right.IMPL-TO-QAST-ARG($context)
                !! $right.IMPL-TO-QAST($context);
            my $qast := self.IMPL-INFIX-QAST($context, $left-qast, $right-qast);
            if $adverb {
                my $val-ast := $adverb.named-arg-value.IMPL-TO-QAST($context);
                $val-ast.named($adverb.named-arg-name);
                $qast.push($val-ast);

                # The adverb is an argument of the call, evaluated after
                # the positional ones, so the reference analysis runs
                # again with it in place.
                if nqp::istype($qast, QAST::Op) {
                    my str $qop := $qast.op;
                    $qast := self.IMPL-SIMPLIFY-REF-ARGS($qast)
                        if $qop eq 'call' || $qop eq 'callstatic';
                }
            }
            $qast
        }
    }

    method IMPL-IS-SMARTMATCHER() {
        $!operator eq '~~' || $!operator eq '!~~'
    }

    method IMPL-IS-NEGATOR() {
        my constant NEGATORS := nqp::hash(
          '!=', 0, '≠', 0, 'ne', 0
        );
        nqp::existskey(NEGATORS,$!operator)
    }

    method IMPL-IS-NUMERIC-COMPARATOR() {
        my constant NUMERICS := nqp::hash(
          '==', 0, '!=', 0, '≠', 0,
          '<', 0, '<=', 0, '>', 0, '>=', 0, '≤', 0, '≥', 0
        );
        nqp::existskey(NUMERICS,$!operator)
    }

    method IMPL-IS-STRING-COMPARATOR() {
        my constant STRINGIES := nqp::hash(
          'eq', 0, 'ne', 0, 'lt', 0, 'le', 0, 'gt', 0, 'ge', 0
        );
        nqp::existskey(STRINGIES,$!operator)
    }

    method IMPL-SET-HOP-CONSTANT(int $on) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!hop-constant', $on)
    }

    method IMPL-HOP-CONSTANT() { $!hop-constant }

    method IMPL-SET-LONE-LINK(int $on) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!lone-link', $on)
    }

    method IMPL-SET-CHAINSTATIC(int $on) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!chainstatic', $on)
    }

    method IMPL-SET-CALLSTATIC(int $on) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!callstatic', $on)
    }

    # The op of a plain call to this operator by name.
    method IMPL-CALL-OP() {
        $!callstatic || $!chainstatic ?? 'callstatic' !! 'call'
    }

    method IMPL-SET-CT-INLINE-CANDIDATE(Mu $routine) {
        nqp::bindattr(self, RakuAST::Infix, '$!ct-inline-candidate', $routine)
    }

    method IMPL-CLEAR-CT-INLINE-CANDIDATE() {
        nqp::bindattr(self, RakuAST::Infix, '$!ct-inline-candidate', nqp::null())
    }

    method IMPL-SET-LITMATCH(Mu $data) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!litmatch', 1);
        nqp::bindattr(self, RakuAST::Infix, '$!litmatch-data', $data);
    }

    method IMPL-SET-PAIRMATCH(Mu $data) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!pairmatch', 1);
        nqp::bindattr(self, RakuAST::Infix, '$!pairmatch-data', $data);
    }

    method IMPL-SET-JUNCTION-FOLD(int $side, Mu $junction, int $guard, Mu $type, int $mask, Mu $kinds, int $negated) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!junction-fold', $side);
        nqp::bindattr(self, RakuAST::Infix, '$!junction-fold-junction', $junction);
        nqp::bindattr_i(self, RakuAST::Infix, '$!junction-fold-guard', $guard);
        nqp::bindattr(self, RakuAST::Infix, '$!junction-fold-type', $type);
        nqp::bindattr_i(self, RakuAST::Infix, '$!junction-fold-mask', $mask);
        nqp::bindattr(self, RakuAST::Infix, '$!junction-fold-kinds', $kinds);
        nqp::bindattr_i(self, RakuAST::Infix, '$!junction-fold-negated', $negated);
    }

    # An enclosing chain withdraws a link's reduced-smartmatch decisions:
    # a link must stay a chain op for the chain protocol.
    method IMPL-CLEAR-SMARTMATCH-MARKS() {
        nqp::bindattr_i(self, RakuAST::Infix, '$!typematch', 0);
        nqp::bindattr_i(self, RakuAST::Infix, '$!litmatch', 0);
        nqp::bindattr_i(self, RakuAST::Infix, '$!pairmatch', 0);
        nqp::bindattr_i(self, RakuAST::Infix, '$!junction-fold', 0);
        nqp::bindattr_i(self, RakuAST::Infix, '$!smartmatch-folded', 0);
        nqp::bindattr_i(self, RakuAST::Infix, '$!juncmatch', 0);
    }

    method IMPL-SET-SMARTMATCH-FOLD(Mu $value) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!smartmatch-folded', 1);
        nqp::bindattr(self, RakuAST::Infix, '$!smartmatch-fold-value', $value);
    }


    method IMPL-SET-LOWERED-ARRAY-INIT(int $on) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!lowered-array-init', $on)
    }

    method IMPL-SET-TYPEMATCH(Mu $type, Mu $junction) {
        nqp::bindattr_i(self, RakuAST::Infix, '$!typematch', 1);
        nqp::bindattr(self, RakuAST::Infix, '$!typematch-type', $type);
        nqp::bindattr(self, RakuAST::Infix, '$!typematch-junction', $junction);
    }

    # Whether the optimize pass reduced this smartmatch to a form that
    # never evaluates the matcher.
    method IMPL-REDUCED-SMARTMATCH() {
        $!smartmatch-folded
          || $!typematch
          || $!litmatch
          || $!pairmatch
          || $!juncmatch
    }

    # A smartmatch the optimize pass reduced to a type check. The topic is
    # bound to a local so the Junction guard and the check evaluate it once.
    # A concrete Junction topic autothreads over the matcher's ACCEPTS, so it
    # takes BOOLIFY-ACCEPTS, as the setting's smartmatch does for that case;
    # any other topic takes the plain type check.
    method IMPL-TYPEMATCH-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast
    ) {
        my int $negated := $!operator eq '!~~';
        my str $name := QAST::Node.unique('typematch_topic');

        $context.ensure-sc($!typematch-type);
        my $topic  := QAST::Var.new(:$name, :scope<local> );
        my $istype := QAST::Op.new(:op<istype>,
          $topic,
          QAST::WVal.new(:value($!typematch-type))
        );
        $istype := QAST::Op.new(:op<not_i>, $istype) if $negated;
        my $check := QAST::Op.new(:op<hllbool>, $istype);

        unless nqp::isnull($!typematch-junction) {
            $context.ensure-sc($!typematch-junction);
            my $negate-value := nqp::hllboolfor($negated, 'Raku');
            $context.ensure-sc($negate-value);
            $check := QAST::Op.new(:op<if>,
              QAST::Op.new(:op<if>,
                QAST::Op.new(:op<istype>,
                  $topic,
                  QAST::WVal.new(:value($!typematch-junction))
                ),
                QAST::Op.new(:op<isconcrete>, $topic)
              ),
              QAST::Op.new(:op<callmethod>, :name<BOOLIFY-ACCEPTS>,
                $topic,
                QAST::WVal.new(:value($!typematch-type)),
                QAST::WVal.new(:value($negate-value))
              ),
              $check
            );
        }
        QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            $left-qast
          ),
          $check
        )
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        if $!smartmatch-folded {
            $context.ensure-sc($!smartmatch-fold-value);
            return QAST::WVal.new( :value($!smartmatch-fold-value) );
        }
        return self.IMPL-TYPEMATCH-QAST($context, $left-qast) if $!typematch;
        return self.IMPL-LITMATCH-QAST($context, $left-qast, $!litmatch-data,
            $!operator eq '!~~' ?? 1 !! 0) if $!litmatch;
        return self.IMPL-PAIRMATCH-QAST($context, $left-qast, $!pairmatch-data,
            $!operator eq '!~~' ?? 1 !! 0) if $!pairmatch;
        return self.IMPL-JUNCTION-TYPEMATCH-QAST($context, $left-qast,
            $!juncmatch-data, $!juncmatch-junction,
            $!operator eq '!~~' ?? 1 !! 0) if $!juncmatch;

        # Operators that map directly into a QAST op, by short-circuit kind
        my constant QAST-OP := nqp::hash(
          'or',         'unless',
          'and',        'if',
          'xor',        'xor',
          'defined-or', 'defor'
        );

        # Directly mapping
        my str $op := nqp::atkey(QAST-OP,self.IMPL-SHORT-CIRCUIT-KIND);
        if $op {
            return QAST::Op.new(:$op, $left-qast, $right-qast);
        }

        # A compile-time-decided dispatch to a routine with inline info
        # stands in for the call. A single-link chain compiles the same as
        # a call, so the inlined body serves either form.
        if nqp::isconcrete($!ct-inline-candidate) {
            my $inlined := self.IMPL-CT-INLINE-QAST(
                $context, $!ct-inline-candidate, [$left-qast, $right-qast]);
            return $inlined unless nqp::isnull($inlined);
        }

        my str $name := self.is-resolved || !$*COMPILING_CORE_SETTING
          ?? self.resolution.lexical-name
          !! '&infix' ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($!operator);
        my str $call-op := self.properties.chain
          && !$!lone-link
          ?? (                $!chainstatic ?? 'chainstatic' !! 'chain')
          !! ($!callstatic || $!chainstatic ?? 'callstatic'  !! 'call');

        # A comparison in boolean position with a junction operand
        # unfolds to short-circuit comparisons per eigenstate.
        if $!junction-fold {
            my $folded := self.IMPL-JUNCTION-FOLD-QAST(
              $context,
              $call-op,
              $name,
              $left-qast,
              $right-qast,
              $!junction-fold, $!junction-fold-junction, $!junction-fold-guard,
              $!junction-fold-type, $!junction-fold-mask, $!junction-fold-kinds,
              $!junction-fold-negated
            );
            return $folded unless nqp::isnull($folded);
        }

        # Otherwise, it's called by finding the lexical sub to call, and
        # compiling it as chaining if required.
        self.IMPL-SIMPLIFY-REF-ARGS(
          QAST::Op.new(:op($call-op), :$name,
            $left-qast,
            $right-qast
        ))
    }

    method IMPL-ASSIGN-OP(QAST::Node $left-qast, QAST::Node $right-qast) {
        my int $initialize;
        # The _i64 and _u64 are only used on backends that emulate int64/uint64
        my constant NATIVE-OPS := ['',
          'assign_i', 'assign_n', 'assign_s',
          'assign_i', 'assign_i', 'assign_i',
          'assign_u', 'assign_u', 'assign_u', 'assign_u'
        ];

        my constant REFS := nqp::hash(
          'lexicalref',   1,
          'attributeref', 1
        );

        my constant CALLS := nqp::hash(
          'call',       1,
          'callstatic', 1
        );

        my constant POSTCIRCUMFIXES := nqp::hash(
          '&postcircumfix:<[ ]>',  1,
          '&postcircumfix:<{ }>',  1,
          '&postcircumfix:<[; ]>', 0,
          '&postcircumfix:<{; }>', 0
        );

        my $qast := nqp::null;
        my str $sigil;
        if nqp::istype($left-qast,QAST::Var) {
            $sigil := nqp::substr($left-qast.name, 0, 1);
            if $sigil eq '%' && nqp::can($right-qast,'name') {
                my str $name := $right-qast.name;
                if $name ~~ /^ '&circumfix:<' ':'? '{ }>' $/ {
                    self.add-worry("Useless use of hash composer on right side of hash assignment; did you mean := instead?");
                }
            }
        }

        # get the sigil out of the my %h is Set = case
        elsif nqp::istype($left-qast,QAST::Op) && $left-qast.op eq 'bind'
          && nqp::istype(nqp::atpos($left-qast,0),QAST::Var) {
            $sigil := nqp::substr(nqp::atpos($left-qast,0).name, 0, 1);
        }

        my $returns := $left-qast.returns;
        if nqp::istype($left-qast,QAST::Var)
          && (my int $primspec := nqp::objprimspec($returns)) {

            # Native assignment is only possible to a reference; complain now
            # rather than at runtime since we'll inevitably fail.
            unless nqp::existskey(REFS,$left-qast.scope) {
                nqp::die("RO assignment");
                $left-qast.node.typed_sorry('X::Assignment::RO::Comp',
                  :variable($left-qast.name)
                );
            }
            $qast := QAST::Op.new(:op(nqp::atpos(NATIVE-OPS,$primspec)),
              :$returns,
              $left-qast,
              $right-qast
            );
        }

        elsif $sigil eq '@' || $sigil eq '%' {
            if $!lowered-array-init {
                my $store := QAST::Op.new(:op<callmethod>, :name<STORE>,
                  $left-qast,
                  $right-qast
                );
                $store.nosink(1);
                my $lowered := self.IMPL-ARRAY-INIT-QAST(
                  $left-qast, $right-qast, $store
                );
                return $lowered unless nqp::isnull($lowered);
            }

            # While the scalar container store op would end up calling .STORE,
            # it may do it in a nested runloop, which gets pricey. This is a
            # simple heuristic check to try and avoid that by calling .STORE.
            $qast := QAST::Op.new(:op<callmethod>, :name<STORE>,
              $left-qast,
              $right-qast
            );

            # let STORE know if this is the first time
            $qast.push(QAST::WVal.new(:value(True), :named<INITIALIZE>))
              if $initialize;
            $qast.nosink(1);
        }

        elsif $sigil eq '$' {
            # If it's a $ scalar, we can assume it's some kind of scalar
            # container with a container spec, so can go directly for a
            # Scalar assign op (via. a level of indirection so that any
            # platform that wants to optimize this somewhat can).
            $qast := QAST::Op.new(:op<p6assign>, $left-qast, $right-qast);
        }

        elsif nqp::istype($left-qast,QAST::Op) {
            my $op := $left-qast.op;

            if nqp::existskey(CALLS,$op)
              && nqp::existskey(POSTCIRCUMFIXES,$left-qast.name)
              && nqp::elems($left-qast) == 2 { # no adverbs
                $left-qast.push($right-qast);
                $qast := $left-qast;
                $qast.nosink(1);
            }
            elsif $op eq 'hllize' {
                my $first := nqp::atpos($left-qast,0);
                if nqp::istype($first,QAST::Op)
                  && nqp::elems($first) == 2 { # no adverbs
                    if nqp::existskey(CALLS,$first.op)
                      && nqp::atkey(POSTCIRCUMFIXES,$first.name) {
                        $first.push($right-qast);
                        $qast := $left-qast;
                        $qast.nosink(1);
                    }
                    elsif $first.ann('direct-pos') {
                        $first.name('ASSIGN-POS');
                        $first.push($right-qast);
                        $qast := $left-qast;
                        $qast.nosink(1);
                    }
                }
            }
        }

        nqp::ifnull(
          $qast,
          QAST::Op.new(:op<p6store>, $left-qast, $right-qast)
        )
    }

    method IMPL-INFIX-FOR-META-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        QAST::Op.new(
          :op(self.properties.chain && !$!lone-link
            ?? ($!chainstatic ?? 'chainstatic' !! 'chain')
            !! self.IMPL-CALL-OP),
          :name(self.resolution.lexical-name),
          $left-qast,
          $right-qast
        )
    }

    method IMPL-SMARTMATCH-QAST( RakuAST::IMPL::QASTContext $context,
                                 RakuAST::Expression $left,
                                 RakuAST::Expression $right,
                                 int $negate ) {
        # Handle cases of s/// or m// separately. For a non-negating
        # smartmatch this case could've been reduced to plain topic
        # localization except that we must ensure a False returned
        # when there is no match.
        if (nqp::istype($right,RakuAST::RegexThunk)
              || nqp::istype($right, RakuAST::Transliteration)
           ) && (!nqp::can($right,'match-immediately')
                   || $right.match-immediately) {
            my $match-type :=
              self.get-implicit-lookups[0].resolution.compile-time-value;
            my str $name := QAST::Node.unique('!sm-result');
            my $rhs      := $right.IMPL-EXPR-QAST($context);

            my $sm-call := QAST::Op.new(:op<bind>,
              QAST::Var.new(:$name, :scope<local>, :decl<var>),
              QAST::Op.new(:op<dispatch>,
                QAST::SVal.new(:value<raku-smartmatch> ),
                QAST::Var.new(:name('$_'), :scope<lexical>),
                $rhs,
                QAST::IVal.new(:value($negate ?? -1 !! 0))
              )
            );
            $sm-call[1].annotate('smartmatch_accepts', 1);
            $sm-call[1].annotate('smartmatch_negated', $negate);

            self.IMPL-TEMPORARIZE-TOPIC(
              $left.IMPL-TO-QAST($context), $sm-call
            )
        }

        # Only the RHS evaluation needs $_ bound to the topic; the match
        # itself is the plain infix operator, which keeps the smartmatch
        # semantics (Junction topics, Regex and custom ACCEPTS matchers) in
        # one place.
        else {
            my str $name := self.is-resolved || !$*COMPILING_CORE_SETTING
              ?? self.resolution.lexical-name
              !! '&infix'
                   ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($!operator);

            self.IMPL-TEMPORARIZE-TOPIC(
              $left.IMPL-TO-QAST($context),
              QAST::Op.new(:op(self.IMPL-CALL-OP), :$name,
                QAST::Var.new( :name<$_>, :scope<lexical> ),
                $right.IMPL-TO-QAST($context)
              )
            )
        }
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        if self.IMPL-SHORT-CIRCUIT-KIND eq 'xor' {
            my $op := QAST::Op.new(:op<xor>);
            for $operands {
                $op.push($_);
            }
            $op.push(QAST::WVal.new(
              :value(
                nqp::atpos(self.get-implicit-lookups,1).resolution.compile-time-value
              ),
              :named<false>
            ));
            $op
        }
        else {
            my str $name := self.is-resolved || !$*COMPILING_CORE_SETTING
              ?? ((try self.resolution.lexical-name)
                    // '&infix'
                         ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($!operator)
                 )
              !! '&infix'
                   ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($!operator);

            my $op := QAST::Op.new(:op(self.IMPL-CALL-OP), :$name);
            for $operands {
                $op.push($_);
            }
            $op
        }
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        nqp::ifnull(
          self.IMPL-CONSTANT-HOP-INFIX-QAST($context, self),
          QAST::Var.new(:name(self.resolution.lexical-name), :scope<lexical>)
        )
    }

    method IMPL-APPLY-SINK-TO-OPERANDS(List $operands, Bool $is-sunk) {
        # Only final part of short-circuiting operators can be sunk
        if self.short-circuit {
            my int $i    := -1;
            my int $last := nqp::elems($operands) - 1;
            nqp::while(
              ++$i < $last,
              nqp::atpos($operands,$i).apply-sink(False)
            );
            nqp::atpos($operands,$i).apply-sink($is-sunk);
        }
        elsif self.operator eq 'xor' {
            nqp::atpos($operands,0).apply-sink(False);
            my int $i;
            nqp::while(
              ++$i < nqp::elems($operands),  # skip first
              nqp::atpos($operands,$i).apply-sink($is-sunk)
            );
        }
        else {
            my $sink  := self.operator eq ',' ?? $is-sunk !! False;
            my int $i := -1;
            nqp::while(
              ++$i < nqp::elems($operands),
              nqp::atpos($operands,$i).apply-sink($sink)
            );
        }
    }

    method IMPL-CAN-INTERPRET() {
        self.is-resolved
          && nqp::istype(self.resolution,RakuAST::CompileTimeValue)
          && (!self.properties.short-circuit || self.IMPL-SHORT-CIRCUIT-KIND)
          && !self.properties.chain
          || $!operator eq ',' && $*COMPILING_CORE_SETTING
    }

    method IMPL-COMPILES-OPERANDS() {
        self.IMPL-SHORT-CIRCUIT-KIND ?? True !! False
    }

    # The QAST op a short-circuit operator compiles to, run on the operands in
    # turn. An xor stops at a second true operand with the Nil it returns.
    method IMPL-INTERPRET-SHORT-CIRCUIT(
      RakuAST::IMPL::InterpContext $ctx,
                               str $kind,
                                   @operands
    ) {
        my int $elems := nqp::elems(@operands);
        my int $i := 1;
        my $value := self.IMPL-BOX-VM-VALUE(
          self.IMPL-INTERPRET-OPERAND($ctx, nqp::atpos(@operands,0))
        );
        if $kind eq 'xor' {
            my $true := nqp::istrue($value) ?? $value !! nqp::null;
            while $i < $elems {
                $value := self.IMPL-BOX-VM-VALUE(
                  self.IMPL-INTERPRET-OPERAND($ctx, @operands[$i++])
                );
                if nqp::istrue($value) {
                    return self.get-implicit-lookups[1].resolution.compile-time-value
                      unless nqp::isnull($true);
                    $true := $value;
                }
            }
            nqp::isnull($true) ?? $value !! $true
        }
        else {
            my int $defined-or := $kind eq 'defined-or';
            my int $and := $kind eq 'and';
            while $i < $elems
              && ($defined-or
                    ?? !$value.defined
                    !! $and ?? nqp::istrue($value) !! !nqp::istrue($value)) {
                $value := self.IMPL-BOX-VM-VALUE(
                  self.IMPL-INTERPRET-OPERAND($ctx, @operands[$i++])
                );
            }
            $value
        }
    }

    # A short-circuit operator that compiles to a QAST op is run here, and
    # the andthen family is called with the operands compiled code passes it.
    method IMPL-INTERPRET(
      RakuAST::IMPL::InterpContext  $ctx,
                              List  $operands,
                              Bool :$list-infix
    ) {
        my str $kind := self.IMPL-SHORT-CIRCUIT-KIND;
        if $kind {
            $kind eq 'then'
              ?? self.IMPL-INTERPRET-CALL(
                   $ctx,
                   self.resolution.compile-time-value,
                   self.IMPL-UNWRAP-LIST($operands),
                   :box
                 )
              !! self.IMPL-INTERPRET-SHORT-CIRCUIT(
                   $ctx, $kind, self.IMPL-UNWRAP-LIST($operands)
                 )
        }
        else {
            my @operands;
            for self.IMPL-UNWRAP-LIST($operands) {
                nqp::push(@operands, $_.IMPL-INTERPRET($ctx));
            }
            if self.is-resolved {
                self.resolution.compile-time-value()(|@operands)
            }
            elsif $!operator eq ',' && $*COMPILING_CORE_SETTING {
                my $list := nqp::create(List);
                nqp::bindattr($list, List, '$!reified', @operands);
                $list
            }
        }
    }

    method dump-markers() { '【' ~ $!operator ~ '】' }
}

class RakuAST::Mixin
  is RakuAST::Infix
{
    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        my $qast := QAST::Op.new(:op<call>,
            :name('&infix:<' ~ self.operator ~ '>'),
            $left-qast
        );
        my $first;

        # Role<value> and Role(value) are split into the role and a named
        # value; any other call is one argument even when its own
        # arguments look the same.
        if nqp::istype($right-qast, QAST::Op)
          && ($right-qast.op eq 'call' || $right-qast.op eq 'callstatic')
          && (!$right-qast.name || $right-qast.name eq '&postcircumfix:<{ }>')
          && nqp::elems($right-qast) == 2
          && ($first := nqp::atpos($right-qast,0)).has_compile_time_value
          && !nqp::isconcrete($first.compile_time_value) {
            $qast.push($first);
            $right-qast[1].named('value');
            $qast.push($right-qast[1]);
        }
        elsif nqp::istype($right-qast,QAST::Stmts)
          && nqp::elems($right-qast) == 1
          && nqp::istype(($first := nqp::atpos($right-qast,0)),QAST::Op)
          && $first.name eq '&infix:<,>' {
            for @($first) {
                $qast.push($_);
            }
        }
        else {
            $qast.push($right-qast);
        }
        $qast
    }
}

class RakuAST::Feed
  is RakuAST::Infix
  does RakuAST::BeginTime
{
    method is-pure() { False }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my str $operator := nqp::getattr_s(self, RakuAST::Infix, '$!operator');
        if $operator eq "==>>" || $operator eq "<<==" {
            self.add-sorry:
              $resolver.build-exception: 'X::Comp::NYI',
                :feature($operator ~ " feed operator");
        }
    }

    method IMPL-LIST-INFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $operands) {
        my @stages;
        my $operator := nqp::getattr_s(self, RakuAST::Infix, '$!operator');
        if $operator eq "==>" {
            for $operands {
                @stages.push: $_;
            }
        } else {  # "<<==" and "==>>" are NYI
            for $operands {
                @stages.unshift: $_;
            }
        }

        # Check what's in each stage and make a chain of blocks
        # that call each other. They'll return lazy things, which
        # will be passed in as var-arg parts to other things. The
        # first thing is just considered the result.
        my $result := @stages.shift;
        for @stages -> $stage {
            # Wrap current result in a block, so it's thunked and can be
            # called at the right point.
            $result := QAST::Block.new($result);

            # Check what we have. XXX Real first step should be looking
            # for @(*) since if we find that it overrides all other things.
            # But that's todo...soon. :-)
            if nqp::istype($stage,QAST::Op) {
                my str $op := $stage.op;
                if $op eq 'call' || $op eq 'callstatic' {
                    # It's a call. Stick a call to the current supplier in
                    # as its last argument.
                    $stage.push(QAST::Op.new(:op<call>, $result ));
                }
                elsif $op eq 'hllize'
                  && nqp::istype((my $first := nqp::atpos($stage,0)),QAST::Op)
                  && $first.op eq 'callmethod' {
                    # It's an indirect method call of the form foo-method($obj:)
                    # Append the call that produces the result as the argument
                    # to the indirect method call...
                    $first.push(QAST::Op.new(:op<call>, $result));
                    # ... and wrap the entire indirect method call with a block
                    # for the next stage to call
                    nqp::bindpos($stage,0,QAST::Op.new(:op<call>,
                      QAST::Block.new($first)
                    ));
                }
            }
            elsif nqp::istype($stage,QAST::Var) {
                # It's a variable. We need code that gets the results, pushes
                # them onto the variable and then returns them (since this
                # could well be a tap.
                my str $name := QAST::Node.unique('feed_tmp');
                $stage := QAST::Stmts.new(
                  QAST::Op.new(:op<bind>,
                    QAST::Var.new(:$name, :scope<local>, :decl<var>),
                    QAST::Op.new(:op<callmethod>, :name<list>,
                      QAST::Op.new(:op<call>, $result)
                    ),
                  ),
                  QAST::Op.new(:op<callmethod>, :name<append>,
                    $stage,
                    QAST::Var.new(:$name, :scope<local>)
                  ),
                  QAST::Var.new(:$name, :scope<local>)
                );
                $stage := QAST::Op.new(:op<locallifetime>, $stage, $name);
            }
            else {
                # ApplyListInfix.PERFORM-CHECK should reject this earlier.
                nqp::die("internal error: feed stage of unsupported QAST kind "
                  ~ $stage.HOW.name($stage));
            }
            $result := $stage;
        }
        $result
    }
}

class RakuAST::FlipFlop
  is RakuAST::Infix
  does RakuAST::BeginTime
{
    has Bool $.excludes-min;
    has Bool $.excludes-max;
    has Bool $.one-only;

    has str $.state-id;
    has RakuAST::VarDeclaration::Implicit::State $!state-var;

    method new(str $operator) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Infix, '$!operator', $operator);

        nqp::bindattr($obj, RakuAST::FlipFlop, '$!excludes-min',
          nqp::eqat($operator,'^',0)  ?? True !! False);
        nqp::bindattr($obj, RakuAST::FlipFlop, '$!excludes-max',
          nqp::eqat($operator,'^',-1) ?? True !! False);
        nqp::bindattr($obj, RakuAST::FlipFlop, '$!one-only',
          nqp::index($operator,'fff') == -1 ?? False !! True);

        my $state-id := QAST::Node.unique('FLIPFLOP_STATE__');
        nqp::bindattr_s($obj, RakuAST::FlipFlop, '$!state-id', $state-id);
        my $state-var := RakuAST::VarDeclaration::Implicit::State.new(
          '!' ~ $state-id, :init-to-zero(True)
        );
        nqp::bindattr($obj, RakuAST::FlipFlop, '$!state-var', $state-var);
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Nil'),
          RakuAST::Type::Setting.from-identifier('True'),
          RakuAST::Type::Setting.from-identifier('False'),
          RakuAST::Type::Setting.from-identifier('Int'),
          RakuAST::Type::Setting.from-identifier('Whatever'),
        ]
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        $!state-var.to-begin-time($resolver, $context);
    }

    method IMPL-PRIMES() { 0 }

    method IMPL-INFIX-COMPILE(RakuAST::IMPL::QASTContext $context,
                              RakuAST::Expression $left, RakuAST::Expression $right, RakuAST::ColonPairish :$adverb) {
        my $qast := self.IMPL-INFIX-QAST: $context, $left.IMPL-TO-QAST($context),
            $right.IMPL-TO-QAST($context);
        if $adverb {
            my $val-ast := $adverb.named-arg-value.IMPL-TO-QAST($context);
            $val-ast.named($adverb.named-arg-name);
            $qast.push($val-ast);
        }
        $qast
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $lhs,
                              Mu $rhs
    ) {
        # Need various constants.
        my $Int   := self.get-implicit-lookups[3].compile-time-value;
        my $Int-zero := $Int.new(0);
        my $Int-one  := $Int.new(1);
        $context.ensure-sc($Int-zero);
        $context.ensure-sc($Int-one);

        my $zero  := QAST::Want.new( QAST::WVal.new(:value($Int-zero), :returns($Int-zero.WHAT)), 'Ii', QAST::IVal.new(:value(0)) );
        my $one   := QAST::Want.new( QAST::WVal.new(:value($Int-one), :returns($Int-one.WHAT)), 'Ii', QAST::IVal.new(:value(1)) );
        my $nil   := QAST::WVal.new( :value(self.get-implicit-lookups[0].compile-time-value) );
        my $true  := QAST::WVal.new( :value(self.get-implicit-lookups[1].compile-time-value) );
        my $false := QAST::WVal.new( :value(self.get-implicit-lookups[2].compile-time-value) );
        my $topic := QAST::Var.new( :name<$_>, :scope<lexical> );

        # Twiddle to make special-case RHS * work.
        my $Whatever := self.get-implicit-lookups[4].compile-time-value;
        if nqp::istype($rhs.returns, $Whatever) {
            $rhs := $false;
        }

        my $id := $!state-id;
        my $state := '!' ~ $id;
        # Evaluate LHS and RHS. Note that in one-only mode, we use
        # the state bit to decide which side to evaluate.
        my $ff-code := QAST::Stmts.new(
            QAST::Op.new(
                :op('bind'),
                QAST::Var.new( :name($id ~ '_lhs'), :scope('local'), :decl('var') ),
                ($!one-only ??
                    QAST::Op.new(
                        :op('if'),
                        QAST::Var.new( :name($state), :scope('lexical') ),
                        $false,
                        QAST::Op.new( :op('call'), :name('&infix:<~~>'), $topic, $lhs )
                    ) !!
                    QAST::Op.new( :op('call'), :name('&infix:<~~>'), $topic, $lhs )
                ),
            ),
            QAST::Op.new(
                :op('bind'),
                QAST::Var.new( :name($id ~ '_rhs'), :scope('local'), :decl('var') ),
                ($!one-only ??
                    QAST::Op.new(
                        :op('if'),
                        QAST::Var.new( :name($state), :scope('lexical') ),
                        QAST::Op.new( :op('call'), :name('&infix:<~~>'), $topic, $rhs ),
                        $false
                    ) !!
                    QAST::Op.new( :op('call'), :name('&infix:<~~>'), $topic, $rhs )
                )
            )
        );

        # Now decide what to do based on current state and current
        # results.
        $ff-code.push(QAST::Op.new(
            :op('if'),
            QAST::Var.new( :name($state), :scope('lexical') ),

            # State is currently true. Check RHS. If it's false, then we
            # increment the sequence count. If it's true, then we reset,
            # the state to zero and and what we return depends on $excludes-max.
            QAST::Op.new(
                :op('if'),
                QAST::Var.new( :name($id ~ '_rhs'), :scope('local') ),
                ($!excludes-max ??
                QAST::Stmts.new(
                    QAST::Op.new(
                        :op('p6store'),
                        QAST::Var.new( :name($state), :scope('lexical') ),
                        $zero
                        ),
                    $nil
                    ) !!
                    QAST::Stmts.new(
                        QAST::Op.new(
                            :op('bind'),
                            QAST::Var.new( :name($id ~ '_orig'), :scope('local'), :decl('var') ),
                            QAST::Op.new(
                                :op('call'), :name('&prefix:<++>'),
                                QAST::Var.new( :name($state), :scope('lexical') )
                                )
                            ),
                        QAST::Op.new(
                            :op('p6store'),
                            QAST::Var.new( :name($state), :scope('lexical') ),
                            $zero
                            ),
                        QAST::Op.new(
                            :op('decont'),
                            QAST::Var.new( :name($id ~ '_orig'), :scope('local') )
                            )
                        )),
                QAST::Stmts.new(
                    QAST::Op.new(
                        :op('call'), :name('&prefix:<++>'),
                        QAST::Var.new( :name($state), :scope('lexical') )
                        )
                    )
                ),

            # State is currently false. Check LHS. If it's false, then we
            # stay in a false state. If it's true, then we flip the bit,
            # but only if the RHS is not also true. We return a result
            # based on $excludes-min.
            QAST::Op.new(
                :op('if'),
                QAST::Var.new( :name($id ~ '_lhs'), :scope('local') ),
                QAST::Op.new(
                    :op('if'),
                    QAST::Var.new( :name($id ~ '_rhs'), :scope('local') ),
                    $!excludes-min || $!excludes-max ?? $nil !! $one,
                    QAST::Stmts.new(
                        QAST::Op.new(
                            :op('p6store'),
                            QAST::Var.new( :name($state), :scope('lexical') ),
                            $one
                            ),
                        $!excludes-min ?? $nil !! $one
                        )
                    ),
                $nil
                )
            ));

        QAST::Op.new( :op('locallifetime'), $ff-code, $id ~ '_lhs', $id ~ '_rhs' );
    }

    method visit-children(Code $visitor) {
        $visitor($!state-var)
    }
}

# Assignment is a special case of infix, as it behaves differently in the
# grammar depending on context.  This subclass covers the case of needing
# to be able to provide different operator properties depending on item
# or list assignment.  Deparses as a normal infix otherwise, this is purely
# to make the grammar do the right thing depending on context.
class RakuAST::Assignment
  is RakuAST::Infix
{
    has int                $.item;
    has OperatorProperties $.properties;

    method new(Bool :$item) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Infix,'$!operator','=');
        nqp::bindattr_i($obj,RakuAST::Assignment,'$!item',$item ?? 1 !! 0);
        nqp::bindattr($obj,RakuAST::Assignment,'$!properties',
          OperatorProperties.infix($item ?? '$=' !! '@='));
        $obj
    }
    method item { $!item ?? True !! False }

    method IMPL-APPLY-SINK-TO-OPERANDS(List $operands, Bool $is-sunk) {
        my int $i := -1;
        nqp::while(
          ++$i < nqp::elems($operands),
          nqp::atpos($operands,$i).apply-sink(False)
        );
    }

    method is-pure() { False }
}

# A bracketed infix.
class RakuAST::BracketedInfix
  is RakuAST::Infixish
{
    has RakuAST::Infixish $.infix;

    method new(RakuAST::Infixish $infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::BracketedInfix, '$!infix', $infix);
        $obj
    }

    method properties() { $!infix.properties }

    method visit-children(Code $visitor) {
        $visitor($!infix);
    }

    method operator() { $!infix }

    method reducer-name() { $!infix.reducer-name }

    method is-pure() { $!infix.is-pure }

    method short-circuit() { $!infix.short-circuit }

    method IMPL-UNBRACKETED() { $!infix.IMPL-UNBRACKETED }

    method IMPL-RESULT-NEEDS-ITERATION() { $!infix.IMPL-RESULT-NEEDS-ITERATION }

    method IMPL-PRIMES() { $!infix.IMPL-PRIMES }

    method IMPL-OPERAND-PRIMES(int $index) {
        $!infix.IMPL-OPERAND-PRIMES($index)
    }

    method IMPL-FIRST-TESTED-OPERAND(int $elems, Bool :$called) {
        $!infix.IMPL-FIRST-TESTED-OPERAND($elems, :$called)
    }

    method IMPL-APPLY-SINK-TO-OPERANDS(List $operands, Bool $is-sunk) {
        $!infix.IMPL-APPLY-SINK-TO-OPERANDS($operands, $is-sunk)
    }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        $!infix.IMPL-THUNK-ARGUMENTS($resolver, $context, |@operands, :$meta)
    }

    method IMPL-THUNK-ARGUMENT(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $expression,
                             str $type
    ) {
        $!infix.IMPL-THUNK-ARGUMENT($resolver, $context, $expression, $type)
    }

    method IMPL-NATIVE-PAIRED-OPERAND(
      RakuAST::Expression  $left,
      RakuAST::Expression  $right,
                       Mu :$adverb
    ) {
        $!infix.IMPL-NATIVE-PAIRED-OPERAND($left, $right, :$adverb)
    }

    method IMPL-OPERATOR() { $!infix.IMPL-HOP-INFIX }

    method IMPL-INFIX-COMPILE(
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression  $left,
             RakuAST::Expression  $right,
           RakuAST::ColonPairish :$adverb
    ) {
        $!infix.IMPL-INFIX-COMPILE($context, $left, $right, :$adverb)
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        $!infix.IMPL-INFIX-QAST($context, $left-qast, $right-qast)
    }

    method IMPL-INFIX-FOR-META-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        $!infix.IMPL-INFIX-FOR-META-QAST($context, $left-qast, $right-qast)
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        $!infix.IMPL-LIST-INFIX-QAST($context, $operands)
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!infix.IMPL-HOP-INFIX-QAST($context)
    }

    method IMPL-CAN-INTERPRET() { $!infix.IMPL-CAN-INTERPRET }

    method IMPL-COMPILES-OPERANDS() { $!infix.IMPL-COMPILES-OPERANDS }

    method IMPL-INTERPRET(
      RakuAST::IMPL::InterpContext  $ctx,
                              List  $operands,
                              Bool :$list-infix
    ) {
        $!infix.IMPL-INTERPRET($ctx, $operands, :$list-infix)
    }
}

# A function infix (`$x [&func] $y`).
class RakuAST::FunctionInfix
  is RakuAST::Infixish
{
    has RakuAST::Expression $.function;

    method new(RakuAST::Expression $function) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::FunctionInfix, '$!function', $function);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!function);
    }

    method properties() {
        # Should check if operator properties can be derived from $!function,
        # and should default to:
        OperatorProperties.infix('+')
    }

    method reducer-name() { '&METAOP_REDUCE_LEFT' }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        QAST::Op.new(:op<call>,
          $!function.IMPL-TO-QAST($context),
          $left-qast,
          $right-qast
        )
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!function.IMPL-TO-QAST($context)
    }
}

#-------------------------------------------------------------------------------
# Meta infixes

# Base class, mostly for type checking
class RakuAST::MetaInfix
  is RakuAST::Infixish
  does RakuAST::CheckTime
{
    # Whether this meta-op calls the operator on its two operands as the
    # plain application does, so the pairing rule of what it wraps
    # applies. A meta-op that hands the operands on through a capture
    # boxes them on the way.
    method IMPL-CALLS-OPERATOR() { False }

    method IMPL-NATIVE-PAIRED-OPERAND(
      RakuAST::Expression  $left,
      RakuAST::Expression  $right,
                       Mu :$adverb
    ) {
        self.IMPL-CALLS-OPERATOR
          ?? self.infix.IMPL-NATIVE-PAIRED-OPERAND($left, $right, :$adverb)
          !! nqp::null
    }

    method IMPL-HOP-INFIX() {
        self.get-implicit-lookups[0].resolution.compile-time-value()(
            self.infix.IMPL-HOP-INFIX
        )
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.infix.properties.fiddly
          ?? self.add-sorry(
               $resolver.build-exception("X::Syntax::CannotMeta",
                 meta     => self.action,
                 operator => self.infix.operator,
                 dba      => self.properties.dba,
                 reason   => "too fiddly"
               )
             )
          !! True
    }

    # A meta-operator primes a Whatever or WhateverCode operand, even one the
    # operator it wraps takes as a value, as in `1 Rxx *`.
    method IMPL-PRIMES() { 3 }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        self.infix.IMPL-THUNK-ARGUMENTS($resolver, $context, |@operands, :meta)
    }

    # A meta operator has the effects of the operator it wraps, so a
    # sunk Z= still assigns while a sunk Z+ is a useless use.
    method is-pure() { self.infix.is-pure }

    method IMPL-RESULT-NEEDS-ITERATION() {
        self.infix.IMPL-RESULT-NEEDS-ITERATION
    }

    # The operands are consumed by the meta operator, so they are never
    # themselves in sink context.
    method IMPL-APPLY-SINK-TO-OPERANDS(List $operands, Bool $is-sunk) {
        for $operands {
            $_.apply-sink(False);
        }
    }
}

# An assign meta-operator, operator on another infix.
class RakuAST::MetaInfix::Assign
  is RakuAST::MetaInfix
{
    has RakuAST::Infixish $.infix;

    # The operand's native primitive spec when the optimize pass has marked a
    # native compound assignment for lowering to a raw op; 0 when it has not.
    has int $!native-step;

    # Set when the optimize pass has marked a boxed scalar compound assignment
    # for inlining the metaop dispatch away.
    has int $!inline;

    method new(RakuAST::Infixish $infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::MetaInfix::Assign, '$!infix', $infix);
        $obj
    }

    method operator() { '=' }

    method visit-children(Code $visitor) {
        $visitor($!infix);
    }

    method properties() {
        OperatorProperties.infix(
            $!infix.properties.precedence gt 'g=' ?? '$=' !! '@='
        )
    }

    method reducer-name() { $!infix.reducer-name }
    method is-pure() { False }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $properties := self.infix.properties;
        $properties.fiddly || $properties.diffy
          ?? self.add-sorry(
               $resolver.build-exception("X::Syntax::CannotMeta",
                 meta     => "assign",
                 operator => self.infix.operator,
                 reason   => "too fiddly or diffy"
               )
             )
          !! True
    }

    method IMPL-RESULT-NEEDS-ITERATION() {
        nqp::istype($!infix, RakuAST::MetaInfix::CrossZip)
    }

    # The assign form of a plain short-circuit operator takes a Whatever or
    # WhateverCode as the value to assign, as `$x = *` does.
    method IMPL-PRIMES() {
        my $base := self.infix.IMPL-UNBRACKETED;
        nqp::istype($base, RakuAST::Infix) && $base.IMPL-SHORT-CIRCUIT-KIND ?? 0 !! 3
    }

    method IMPL-IS-TEST() {
        my constant TESTERS := nqp::hash(
          '||',         1,
          '&&',         1,
          '//',         1,
          'or',         1,
          'and',        1,
          'orelse',     1,
          'andthen',    1,
          'notandthen', 1
        );

        my $base := self.infix.IMPL-UNBRACKETED;
        nqp::istype($base,RakuAST::Infix)
          && nqp::existskey(TESTERS,$base.operator)
    }

    # The test operators whose base compiles to a QAST conditional rather
    # than a routine call. The andthen family is excluded: it compiles to
    # a routine call that takes a thunked right operand.
    method IMPL-IS-STRUCTURAL-TEST() {
        my constant TESTERS := nqp::hash(
          '||',         1,
          '&&',         1,
          '//',         1,
          'or',         1,
          'and',        1
        );

        my $base := self.infix.IMPL-UNBRACKETED;
        nqp::istype($base,RakuAST::Infix)
          && nqp::existskey(TESTERS,$base.operator)
    }

    # A structural test assignment emits its right operand in place, so it
    # takes no thunk. A thunk would add a frame the source has no block
    # for, which a caller-walking lookup in the operand would see.
    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        # The target is assigned to rather than thunked, so a constant holds
        # its place while the operator thunks the value.
        self.infix.IMPL-THUNK-ARGUMENTS($resolver, $context,
            RakuAST::IntLiteral.new(0), @operands[1], :meta)
            unless self.IMPL-IS-STRUCTURAL-TEST;
    }

    method IMPL-OPERATOR-NAME($thunked) {
        self.IMPL-IS-TEST
          ?? ($thunked
               ?? '&METAOP_TEST_ASSIGN:<'
               !! '&METAOP_TEST_ASSIGN_VALUE:<'
             ) ~ self.infix.IMPL-UNBRACKETED.operator ~ '>'
          !! '&METAOP_ASSIGN'
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier(self.IMPL-OPERATOR-NAME(1)) ]
    }

    method IMPL-OPERATOR() {
        self.get-implicit-lookups[0].resolution.compile-time-value
    }

    method IMPL-SET-NATIVE-STEP(int $step) {
        nqp::bindattr_i(self,RakuAST::MetaInfix::Assign,'$!native-step',$step)
    }

    method IMPL-NATIVE-STEP-SET() { $!native-step }

    method IMPL-SET-INLINE(int $on) {
        nqp::bindattr_i(self, RakuAST::MetaInfix::Assign, '$!inline', $on)
    }

    # A boxed scalar compound assignment the optimize pass marked: assign the
    # operator's result back to the left rather than dispatching the metaop.
    # The left is bound to a temporary so it is evaluated once, and the
    # temporary, a container, is yielded so the result is an lvalue that a
    # surrounding compound assignment can assign through in turn. For a test
    # operator (// || &&) the assignment is the right operand of the base
    # operator, which selects it only when the left side does not, keeping the
    # assignment conditional. A plain scalar variable takes the scalar assign
    # op. Any other left, such as a nested compound assignment, may yield a
    # value that is no container, so it stores through p6store, whose STORE
    # fallback reports the immutability as the metaop does.
    method IMPL-INLINE-METAOP-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        my str $name := QAST::Node.unique('inline_metaop');
        my str $op   := nqp::istype($left-qast, QAST::Var)
          && nqp::eqat($left-qast.name, '$', 0)
          ?? 'p6assign'
          !! 'p6store';

        my $effect;
        if self.IMPL-IS-TEST {
            $effect := $!infix.IMPL-INFIX-QAST(
              $context,
              QAST::Var.new(:$name, :scope<local>),
              QAST::Op.new(:$op,
                QAST::Var.new(:$name, :scope<local>),
                $right-qast
              )
            );
        }
        else {
            # An undefined left is not passed to the operator. The metaop uses
            # the operator's identity there instead, the value it returns with
            # no arguments, so `$x += 1` on an undefined `$x` is 1 rather than a
            # use-of-uninitialized warning.
            my $left := QAST::Op.new(:op<if>,
              QAST::Op.new(:op<isconcrete>,
                QAST::Op.new(:op<decont>,
                  QAST::Var.new(:$name, :scope<local>)
                )
              ),
              QAST::Var.new(:$name, :scope<local>),
              QAST::Op.new(:op($!infix.IMPL-CALL-OP),
                :name($!infix.resolution.lexical-name)
              )
            );
            $effect := QAST::Op.new(:$op,
              QAST::Var.new(:$name, :scope<local>),
              $!infix.IMPL-INFIX-QAST($context, $left, $right-qast)
            );
        }
        QAST::Stmt.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :decl<var>, :scope<local>),
            $left-qast
          ),
          $effect,
          QAST::Var.new(:$name, :scope<local>)
        )
    }

    # Whether the compound assignment compiles its base operator itself
    # and stores the result into a native target, rather than dispatching
    # the metaop with the target by reference.
    # `^^` and `xor` compile to the `xor` QAST op, which yields a VMNull
    # when neither operand is the result, where the metaop's routine call
    # yields a Nil, so they are left to the metaop.
    method IMPL-COMPILES-BASE-OPERATOR(RakuAST::Expression $left) {
        if nqp::istype($!infix,RakuAST::Infix)
          && !self.IMPL-IS-TEST
          && !self.IMPL-WRAPS-LIST-META
          && ((nqp::istype($left,RakuAST::Var::Lexical) && $left.is-resolved)
               || nqp::istype($left,RakuAST::Var::Attribute)
             ) {
            my str $op := $!infix.operator;
            $op eq '^^' || $op eq 'xor'
              ?? 0
              !! nqp::objprimspec(self.IMPL-NATIVE-ASSIGN-TARGET-TYPE($left))
        }
        else {
            0
        }
    }

    # The base assigns operands to QAST then calls IMPL-INFIX-QAST. A raw
    # op step the optimize pass marked, and a native target taking the base
    # operator's result with no adverb, need the operand ASTs for the left.
    method IMPL-INFIX-COMPILE(
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression  $left,
             RakuAST::Expression  $right,
           RakuAST::ColonPairish :$adverb
    ) {
        if $!native-step {
            self.IMPL-NATIVE-STEP-QAST($context, $left, $right)
        }
        elsif !$adverb && self.IMPL-COMPILES-BASE-OPERATOR($left) {
            self.IMPL-NATIVE-ASSIGN-QAST(
              $context, $left, $right,
              nqp::objprimspec(self.IMPL-NATIVE-ASSIGN-TARGET-TYPE($left))
            )
        }
        else {
            my $qast := self.IMPL-INFIX-QAST(
              $context,
              $left.IMPL-TO-QAST($context),
              $right.IMPL-TO-QAST($context)
            );
            if $adverb {
                my $val-ast := $adverb.named-arg-value.IMPL-TO-QAST($context);
                $val-ast.named($adverb.named-arg-name);
                $qast.push($val-ast);
            }
            $qast
        }
    }

    # A native int or num compound assignment the optimize pass marked: assign
    # the result of the raw op back to the left, whose native ref is read
    # and written in place.
    method IMPL-NATIVE-STEP-QAST(
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $left,
             RakuAST::Expression $right
    ) {
        my str $suffix := $!native-step == 1 ?? 'i' !! 'n';
        my str $infix  := $!infix.operator;
        my str $base   := $infix eq '+'
                            ?? 'add_'
                            !! $infix eq '-'
                              ?? 'sub_'
                              !! 'mul_';

        my $var     := self.IMPL-NATIVE-STEP-TARGET-QAST($context, $left);
        my $returns := $var.returns;
        QAST::Op.new(:op('assign_' ~ $suffix), :$returns,
          $var,
          QAST::Op.new(:op($base ~ $suffix), :$returns,
            $var,
            $right.IMPL-TO-QAST($context)
          )
        )
    }

    # The type the store judges its target by: the type a native step
    # judges by, and for an `is rw` native parameter, whose lexical is an
    # alias of the caller's native, the parameter's declared type, since
    # an assignment to the alias writes through where a raw op step would
    # not.
    method IMPL-NATIVE-ASSIGN-TARGET-TYPE(Mu $target) {
        if nqp::istype($target,RakuAST::Var::Lexical)
          && $target.is-resolved {
            my $resolution := $target.resolution;
            if nqp::istype($resolution,RakuAST::ParameterTarget::Var) {
                my $declaration := $resolution.declaration;
                return $declaration.return-type
                  if $declaration
                  && $declaration.IMPL-IS-RW;
            }
        }
        self.IMPL-NATIVE-STEP-TARGET-TYPE($target)
    }

    # A native target is always defined, so the metaop's identity value
    # for an undefined left has no place, and it holds no container, so
    # the compound assignment is a plain store of the operator's result,
    # with the target passed to the operator as the native it is. The
    # metaop takes the target by native reference and passes its value to
    # the operator boxed, so the operator dispatch would see a boxed
    # operand where the expanded form passes the native one. The store
    # yields the value, as the raw op step does. The target is built the
    # way an assignment builds its left, so an rw parameter's alias is
    # written through.
    method IMPL-NATIVE-ASSIGN-QAST(
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $left,
             RakuAST::Expression $right,
             int $primspec
    ) {
        my constant OPS := ['',
          'assign_i', 'assign_n', 'assign_s',
          'assign_i', 'assign_i', 'assign_i',
          'assign_u', 'assign_u', 'assign_u', 'assign_u'
        ];

        my $var := $left.IMPL-ADJUST-QAST-FOR-LVALUE(
          $left.IMPL-TO-QAST($context)
        );
        QAST::Op.new(:op(nqp::atpos(OPS,$primspec)), :returns($var.returns),
          $var,
          $!infix.IMPL-INFIX-COMPILE($context, $left, $right)
        )
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        if $!inline {
            self.IMPL-INLINE-METAOP-QAST($context, $left-qast, $right-qast)
        }

        elsif self.IMPL-IS-STRUCTURAL-TEST {
            # The optimize pass marks targets that can assign directly,
            # which IMPL-INLINE-METAOP-QAST handles. Here the temporary
            # keeps the left evaluated once whatever it is, and the
            # assignment nests as the base operator's right operand so it
            # only runs when the test selects it. The target can be any
            # assignable, an aggregate among them, so the store goes
            # through p6store, which falls back to calling STORE when the
            # target is not a container.
            my str $name := QAST::Node.unique('meta_assign');
            QAST::Stmt.new(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:$name, :scope<local>, :decl<var>),
                $left-qast
              ),
              $!infix.IMPL-INFIX-QAST(
                $context,
                QAST::Var.new(:$name, :scope<local>),
                QAST::Op.new(:op<p6store>,
                  QAST::Var.new(:$name, :scope<local>),
                  $right-qast
                )
              )
            )
        }
        elsif self.IMPL-IS-TEST {
            QAST::Op.new(:op<callstatic>,
              :name(self.IMPL-OPERATOR-NAME($right-qast.ann('thunked'))),
              $left-qast,
              $right-qast
            )
        }
        elsif self.IMPL-WRAPS-LIST-META {
            QAST::Op.new(:op<call>,
              self.IMPL-NESTED-META-HOP-QAST($context),
              $left-qast,
              $right-qast
            )
        }
        else {
            QAST::Op.new(:op<call>,
              self.IMPL-HOP-INFIX-QAST($context),
              $left-qast,
              $right-qast
            )
        }
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<callstatic>, :name(self.IMPL-OPERATOR-NAME(1)),
          $!infix.IMPL-HOP-INFIX-QAST($context)
        )
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        if self.IMPL-WRAPS-LIST-META {
            my $op := QAST::Op.new(:op<call>,
              self.IMPL-NESTED-META-HOP-QAST($context)
            );
            for $operands { $op.push($_) }
            $op
        }
        else {
            self.IMPL-INFIX-QAST(
              $context, nqp::atpos($operands,0), nqp::atpos($operands,1)
            )
        }
    }

    method IMPL-WRAPS-LIST-META() {
        self.IMPL-RESULT-NEEDS-ITERATION
          || nqp::istype($!infix,RakuAST::MetaInfix::Hyper)
    }

    # Emits METAOP_<TYPE>(METAOP_ASSIGN(base)).  The flipped
    # METAOP_ASSIGN(METAOP_<TYPE>(base)) returns a Seq that breaks native arrays.
    method IMPL-NESTED-META-HOP-QAST(RakuAST::IMPL::QASTContext $context) {
        my $infix  := $!infix;
        my $base   := $infix.infix;
        my $assign := QAST::Op.new(:op<call>, :name<&METAOP_ASSIGN>,
                        $base.IMPL-HOP-INFIX-QAST($context)
                      );

        if nqp::istype($!infix,RakuAST::MetaInfix::Hyper) {
            my $hop := QAST::Op.new(:op<call>, :name<&METAOP_HYPER>, $assign);

            $hop.push(QAST::WVal.new(:value(True), :named<dwim-left>))
              if $infix.dwim-left;
            $hop.push(QAST::WVal.new(:value(True), :named<dwim-right>))
              if $infix.dwim-right;
            $hop
        }
        else {
            QAST::Op.new(:op<call>,
              :name(nqp::istype($!infix,RakuAST::MetaInfix::Zip)
                ?? '&METAOP_ZIP'
                !! '&METAOP_CROSS'
              ),
              $assign,
              QAST::Var.new(:name<&METAOP_REDUCE_RIGHT>, :scope<lexical>)
            )
        }
    }
}

# The negate infix meta-operator (e.g. $a !cmp $b)
class RakuAST::MetaInfix::Negate
  is RakuAST::MetaInfix
{
    has RakuAST::Infixish $.infix;

    # Set by the optimize pass on an application that stands alone and
    # carries no adverb: the negation compiles as the setting prefix !
    # around the plain operator call, which is what the meta-op computes
    # for two arguments, sparing its formation and invocation. The flag
    # and the resolved prefix ! routine.
    has int $!negate-not;
    has Mu $!negate-not-op;

    method new(RakuAST::Infixish $infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::MetaInfix::Negate, '$!infix', $infix);
        $obj
    }

    method action { 'negate' }
    method properties() { $!infix.properties }
    method reducer-name() { $!infix.reducer-name }
    method visit-children(Code $visitor) { $visitor($!infix) }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception("X::Syntax::CannotMeta",
            :meta<negate>,
            :operator(self.infix.operator),
            :dba(self.properties.dba),
            :reason("not iffy enough")
          )
        ) unless self.properties.iffy;
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('&METAOP_NEGATE') ]
    }

    method IMPL-SET-NEGATE-NOT(Mu $op) {
        nqp::bindattr_i(self, RakuAST::MetaInfix::Negate, '$!negate-not', 1);
        nqp::bindattr(self, RakuAST::MetaInfix::Negate, '$!negate-not-op', $op);
    }

    method IMPL-CLEAR-NEGATE-NOT() {
        nqp::bindattr_i(self, RakuAST::MetaInfix::Negate, '$!negate-not', 0);
        nqp::bindattr(self, RakuAST::MetaInfix::Negate, '$!negate-not-op', Mu);
    }

    method IMPL-OPERATOR() {
        self.get-implicit-lookups[0].resolution.compile-time-value
    }

    method IMPL-CALLS-OPERATOR() { $!negate-not ?? True !! False }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        # The negated operator's own lookup decides its reference
        # arguments. A meta-op standing in for it has no lookup.
        my     $infix      := $!infix;
        my int $own-lookup := nqp::istype($infix,RakuAST::Infix);

        if $!negate-not {
            $context.ensure-sc($!negate-not-op);
            QAST::Op.new(:op<call>,
              QAST::WVal.new(:value($!negate-not-op)),
              $own-lookup
                ?? $infix.IMPL-SIMPLIFY-REF-ARGS(
                     QAST::Op.new(:op<call>,
                       $infix.IMPL-HOP-INFIX-QAST($context),
                       $left-qast,
                       $right-qast
                     )
                    )
                !! $infix.IMPL-INFIX-FOR-META-QAST(
                     $context, $left-qast, $right-qast
                   )
            )
        }
        else {
            my $op := QAST::Op.new(:op($!infix.properties.chain ?? 'chain' !! 'call'),
              self.IMPL-HOP-INFIX-QAST($context),
              $left-qast,
              $right-qast
            );
            $own-lookup
              ?? $!infix.IMPL-SIMPLIFY-REF-ARGS($op)
              !! $op
        }
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        nqp::ifnull(
          self.IMPL-CONSTANT-HOP-INFIX-QAST($context, $!infix),
          QAST::Op.new(:op<call>,
            :name<&METAOP_NEGATE>, $!infix.IMPL-HOP-INFIX-QAST($context)
          )
        )
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        my $op := QAST::Op.new(:op<call>, self.IMPL-HOP-INFIX-QAST($context));
        for $operands {
            $op.push($_);
        }
        $op
    }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        self.infix.IMPL-THUNK-ARGUMENTS($resolver, $context, |@operands, :meta)
    }
}

# A reverse meta-operator.
class RakuAST::MetaInfix::Reverse
  is RakuAST::MetaInfix
{
    has RakuAST::Infixish  $.infix;
    has OperatorProperties $.properties;

    method new(RakuAST::Infixish $infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::MetaInfix::Reverse, '$!infix', $infix);
        nqp::bindattr($obj, RakuAST::MetaInfix::Reverse, '$!properties',
          $infix.properties.associative-reversed
        );
        $obj
    }

    method action { 'reverse the args of' }
    method reducer-name() { self.properties.reducer-name }
    method visit-children(Code $visitor) { $visitor($!infix) }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('&METAOP_REVERSE') ]
    }

    method IMPL-OPERATOR() {
        self.get-implicit-lookups[0].resolution.compile-time-value
    }

    method IMPL-CALLS-OPERATOR() { True }

    method IMPL-FIRST-TESTED-OPERAND(int $elems, Bool :$called) {
        my int $index := self.infix.IMPL-FIRST-TESTED-OPERAND($elems, :called);
        $index < 0 ?? -1 !! $elems - 1 - $index
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        # Note the reversal of the arguments here
        $!infix.IMPL-INFIX-FOR-META-QAST($context, $right-qast, $left-qast)
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        my $op := QAST::Op.new(:op<call>, self.IMPL-HOP-INFIX-QAST($context));
        for $operands {
            $op.push($_);
        }
        $op
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        nqp::ifnull(
          self.IMPL-CONSTANT-HOP-INFIX-QAST($context, $!infix),
          QAST::Op.new(:op<callstatic>, :name<&METAOP_REVERSE>,
            $!infix.IMPL-HOP-INFIX-QAST($context)
          )
        )
    }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        my @args;
        for @operands {
            nqp::unshift(@args, $_);
        }
        self.infix.IMPL-THUNK-ARGUMENTS($resolver, $context, |@args, :meta)
    }

    method IMPL-CAN-INTERPRET() {
        nqp::istype(self.infix.IMPL-UNBRACKETED,RakuAST::Infix)
          && self.infix.IMPL-CAN-INTERPRET
    }

    method IMPL-COMPILES-OPERANDS() { self.infix.IMPL-COMPILES-OPERANDS }

    # A binary application evaluates the right operand first and calls the
    # operator with the operands swapped. A list application evaluates them
    # in order and calls the reversing wrapper around the operator.
    method IMPL-INTERPRET(
      RakuAST::IMPL::InterpContext  $ctx,
                              List  $operands,
                              Bool :$list-infix
    ) {
        my @operands := self.IMPL-UNWRAP-LIST($operands);
        $list-infix
          ?? self.IMPL-INTERPRET-CALL(
               $ctx, self.IMPL-HOP-INFIX, @operands, :box
             )
          !! self.IMPL-INTERPRET-CALL(
               $ctx,
               self.infix.IMPL-HOP-INFIX,
               [@operands[1], @operands[0]],
               :box
             )
    }
}

# A sequence meta-operator.
class RakuAST::MetaInfix::Sequence
  is RakuAST::MetaInfix
{
    has RakuAST::Infixish  $.infix;
    has OperatorProperties $.properties;

    method new(RakuAST::Infixish $infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::MetaInfix::Sequence, '$!infix', $infix);
        # Sequencing only pins the evaluation order of the operands; the
        # operator itself keeps its precedence and associativity.
        nqp::bindattr($obj, RakuAST::MetaInfix::Sequence, '$!properties',
          $infix.properties
        );
        $obj
    }

    method action { 'sequence the args of' }
    method reducer-name() { $!infix.reducer-name }
    method visit-children(Code $visitor) { $visitor($!infix) }

    method PRODUCE-IMPLICIT-LOOKUPS() { [] }

    method IMPL-OPERATOR() {
        self.infix.IMPL-OPERATOR
    }

    # Sequencing pins the evaluation order of the operands, not the
    # operator, so the formed value is the wrapped operator's own. The
    # generic formation does not apply: there is no METAOP routine for
    # sequencing, as the empty implicit lookups say.
    method IMPL-HOP-INFIX() { self.infix.IMPL-HOP-INFIX }

    method IMPL-CALLS-OPERATOR() { True }

    method IMPL-FIRST-TESTED-OPERAND(int $elems, Bool :$called) {
        self.infix.IMPL-FIRST-TESTED-OPERAND($elems, :called)
    }

    method IMPL-CAN-INTERPRET() {
        nqp::istype(self.infix.IMPL-UNBRACKETED,RakuAST::Infix)
          && self.infix.IMPL-CAN-INTERPRET
    }

    method IMPL-COMPILES-OPERANDS() { self.infix.IMPL-COMPILES-OPERANDS }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx, List $operands, Bool :$list-infix) {
        self.IMPL-INTERPRET-CALL(
          $ctx,
          self.infix.IMPL-HOP-INFIX,
          self.IMPL-UNWRAP-LIST($operands),
          :box
        )
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        $!infix.IMPL-INFIX-FOR-META-QAST($context, $left-qast, $right-qast)
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        my $op := QAST::Op.new(:op<call>, self.IMPL-HOP-INFIX-QAST($context));
        for $operands {
            $op.push($_);
        }
        $op
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!infix.IMPL-HOP-INFIX-QAST($context)
    }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        self.infix.IMPL-THUNK-ARGUMENTS($resolver, $context, |@operands, :meta)
    }
}

# A cross or zip meta-operator.
class RakuAST::MetaInfix::CrossZip
  is RakuAST::MetaInfix
{
    has RakuAST::Infixish $.infix;

    method new(RakuAST::Infixish $infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::MetaInfix::CrossZip, '$!infix', $infix);
        $obj
    }


    method properties() { OperatorProperties.infix(self.metaop) }
    method reducer-name() { self.properties.reducer-name }
    method visit-children(Code $visitor) { $visitor($!infix) }

    # The zip/cross produces a lazy sequence, so when the wrapped operator
    # has side effects a sunk result must still be iterated to run
    # those effects.
    method IMPL-RESULT-NEEDS-ITERATION() {
        !$!infix.is-pure || $!infix.IMPL-RESULT-NEEDS-ITERATION
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier(self.handler),
          RakuAST::Type::Setting.from-identifier($!infix.reducer-name),
        ]
    }

    method IMPL-OPERATOR() {
        self.get-implicit-lookups[0].resolution.compile-time-value
    }

    method IMPL-LIST-INFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $operands) {
        my $op := QAST::Op.new(:op<call>, self.IMPL-HOP-INFIX-QAST($context));
        for $operands {
            $op.push($_);
        }
        $op
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        nqp::ifnull(
          self.IMPL-CONSTANT-HOP-INFIX-QAST($context, $!infix),
          QAST::Op.new(:op<callstatic>, :name(self.handler),
            $!infix.IMPL-HOP-INFIX-QAST($context),
            QAST::Var.new(:name($!infix.reducer-name), :scope<lexical>)
          )
        )
    }

    method IMPL-HOP-INFIX() {
        my $lookups := self.get-implicit-lookups;
        $lookups[0].resolution.compile-time-value()(
            self.infix.IMPL-HOP-INFIX,
            $lookups[1].resolution.compile-time-value,
        )
    }

    method IMPL-THUNK-ARGUMENT(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $expression,
                             str $type
    ) {
        # Circumfix::Parentheses  ⎡((say(\"ooh\"),),)⎤
        #   SemiList  ⎡(say(\"ooh\"),),⎤
        #     Statement::Expression  ⎡(say(\"ooh\"),),⎤
        #       ApplyListInfix  ⎡,⎤
        #         Infix 【,】  ⎡,⎤
        if nqp::istype($expression, RakuAST::Circumfix::Parentheses) {
            my $semilist := $expression.semilist;
            if $semilist.IMPL-IS-SINGLE-EXPRESSION {
                my $expr := $semilist.code-statements[0].expression;
                if nqp::istype($expr,RakuAST::ApplyListInfix)
                  && $expr.IMPL-IS-LIST-LITERAL {
                    for $expr.IMPL-UNWRAP-LIST($expr.operands) {
                        self.infix.IMPL-THUNK-ARGUMENT($resolver, $context, $_, $type);
                    }
                }
            }
        }
    }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) {
        my $thunky := self.infix.properties.thunky;
        my int $i;
        for @operands {
            my $type := nqp::substr($thunky, $i, $i + 1);
            if $type && $type ne '.' {
                self.IMPL-THUNK-ARGUMENT($resolver, $context, $_, $type);
            }
            ++$i if $i < nqp::chars($thunky) - 1;
        }
    }
}

# A cross meta-operator.
class RakuAST::MetaInfix::Cross
  is RakuAST::MetaInfix::CrossZip
{
    method action  { 'cross with'    }
    method metaop  { 'X'             }
    method handler { '&METAOP_CROSS' }
}

# A zip meta-operator.
class RakuAST::MetaInfix::Zip
  is RakuAST::MetaInfix::CrossZip
{
    method action  { 'zip with'    }
    method metaop  { 'Z'           }
    method handler { '&METAOP_ZIP' }
}

# An infix hyper operator.
class RakuAST::MetaInfix::Hyper
  is RakuAST::MetaInfix
{
    has RakuAST::Infixish $.infix;
    has Bool $.dwim-left;
    has Bool $.dwim-right;

    method new(
      RakuAST::Infixish :$infix!,
                   Bool :$dwim-left,
                   Bool :$dwim-right
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::MetaInfix::Hyper,'$!infix',$infix);
        nqp::bindattr($obj,RakuAST::MetaInfix::Hyper,'$!dwim-left',
          $dwim-left ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::MetaInfix::Hyper,'$!dwim-right',
          $dwim-right ?? True !! False
        );
        $obj
    }

    method properties() { $!infix.properties }
    method reducer-name() { $!infix.reducer-name }
    method visit-children(Code $visitor) { $visitor($!infix); }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('&METAOP_HYPER') ]
    }

    method IMPL-OPERATOR() {
        self.get-implicit-lookups[0].resolution.compile-time-value
    }

    method IMPL-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $left-qast,
                              Mu $right-qast
    ) {
        QAST::Op.new(:op<call>,
          self.IMPL-HOP-INFIX-QAST($context),
          $left-qast,
          $right-qast
        )
    }

    method IMPL-LIST-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $operands
    ) {
        my $op := QAST::Op.new(:op<call>, self.IMPL-HOP-INFIX-QAST($context));
        for $operands {
            $op.push($_);
        }
        $op
    }

    method IMPL-HOP-INFIX-QAST(RakuAST::IMPL::QASTContext $context) {
        nqp::ifnull(
          self.IMPL-CONSTANT-HOP-INFIX-QAST($context, $!infix),
          nqp::stmts(
            (my $call := QAST::Op.new(:op<callstatic>, :name<&METAOP_HYPER>,
              $!infix.IMPL-HOP-INFIX-QAST($context)
            )),
            nqp::if(
              $!dwim-left,
              $call.push(QAST::WVal.new(:value(True), :named<dwim-left>))
            ),
            nqp::if(
              $!dwim-right,
              $call.push(QAST::WVal.new(:value(True), :named<dwim-right>))
            ),
            $call
          )
        )
    }

    method IMPL-HOP-INFIX() {
        self.get-implicit-lookups[0].resolution.compile-time-value()(
          self.infix.IMPL-HOP-INFIX,
          :dwim-left($!dwim-left),
          :dwim-right($!dwim-right)
        )
    }

    method IMPL-THUNK-ARGUMENTS(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context,
                                RakuAST::Expression *@operands, Bool :$meta) {
        # Hypers are not supposed to thunk at all. I don't know why this is the case,
        # but some spec tests rely on this.
    }
}

#-------------------------------------------------------------------------------
# Dotty stuff

# The base of all dotty infixes (`$foo .bar` or `$foo .= bar()`).
class RakuAST::DottyInfixish
  is RakuAST::Node
  does RakuAST::OperatorProperties
{
    method default-operator-properties() {
        OperatorProperties.infix(self.operator)
    }

    method new() { nqp::create(self) }

    method IMPL-PRIMES() { 0 }

    method IMPL-THUNK-ARGUMENTS(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
             RakuAST::Expression *@operands,
                            Bool :$meta
    ) { }
}

# The `.` dotty infix.
class RakuAST::DottyInfix::Call
  is RakuAST::DottyInfixish
{

    method IMPL-DOTTY-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $lhs-qast,
             RakuAST::Postfixish $rhs-ast
    ) {
        $rhs-ast.IMPL-POSTFIX-QAST($context, $lhs-qast)
    }

    method operator() { '.' }
}

# The `.=` dotty infix.
class RakuAST::DottyInfix::CallAssign
  is RakuAST::DottyInfixish
{
    # Set when the optimize pass has marked this dot-assignment for inlining the
    # method-call-and-assign dispatcher away.
    has int $!inline;

    method operator() { '.=' }

    method IMPL-SET-INLINE() {
        nqp::bindattr_i(self,RakuAST::DottyInfix::CallAssign,'$!inline',1)
    }

    method IMPL-DOTTY-INFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $lhs-qast,
             RakuAST::Postfixish $rhs-ast
    ) {
        my $call := $rhs-ast.IMPL-POSTFIX-QAST($context, $lhs-qast);
        my $target := $call.shift;
        $call.unshift(QAST::SVal.new(:value($call.name)))
          if $call.name || !$call.list;
        $call.unshift($target);
        $call.name('dispatch:<.=>');
        $call.op('callmethod');
        $call.nosink(1);

        $!inline
          ?? self.IMPL-INLINE-DOT-ASSIGN($call)
          !! $call
    }
}
