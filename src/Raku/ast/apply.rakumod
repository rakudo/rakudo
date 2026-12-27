#-------------------------------------------------------------------------------
# Application of operators

# This role is used by the Apply* family of expressions. We group all of
# the logic here as well as using the role as a generic marker during
# searches for "primeability".  The design uses find-nodes-exclusive to
# determine wheter a given WhateverApplicable node has child nodes that
# it needs to prime across as it hands out parameters with
# RakuAST::ParameterTarget::Whatever nodes as targets. These parameter
# target nodes are added to the *origin* WhateverApplicable's signature
# and then bound to operands that were previously storing
# RakuAST::Term::Whatever nodes.

role RakuAST::WhateverApplicable
{
    has int $!must-not-prime;
    has int $!hyperwhatever;
    has int $!prime-called;

    # The worry about a Whatever or WhateverCode that a short-circuit operator
    # tests first once it is added, or True once a sorry covers it.
    has Mu $!first-tested-worry;

    method IMPL-MUST-NOT-PRIME() {
        nqp::bindattr_i(self,RakuAST::WhateverApplicable,'$!must-not-prime',1);
    }

    # Set when the operator holding this expression calls its WhateverCode,
    # as andthen does, rather than taking the WhateverCode as a value.
    method IMPL-SET-PRIME-CALLED() {
        nqp::bindattr_i(self,RakuAST::WhateverApplicable,'$!prime-called',1);
    }

    # A primed expression evaluates to its WhateverCode and nothing else, so
    # a sunk one is a useless use unless the operator holding it calls it.
    method IMPL-CHECK-SUNK(RakuAST::Resolver $resolver) {
        self.add-sunk-worry(
          $resolver, self.origin ?? self.origin.Str !! self.DEPARSE
        ) if self.sunk
          && (!$!prime-called && self.IMPL-PRIMED
               || self.IMPL-SUNK-OPERATOR-USELESS
             )
    }

    # Whether the operator computes a value and nothing else, so that a sunk
    # application of it is a useless use.
    method IMPL-SUNK-OPERATOR-USELESS() { False }

    method IMPL-PRIME(@params) {
        my str $expr := self.origin ?? self.origin.Str !! self.DEPARSE;
        my $thunk := $!hyperwhatever
          ?? RakuAST::HyperPrimeThunk.new($expr, @params)
          !! RakuAST::PrimeThunk.new($expr, @params);
        self.wrap-with-thunk($thunk);
        $thunk
    }

    method IMPL-MAYBE-PRIME(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if self.IMPL-SHOULD-PRIME {
            my $args := self.IMPL-REPLACE-PRIME-OPERANDS;
            $!hyperwhatever && nqp::elems($args) > 1
              ?? self.add-sorry(
                   $resolver.build-exception('X::HyperWhatever::Multiple')
                 )
              !! self.IMPL-PRIME($args).to-begin-time($resolver, $context)
        }
    }

    # A short-circuit operator tests its first operand without priming it,
    # so a Whatever or WhateverCode there always tests true and defined.
    method IMPL-CHECK-FIRST-TESTED-WHATEVER(
      RakuAST::Resolver $resolver,
      RakuAST::Infixish $infix,
                     Mu $first
    ) {
        if nqp::isconcrete($!first-tested-worry) {
            Nil
        }
        else {
            my $operand := self.IMPL-UNWRAP-PARENS($first);
            my str $what := nqp::istype($operand,RakuAST::Term::Whatever)
              ?? 'Whatever'
              !! $operand.IMPL-PRIMED
                ?? 'WhateverCode'
                !! '';
            if $what {
                my $base := $infix.IMPL-UNBRACKETED;
                $base := $base.infix.IMPL-UNBRACKETED
                  while nqp::istype($base, RakuAST::MetaInfix);
                my $worry := $resolver.build-exception(
                  'X::Whatever::ShortCircuit',
                  :$what,
                  :operator($base.operator)
                );
                self.add-worry($worry);
                $operand.IMPL-LOCATE-EXCEPTION($worry, :at-start);
                nqp::bindattr(self,
                  RakuAST::WhateverApplicable,'$!first-tested-worry',$worry
                );
            }
        }
    }

    # A sorry about the code holding this expression covers the worry.
    method IMPL-SUPERSEDE-FIRST-TESTED-WORRY() {
        self.IMPL-DROP-WORRY($!first-tested-worry)
          if nqp::isconcrete($!first-tested-worry);
        nqp::bindattr(self,RakuAST::WhateverApplicable,'$!first-tested-worry',
          True
        );
    }

    # A primed expression's value is its WhateverCode, and a BEGIN-time
    # call may interpret it: the prime compiles as a static block whose
    # outer is the compunit, so the closure survives serialization into
    # a precompiled unit. Building it by running a dynamically compiled
    # thunk instead gives it a throwaway outer frame that no longer
    # matches after precompilation. Other interpret consumers, such as
    # constant folding, must not treat the prime as a constant and have
    # no QAST context to compile the block with, so this is gated by the
    # dynamic flag the BEGIN-time call paths set.
    method IMPL-PRIMED-CAN-INTERPRET() {
        self.IMPL-PRIMED
          && self.IMPL-IN-BEGIN-TIME-CALL('$*IMPL-INTERPRET-PRIMED')
    }

    method IMPL-PRIMED-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        my $prime := self.IMPL-PRIMED;
        $prime.IMPL-QAST-BLOCK-AHEAD-OF-UNIT(
          $ctx.resolver,
          $ctx.context,
          :blocktype<declaration_static>,
          :expression(self)
        );
        # A HyperWhatever maps its WhateverCode over the arguments, as the
        # compiled prime does through HYPERWHATEVER.
        if nqp::istype($prime,RakuAST::HyperPrimeThunk) {
            $ctx.resolver.resolve-lexical-constant(
              '&HYPERWHATEVER'
            ).compile-time-value()($prime.meta-object)
        }
        else {
            $prime.meta-object
        }
    }

    method IMPL-IS-XX() { False }

    # The WhateverCode in a parenthesized operand whose prime this takes over.
    # A parenthesized WhateverCode is a value to xx, so that `(* > 1) xx 3`
    # and `(* > 1) xx *.succ` both repeat `* > 1`.
    method IMPL-PARENTHESIZED-PRIMED-EXPRESSION(Mu $operand) {
        nqp::istype($operand,RakuAST::Circumfix::Parentheses)
          && !self.IMPL-IS-XX
          ?? $operand.IMPL-SINGULAR-PRIMED-EXPRESSION
          !! Nil
    }

    method IMPL-SHOULD-PRIME() {
        if !$!must-not-prime
          && self.operator.IMPL-PRIMES
          && self.IMPL-CUSTOM-SHOULD-PRIME-CONDITIONS {
            my int $index;
            for self.IMPL-UNWRAP-LIST(self.operands) {
                my int $primes := self.IMPL-OPERAND-PRIMES($index++);
                if nqp::bitand_i($primes,1) {
                    return True
                      if nqp::istype($_,RakuAST::Term::Whatever)
                      || nqp::istype($_,RakuAST::Term::HyperWhatever)
                }
                if nqp::bitand_i($primes,2) {
                    return True
                      if nqp::istype($_,RakuAST::Expression)
                      && $_.IMPL-PRIMED;
                    return True
                      if self.IMPL-PARENTHESIZED-PRIMED-EXPRESSION($_);
                }
            }
        }
        False
    }

    method IMPL-OPERAND-PRIMES(int $index) { self.operator.IMPL-PRIMES }

    method IMPL-REPLACE-PRIME-OPERANDS() {
        my int $index;
        my @operands := self.IMPL-UNWRAP-LIST(self.operands);
        for @operands {
            my int $primes := self.IMPL-OPERAND-PRIMES($index);
            if nqp::bitand_i($primes, 1)
              && (nqp::istype($_, RakuAST::Term::Whatever)
                   || nqp::istype($_, RakuAST::Term::HyperWhatever)) {
                my $argument := RakuAST::WhateverCode::Argument.new;
                if nqp::istype($_, RakuAST::Term::HyperWhatever) {
                    nqp::bindattr_i(self,
                      RakuAST::WhateverApplicable,'$!hyperwhatever',1
                    );
                    $argument.set-hyper;
                }
                @operands[$index] := $argument;
            }

            # If we can prime WhateverCodes, unprime them first,
            # i.e. move the thunk up to this node
            if nqp::bitand_i($primes,2) {
                if $_.IMPL-PRIMED {
                    $_.IMPL-UNPRIME;
                }
                elsif my $expression :=
                        self.IMPL-PARENTHESIZED-PRIMED-EXPRESSION($_) {
                    $expression.IMPL-UNPRIME;
                }
            }

            # it needs to count every time so that we write into the
            # appropriate slot in @operands
            ++$index;
        }
        self.set-operands(@operands);

        my int $primes-whatevercode :=
          nqp::bitand_i(self.operator.IMPL-PRIMES,2);

        # Re-number WhateverCode arguments
        my int $args;
        my @args;
        my $visitor := -> $n {
            if nqp::istype($n, RakuAST::WhateverCode::Argument) {
                ++$args;
                $n.set-name(
                  RakuAST::Name.from-identifier("_whatever_arg_$args")
                );
                nqp::push(@args, $n);
            }

            # Continue traversal if node is not any of the priming boundaries
            !(nqp::istype($n, RakuAST::Block)
               || nqp::istype($n, RakuAST::Postcircumfix::ArrayIndex)
               || nqp::istype($n, RakuAST::Call)
               || nqp::istype($n, RakuAST::VarDeclaration::Simple)
               # An applicable node bounds the search when this operator primes
               # no WhateverCode, or when it primed on its own and so keeps its
               # own parameters.
               || (nqp::istype($n, RakuAST::WhateverApplicable)
                     && (!$primes-whatevercode || $n.IMPL-PRIMED))
            )
        };
        self.visit-dfs($visitor, :strict);

        # Return WhateverCode arguments as they will be used to construct
        # the signature
        @args
    }

    # Override this to ask questions about the self when it comes to
    # the should-prime question
    method IMPL-CUSTOM-SHOULD-PRIME-CONDITIONS { True }
}

# Application of an infix operator.
class RakuAST::ApplyInfix
  is RakuAST::Expression
  does RakuAST::SinkPropagator
  does RakuAST::WhateverApplicable
  does RakuAST::BeginTime
{
    has RakuAST::Infixish $.infix;
    has RakuAST::ArgList  $.arglist;
    has Mu                $!native-return-type;

    method new(
      RakuAST::Infixish   :$infix!,
      RakuAST::Expression :$left!,
      RakuAST::Expression :$right!,
      List                :$colonpairs
    ) {
        unless nqp::islist($colonpairs) {
            $colonpairs := nqp::isconcrete($colonpairs)
              ?? self.IMPL-UNWRAP-LIST($colonpairs)
              !! [];
        }

        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ApplyInfix,'$!infix',$infix);
        nqp::bindattr($obj,RakuAST::ApplyInfix,
          '$!arglist',RakuAST::ArgList.new($left, $right, |$colonpairs)
        );
        $obj
    }

    method left()  { $!arglist.arg-at-pos(0) }
    method right() { $!arglist.arg-at-pos(1) }
    method set-operands(@operands) {
        $!arglist.set-arg-at-pos(0, nqp::atpos(@operands,0));
        $!arglist.set-arg-at-pos(1, nqp::atpos(@operands,1));
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!arglist.push($pair);
        Nil
    }
    method colonpairs() {
        my $arglist := $!arglist;
        my @colonpairs;
        my int $i := 2;
        while nqp::isconcrete($arglist.arg-at-pos($i)) {
            @colonpairs.push($arglist.arg-at-pos($i++));
        }
        @colonpairs
    }

    method operands() { self.IMPL-UNWRAP-LIST($!arglist.args) }
    method operator() { $!infix }
    method IMPL-OPERAND-PRIMES(int $index) {
        $!infix.IMPL-OPERAND-PRIMES($index)
    }

    method return-type() {
        nqp::objprimspec($!native-return-type)
          ?? $!native-return-type
          !! Mu
    }

    method visit-children(Code $visitor) {
        $visitor($!infix);
        $visitor($!arglist)
    }

    method propagate-sink(Bool $is-sunk) {
        my $operands := self.IMPL-UNWRAP-LIST($!arglist.args);
        $!infix.IMPL-APPLY-SINK-TO-OPERANDS($operands, $is-sunk);
    }

    method needs-sink-call(--> Bool) {
        ?$!infix.is-pure || ?$!infix.IMPL-RESULT-NEEDS-ITERATION
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-MAYBE-PRIME($resolver, $context);

        $!infix.IMPL-THUNK-ARGUMENTS(
          $resolver, $context, self.left, self.right
        );
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $infix := $!infix.IMPL-UNBRACKETED;
        my $left  := self.left;
        my $right := self.right;

        # A meta-op that keeps the operator's properties declines the
        # adverb as the plain application does.
        my $base := $infix;
        $base := $base.infix.IMPL-UNBRACKETED
          while nqp::istype($base,RakuAST::MetaInfix);

        self.add-sorry(
          $resolver.build-exception('X::Syntax::Adverb',
            :what('&infix'
                    ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($base.operator)
                 )
          )
        ) if nqp::elems(self.colonpairs)
          && nqp::istype($base,RakuAST::Infix)
          && (nqp::chars($infix.properties.thunky) || $infix.properties.chain);

        my int $first := $!infix.IMPL-FIRST-TESTED-OPERAND(2);
        self.IMPL-CHECK-FIRST-TESTED-WHATEVER(
          $resolver, $!infix, $first ?? $right !! $left
        ) if $first >= 0;

        my constant WORRISOME-RANGE := nqp::hash(
          '..', 1,
          '^..', 1,
          '..^', 1,
          '^..^', 1,
        );

        # handle op=
        if nqp::istype($infix,RakuAST::MetaInfix::Assign)
          && nqp::istype($infix.infix,RakuAST::Infix) {
            my str $operator := $infix.infix.operator;
            if $operator eq ',' || $operator eq 'xx' {
                my str $sigil := (try $left.sigil) // '';
                self.add-worry(
                  $resolver.build-exception('X::AdHoc',
                    :payload("Using $operator on a "
                      ~ ($sigil eq '$' ?? 'scalar' !! 'array')
                      ~ " is probably NOT what you want, as it will create\n"
                      ~ "a self-referential structure with little meaning"
                    )
                  )
                ) if $sigil eq '$' || $sigil eq '@';
            }
        }

        elsif nqp::istype($infix,RakuAST::MetaInfix::Reverse)
          && nqp::istype($infix.infix,RakuAST::Infix) {
            if nqp::existskey(WORRISOME-RANGE,$infix.infix.operator)
              && nqp::istype($left,RakuAST::ApplyPrefix) {
                my str $operator := $left.prefix.operator;

                if $operator eq '|' {
                    self.add-worry(
                      $resolver.build-exception('X::Worry::Precedence::Range',
                        :action("apply a Slip flattener to"),
                        :precursor(1)
                      )
                    );
                }
                elsif $operator eq '~' {
                    self.add-worry(
                      $resolver.build-exception('X::Worry::Precedence::Range',
                        :action<stringify>,
                        :precursor(1)
                      )
                    )
                }
            }
        }

        # a "normal" infix op
        elsif nqp::istype($infix,RakuAST::Infix) {
            my str $operator := $infix.operator;

            if ($operator eq ':=' || $operator eq '≔')
              && !$left.can-be-bound-to {
                self.add-sorry($left.build-bind-exception($resolver));
            }
            elsif $operator eq '~~' && $left.IMPL-PRIMED {
                self.add-worry(
                  $resolver.build-exception('X::WhateverCode::SmartMatch::LHS')
                );
            }

            if nqp::existskey(WORRISOME-RANGE,$operator)
              && nqp::istype($left,RakuAST::ApplyPrefix) {
                my str $operator := $left.prefix.operator;

                if $operator eq '|' {
                    self.add-worry(
                      $resolver.build-exception('X::Worry::Precedence::Range',
                        :action("apply a Slip flattener to"),
                        :precursor(1)
                      )
                    );
                }
                elsif $operator eq '~' {
                    self.add-worry(
                      $resolver.build-exception('X::Worry::Precedence::Range',
                        :action<stringify>,
                        :precursor(1)
                      )
                    );
                }
            }

            my $type := self.left.return-type;
            if nqp::istype($infix, RakuAST::Assignment) {
                if !nqp::istype(self.left, RakuAST::Literal)
                  && !nqp::eqaddr($type,Mu)
                  # Subset type checking can have side effects, so
                  # don't do that at compile time.
                  && !nqp::istype($type.HOW,Metamodel::SubsetHOW)
                  # An attribute read answers its declared type for the
                  # optimize pass, while an assignment to one keeps its
                  # run time check.
                  && !nqp::istype(self.left,RakuAST::Var::Attribute) {
                    my $right := self.right;
                    if nqp::istype($right,RakuAST::Literal) {
                        my int $primspec := nqp::objprimspec($type);
                        if $primspec {
                            $type := $type.HOW.mro($type)[1];
                        }

                        my $value := $right.compile-time-value;

                        self.add-sorry(
                          $resolver.build-exception(
                            'X::Syntax::Number::LiteralType',
                            :vartype($type),
                            :$value,
                            :varname(nqp::istype($left,RakuAST::Var::Lexical)
                               ?? $left.name
                               !! ''
                            ),
                            :native($primspec)
                          )
                        ) if !nqp::istype($value,$type)
                          && nqp::istype(
                               $type,
                               $resolver.type-from-setting('Numeric')
                             );
                    }
                }

                self.add-sorry(
                  $resolver.build-exception('X::Assignment::RO::Comp',
                    :variable($left.name)
                  )
                ) if nqp::istype($left,RakuAST::Var::Lexical)
                  && $left.is-resolved
                  && nqp::istype(
                       (my $target := $left.resolution),
                       RakuAST::ParameterTarget::Var
                     )
                  && $target.declaration
                  && $target.declaration.is-ro
                  && nqp::objprimspec($target.declaration.return-type);
            }
        }

        self.IMPL-CHECK-SUNK($resolver);

        self.IMPL-RECORD-NATIVE-RETURN-TYPE($resolver);

        True
    }

    method IMPL-SUNK-OPERATOR-USELESS() {
        !self.infix.short-circuit && self.IMPL-SUNK-OPERATOR-PURE(self.infix)
    }

    # Record the native return type when the operator settles on a single
    # candidate, so a native-typed target coerces with the matching unbox
    # and an enclosing operator sees this result as native. The operands
    # are read through the same analysis the inline pass and the operand
    # emission use, so a literal counts as native exactly when its native
    # form is what gets passed.
    method IMPL-RECORD-NATIVE-RETURN-TYPE(RakuAST::Resolver $resolver) {
        my $infix := $!infix;
        return Nil unless nqp::istype($infix, RakuAST::Infix) && $infix.is-resolved;

        # Each link of a chain-associative operator dispatches on the
        # original operands at run time, while this node's left operand is
        # the preceding link, so the candidate analysis would settle on the
        # wrong link signature.
        return Nil if $infix.properties.chain;

        # An adverb reaches the callee as a named argument the trial bind
        # below never saw, and a short-circuit operator yields an operand
        # rather than dispatching, so run-time dispatch may answer
        # differently for either.
        return Nil if nqp::elems(self.colonpairs);
        return Nil if $infix.short-circuit;

        return Nil unless nqp::can($infix.resolution, 'compile-time-value');
        my $routine := $infix.resolved-value;
        return Nil unless nqp::isconcrete($routine) && nqp::istype($routine, Code);

        my $left := self.left;
        my $right := self.right;
        return Nil unless nqp::isconcrete($left) && nqp::isconcrete($right);
        my @info := self.IMPL-CT-ARG-TYPES($resolver, [$left, $right]);
        return Nil unless nqp::elems(@info);

        my $ret := $infix.IMPL-NATIVE-RETURN-TYPE($routine, @info[0], @info[1]);
        nqp::bindattr(self, RakuAST::ApplyInfix, '$!native-return-type', $ret)
            unless nqp::isnull($ret);
        Nil
    }

    # An assignment to a native variable yields the value it stored, so as
    # an argument it carries the variable's native type.
    method IMPL-STATIC-ARG-TYPE() {
        my $type := self.return-type;

        if nqp::eqaddr($type,Mu)
          && nqp::istype($!infix,RakuAST::Infix)
          && $!infix.operator eq '='
          && self.IMPL-NATIVE-LEXICAL-PRIMSPEC(self.left) {
            my $declaration := self.left.resolution;
            $declaration := $declaration.declaration
              if nqp::istype($declaration,RakuAST::ParameterTarget::Var);
            $declaration.return-type
        }
        else {
            $type  # can also be Mu
        }
    }

    method IMPL-IS-XX() {
        (my $operator := self.operator.IMPL-UNBRACKETED)
          && nqp::istype($operator,RakuAST::Infix)
          && $operator.operator eq 'xx'
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $adverb := $!arglist.arg-at-pos(2) // RakuAST::ColonPairish;
        my $qast := $!infix.IMPL-INFIX-COMPILE(
          $context, self.left, self.right, :$adverb
        );
        nqp::objprimspec($!native-return-type)
          && nqp::istype($qast,QAST::Op)
          && ($qast.op eq 'call' || $qast.op eq 'callstatic')
          ?? $!infix.IMPL-NATIVE-RETURN-WANT($qast, $!native-return-type)
          !! $qast
    }

    # The interpreter passes no adverbs, so an application with one is
    # compiled.
    method IMPL-CAN-INTERPRET() {
        self.IMPL-PRIMED-CAN-INTERPRET || !nqp::elems(self.colonpairs)
          && $!infix.IMPL-CAN-INTERPRET-OPERANDS([self.left, self.right])
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.IMPL-PRIMED-CAN-INTERPRET
          ?? self.IMPL-PRIMED-INTERPRET($ctx)
          !! self.IMPL-INTERPRET-OR-COMPILE($ctx, -> {
               $!infix.IMPL-INTERPRET(
                 $ctx, self.IMPL-UNWRAP-LIST($!arglist.args)
               )
             })
    }

    method IMPL-FRAME-OPERANDS() {
        $!infix.IMPL-COMPILES-OPERANDS ?? [self.left, self.right] !! []
    }
}

# Application of an list-precedence infix operator.
class RakuAST::ApplyListInfix
  is RakuAST::Expression
  does RakuAST::SinkPropagator
  does RakuAST::WhateverApplicable
  does RakuAST::BeginTime
{
    has RakuAST::Infixish $.infix;
    has List              $!operands;
    has List              $!adverbs;

    method new(RakuAST::Infixish :$infix!, List :$operands!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ApplyListInfix,'$!infix', $infix);
        nqp::bindattr($obj,RakuAST::ApplyListInfix,'$!operands',my $list := []);
        nqp::bindattr($obj,RakuAST::ApplyListInfix,'$!adverbs',[]);

        for self.IMPL-UNWRAP-LIST($operands) {
            if nqp::istype($_, RakuAST::ColonPairs) {
                for $_.colonpairs {
                    nqp::push($list, $_);
                }
            }
            else {
                nqp::push($list, $_);
            }
        }
        $obj
    }

    method operands() { self.IMPL-WRAP-LIST($!operands)}
    method set-operands(@operands) {
        nqp::bindattr(self, RakuAST::ApplyListInfix, '$!operands', @operands);
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!adverbs.push($pair);
        Nil
    }

    method operator() { $!infix }

    method visit-children(Code $visitor) {
        $visitor($!infix);
        for $!operands {
            $visitor($_);
        }
    }

    method propagate-sink(Bool $is-sunk) {
        $!infix.IMPL-APPLY-SINK-TO-OPERANDS($!operands, $is-sunk);
    }

    method IMPL-OPERAND-PRIMES(int $index) {
        $!infix.IMPL-OPERAND-PRIMES($index)
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my @operands;
        for $!operands {
            @operands.push($_.IMPL-TO-QAST($context));
        }
        for $!adverbs {
            my $arg := $_.IMPL-VALUE-QAST($context);
            $arg.named($_.named-arg-name);
            @operands.push($arg);
        }
        $!infix.IMPL-LIST-INFIX-QAST($context, @operands)
    }

    method IMPL-IS-LIST-LITERAL() {
        my $infix := $!infix.IMPL-UNBRACKETED;
        nqp::istype($infix,RakuAST::Infix) && $infix.operator eq ','
    }

    method IMPL-IS-CONSTANT() {
        if self.IMPL-IS-LIST-LITERAL {
            for $!operands {
                return False unless $_.IMPL-IS-CONSTANT;
            }
            True
        }
        else {
            False
        }
    }

    method IMPL-CUSTOM-SHOULD-PRIME-CONDITIONS() {
        # Anything but a ','
        !self.IMPL-IS-LIST-LITERAL
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-MAYBE-PRIME($resolver, $context);

        if nqp::istype($!infix.IMPL-UNBRACKETED,RakuAST::Feed) {
            for self.IMPL-FEED-STAGES {
                $_.set-feed-stage if nqp::istype($_,RakuAST::Call);
            }
            $_.IMPL-MARK-PACKAGES-IN-HIDDEN-BLOCK
              for self.IMPL-UNWRAP-LIST($!operands);
        }

        $!infix.IMPL-THUNK-ARGUMENTS(
          $resolver, $context, |self.IMPL-UNWRAP-LIST($!operands)
        );
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $infix := $!infix.IMPL-UNBRACKETED;

        self.add-sorry(
          $resolver.build-exception('X::Syntax::Adverb',
            :what('&infix'
                     ~ RakuAST::Resolver.IMPL-CANONICALIZE-PAIR($infix.operator)
                 )
          )
        ) if nqp::elems($!adverbs)
          && nqp::istype($infix,RakuAST::Infix)
          && ($infix.short-circuit
                || nqp::chars($infix.properties.thunky)
                || $infix.properties.chain);

        my @operands := self.IMPL-UNWRAP-LIST($!operands);
        my int $first := $!infix.IMPL-FIRST-TESTED-OPERAND(
          nqp::elems(@operands)
        );
        self.IMPL-CHECK-FIRST-TESTED-WHATEVER(
          $resolver, $!infix, @operands[$first]
        ) if $first >= 0;

        if nqp::istype($infix,RakuAST::Feed) {
            for self.IMPL-FEED-STAGES -> $stage {
                if nqp::istype($stage,RakuAST::Var)
                  && $stage.sigil eq '&' {
                    self.add-sorry(
                      $resolver.build-exception('X::AdHoc',
                        :payload(
                          "A feed may not sink values into a code object.\n"
                            ~ "Did you mean a call like '"
                            ~ self.IMPL-FEED-CODE-OBJECT-NAME($stage)
                            ~ "()' instead?"
                        )
                      )
                    );
                }
                elsif !self.IMPL-IS-VALID-FEED-STAGE($stage) {

                    # `my @x = ...` / `our @x = ...` gets legacy's
                    # "shaped arrays" wording even without a declared
                    # shape; other scopes get the generic message.
                    my str $payload := nqp::istype(
                      $stage,RakuAST::VarDeclaration::Simple
                    ) && $stage.sigil eq '@'
                      && ($stage.scope eq 'my' || $stage.scope eq 'our')
                      ?? "Cannot feed into shaped arrays, as one cannot '.append' to them."
                      !! "Only routine calls or variables that can '.append' may appear on either side\nof feed operators.";

                    self.add-sorry(
                      $resolver.build-exception('X::AdHoc', :$payload)
                    );
                }
            }
        }

        self.IMPL-CHECK-SUNK($resolver);
    }

    method IMPL-SUNK-OPERATOR-USELESS() {
        !self.infix.short-circuit
          && !self.IMPL-IS-LIST-LITERAL
          && self.IMPL-SUNK-OPERATOR-PURE(self.infix)
    }

    # The operands of a feed in flow order, with the source operand
    # removed, leaving just the stages. A rightward feed (`==>`, `==>>`)
    # takes its source from the front; a leftward feed (`<==`, `<<==`)
    # from the back, so its operands are reversed into flow order first.
    method IMPL-FEED-STAGES() {
        my str $op := $!infix.IMPL-UNBRACKETED.operator;
        my @stages;
        if $op eq '==>' || $op eq '==>>' {
            for $!operands { @stages.push($_) }
        }
        else {
            for $!operands { @stages.unshift($_) }
        }
        @stages.shift;  # drop the source operand
        @stages
    }

    method IMPL-IS-VALID-FEED-STAGE($stage) {
        if nqp::istype($stage,RakuAST::Call)
          || nqp::istype($stage,RakuAST::Var) {
            1
        }

        # An invoked term, hyper or not, compiles to a call that takes the
        # fed value as its last argument, as a named call does.
        elsif nqp::istype($stage,RakuAST::ApplyPostfix) {
            my $postfix := $stage.postfix;
            $postfix := $postfix.postfix
              if nqp::istype($postfix,RakuAST::MetaPostfix::Hyper);
            nqp::istype($postfix, RakuAST::Call::Term);
        }

        # `my @a <== source`: a bare declaration acts as the Var.
        # An initializer (`my @a = grep(...)`) or a shape
        # (`my @a[5]`) makes it a complex expression that legacy
        # correctly rejects, so we reject too.
        elsif nqp::istype($stage,RakuAST::VarDeclaration::Simple) {
            !($stage.initializer || $stage.shape)
        }
        else {
            0
        }
    }

    method IMPL-FEED-CODE-OBJECT-NAME($stage) {
        nqp::istype($stage,RakuAST::Var::Lexical)
          ?? $stage.desigilname.canonicalize
          !! nqp::istype($stage,RakuAST::Var::Package)
            ?? $stage.name.canonicalize
            !! nqp::can($stage,'name')
              ?? ~$stage.name
              !! ''
    }

    # The interpreter passes no adverbs, so an application with one is
    # compiled.
    method IMPL-CAN-INTERPRET() {
        self.IMPL-PRIMED-CAN-INTERPRET || !nqp::elems($!adverbs)
          && $!infix.IMPL-CAN-INTERPRET-OPERANDS(
               self.IMPL-UNWRAP-LIST($!operands)
             )
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.IMPL-PRIMED-CAN-INTERPRET
          ?? self.IMPL-PRIMED-INTERPRET($ctx)
          !! self.IMPL-INTERPRET-OR-COMPILE($ctx, -> {
               $!infix.IMPL-INTERPRET($ctx, $!operands, :list-infix)
             })
    }

    method IMPL-FRAME-OPERANDS() {
        $!infix.IMPL-COMPILES-OPERANDS
          ?? self.IMPL-UNWRAP-LIST($!operands)
          !! []
    }
}

# Application of an dotty infix operator. These are infixes that actually
# parse a postfix operation on their right hand side, and thus won't fit in
# the standard infix model.
class RakuAST::ApplyDottyInfix
  is RakuAST::Expression
{
    has RakuAST::DottyInfixish $.infix;
    has RakuAST::Expression $.left;
    has RakuAST::Postfixish $.right;

    method new(RakuAST::DottyInfixish :$infix!, RakuAST::Expression :$left!,
            RakuAST::Postfixish :$right!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ApplyDottyInfix,'$!infix',$infix);
        nqp::bindattr($obj,RakuAST::ApplyDottyInfix,'$!left', $left);
        nqp::bindattr($obj,RakuAST::ApplyDottyInfix,'$!right',$right);
        $obj
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!right.add-colonpair($pair);
        Nil
    }

    method properties() { $!infix.properties }

    method needs-sink-call() {
        nqp::not_i(nqp::istype($!infix, RakuAST::DottyInfix::CallAssign))
    }

    method visit-children(Code $visitor) {
        $visitor($!left);
        $visitor($!infix);
        $visitor($!right);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) { }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $!infix.IMPL-DOTTY-INFIX-QAST(
          $context,
          $!left.IMPL-TO-QAST($context),
          $!right
        )
    }
}

# Application of a prefix operator.
class RakuAST::ApplyPrefix
  is RakuAST::Termish
  does RakuAST::SinkPropagator
  does RakuAST::WhateverApplicable
  does RakuAST::BeginTime
{
    has RakuAST::Prefixish $.prefix;
    has RakuAST::Expression $.operand;
    has Mu $!native-return-type;

    method new(:$prefix!, :$operand!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::ApplyPrefix, '$!prefix', $prefix);
        nqp::bindattr($obj, RakuAST::ApplyPrefix, '$!operand', $operand);
        $obj
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!prefix.add-colonpair($pair);
    }

    method operands() { [$!operand] }
    method set-operands(@operands) {
        nqp::bindattr(self, RakuAST::ApplyPrefix, '$!operand', @operands[0]);
    }

    method operator() { $!prefix }

    # Set by the optimize pass to the native primitive spec when this is a
    # native increment or decrement to lower to a raw op.
    has int $!native-incdec;

    method IMPL-SET-NATIVE-INCDEC(int $primspec) {
        nqp::bindattr_i(self, RakuAST::ApplyPrefix, '$!native-incdec', $primspec)
    }

    method IMPL-NATIVE-INCDEC-SET() { $!native-incdec }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-MAYBE-PRIME($resolver, $context);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-CHECK-SUNK($resolver);
        self.IMPL-RECORD-NATIVE-RETURN-TYPE($resolver);
    }

    method IMPL-SUNK-OPERATOR-USELESS() {
        self.IMPL-SUNK-OPERATOR-PURE(self.prefix)
    }

    # Record the native return type when the operator settles on a single
    # candidate, so a native-typed target coerces with the matching unbox
    # and an enclosing operator sees this result as native. The operand is
    # read through the same analysis the inline pass uses. A lone literal
    # operand reads as the boxed value it is, which matches the boxed form
    # the emission passes.
    method IMPL-RECORD-NATIVE-RETURN-TYPE(RakuAST::Resolver $resolver) {
        if nqp::isconcrete($!operand)
          && nqp::istype((my $prefix := $!prefix), RakuAST::Prefix)
          && $prefix.is-resolved
          && nqp::can((my $resolved := $prefix.resolution),'compile-time-value')
          && nqp::isconcrete(my $routine := $resolved.compile-time-value)
          && nqp::istype($routine,Code)
          && (my @info := self.IMPL-CT-ARG-TYPES($resolver, [$!operand])) {
            nqp::bindattr(
              self,RakuAST::ApplyPrefix,'$!native-return-type',
              nqp::ifnull(
                $prefix.IMPL-NATIVE-RETURN-TYPE(
                  $routine, nqp::atpos(@info,0), nqp::atpos(@info,1)
                ),
                Mu
              )
            )
        }
        Nil
    }

    method return-type() {
        nqp::objprimspec($!native-return-type)
          ?? $!native-return-type
          !! Mu
    }

    method visit-children(Code $visitor) {
        $visitor($!prefix);
        $visitor($!operand);
    }
    method propagate-sink(Bool $is-sunk) { $!operand.apply-sink(False) }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        if $!native-incdec {
            self.IMPL-NATIVE-INCDEC-QAST($context);
        }
        else {
            my $qast := $!prefix.IMPL-PREFIX-QAST(
              $context, $!operand.IMPL-TO-QAST($context)
            );
            nqp::objprimspec($!native-return-type)
              && nqp::istype($qast, QAST::Op)
              && ($qast.op eq 'call' || $qast.op eq 'callstatic')
              ?? $!prefix.IMPL-NATIVE-RETURN-WANT($qast, $!native-return-type)
              !! $qast
        }
    }

    # A native int/num ++ or -- the optimize pass marked: emit the raw op on
    # the target's native ref instead of calling the operator. A prefix
    # yields the stepped value, which the assignment already returns, so it
    # needs no reverse step.
    method IMPL-NATIVE-INCDEC-QAST(RakuAST::IMPL::QASTContext $context) {
        my int $is-int := $!native-incdec == 1;
        my str $assign := $is-int ?? 'assign_i' !! 'assign_n';
        my str $op := $!prefix.operator eq '--'
          ?? $is-int ?? 'sub_i' !! 'sub_n'
          !! $is-int ?? 'add_i' !! 'add_n';

        my $var     := self.IMPL-NATIVE-STEP-TARGET-QAST($context, $!operand);
        my $returns := $var.returns;

        QAST::Op.new(:op($assign), :$returns,
          $var,
          QAST::Op.new(:$op, :$returns,
            $var,
            $is-int
              ?? QAST::IVal.new(:value(1))
              !! QAST::NVal.new(:value(1.0))
          )
        )
    }

    method IMPL-CAN-INTERPRET() {
        self.IMPL-PRIMED-CAN-INTERPRET || $!operand.IMPL-CAN-INTERPRET
          && $!prefix.IMPL-CAN-INTERPRET
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.IMPL-PRIMED-CAN-INTERPRET
          ?? self.IMPL-PRIMED-INTERPRET($ctx)
          !! $!prefix.IMPL-INTERPRET($ctx)($!operand.IMPL-INTERPRET($ctx))
    }
}

# Application of a postfix operator.
class RakuAST::ApplyPostfix
  is RakuAST::Termish
  does RakuAST::WhateverApplicable
  does RakuAST::BeginTime
{
    has RakuAST::Postfixish $.postfix;
    has RakuAST::Expression $.operand;

    # The operand's native primitive spec when the optimize pass has marked a
    # native ++/-- for lowering to a raw op; 0 when it has not.
    has int $!native-incdec;

    method new(
      RakuAST::Postfixish :$postfix!,
      RakuAST::Expression :$operand!
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ApplyPostfix,'$!postfix',$postfix);

        if nqp::istype($operand,RakuAST::Circumfix::Parentheses)
            && $operand.semilist.IMPL-IS-SINGLE-EXPRESSION {
            my $statement :=
              self.IMPL-UNWRAP-LIST($operand.semilist.code-statements)[0];
            $operand := $statement.expression
              unless $statement.condition-modifier
                  || $statement.loop-modifier;

            # Double parentheses act as a priming border.
            $obj.IMPL-MUST-NOT-PRIME
              if nqp::istype($operand,RakuAST::Circumfix::Parentheses);
        }
        nqp::bindattr($obj, RakuAST::ApplyPostfix, '$!operand', $operand);
        $obj
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!postfix.add-colonpair($pair);
    }

    method set-operands(@operands) {
        nqp::bindattr(self, RakuAST::ApplyPostfix, '$!operand', @operands[0]);
    }

    method operands() { [$!operand] }
    method operator() { $!postfix }
    method can-be-bound-to() { $!postfix.can-be-bound-to }

    method build-bind-exception(RakuAST::Resolver $resolver) {
        $!postfix.build-bind-exception($resolver)
    }

    method on-topic() {
        nqp::istype($!operand,RakuAST::Var::Lexical) && $!operand.name eq '$_'
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-MAYBE-PRIME($resolver, $context);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        #  ApplyPostfix  ⎡(...)⎤
        #    Block  ⎡{*.{}}⎤
        #      Blockoid 𝄞 -e:1 ⎡{*.{}}⎤
        #        StatementList 𝄞 -e:1 ⎡*.{}⎤
        #          Statement::Expression ▪𝄞 -e:1 ⎡*.{}⎤
        #            ... [primed]
        #    Call::Term  ⎡(...)⎤
        #      ArgList  ⎡...⎤
        self.IMPL-CHECK-FOR-DOUBLE-CLOSURE($!operand, $resolver, $context)
          if nqp::istype($!postfix,RakuAST::Call::Term);
        self.IMPL-CHECK-SUNK($resolver);
    }

    method IMPL-SET-NATIVE-INCDEC(int $primspec) {
        nqp::bindattr_i(self,RakuAST::ApplyPostfix,'$!native-incdec',$primspec);
    }

    method IMPL-NATIVE-INCDEC-SET() { $!native-incdec }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        if $!native-incdec {
            self.IMPL-NATIVE-INCDEC-QAST($context)
        }
        else {
            my $qast := $!postfix.IMPL-POSTFIX-QAST(
              $context, $!operand.IMPL-TO-QAST($context)
            );

            # Method calls may be to a foreign language, and thus return
            # values may need type mapping into Raku land.
            nqp::istype($!postfix,RakuAST::Call::Methodish)
              && $!postfix.IMPL-HLLIZE-RESULT
              ?? QAST::Op.new(:op<hllize>, $qast)
              !! $qast
        }
    }

    # A native int/num ++ or -- the optimize pass marked: emit the raw op on
    # the target's native ref instead of calling the operator. In sink context
    # just assign the stepped value; otherwise reverse the step on the
    # assigned value to yield the original, which a postfix returns, without
    # a temporary.
    method IMPL-NATIVE-INCDEC-QAST(RakuAST::IMPL::QASTContext $context) {
        my int $is-int := $!native-incdec == 1;
        my int $is-dec := $!postfix.operator eq '--';
        my str $suffix := $is-int ?? '_i' !! '_n';

        my $var     := self.IMPL-NATIVE-STEP-TARGET-QAST($context, $!operand);
        my $returns := $var.returns;
        my $one     := $is-int
          ?? QAST::IVal.new(:value(1))
          !! QAST::NVal.new(:value(1.0));

        my $store := QAST::Op.new(:op("assign$suffix"), :$returns,
          $var,
          QAST::Op.new(:op(($is-dec ?? 'sub' !! 'add') ~ $suffix),
            :$returns, $var, $one
          )
        );
        self.sunk
          ?? $store
          !! QAST::Op.new(:op(($is-dec ?? 'add' !! 'sub') ~ $suffix),
               :$returns, $store, $one
             )
    }

    method visit-children(Code $visitor) {
        $visitor($!operand);
        $visitor($!postfix);
    }

    method IMPL-BIND-QAST(
      RakuAST::IMPL::QASTContext $context,
                      QAST::Node $qast
    ) {
        $!postfix.IMPL-BIND-POSTFIX-QAST($context, $!operand, $qast)
    }

    method IMPL-CAN-INTERPRET() {
        self.IMPL-PRIMED-CAN-INTERPRET
          || $!operand.IMPL-CAN-INTERPRET
          && $!postfix.IMPL-CAN-INTERPRET
          && !self.IMPL-CALLS-CALLFRAME
    }

    # Whether this calls callframe or CallFrame.new, which find a frame by
    # counting from the one that calls them, so the call must compile rather
    # than run in the interpreter.
    method IMPL-CALLS-CALLFRAME() {
        nqp::istype($!operand, RakuAST::Lookup)
          && (nqp::istype($!postfix, RakuAST::Call::Term)
                && $!operand.IMPL-RESOLVES-TO-SETTING('&callframe')
              || nqp::istype($!postfix, RakuAST::Call::Method)
                && $!postfix.name.canonicalize eq 'new'
                && $!operand.IMPL-RESOLVES-TO-SETTING('CallFrame'))
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        if self.IMPL-PRIMED-CAN-INTERPRET {
            self.IMPL-PRIMED-INTERPRET($ctx)
        }
        else {
            my $result := $!postfix.IMPL-INTERPRET(
              $ctx, -> { $!operand.IMPL-INTERPRET($ctx) }
            );
            nqp::istype($!postfix,RakuAST::Call::Methodish)
              && $!postfix.IMPL-HLLIZE-RESULT
              ?? nqp::hllizefor($result, 'Raku')
              !! $result
        }
    }
}
