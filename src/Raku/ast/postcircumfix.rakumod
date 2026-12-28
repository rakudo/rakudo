#-------------------------------------------------------------------------------
# Postcircumfixes

# A marker for all postcircumfixes. These each have relatively special
# compilation, so they get distinct nodes.
class RakuAST::Postcircumfix
  is RakuAST::Postfixish {
    method category() { 'postcircumfix' }
}

class RakuAST::Postcircumfix::Index
  is RakuAST::Postcircumfix
{
    method is-multislice() {
        nqp::elems(self.index.code-statements) > 1
          || nqp::elems(self.index.find-nodes(
               RakuAST::Prefix::Multislice,
               :stopper(RakuAST::Code),
               :dontwrap
             )) ?? True !! False
    }

    method IMPL-INDEX-QAST(RakuAST::IMPL::QASTContext $context) {
        if self.is-multislice && nqp::elems(self.index.code-statements) == 1 {
            my $stmt := nqp::atpos(self.index.code-statements,0);
            if nqp::istype($stmt,RakuAST::Statement::Expression) {
                my $expression := $stmt.expression;
                if nqp::istype($expression,RakuAST::ApplyPrefix)
                  && nqp::istype(
                       $expression.prefix,
                       RakuAST::Prefix::Multislice
                     ) {
                    # cut out the || op
                    $stmt.expression.operand.IMPL-TO-QAST($context)
                }
                elsif nqp::istype($expression,RakuAST::ApplyListInfix)
                  && nqp::istype($expression.infix,RakuAST::Infix)
                  && $expression.infix.operator eq ','
                  && nqp::istype(
                       (my $operand := nqp::atpos(
                         self.IMPL-UNWRAP-LIST($expression.operands),0
                       )),
                       RakuAST::ApplyPrefix
                     )
                  && nqp::istype($operand.prefix,RakuAST::Prefix::Multislice) {
                    # cut out the || op
                    my $qast := $stmt.IMPL-TO-QAST($context);
                    $qast[0] := $qast[0][0];
                    $qast
                }
                else {
                    $stmt.IMPL-TO-QAST($context)
                }
            }
            else {
                $stmt.IMPL-TO-QAST($context)
            }
        }
        else {
            self.index.IMPL-TO-QAST($context)
        }
    }
}

# A postcircumfix array index operator, possibly multi-dimensional.
class RakuAST::Postcircumfix::ArrayIndex
  is RakuAST::Postcircumfix::Index
  does RakuAST::Lookup
  does RakuAST::CheckTime
  does RakuAST::ParseTime
{
    has RakuAST::SemiList   $.index;
    has RakuAST::Expression $.assignee;

    # Set by the optimize pass when the subscripted array declaration
    # and the index qualify, so the access compiles to a raw op. A
    # lexical index keeps the general call behind a sign guard, and a
    # bind statement targeting the declaration, found at any point of
    # the pass, makes the emission stand down entirely.
    has int $!native-spec;
    has Mu  $!native-decl;

    # Set by the optimize pass when the setting's subscript would only
    # forward an int index to AT-POS or ASSIGN-POS, so the access calls
    # that method itself with the very arguments the subscript passes on.
    has int $!direct-pos;

    method new(
        RakuAST::SemiList :$index!,
      RakuAST::Expression :$assignee,
                     List :$colonpairs
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Postcircumfix::ArrayIndex,'$!index',$index);
        nqp::bindattr($obj,RakuAST::Postcircumfix::ArrayIndex,'$!assignee',
          $assignee // RakuAST::Expression
        );
        $obj.set-colonpairs($colonpairs);
        $obj
    }

    method set-assignee(RakuAST::Expression $assignee) {
        nqp::bindattr(self,RakuAST::Postcircumfix::ArrayIndex,'$!assignee',
          $assignee
        );
    }

    method can-be-bound-to() { True }

    method default-operator-properties() {
        OperatorProperties.postcircumfix('[ ]')
    }

    method visit-children(Code $visitor) {
        $visitor($!index);
        $visitor($!assignee) if nqp::isconcrete($!assignee);
        self.visit-colonpairs($visitor);
    }

    method IMPL-SET-NATIVE-INDEX(int $spec, Mu $decl) {
        nqp::bindattr_i(self,RakuAST::Postcircumfix::ArrayIndex,
          '$!native-spec',$spec
        );
        nqp::bindattr(self,RakuAST::Postcircumfix::ArrayIndex,
          '$!native-decl',$decl
        );
    }

    method IMPL-SET-DIRECT-POS(int $on) {
        nqp::bindattr_i(self,RakuAST::Postcircumfix::ArrayIndex,
          '$!direct-pos',$on
        );
    }

    # The index of the direct call. An operator result is taken as the
    # object the subscript routine would have received, an Int or the
    # Failure the operator returned, while a variable or literal stands.
    method IMPL-DIRECT-INDEX-QAST(RakuAST::IMPL::QASTContext $context) {
        my $qast := self.IMPL-INDEX-QAST($context);
        my $index := $!index.code-statements[0].expression;

        nqp::istype($index,RakuAST::Var)
          || nqp::istype($index,RakuAST::IntLiteral)
          ?? $qast
          !! QAST::Op.new(:op<decont>, $qast)
    }

    method IMPL-RESOLVE(RakuAST::Resolver $resolver) {
        my $resolved := $resolver.resolve-lexical(self.is-multislice
          ?? '&postcircumfix:<[; ]>'
          !! '&postcircumfix:<[ ]>'
        );
        self.set-resolution($resolved) if $resolved;
        Nil
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE($resolver)
    }

    method IMPL-PRIMES() { 3 }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # 2nd chance to resolve to avoid bootstrapping issue in the setting
        self.IMPL-RESOLVE($resolver) unless self.is-resolved;

        my $statements := $!index.code-statements;

        # Helper sub for -N usage as index
        my sub old-negative-literal($node) {
            my $literal := $node.operand.value;
            self.add-sorry(
              $resolver.build-exception('X::Obsolete',
                :old("a negative -$literal subscript to index from the end"),
                :replacement("a function such as *-$literal")
              )
            );
        }

        if nqp::elems($statements) == 1
          && nqp::istype($statements[0],RakuAST::Statement::Expression) {
            my $expression := $statements[0].expression;

            # ApplyPrefix  ⎡-⎤
            #   Prefix  ⎡-⎤
            #   IntLiteral  ⎡2⎤
            old-negative-literal($expression)
              if nqp::istype($expression,RakuAST::ApplyPrefix)
              && nqp::istype($expression.prefix,RakuAST::Prefix)
              && $expression.prefix.operator eq '-'
              && nqp::istype($expression.operand,RakuAST::IntLiteral);

            # ApplyInfix  ⎡..⎤
            #   Infix 【..】  ⎡..⎤
            #   ArgList
            #     IntLiteral  ⎡0⎤
            #     ApplyPrefix  ⎡-⎤
            #       Prefix  ⎡-⎤
            #       IntLiteral  ⎡2⎤
            if nqp::istype($expression,RakuAST::ApplyInfix)
              && nqp::istype((my $infix := $expression.infix),RakuAST::Infix)
              && $infix.operator eq '..'
              && nqp::elems(my $args := $expression.arglist.ARGS) == 2
              && nqp::istype(
                   (my $end := nqp::atpos($args,1)),RakuAST::ApplyPrefix
                 )
              && nqp::istype((my $prefix := $end.prefix),RakuAST::Prefix)
              && $prefix.operator eq '-'
              && nqp::istype($end.operand,RakuAST::IntLiteral) {
                old-negative-literal($end);
            }
        }
    }

    method IMPL-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my    $value := $!assignee;
        my str $name := self.is-resolved || !$*COMPILING_CORE_SETTING
          ?? self.resolution.lexical-name
          !! self.is-multislice
            ?? '&postcircumfix:<[; ]>'
            !! '&postcircumfix:<[ ]>';

        if $!native-spec && !$!native-decl.IMPL-BIND-TARGETED {
            # The raw op serves every index the mark admitted: a fitting
            # literal at or above zero takes it outright, while a native
            # lexical keeps the general call behind a sign guard, whose
            # candidates own the negative index error. The operand and
            # index nodes are pure by the mark's terms, so each may
            # compile in both branches.
            my $index := $!index.code-statements[0].expression;
            my int $literal := nqp::istype($index, RakuAST::IntLiteral);

            my $fast-index := $literal
              ?? QAST::IVal.new(:value(nqp::unbox_i($index.compile-time-value)))
              !! $index.IMPL-TO-QAST($context);

            my $fast;
            if $value {
                my constant BINDS := ['',
                  'bindpos_i', 'bindpos_n', 'bindpos_s',
                  'bindpos_i', 'bindpos_i', 'bindpos_i',
                  'bindpos_u', 'bindpos_u', 'bindpos_u', 'bindpos_u'
                ];
                my $fast-value := nqp::istype($value,RakuAST::IntLiteral)
                  ?? QAST::IVal.new(:value(
                       nqp::unbox_i($value.compile-time-value
                     )))
                  !! nqp::istype($value,RakuAST::NumLiteral)
                    ?? QAST::NVal.new(:value(
                         nqp::unbox_n($value.compile-time-value
                       )))
                    !! nqp::istype($value, RakuAST::StrLiteral)
                      ?? QAST::SVal.new(:value(
                           nqp::unbox_s($value.compile-time-value
                         )))
                      !! $value.IMPL-TO-QAST($context);
                $fast := QAST::Op.new(:op(nqp::atpos(BINDS,$!native-spec)),
                  $qast,
                  $fast-index,
                  $fast-value
                );
            }
            else {
                my constant REFS := ['',
                  'atposref_i', 'atposref_n', 'atposref_s',
                  'atposref_i', 'atposref_i', 'atposref_i',
                  'atposref_u', 'atposref_u', 'atposref_u', 'atposref_u'
                ];
                $fast := QAST::Op.new(:op(nqp::atpos(REFS,$!native-spec)),
                  $qast,
                  $fast-index
                );
            }

            if $literal {
                $fast
            }
            else {
                my $slow := QAST::Op.new(:op(self.IMPL-CALL-OP), :$name,
                  $qast
                );
                $slow.push(self.IMPL-INDEX-QAST($context));
                $slow.push($value.IMPL-TO-QAST($context)) if $value;
                QAST::Op.new(:op<if>,
                  QAST::Op.new(:op<islt_i>,
                    $index.IMPL-TO-QAST($context),
                    QAST::IVal.new
                  ),
                  $slow,
                  $fast
                )
            }
        }

        elsif $!direct-pos {
            # An attribute may hold a raw VM array a metamodel role or a
            # bindattr put there, which the routine's binder mapped to a
            # List and the method call must map the same way.
            my $self-qast := nqp::istype($qast,QAST::Var)
              && $qast.scope eq 'attribute'
              ?? QAST::Op.new(:op<hllize>, $qast)
              !! $qast;

            my $direct := QAST::Op.new(:op<callmethod>,
              :name($value ?? 'ASSIGN-POS' !! 'AT-POS'),
              $self-qast,
              self.IMPL-DIRECT-INDEX-QAST($context)
            );
            $direct.push($value.IMPL-TO-QAST($context)) if $value;
            $direct.annotate('direct-pos', 1);
            QAST::Op.new(:op<hllize>, $direct)
        }
        else {
            my $op := QAST::Op.new(:op(self.IMPL-CALL-OP), :$name,
              $qast
            );
            $op.push(self.IMPL-INDEX-QAST($context))
              unless $!index.is-empty;
            $op.push($value.IMPL-TO-QAST($context))
              if $value;
            self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);
            $op
        }
    }

    method IMPL-BIND-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $operand,
                      QAST::Node $qast
    ) {
        my $op := QAST::Op.new(:op(self.IMPL-CALL-OP),
          :name(self.resolution.lexical-name),
          $operand.IMPL-TO-QAST($context)
        );
        $op.push(self.IMPL-INDEX-QAST($context))
          unless $!index.is-empty;
        $qast.named('BIND');
        $op.push($qast);
        $op
    }

    method can-be-used-with-hyper() { True }

    method IMPL-POSTFIX-HYPER-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $op := QAST::Op.new(:op<callstatic>, :name<&METAOP_HYPER_POSTFIX_ARGS>,
          $qast
        );
        $op.push($!index.IMPL-TO-QAST($context))
          unless $!index.is-empty;
        $op.push(self.resolution.IMPL-LOOKUP-QAST($context));
        $op
    }
}

# A postcircumfix hash index operator, possibly multi-dimensional.
class RakuAST::Postcircumfix::HashIndex
  is RakuAST::Postcircumfix::Index
  does RakuAST::Lookup
  does RakuAST::ParseTime
  does RakuAST::CheckTime
{
    has RakuAST::SemiList $.index;

    method new(RakuAST::SemiList :$index!, List :$colonpairs) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Postcircumfix::HashIndex,'$!index',$index);
        $obj.set-colonpairs($colonpairs);
        $obj
    }

    method can-be-bound-to() { True }
    method can-be-used-with-hyper() { True }

    method visit-children(Code $visitor) {
        $visitor($!index);
        self.visit-colonpairs($visitor);
    }

    method default-operator-properties() {
        OperatorProperties.postcircumfix('{ }')
    }

    method IMPL-RESOLVE(RakuAST::Resolver $resolver) {
        my $resolved := $resolver.resolve-lexical(self.IMPL-LEXICAL-NAME);
        self.set-resolution($resolved) if $resolved;
        Nil
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-RESOLVE($resolver)
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        self.IMPL-RESOLVE($resolver) unless self.is-resolved;
        True
    }

    method IMPL-LEXICAL-NAME() {
        self.is-multislice
          ?? '&postcircumfix:<{; }>'
          !! '&postcircumfix:<{ }>';
    }

    method IMPL-PRIMES() { 3 }

    method IMPL-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $op := QAST::Op.new(:op(self.IMPL-CALL-OP),
          :name(self.is-resolved
            ?? self.resolution.lexical-name
            !! self.IMPL-LEXICAL-NAME
          ),
          $qast
        );
        $op.push(self.IMPL-INDEX-QAST($context))
          unless $!index.is-empty;
        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);
        $op
    }

    method IMPL-BIND-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $operand,
                      QAST::Node $qast
    ) {
        my $op := QAST::Op.new(:op(self.IMPL-CALL-OP),
          :name(self.resolution.lexical-name),
          $operand.IMPL-TO-QAST($context)
        );
        $op.push(self.IMPL-INDEX-QAST($context))
          unless $!index.is-empty;
        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);

        $qast.named('BIND');
        $op.push($qast);
        $op
    }

    method IMPL-POSTFIX-HYPER-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $op := QAST::Op.new(:op<callstatic>,
          :name<&METAOP_HYPER_POSTFIX_ARGS>,
          $qast
        );
        $op.push($!index.IMPL-TO-QAST($context))
          unless $!index.is-empty;
        $op.push(self.resolution.IMPL-LOOKUP-QAST($context));
        $op
    }
}

# A postcircumfix literal hash index operator.
class RakuAST::Postcircumfix::LiteralHashIndex
  is RakuAST::Postcircumfix
  does RakuAST::Lookup
  does RakuAST::ParseTime
  does RakuAST::CheckTime
{
    has RakuAST::QuotedString $.index;
    has RakuAST::Expression   $.assignee;

    method new(
      RakuAST::QuotedString :$index!,
        RakuAST::Expression :$assignee,
                       List :$colonpairs
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Postcircumfix::LiteralHashIndex,
          '$!index', $index
        );
        nqp::bindattr($obj,RakuAST::Postcircumfix::LiteralHashIndex,
          '$!assignee', $assignee // RakuAST::Expression
        );
        $obj.set-colonpairs($colonpairs);
        $obj
    }

    method set-assignee(RakuAST::Expression $assignee) {
        nqp::bindattr(self,RakuAST::Postcircumfix::LiteralHashIndex,
          '$!assignee', $assignee
        );
    }

    method can-be-bound-to() { True }
    method can-be-used-with-hyper() { True }

    method visit-children(Code $visitor) {
        $visitor($!index);
        $visitor($!assignee) if nqp::isconcrete($!assignee);
        self.visit-colonpairs($visitor);
    }

    method default-operator-properties() {
        OperatorProperties.postcircumfix('< >')
    }

    method IMPL-RESOLVE(RakuAST::Resolver $resolver) {
        my $resolved := $resolver.resolve-lexical('&postcircumfix:<{ }>');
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

    method IMPL-PRIMES() { 3 }

    method IMPL-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $op := QAST::Op.new(:op(self.IMPL-CALL-OP),
          :name(self.resolution.lexical-name),
          $qast
        );
        $op.push($!index.IMPL-TO-QAST($context))
          unless $!index.is-empty-words;
        $op.push($!assignee.IMPL-TO-QAST($context))
          if $!assignee;
        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);
        $op
    }

    method IMPL-POSTFIX-HYPER-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $op := QAST::Op.new(:op<callstatic>,
          :name<&METAOP_HYPER_POSTFIX_ARGS>,
          $qast
        );
        $op.push($!index.IMPL-TO-QAST($context))
          unless $!index.is-empty-words;
        $op.push(self.resolution.IMPL-LOOKUP-QAST($context));
        $op
    }

    method IMPL-BIND-POSTFIX-QAST(
      RakuAST::IMPL::QASTContext $context,
             RakuAST::Expression $operand,
                      QAST::Node $qast
    ) {
        my $op := QAST::Op.new(:op(self.IMPL-CALL-OP),
          :name(self.resolution.lexical-name),
          $operand.IMPL-TO-QAST($context)
        );
        $op.push($!index.IMPL-TO-QAST($context))
          unless $!index.is-empty-words;
        self.IMPL-ADD-COLONPAIRS-TO-OP($context, $op);

        $qast.named('BIND');
        $op.push($qast);
        $op
    }
}
