# Block or statement, used in statement prefixes which can take either a
# block or a statement
role RakuAST::Blorst {
    method as-block() {
        nqp::die("RakuAST::Blorst classes must define 'as-block'. " ~ self.HOW.name(self) ~ " does not.")
    }
}

# Something that can be the target of a contextualizer.
role RakuAST::Contextualizable {}

# A label, which can be placed on a statement.
class RakuAST::Label
  is RakuAST::Node
  does RakuAST::Declaration
  does RakuAST::ImplicitLookups
  does RakuAST::Meta
{
    has str $.name;

    method new(str $name) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Label,'$!name',$name);
        $obj
    }

    method default-scope() { 'my' }
    method allowed-scopes() { self.IMPL-WRAP-LIST(self.ALLOWED-SCOPES) }
    method lexical-name() { $!name }

    method ALLOWED-SCOPES() { ['my'] }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('Label') ]
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $label-type :=
          self.get-implicit-lookups[0].resolved-value;
        my int $line;
        my str $prematch  := '';
        my str $postmatch := '';

        my $origin := self.origin;
        if nqp::isconcrete($origin) && nqp::isconcrete($origin.source) {
            my $source   := $origin.source;
            my str $orig := $source.orig;
            my int $from := $origin.from;
            my int $to   := $from + nqp::chars($!name);
            $line      := $source.line-of-pos($from);
            $prematch  := nqp::substr($orig, $from > 20 ?? $from - 20 !! 0, $from > 20 ?? 20 !! $from);
            $postmatch := nqp::substr($orig, $to, 20);
        }
        $label-type.new(:name($!name), :$line, :$prematch, :$postmatch)
    }

    method IMPL-QAST-DECL(RakuAST::IMPL::QASTContext $context) {
        my $label := self.meta-object;
        $context.ensure-sc($label);
        QAST::Var.new(:name($!name), :scope<lexical>, :decl<static>,
          :value($label)
        )
    }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context, Mu :$rvalue) {
        my $label := self.meta-object;
        $context.ensure-sc($label);
        QAST::WVal.new(:value($label))
    }
}

# Everything that can appear at statement level does RakuAST::Statement.
class RakuAST::Statement
  is RakuAST::Node
  does RakuAST::Blorst
{
    has Mu  $.labels;
    has int $.trace;
    has int $.statement-id;

    # this attribute is only for collecting doc blocks in the Raku grammar
    # so that they can be inserted into the appropriate statement list at
    # the appropriate time.  It has no meaning anywhere else.
    has Mu $!doc-blocks;

    method set-labels(List $labels) {
        nqp::bindattr(self,RakuAST::Statement,'$!labels',
          $labels ?? self.IMPL-UNWRAP-LIST($labels) !! []);
        Nil
    }
    method add-label(RakuAST::Label $label) {
        nqp::push($!labels,$label);
        Nil
    }
    method labels() { self.IMPL-WRAP-LIST($!labels) }

    # Attach any collected RakuDoc blocks that this statement owns: those
    # parsed after the enclosing statement list started and before this
    # statement started.  Statement actions run innermost first, so blocks
    # parsed before an outer statement must be left for that statement
    # rather than claimed by the first statement completed inside it.
    method attach-doc-blocks() {
        my @collected := $*DOC-BLOCKS-COLLECTED;

        if nqp::elems(@collected) {
            my $list-mark := $*STATEMENT-LIST-MARK;
            my $my-id     := self.statement-id;
            my @mine;
            my @keep;
            for @collected {
                my $mark := nqp::atpos($_,0);
                $mark >= $list-mark && $mark < $my-id
                  ?? nqp::push(@mine,nqp::atpos($_, 1))
                  !! nqp::push(@keep,$_);
            }
            if nqp::elems(@mine) {
                nqp::bindattr(self,RakuAST::Statement,'$!doc-blocks',@mine);
                $*DOC-BLOCKS-COLLECTED := @keep;
            }
        }
    }

    # Hand back any claimed doc blocks.  Used when this statement was
    # parsed outside of any statement list, as in the argument of a
    # statement prefix, where claimed blocks would never reach one.
    method take-doc-blocks() {
        my $blocks := $!doc-blocks;
        nqp::bindattr(self,RakuAST::Statement,'$!doc-blocks',nqp::null);
        $blocks
    }

    # Add any RakuDoc blocks attached to this statement to the given
    # statementlisty object, and add the statement itself to it as well.
    method add-to-statements($statements) {
        if $!doc-blocks {
            for $!doc-blocks {
                $statements.add-doc-block($_);
            }
        }
        $statements.add-statement(self);
        Nil
    }

    method set-statement-id(int $statement-id) {
        nqp::bindattr_i(self,RakuAST::Statement,'$!statement-id',$statement-id);
    }

    method set-trace(Bool $trace) {
        nqp::bindattr_i(self,RakuAST::Statement,'$!trace',$trace ?? 1 !! 0);
    }

    method visit-labels(Code $visitor) {
        for $!labels {
            $visitor($_);
        }
        Nil
    }

    method IMPL-DISCARD-RESULT() { False }

    method IMPL-WRAP-WHEN-OR-DEFAULT(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {

        QAST::Op.new(:op<handle>,
          QAST::Op.new(:op<call>, :name<&succeed>, $qast),
          'PROCEED',
          QAST::Op.new(:op<getpayload>,
            QAST::Op.new(:op<exception>)
          )
        )
    }

    method as-block() {
        RakuAST::Block.new(
          :body(RakuAST::Blockoid.new(RakuAST::StatementList.new(self)))
        )
    }
}

# Some nodes cause their child nodes to gain an implicit, or even required,
# topic. They can supply a callback to do that during resolution.
role RakuAST::ImplicitBlockSemanticsProvider {
    method apply-implicit-block-semantics(:$resolver, :$context) { ... }
}

role RakuAST::ForLoopImplementation {
    method IMPL-FOR-QAST(
      RakuAST::IMPL::QASTContext $context,
                             str $mode,
                             str $after-mode,
                              Mu $source-qast,
                              Mu $body-qast,
                  RakuAST::Label $label?
    ) {
        # TODO various optimized forms are possible here
        self.IMPL-TO-QAST-GENERAL(
          $context, $mode, $after-mode, $source-qast, $body-qast,
          $label // RakuAST::Label
        )
    }

    # Strip parentheses that are pure syntactic grouping around a single
    # expression, returning the expression inside.
    method IMPL-UNWRAP-RANGE-EXPRESSION(Mu $node) {
        my $expr := $node;
        nqp::while(
          nqp::istype($expr,RakuAST::Circumfix::Parentheses)
            && nqp::iseq_i(
                 nqp::elems(my @statements := $expr.semilist.STATEMENTS),
                 1
               )
            && nqp::istype(
                 (my $next := nqp::atpos(@statements,0)),
                 RakuAST::Statement::Expression
               ),
          ($expr := $next.expression)
        );
        $expr
    }

    # The operator node of a for source that is shaped like an integer
    # range: an infix range constructor, an infix sequence constructor
    # with two operands, a ^ prefix, or an argument-less reverse method
    # call on any of them. Returns Nil for any other shape.
    method IMPL-RANGE-FOR-OPERATOR(Mu $source) {
        my $expr := self.IMPL-UNWRAP-RANGE-EXPRESSION($source);

        if nqp::istype($expr,RakuAST::ApplyPostfix)
          && nqp::istype((my $postfix := $expr.postfix),RakuAST::Call::Method)
          && $postfix.name.canonicalize eq 'reverse'
          && !(nqp::isconcrete($postfix.arglist) && $postfix.arglist.arity) {
            $expr := self.IMPL-UNWRAP-RANGE-EXPRESSION($expr.operand);
        }

        if nqp::istype($expr,RakuAST::ApplyInfix)
          && nqp::istype((my $infix := $expr.infix),RakuAST::Infix) {
            my constant RANGEOPS := nqp::hash(
              '..', 0, '..^', 0, '^..', 0, '^..^', 0
            );
            nqp::existskey(RANGEOPS,$infix.operator)
              ?? $infix
              !! Nil
        }
        elsif nqp::istype($expr,RakuAST::ApplyListInfix)
          && nqp::istype((my $linfix := $expr.infix),RakuAST::Infix)
          && $linfix.operator eq '...' {
            nqp::iseq_i(nqp::elems(self.IMPL-UNWRAP-LIST($expr.operands)),2)
              ?? $linfix
              !! Nil
        }
        elsif nqp::istype($expr, RakuAST::ApplyPrefix)
          && nqp::istype((my $prefix := $expr.prefix),RakuAST::Prefix)
          && $prefix.operator eq '^' {
            $prefix
        }
        else {
            Nil
        }
    }

    # QAST for one bound of a lowered range loop: an integer known at
    # compile time, or a native int variable, with the exclusivity
    # adjustment folded in. Returns Mu for a bound that cannot be turned
    # into a native int without changing behaviour. Compile-time values
    # stay within 32 bits so the loop's native arithmetic cannot overflow.
    method IMPL-RANGE-BOUND-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $node,
                             int $extra
    ) {
        if $node.has-compile-time-value {
            my $value := nqp::decont($node.maybe-compile-time-value);
            if nqp::istype($value,Int) && nqp::isconcrete($value) {
                my num $test := nqp::tonum_I($value) + $extra;
                $test > -2147483648e0 && $test < 2147483647e0
                  ?? QAST::IVal.new(
                       :value(nqp::add_i(nqp::unbox_i($value),$extra))
                     )
                  !! Mu
            }
            else {
                Mu
            }
        }
        elsif nqp::istype($node,RakuAST::Var::Lexical)
          && $node.is-resolved
          && nqp::objprimspec($node.return-type) == 1 {
            my $qast := $node.IMPL-TO-QAST($context);
            $extra
              ?? QAST::Op.new(:op<add_i>, :returns(int),
                   $qast,
                   QAST::IVal.new(:value($extra))
                 )
              !! $qast
        }
        else {
            Mu
        }
    }

    # Whether a sequence bound is a plain Int and nothing more derived.
    method IMPL-SEQUENCE-BOUND-IS-INT(Mu $node) {
        $node.has-compile-time-value
          && nqp::eqaddr(nqp::decont($node.maybe-compile-time-value).WHAT,Int)
    }

    # The native counting loop for a sunk statement-level `for` over an
    # integer range or sequence, the counterpart of the legacy
    # optimizer's for-range rewrite, which also lowers a stepped list
    # start while this declines it. Steps a native int from start to
    # end and calls the body with it, never building the Range or Seq
    # or its iterator. Returns Mu when a bound disqualifies; the caller
    # then falls back to the iterator form. The caller has already verified
    # the operator is the CORE one via the optimize pass and that the body
    # is a simple one-argument block with no phasers.
    method IMPL-TO-QAST-RANGE(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $source,
                              Mu  $body-qast,
                              Mu  $Nil,
                                 :$flatten-body
    ) {
        my $expr := self.IMPL-UNWRAP-RANGE-EXPRESSION($source);
        my int $reverse;

        if nqp::istype($expr,RakuAST::ApplyPostfix)
          && nqp::istype((my $postfix := $expr.postfix),RakuAST::Call::Method)
          && $postfix.name.canonicalize eq 'reverse'
            && !(nqp::isconcrete($postfix.arglist) && $postfix.arglist.arity) {
            $reverse := 1;
            $expr := self.IMPL-UNWRAP-RANGE-EXPRESSION($expr.operand);
        }

        my $start-node;
        my $end-node;
        my int $start-extra;
        my int $end-extra;
        my int $sequence;
        if nqp::istype($expr,RakuAST::ApplyInfix)
          && nqp::istype((my $infix := $expr.infix),RakuAST::Infix) {
            my str $op := $infix.operator;
            return Mu
              unless $op eq '..' || $op eq '..^' || $op eq '^..' || $op eq '^..^';
            $start-node  := $expr.left;
            $start-extra :=  1 if $op eq '^..' || $op eq '^..^';
            $end-extra   := -1 if $op eq '..^' || $op eq '^..^';
            $end-node    := $expr.right;
        }
        elsif nqp::istype($expr,RakuAST::ApplyListInfix)
          && nqp::istype((my $linfix := $expr.infix),RakuAST::Infix)
          && $linfix.operator eq '...' {

            my @operands := self.IMPL-UNWRAP-LIST($expr.operands);
            return Mu unless nqp::elems(@operands) == 2;

            $sequence   := 1;
            $start-node := nqp::atpos(@operands,0);
            $end-node   := nqp::atpos(@operands,1);
        }
        elsif nqp::istype($expr,RakuAST::ApplyPrefix)
          && nqp::istype((my $prefix := $expr.prefix),RakuAST::Prefix)
          && $prefix.operator eq '^' {
            $end-node  := $expr.operand;
            $end-extra := -1;
        }
        else {
            return Mu;
        }

        my $start-qast := $start-node
          ?? self.IMPL-RANGE-BOUND-QAST($context, $start-node, $start-extra)
          !! QAST::IVal.new;
        return Mu if nqp::eqaddr($start-qast,Mu);

        my $end-qast :=
          self.IMPL-RANGE-BOUND-QAST($context, $end-node, $end-extra);
        return Mu if nqp::eqaddr($end-qast,Mu);

        my int $step := 1;
        if $sequence {
            # A sequence counts toward its endpoint from either side, so
            # the direction is part of its meaning and both bounds must
            # be known to pick it. A variable bound keeps the iterator
            # form. So does an Int subtype: a sequence walks its
            # endpoints with .succ, so a Bool, an enum, or an allomorph
            # yields elements of its own type and steps by its own
            # succession.

            return Mu unless nqp::istype($start-qast,QAST::IVal)
              && nqp::istype($end-qast,QAST::IVal)
              && self.IMPL-SEQUENCE-BOUND-IS-INT($start-node)
              && self.IMPL-SEQUENCE-BOUND-IS-INT($end-node);
            $step := -1 if $start-qast.value > $end-qast.value;
        }

        if $reverse {
            my $swap    := $start-qast;
            $start-qast := $end-qast;
            $end-qast   := $swap;
            $step       := -$step;
        }

        # Bind the iteration and end values into native int temporaries,
        # and the body closure into a temporary. The iteration value
        # starts one step early because the loop condition steps it.
        my $it-name     := QAST::Node.unique('range_it');
        my $last-name   := QAST::Node.unique('range_last');
        my $callee-name := QAST::Node.unique('range_callee');
        my $bind-it := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($it-name), :scope<local>, :decl<var>,
            :returns(int)
          ),
          nqp::istype($start-qast,QAST::IVal)
            ?? QAST::IVal.new(:value($start-qast.value - $step))
            !! QAST::Op.new(:op<sub_i>, :returns(int),
                 $start-qast,
                 QAST::IVal.new(:value($step))
               )
        );
        my $bind-last := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($last-name), :scope<local>, :decl<var>,
            :returns(int)
          ),
          $end-qast
        );

        my int $flatten := nqp::isconcrete($flatten-body);
        my $bind-callee;
        $bind-callee := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($callee-name), :scope<local>, :decl<var>),
          $body-qast
        ) unless $flatten;

        # Step the iteration value and run the body with it while it is
        # on the start side of the end value: inline when the body
        # flattens, as a call otherwise.
        my $body-run := $flatten
          ?? $flatten-body.IMPL-QAST-FLATTENED-WITH-ARG(
               $context,
               QAST::Var.new(:name($it-name), :scope<local>, :returns(int))
             )
          !! QAST::Op.new(:op<call>,
               QAST::Var.new(:name($callee-name), :scope<local>),
               QAST::Var.new(:name($it-name), :scope<local>, :returns(int))
             );

        my $loop := QAST::Op.new(:op<while>,
          QAST::Op.new(:op($step < 0 ?? 'isge_i' !! 'isle_i'),
            QAST::Op.new(:op<bind>,
              QAST::Var.new(:name($it-name), :scope<local>, :returns(int)),
              QAST::Op.new(:op<add_i>, :returns(int),
                QAST::Var.new(:name($it-name), :scope<local>, :returns(int)),
                QAST::IVal.new(:value($step))
              )
            ),
            QAST::Var.new(:name($last-name), :scope<local>, :returns(int))
          ),
          $body-run
        );

        $context.ensure-sc($Nil);
        my $stmts := QAST::Stmts.new( $bind-it, $bind-last );
        $stmts.push($bind-callee) unless $flatten;
        $stmts.push($loop);
        $stmts.push(QAST::WVal.new(:value($Nil)));
        self.IMPL-SET-NODE($stmts, :key)
    }

    # Whether a sunk statement-level for loop with the given body can
    # compile to the direct iterator-driven form. The body must be known
    # to take exactly one argument and have no loop phasers, which only
    # the map-driven form runs.
    method IMPL-CAN-USE-STATEMENT-FORM(RakuAST::Code $body) {
        my $count := nqp::getattr(
          nqp::getattr($body.meta-object,Code,'$!signature'),
          Signature, '$!count'
        );

        # A slurpy positional or capture parameter makes the count a boxed
        # Inf, and NQP's == compares as integers.
        nqp::istype($count,Int)
          && nqp::isconcrete($count)
          && $count == 1
          && !$body.has-loop-phasers
    }

    # The iterator-driven form for a sunk statement-level `for` loop.
    # This drives the source's iterator directly rather than calling its
    # `map` method, so a user-supplied `map` override never sees the
    # loop. It only applies when the body takes exactly one argument and
    # has no loop phasers, matching the legacy p6forstmt op.
    method IMPL-TO-QAST-STATEMENT(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $source-qast,
                              Mu  $body-qast,
                  RakuAST::Label  $label,
                              Mu  $IterationEnd,
                              Mu  $Nil,
                                 :$flatten-body
    ) {
        # Bind the source into a temporary.
        my $for-target-name := QAST::Node.unique('for_target');
        my $bind-target := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($for-target-name), :scope<local>, :decl<var>),
            $source-qast
        );

        # Get the iterator. A source in a container iterates as a single
        # item, except a Slip, which flattens. Wrapping it with
        # `infix:<,>` gives both.
        my $iterator-name := QAST::Node.unique('for_iterator');
        my $bind-iterator := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($iterator-name), :scope<local>, :decl<var>),
          QAST::Op.new(:op<callmethod>, :name<iterator>,
            QAST::Op.new(:op<if>,
              QAST::Op.new(:op<iscont>,
                QAST::Var.new(:name($for-target-name),:scope<local>)
              ),
              QAST::Op.new(:op<callstatic>, :name('&infix:<,>'),
                QAST::Var.new(:name($for-target-name), :scope<local>)
              ),
              QAST::Var.new(:name($for-target-name), :scope<local>)
            )
          )
        );

        $context.ensure-sc($IterationEnd);
        my $iteration-end-name := QAST::Node.unique('for_iterationend');
        my $bind-iteration-end := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($iteration-end-name), :scope<local>, :decl<var>),
          QAST::WVal.new(:value($IterationEnd))
        );

        # Bind the underlying VM code ref of the body so each iteration
        # invokes it without going through the code object. A flattened
        # body runs inline instead, with the pulled value bound to its
        # argument declaration.
        my int $flatten := nqp::isconcrete($flatten-body);
        my $block-name  := QAST::Node.unique('for_block');
        my $bind-block;
        $bind-block := QAST::Op.new(:op<bind>,
          QAST::Var.new( :name($block-name), :scope<local>, :decl<var>),
          QAST::Op.new(:op<getattr>,
            $body-qast,
            QAST::WVal.new(:value(Code)),
            QAST::SVal.new(:value('$!do'))
          )
        ) unless $flatten;

        # Pull values until IterationEnd, running the body with each one.
        my $iter-val-name := QAST::Node.unique('for_iterval');
        my $body-run := $flatten
          ?? $flatten-body.IMPL-QAST-FLATTENED-WITH-ARG(
               $context,
               QAST::Var.new(:name($iter-val-name), :scope<local>)
             )
          !! QAST::Op.new(:op<call>,
               QAST::Var.new(:name($block-name), :scope<local>),
               QAST::Var.new(:name($iter-val-name), :scope<local>)
             );

        my $loop := QAST::Op.new(:op<until>,
          QAST::Op.new(:op<eqaddr>,
            QAST::Op.new(:op<decont>,
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:name($iter-val-name), :scope<local>, :decl<var>),
                QAST::Op.new(:op<callmethod>, :name<pull-one>,
                  QAST::Var.new(:name($iterator-name), :scope<local>)
                )
              )
            ),
            QAST::Var.new(:name($iteration-end-name), :scope<local>)
          ),
          $body-run
        );

        if $label {
            my $label-qast := $label.IMPL-LOOKUP-QAST($context);
            $label-qast.named('label');
            $loop.push($label-qast);
        }

        $context.ensure-sc($Nil);
        my $stmts := QAST::Stmts.new(
          $bind-target, $bind-iterator, $bind-iteration-end
        );
        $stmts.push($bind-block) unless $flatten;
        $stmts.push($loop);
        $stmts.push(QAST::WVal.new(:value($Nil)));
        self.IMPL-SET-NODE($stmts, :key)
    }

    # The most general, least optimized, form for a `for` loop, which
    # delegates to `map`.
    method IMPL-TO-QAST-GENERAL(
      RakuAST::IMPL::QASTContext $context,
                             str $mode,
                             str $after-mode,
                              Mu $source-qast,
                              Mu $body-qast,
                  RakuAST::Label $label
    ) {
        # Bind the source into a temporary.
        my $for-list-name := QAST::Node.unique('for-list');
        my $bind-source := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($for-list-name), :scope<local>, :decl<var>),
          $source-qast
        );

        # Produce the map call. A source in a container iterates as a single
        # item, except a Slip, which flattens. Wrapping it with `infix:<,>`
        # gives both: `($x,)` is one element for an ordinary value and the
        # flattened elements for a Slip.
        my $map-call := QAST::Op.new(:op<if>,
          QAST::Op.new(:op<iscont>,
            QAST::Var.new(:name($for-list-name), :scope<local>)
          ),
          QAST::Op.new(:op<callmethod>, :name<map>,
            QAST::Op.new(:op<callstatic>, :name('&infix:<,>'),
              QAST::Var.new(:name($for-list-name), :scope<local>)
            ),
            $body-qast
          ),
          QAST::Op.new(:op<callmethod>, :name<map>,
            QAST::Op.new(:op<callmethod>, :name($mode),
              QAST::Var.new( :name($for-list-name), :scope<local>)
            ),
            $body-qast
          )
        );

        if $label {
            my $label-qast := $label.IMPL-LOOKUP-QAST($context);
            $label-qast.named('label');
            nqp::atpos($map-call,1).push($label-qast);
            nqp::atpos($map-call,2).push($label-qast);
        }

        # Apply after mode to the map result, and we're done.
        self.IMPL-SET-NODE(
          QAST::Stmts.new(
            $bind-source,
            QAST::Op.new(:op<callmethod>, :name($after-mode), $map-call)
          ),
          :key
        )
    }
}

# A list of statements, often appearing as the body of a block.
class RakuAST::StatementList
  is RakuAST::Node
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitLookups
  does RakuAST::CheckTime
{
    has List $!statements;
    has int $!is-sunk;
    has Mu   $.code-statements;  # internal only: actual code statements
    has Mu   $!origin-comp-unit; # internal only: set by Cool.AST, see below

    # A statement list handed out by Cool.AST was already begun as part of
    # its parse's compilation unit, so begin-time state that lives on that
    # unit's mainline scope (an implicit proto, require's symbol captures)
    # is not part of the statement list itself. Cool.AST records the unit
    # here so EVAL can compile it rather than wrap the statement list in a
    # fresh unit whose mainline lacks that state.
    method IMPL-SET-ORIGIN-COMP-UNIT(Mu $comp-unit) {
        nqp::bindattr(self, RakuAST::StatementList, '$!origin-comp-unit',
          $comp-unit);
    }
    method IMPL-ORIGIN-COMP-UNIT() { nqp::ifnull($!origin-comp-unit, Mu) }

    method new(*@statements, Bool :$trace) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::StatementList,'$!statements',@statements);

        # make sure any code statements are known in the internal code-only list
        my @code;
        nqp::bindattr($obj,RakuAST::StatementList,'$!code-statements',@code);

        my int $n := nqp::elems(@statements);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::unless(
            nqp::istype(
              (my $node := nqp::atpos(@statements,$i)),
              RakuAST::Doc::Block
            ),
            nqp::push(@code,$node)
          )
        );
        $obj
    }

    method add-doc-block(RakuAST::Doc::Block $doc-block) {
        nqp::push($!statements,$doc-block);
    }
    method insert-doc-block(int $i,RakuAST::Node $block) {
        nqp::splice($!statements,nqp::list($block),$i,0);
    }
    method add-statement(RakuAST::Statement $statement) {
        nqp::push(     $!statements, $statement);
        nqp::push($!code-statements, $statement);
    }
    method unshift-statement(RakuAST::Statement $statement) {
        nqp::unshift(     $!statements, $statement);
        nqp::unshift($!code-statements, $statement);
    }
    method insert-statement(int $i, RakuAST::Statement $statement) {
        my $statements := $!statements;

        nqp::die(
          "Cannot insert a statement at $i in a list of "
            ~ nqp::elems($statements)
            ~ " statements"
        ) if $i < 0 || $i > nqp::elems($statements);

        if nqp::istype($statement,RakuAST::Doc::Block) {
            my int $code;
            my int $j := -1;
            nqp::while(
              nqp::islt_i(++$j,$i),
              nqp::unless(
                nqp::istype(nqp::atpos($statements,$j),RakuAST::Doc::Block),
                ++$code
              )
            );
            nqp::splice($!code-statements,nqp::list($statement),$code,0);
        }
        nqp::splice($statements,nqp::list($statement),$i,0);
    }
    method statements() { self.IMPL-WRAP-LIST($!statements) }

    method first-statement() { nqp::atpos($!statements,0) }

    # Return whether there are any whenevers
    method any-whenevers(--> Bool) {
        my $statements := $!statements;

        my int $n := nqp::elems($statements);
        my int $i;
        nqp::until(
          nqp::iseq_i($i,$n)
            || nqp::istype(
                 (my $node := nqp::atpos($statements,$i)),
                 RakuAST::Statement::Whenever
               )
            || (nqp::istype($node,RakuAST::Block) && $node.any-whenevers),
          ++$i
        );

        nqp::isne_i($i,$n)
    }

    # Return whether there is a single whenever and it's the last one
    method single-last-whenever() {
        if nqp::isconcrete(self) {
            my int $i := +$!statements;
            if $i {
                my $last := $!statements[--$i];
                if nqp::istype($last,RakuAST::Statement::Whenever) {
                    return False                      # embedded whenevers
                      if $last.body.any-whenevers;

                    while $i-- {
                        return False if nqp::istype(  # found another here!
                          $!statements[$i],
                          RakuAST::Statement::Whenever
                        );
                    }
                    return True;                      # no other found
                }
            }
        }
        False
    }

    method set-STATEMENTS($statements) {
        nqp::bindattr(self,RakuAST::StatementList,'$!statements',$statements);
    }
    method STATEMENTS() { $!statements }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my int $catch-seen;
        my int $control-seen;
        for $!code-statements {
            if nqp::istype($_,RakuAST::Statement::Catch) {
                $catch-seen
                  ?? self.add-sorry(
                       $resolver.build-exception('X::Phaser::Multiple',
                         :block<CATCH>
                       )
                     )
                  !! ($catch-seen := 1);
            }
            elsif nqp::istype($_,RakuAST::Statement::Control) {
                $control-seen
                  ?? self.add-sorry(
                      $resolver.build-exception('X::Phaser::Multiple',
                        :block<CONTROL>
                      )
                    )
                  !! ($control-seen := 1)
            }
        }
        True
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Nil'),
        ]
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context, :$immediate) {
        my $qast := self.IMPL-SET-NODE(QAST::Stmts.new, :key);
        my @code := $!code-statements;
        my $comp := nqp::not_i(try $*CU.precompilation-mode);
        my $Nil  := nqp::atpos(self.get-implicit-lookups,0);

        for @code {
            my $stmt-qast := $_.IMPL-TO-QAST($context);

            if nqp::isconcrete(my $origin := $_.origin) {
                $stmt-qast := QAST::Stmt.new(
                  :node($origin.as-match),
                  $stmt-qast
                ) if $origin.is-key;

                if $comp && $_.trace {
                    my $source   := $origin.source;
                    my int $from := $origin.from;
                    my int $to   := $origin.to;
                    my $code     := nqp::substr($source.orig,$from,$to - $from);

                    if $code ne 'use trace' {
                        my $id   := $_.statement-id;
                        my $file := $source.original-file;
                        my $line := $source.original-line($from);
                        $qast.push(
                          QAST::Op.new(:op<callmethod>, :name<note>,
                            QAST::WVal.new(:value(RakuAST::Node)),
                            QAST::SVal.new(
                              :value("$id ($file line $line)\n$code")
                            )
                          )
                        );
                    }
                }
            }

            # CATCH and CONTROL block should really always be put at
            # the start of scopes, but aren't in some cases because
            # they need to refer to variables.  In other cases people
            # would put CATCH/CONTROL blocks at the end of a scope,
            # which would then interfere with return values.  Since
            # the QAST of CATCH/CONTROL blocks can live anywhere in
            # the scope, move them to the start so at least we can be
            # sure they won't interfere with any return value.
            nqp::istype($_,RakuAST::Statement::Catch)
              || nqp::istype($_,RakuAST::Statement::Control)
              ?? $qast.unshift($stmt-qast)
              !! $qast.push($stmt-qast);
        }

        my sub Nillify() {
            $qast.push($Nil.IMPL-TO-QAST($context));
        }

        if nqp::elems(@code) {
            my $last-node := nqp::atpos(@code,-1);
            if $!is-sunk || $last-node.IMPL-DISCARD-RESULT {
                Nillify();
            }
            else {
                my int $i := nqp::elems(@code) - 1;
                nqp::while(
                  nqp::isge_i($i,0)
                    && nqp::istype($last-node,RakuAST::Statement::Empty),
                  nqp::stmts(
                    $qast.pop,
                    $last-node := nqp::atpos(@code,--$i)
                  )
                );

                if nqp::isge_i($i,0) {
                    my $last := nqp::atpos($qast,-1);
                    $last.final(1);
                    $qast.returns($last.returns);
                }
                else {
                    Nillify();
                }
            }
        }
        else {
            Nillify();
        }
        $qast
    }

    method propagate-sink(Bool $is-sunk, Bool :$has-block-parent) {
        # Sink all statements, with the possible exception of the last one
        # (only if we are not sunk).
        my @code  := $!code-statements;
        my int $n := nqp::elems(@code);
        my int $i      := -1;

        if $is-sunk {
            nqp::if(
              $has-block-parent,
              nqp::while(
                nqp::islt_i(++$i,$n),
                nqp::stmts(
                  (my $node := nqp::atpos(@code,$i)).apply-sink(True),
                  nqp::if(
                    nqp::istype($node,RakuAST::BlockStatementSensitive),
                    $node.mark-block-statement
                  )
                )
              ),
              nqp::while(
                nqp::islt_i(++$i,$n),
                nqp::atpos(@code,$i).apply-sink(True)
              )
            );
        }
        else {
            my int $last := $n - 1;
            nqp::if(
              $has-block-parent,
              nqp::while(
                nqp::islt_i(++$i,$n),
                nqp::stmts(
                  (my $node := nqp::atpos(@code,$i)).apply-sink(
                    $i != $last
                  ),
                  nqp::if(
                    nqp::istype($node,RakuAST::BlockStatementSensitive),
                    $node.mark-block-statement
                  )
                )
              ),
              nqp::while(
                nqp::islt_i(++$i,$n),
                nqp::atpos(@code,$i).apply-sink($i != $last)
              )
            );
        }
        nqp::bindattr_i(self,RakuAST::StatementList,
          '$!is-sunk',$is-sunk ?? 1 !! 0
        );
        Nil
    }

    method visit-children(Code $visitor) {
        for $!statements {
            $visitor($_);
        }
    }

    method is-empty(--> Bool) {
        nqp::not_i(nqp::elems(self.code-statements))
    }

    method has-compile-time-value(--> Bool) {
        nqp::elems($!statements) == 1
          && nqp::istype(
               (my $statement := nqp::atpos($!statements,0)),
               RakuAST::Statement::Expression
             )
          && $statement.has-compile-time-value
    }

    method maybe-compile-time-value() {
        nqp::atpos($!statements,0).maybe-compile-time-value
    }

    method IMPL-SINGLE-EXPRESSION {
        nqp::elems($!code-statements) == 1
          && nqp::istype(
               (my $statement := nqp::atpos($!code-statements,0)),
               RakuAST::Statement::Expression
             )
          ?? $statement
          !! nqp::null
    }

    # The expressions of the statements when each is an expression statement
    # without a modifier, or null.
    method IMPL-PLAIN-EXPRESSIONS() {
        my @expressions;

        my $statements := $!statements;
        my int $n := nqp::elems($statements);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n)
            && nqp::istype(
                 (my $stmt := nqp::atpos($statements,$i)),
                 RakuAST::Statement::Expression
               )
            && $stmt.is-plain,
          nqp::push(@expressions,$stmt.expression)
        );

        nqp::iseq_i($i,$n)
          ?? @expressions    # completed ok
          !! nqp::null       # alas, something not right type or not plain
    }

    method IMPL-CAN-INTERPRET() {
        my @code := self.code-statements;
        my int $n := nqp::elems(@code);
        my int $i := -1;

        nqp::while(
          nqp::islt_i(++$i,$n)
            && nqp::atpos(@code,$i).IMPL-CAN-INTERPRET,
          nqp::null
        );

        nqp::iseq_i($i,$n)
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        my $result;
        my @code := self.code-statements;

        my int $n := nqp::elems(@code);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          ($result := nqp::atpos(@code,$i).IMPL-INTERPRET($ctx))
        );
        $!is-sunk
          || !@code
          || nqp::atpos(@code,-1).IMPL-DISCARD-RESULT
            ?? nqp::atpos(self.get-implicit-lookups,0).compile-time-value
            !! $result
    }
}

# A semilist is a semicolon-separted list of statements, but used for the
# purpose of multi-dimensional array and hash indexing.
class RakuAST::SemiList
  is RakuAST::StatementList
{
    method propagate-sink(Bool $is-sunk, Bool :$has-block-parent) {
        # Sink all statements only if the whole list is sunk
        # If not, we're gonna need all values as they are used for
        # creating an indexing list.
        my @code  := self.code-statements;
        my int $n := nqp::elems(@code);
        my int $i := -1;

        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::atpos(@code,$i).apply-sink($is-sunk)
        );
        nqp::bindattr_i(self,RakuAST::StatementList,
          '$!is-sunk', $is-sunk ?? 1 !! 0
        );
        Nil
    }

    # Tries to get a literal value for a quoted string. If that is not
    # possible, returns Nil.
    method literal-value() {
        self.IMPL-SINGLE-EXPRESSION
          && self.IMPL-CAN-INTERPRET
          ?? self.IMPL-INTERPRET(RakuAST::IMPL::InterpContext.new)
          !! Nil
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Var::Lexical.new('&infix:<,>') ]
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my @code := self.code-statements;
        my int $n := nqp::elems(@code);

        if $n == 0 && $*COMPILING_CORE_SETTING {
            my $list := nqp::create(List);
            $context.ensure-sc($list);
            QAST::WVal.new(:value($list));
        }
        elsif $n == 1 {
            nqp::atpos(@code,0).IMPL-TO-QAST($context)
        }
        else {
            my $comma := nqp::atpos(self.get-implicit-lookups,0);
            my $name := $comma.is-resolved
              ?? $comma.resolution.lexical-name
              !! '&infix:<,>';
            my $qast := QAST::Op.new(:op<call>, :$name);

            my int $i := -1;
            nqp::while(
              nqp::islt_i(++$i,$n),
              $qast.push(nqp::atpos(@code,$i).IMPL-TO-QAST($context))
            );
            $qast
        }
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        my @code := self.code-statements;
        my int $n := nqp::elems(@code);

        if $n == 1 {
            nqp::atpos(@code, 0).IMPL-INTERPRET($ctx)
        }
        else {
            my @list;
            my int $n := nqp::elems(@code);
            my int $i := -1;
            nqp::while(
              nqp::islt_i(++$i,$n),
              nqp::push(@list,nqp::atpos(@code,$i).IMPL-INTERPRET($ctx))
            );
            self.IMPL-WRAP-LIST(@list)
        }
    }
}

# A statement sequence is a semicolon-separated list of statements, used as
# the target for a contextualizer. Like a normal statement list, it puts all
# but its last statement in sink context and evaluates to the value of the
# final statement. However, if empty it evaluates instead to an empty list.
class RakuAST::StatementSequence
  is RakuAST::StatementList
  does RakuAST::Contextualizable
{
    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Var::Lexical.new('&infix:<,>') ]
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my @code := self.code-statements;
        my sub no-node-qast() {
            QAST::Op.new(:op<call>, :name(
              nqp::atpos(self.get-implicit-lookups,0).resolution.lexical-name
            ))
        }

        my int $n := nqp::elems(@code);
        if $n == 1 {
            nqp::istype(
              (my $node := nqp::atpos(@code,0)),RakuAST::Statement::Empty
            ) ?? no-node-qast()
              !! $node.IMPL-TO-QAST($context)
        }
        elsif $n {
            my $qast := self.IMPL-SET-NODE(QAST::Stmts.new, :key);
            my int $i := -1;

            nqp::while(
              nqp::islt_i(++$i,$n),
              nqp::unless(
                nqp::istype(
                  (my $node := nqp::atpos(@code,$i)),RakuAST::Statement::Empty
                ),
                $qast.push($node.IMPL-TO-QAST($context))
              )
            );

            # If all just empty statement, produce the no-node-qast
            nqp::elems($qast)
              ?? $qast
              !! no-node-qast()
        }
        else {
            no-node-qast()
        }
    }

    # Mirror IMPL-TO-QAST rather than inherit StatementList's sink-value
    # logic, which reaches a second implicit lookup this node does not have.
    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        my @code := self.code-statements;
        my sub no-node-value() {
            nqp::atpos(self.get-implicit-lookups,0).resolved-value()()
        }

        my int $n := nqp::elems(@code);
        if $n == 1 {
            nqp::istype(
              (my $node := nqp::atpos(@code,0)),RakuAST::Statement::Empty
            ) ?? no-node-value()
              !! $node.IMPL-INTERPRET($ctx)
        }
        elsif $n {
            my $result := nqp::null;
            my int $i := -1;

            nqp::while(
              nqp::islt_i(++$i,$n),
              nqp::unless(
                nqp::istype(
                  (my $node := nqp::atpos(@code,$i)),RakuAST::Statement::Empty
                ),
                $result := $node.IMPL-INTERPRET($ctx)
              )
            );

            # If all just empty statement, produce the no-node-value
            nqp::ifnull($result,no-node-value())
        }
        else {
            no-node-value()
        }
    }
}

# Done by all classes that always produce Nil
role RakuAST::ProducesNil
  does RakuAST::ImplicitLookups
{
    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('Nil') ]
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        self.get-implicit-lookups[0].IMPL-TO-QAST($context)
    }
}

# Any empty statement. Retained because it can have a semantic effect (for
# example, in block vs. hash distinction with a leading `;`).
class RakuAST::Statement::Empty
  is RakuAST::Statement
  does RakuAST::ProducesNil
{
    method new(List :$labels) {
        my $obj := nqp::create(self);
        $obj.set-labels($labels);
        $obj
    }

    method visit-children(Code $visitor) {
        self.visit-labels($visitor);
    }
}

# A statement that adds traits to the package or routine it is in, such as
# `also is Foo`.
class RakuAST::Statement::Also
  is RakuAST::Statement
  does RakuAST::ProducesNil
  does RakuAST::TraitTarget
  does RakuAST::ParseTime
  does RakuAST::BeginTime
  does RakuAST::CheckTime
{
    has RakuAST::TraitTarget $!target;

    method new(List :$traits, List :$labels) {
        my $obj := nqp::create(self);
        $obj.set-traits($traits) if $traits;
        $obj.set-labels($labels);
        $obj
    }

    method visit-children(Code $visitor) {
        self.visit-labels($visitor);
        self.visit-traits($visitor);
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr(self,RakuAST::Statement::Also,
          '$!target',$resolver.find-attach-target('also')
        );
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $!target
          ?? self.apply-traits($resolver, $context, $!target)
          !! self.add-sorry(
               $resolver.build-exception('X::AdHoc',
                 :payload("Could not find target for 'also'")
               )
             )
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context) {
        self.add-sorry(
          $resolver.build-exception('X::AdHoc',
            :payload("No valid trait found after 'also'")
          )
        ) unless self.num-traits;
        self.add-trait-sorries;

        True
    }
}

# A trusts statement in a package body. It holds the trusts trait and
# applies it to the package at BEGIN time, and stays a statement of the
# body.
class RakuAST::Statement::Trusts
  is RakuAST::Statement
  does RakuAST::ProducesNil
  does RakuAST::ParseTime
  does RakuAST::BeginTime
  does RakuAST::CheckTime
{
    has RakuAST::Trait::Trusts $.trait;
    has RakuAST::Package       $!target;

    method new(RakuAST::Type :$type!, List :$labels) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Trusts,
          '$!trait',RakuAST::Trait::Trusts.new(:$type)
        );
        $obj.set-labels($labels);
        $obj
    }

    method type() { $!trait.type }

    method visit-children(Code $visitor) {
        self.visit-labels($visitor);
        $visitor($!trait);
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr(self,RakuAST::Statement::Trusts,
          '$!target',$resolver.find-attach-target('package')
        );
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $!target
          ?? $!trait.apply($resolver, $context, $!target)
          !! self.add-sorry(
               $resolver.build-exception('X::AdHoc',
                 :payload("Could not find target for 'trusts'")
               )
             )
    }

    method PERFORM-CHECK(  # XXX needed to prevent error in error handling
      RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        True
    }
}

# An expression statement is a statement consisting of the evaluation of an
# expression. It may have modifiers also, and the expression may consist of a
# single term.
class RakuAST::Statement::Expression
  is RakuAST::Statement
  does RakuAST::SinkPropagator
  does RakuAST::Sinkable
  does RakuAST::BlockStatementSensitive
  does RakuAST::BeginTime
  does RakuAST::CheckTime
  does RakuAST::IMPL::Optimizable
{
    has RakuAST::Expression                   $.expression;
    has RakuAST::ExpressionThunk              $.expression-thunk;
    has RakuAST::StatementModifier::Condition $.condition-modifier;
    has RakuAST::ExpressionThunk              $.condition-thunk;
    has RakuAST::StatementModifier::Loop      $.loop-modifier;
    has RakuAST::ExpressionThunk              $.loop-thunk;

    method new(
                        RakuAST::Expression :$expression!,
                                       List :$labels,
      RakuAST::StatementModifier::Condition :$condition-modifier,
           RakuAST::StatementModifier::Loop :$loop-modifier
    ) {

        my $obj := nqp::create(self);
        $obj.set-expression($expression);
        $obj.set-labels($labels);
        nqp::bindattr($obj,RakuAST::Statement::Expression,
          '$!condition-modifier',
          $condition-modifier // RakuAST::StatementModifier::Condition
        );
        nqp::bindattr($obj,RakuAST::Statement::Expression,
          '$!loop-modifier',
          $loop-modifier // RakuAST::StatementModifier::Loop
        );
        $obj
    }

    method set-expression(RakuAST::Expression $expression) {
        nqp::bindattr(self,RakuAST::Statement::Expression,
          '$!expression',$expression // RakuAST::Expression
        );
        Nil
    }


    method set-condition-modifier(
      RakuAST::StatementModifier::Condition $condition-modifier
    ) {
        nqp::bindattr(self,RakuAST::Statement::Expression,
          '$!condition-modifier',$condition-modifier
        );
        Nil
    }

    method set-loop-modifier(
      RakuAST::StatementModifier::Loop $loop-modifier
    ) {
        nqp::bindattr(self,RakuAST::Statement::Expression,
          '$!loop-modifier',$loop-modifier
        );
        Nil
    }

    method is-plain() {
        nqp::not_i(
          nqp::isconcrete($!condition-modifier)
            || nqp::isconcrete($!loop-modifier)
        )
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my $expression         := $!expression;
        my $condition-modifier := $!condition-modifier;
        my $loop-modifier      := $!loop-modifier;

        # A condition modifier wraps the statement here unless it went into
        # the thunk a loop modifier puts around the expression.
        my int $wrap-condition := $condition-modifier
          && !$!condition-thunk
          ?? 1
          !! 0;

        my $qast;
        if $wrap-condition
          && $condition-modifier.IMPL-IMMEDIATE-BLOCK($expression) {
            $qast := $expression.IMPL-TO-QAST($context, :immediate);
        }

        # Sunk, so the closure clone this would form is discarded. The
        # declaration walk installs the routine and captures its frame.
        elsif self.sunk
          && !$condition-modifier
          && !$loop-modifier
          && nqp::istype($expression,RakuAST::Routine)
          && !$expression.outer-most-thunk {
            $qast := QAST::Op.new(:op<null>);
        }

        else {
            $qast := $expression.IMPL-TO-QAST($context);

            # A routine strips the container off a containerized return;
            # an `is rw` one skips that strip; a bare block does neither.
            # So a sunk postfix `()` call of a block must decont its
            # result, else a returned Failure stays wrapped in a Scalar
            # and sinking a container is a no-op. A routine callee has a
            # `rw` method and is left alone.
            if self.sunk
              && $expression.needs-sink-call {
                if nqp::istype($expression, RakuAST::ApplyPostfix)
                  && nqp::istype($expression.postfix, RakuAST::Call::Term)
                  && nqp::istype($qast,QAST::Op)
                  && $qast.op eq 'call' {
                    my $callee := $qast.shift;
                    my str $tc  := QAST::Node.unique('sink_callee');
                    my str $tr  := QAST::Node.unique('sink_result');
                    $qast.unshift(QAST::Var.new(:name($tc), :scope<local>));
                    $qast := QAST::Stmts.new(
                      QAST::Op.new(:op<bind>,
                        QAST::Var.new(:name($tc), :scope<local>, :decl<var>),
                        $callee
                      ),
                      QAST::Op.new(:op<bind>,
                        QAST::Var.new(:name($tr), :scope<local>, :decl<var>),
                        $qast
                      ),
                      QAST::Op.new(:op<p6sink>,
                        QAST::Op.new(:op<if>,
                          QAST::Op.new(:op<can>,
                            QAST::Var.new(:name($tc), :scope<local>),
                            QAST::SVal.new(:value('rw'))
                          ),
                          QAST::Var.new(:name($tr), :scope<local>),
                          QAST::Op.new(:op<decont>,
                            QAST::Var.new(:name($tr), :scope<local>)
                          )
                        )
                      )
                    );
                }
                else {
                    $qast := QAST::Op.new(:op<p6sink>, $qast);
                }
            }
        }

        $qast := $condition-modifier.IMPL-WRAP-QAST($context, $qast)
          if $wrap-condition;

        $loop-modifier
          ?? $loop-modifier.IMPL-WRAP-QAST(
               $context,
               $qast,
               :sink(self.IMPL-DISCARD-RESULT),
               :block(self.IMPL-BLOCK-IS-LOOP-BODY),
               :$expression
             )
          !! $qast
    }

    # A loop modifier takes a block as its body, unless a condition modifier
    # has to be tested before the block runs.
    method IMPL-BLOCK-IS-LOOP-BODY() {
        nqp::istype($!expression, RakuAST::Block)
          && !$!condition-modifier
    }

    # StatementModifier::WhileUntil needs us to thunk loop-condition,
    # condition-modifier and expression but crucially it only needs this
    # if we're not a block statement and we're not sunk. The problem is
    # that at BEGIN time we don't know that yet. But BEGIN time is the
    # latest that we can thunk those expressions. We may not even get a
    # CHECK time if this statement is executed at BEGIN time. Thus we
    # thunk just in case and if it turns out we're sunk, we have to undo
    # that thunking again.
    method IMPL-UNTHUNK() {
        my $loop-modifier := $!loop-modifier;

        if $loop-modifier
          && nqp::istype($loop-modifier,RakuAST::StatementModifier::WhileUntil)
          && nqp::defined($!loop-thunk) {

            $loop-modifier.expression.IMPL-REMOVE-THUNK($!loop-thunk);
            nqp::bindattr(self,RakuAST::Statement::Expression,
              '$!loop-thunk',RakuAST::ExpressionThunk
            );

            if nqp::defined($!condition-thunk) {
                $!expression.IMPL-REMOVE-THUNK($!condition-thunk);
                nqp::bindattr(self,RakuAST::Statement::Expression,
                  '$!condition-thunk',RakuAST::ExpressionThunk
                );
            }

            if nqp::defined($!expression-thunk) {
                $!expression.IMPL-REMOVE-THUNK($!expression-thunk);
                nqp::bindattr(self,RakuAST::Statement::Expression,
                  '$!expression-thunk',RakuAST::ExpressionThunk
                );
            }
        }
    }

    method IMPL-DISCARD-RESULT() {
        self.is-block-statement
          && $!loop-modifier
          && nqp::not_i(
               nqp::istype($!loop-modifier,RakuAST::StatementModifier::Given)
             )
          || self.sunk
    }

    method propagate-sink(Bool $is-sunk) {
        self.IMPL-UNTHUNK if $is-sunk;
        $!expression.apply-sink($is-sunk, :okifnil(?$!loop-modifier));
        $!condition-modifier.apply-sink(False) if $!condition-modifier;
        $!loop-modifier.apply-sink(False)      if $!loop-modifier;
    }

    method IMPL-ON-BLOCK-STATEMENT() {
        self.IMPL-UNTHUNK;
        $!expression.mark-block-statement
          if nqp::istype($!expression, RakuAST::BlockStatementSensitive);
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $loop-modifier := $!loop-modifier;

        # A bare block under a condition or given modifier runs where it
        # stands, as a block statement does.
        $!expression.mark-block-statement
          if nqp::istype($!expression,RakuAST::Block)
          && ($!condition-modifier
               || nqp::istype($loop-modifier,RakuAST::StatementModifier::Given)
             );

        # Thunk the loop modifier, as we don't have a chance to do this
        # later, only a chance to undo it with IMPL-UNTHUNK
        if $loop-modifier {
            my $thunk := $loop-modifier.expression-thunk;

            self.IMPL-THUNK-LOOP-BODY($resolver, $context, $thunk)
              if $thunk
              && !self.IMPL-BLOCK-IS-LOOP-BODY;

            if nqp::istype(
                 $loop-modifier,RakuAST::StatementModifier::WhileUntil
               ) {
                my $loop-thunk := RakuAST::ExpressionThunk.new;
                $loop-thunk.IMPL-SET-NEGATED if $loop-modifier.IMPL-NEGATE;
                $loop-modifier.expression.wrap-with-thunk($loop-thunk);
                $loop-thunk.ensure-begin-performed($resolver, $context);
                nqp::bindattr(self,RakuAST::Statement::Expression,
                  '$!loop-thunk',$loop-thunk
                );

                unless self.IMPL-BLOCK-IS-LOOP-BODY {
                    my $expression-thunk := RakuAST::ExpressionThunk.new;
                    self.IMPL-THUNK-LOOP-BODY(
                      $resolver, $context, $expression-thunk
                    );
                    nqp::bindattr(self,RakuAST::Statement::Expression,
                      '$!expression-thunk',$expression-thunk
                    );
                }
            }
        }
    }

    # Wraps the expression in the thunk a loop runs on each iteration, with
    # any condition modifier inside it so the condition is tested there.
    method IMPL-THUNK-LOOP-BODY(
                 RakuAST::Resolver $resolver,
        RakuAST::IMPL::QASTContext $context,
          RakuAST::ExpressionThunk $thunk
    ) {
        if $!condition-modifier {
            my $condition-thunk := $!condition-modifier.expression-thunk;
            $!expression.wrap-with-thunk($condition-thunk);
            $condition-thunk.ensure-begin-performed($resolver, $context);
            nqp::bindattr(self,RakuAST::Statement::Expression,
              '$!condition-thunk',$condition-thunk
            );
        }

        $!expression.wrap-with-thunk($thunk);
        $thunk.ensure-begin-performed($resolver, $context);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
    }

    method visit-children(Code $visitor) {
        $visitor($!expression);
        $visitor($!condition-modifier) if nqp::isconcrete($!condition-modifier);
        $visitor($!loop-modifier)      if nqp::isconcrete($!loop-modifier);
        self.visit-labels($visitor);
    }

    method has-compile-time-value(--> Bool) {
        !$!condition-modifier
          && !$!loop-modifier
          && ?$!expression.has-compile-time-value
    }

    method maybe-compile-time-value() {
        $!expression.maybe-compile-time-value
    }

    method IMPL-CAN-INTERPRET() {
        !$!condition-modifier
          && !$!loop-modifier
          && $!expression.IMPL-CAN-INTERPRET
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        $!expression.IMPL-INTERPRET($ctx)
    }
}

# Mark out things that immediately consume their body, rather than needing it as
# a closure.
role RakuAST::IMPL::ImmediateBlockUser {
    method IMPL-IMMEDIATELY-USES(RakuAST::Node $node) { True }
}

# Base class for if / with conditional, with optional elsif/orwith/else parts
class RakuAST::Statement::IfWith
  is RakuAST::Statement
  does RakuAST::ImplicitLookups
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::IMPL::ImmediateBlockUser
  does RakuAST::IMPL::Optimizable
{
    has RakuAST::Expression $.condition;
    has RakuAST::Expression $.then;
    has List                $!elsifs;
    has RakuAST::Block      $.else;

    method new(
      RakuAST::Expression :$condition!,
      RakuAST::Expression :$then!,
                     List :$elsifs,
           RakuAST::Block :$else,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::IfWith,'$!condition',$condition);
        nqp::bindattr($obj,RakuAST::Statement::IfWith,'$!then',$then);
        $obj.set-elsifs($elsifs);
        $obj.set-else($else);
        $obj.set-labels($labels);
        $obj
    }

    method set-elsifs($elsifs) {
        nqp::bindattr(self,RakuAST::Statement::IfWith,'$!elsifs',
          $elsifs ?? self.IMPL-UNWRAP-LIST($elsifs) !! []
        );
        Nil
    }
    method elsifs() { self.IMPL-WRAP-LIST($!elsifs) }

    method set-else($else) {
        nqp::bindattr(self,RakuAST::Statement::IfWith,'$!else',
          $else // RakuAST::Block);
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        my int $last-was-with;
        if self.IMPL-QAST-TYPE eq 'with' {
            $last-was-with := 1;
            $!then.set-implicit-topic(True, :required);
        }
        else {
            $!then.set-implicit-topic(False, :local);
        }
        $!then.set-immediate-block-user-body();
        for $!elsifs {
            $_.apply-implicit-block-semantics();
            $last-was-with := $_.IMPL-QAST-TYPE eq 'with';
        }
        if $!else {
            if $last-was-with {
                $!else.set-implicit-topic(True, :required);
            }
            else {
                $!else.set-implicit-topic(False, :local);
            }
            $!else.set-immediate-block-user-body();
        }
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        $!else
          ?? []
          !! [RakuAST::Type::Setting.from-identifier('Empty')]
    }

    method IMPL-BRANCH-QAST(RakuAST::IMPL::QASTContext $context, Mu $body) {
        nqp::istype($body,RakuAST::Block)
          && $body.IMPL-FLATTEN-APPROVED
          ?? $body.IMPL-QAST-FLATTENED($context)
          !! $body.IMPL-TO-QAST($context, :immediate)
    }

    # Set by the optimize pass, allowing a native-int condition of a
    # plain if part to be tested directly.
    has int $!native-condition;

    method IMPL-SET-NATIVE-CONDITION() {
        nqp::bindattr_i(self,RakuAST::Statement::IfWith,'$!native-condition',1);
    }

    method IMPL-CONDITIONAL-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $condition,
                             str $type,
                              Mu $then,
                              Mu $else
    ) {
        my $cond-qast := $condition.IMPL-TO-QAST($context);
        my $then-qast := self.IMPL-BRANCH-QAST($context, $then);
        $cond-qast := self.IMPL-NATIVE-CONDITION-QAST(
          $cond-qast, $then-qast, $else
        ) if $!native-condition && $type eq 'if';
        QAST::Op.new(:op($type), $cond-qast, $then-qast, $else)
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        # Start with the else (or Empty).
        my $cur-end := $!else
          ?? self.IMPL-BRANCH-QAST($context, $!else)
          !! nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context);

        # Add the branches.
        my $elsifs := $!elsifs;
        my int $i  := nqp::elems($elsifs);
        nqp::while(
          nqp::isge_i(--$i,0),
          nqp::stmts(
            (my $branch := nqp::atpos($elsifs,$i)),
            $cur-end := self.IMPL-CONDITIONAL-QAST(
              $context, $branch.condition, $branch.IMPL-QAST-TYPE,
              $branch.then, $cur-end
            )
          )
        );

        # Finally, the initial condition.
        self.IMPL-CONDITIONAL-QAST(
          $context, $!condition, self.IMPL-QAST-TYPE, $!then, $cur-end
        )
    }

    method propagate-sink(Bool $is-sunk) {
        $!condition.apply-sink(False);
        $!then.apply-sink($is-sunk);
        for $!elsifs {
            $_.condition.apply-sink(False);
            $_.then.apply-sink($is-sunk);
        }
        $!else.apply-sink($is-sunk) if nqp::isconcrete($!else);
    }

    method visit-children(Code $visitor) {
        $visitor($!condition);
        $visitor($!then);
        for $!elsifs {
            $visitor($_.condition);
            $visitor($_.then);
        }
        $visitor($!else) if nqp::isconcrete($!else);
        self.visit-labels($visitor);
    }

    method IMPL-IMMEDIATELY-USES(RakuAST::Node $node) {
        if nqp::eqaddr($node,$!condition) {
            False
        }
        else {
            my $elsifs := $!elsifs;
            my int $n  := nqp::elems($elsifs);
            my int $i  := -1;

            nqp::until(
              nqp::iseq_i(++$i,$n)
                || nqp::eqaddr($node,nqp::atpos($elsifs,$i).condition),
              nqp::null
            );

            $i == $n
        }
    }
}

# An if conditional, with optional elsif/orwith/else parts.
class RakuAST::Statement::If
  is RakuAST::Statement::IfWith
{
    method IMPL-QAST-TYPE() { 'if' }
}

# A with conditional, with optional elsif/orwith/else parts.
class RakuAST::Statement::With
  is RakuAST::Statement::IfWith
{
    method IMPL-QAST-TYPE() { 'with' }
}

# An elsif part. Not a standalone RakuAST node; can only be used inside
# of an Statement::If or Statement::With node.
class RakuAST::Statement::Elsif {
    has RakuAST::Expression $.condition;
    has RakuAST::Expression $.then;

    method new(RakuAST::Expression :$condition!, RakuAST::Expression :$then!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Elsif,
          '$!condition',$condition
        );
        nqp::bindattr($obj,RakuAST::Statement::Elsif,
          '$!then',$then
        );
        $obj
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!then.set-implicit-topic(False, :local);
        $!then.set-immediate-block-user-body;
    }

    method IMPL-QAST-TYPE() { 'if' }
}

# An orwith part. Not a standalone RakuAST node; can only be used inside of
# an If or With node.
class RakuAST::Statement::Orwith
  is RakuAST::Statement::Elsif
{
    method IMPL-QAST-TYPE() { 'with' }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        self.then.set-implicit-topic(True, :required);
        self.then.set-immediate-block-user-body;
    }
}

# An unless statement control.
class RakuAST::Statement::Unless
  is RakuAST::Statement
  does RakuAST::ImplicitLookups
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::IMPL::ImmediateBlockUser
  does RakuAST::IMPL::Optimizable
{
    has RakuAST::Expression $.condition;
    has RakuAST::Block      $.body;

    # Set by the optimize pass, allowing a native-int condition to be
    # tested directly.
    has int $!native-condition;

    method new(
      RakuAST::Expression :$condition!,
           RakuAST::Block :$body!,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Unless,
          '$!condition', $condition
        );
        nqp::bindattr($obj,RakuAST::Statement::Unless,'$!body',$body);
        $obj.set-labels($labels);
        $obj
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(False, :local);
        $!body.set-immediate-block-user-body;
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('Empty') ]
    }

    method IMPL-SET-NATIVE-CONDITION() {
        nqp::bindattr_i(self,RakuAST::Statement::Unless,'$!native-condition',1);
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my $cond-qast := $!condition.IMPL-TO-QAST($context);
        my $body-qast := $!body.IMPL-FLATTEN-APPROVED
          ?? $!body.IMPL-QAST-FLATTENED($context)
          !! $!body.IMPL-TO-QAST($context, :immediate);

        $cond-qast := self.IMPL-NATIVE-CONDITION-QAST($cond-qast, $body-qast)
          if $!native-condition;

        QAST::Op.new(:op<unless>,
          $cond-qast,
          $body-qast,
          nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context)
        )
    }

    method propagate-sink(Bool $is-sunk) {
        $!condition.apply-sink(False);
        $!body.apply-sink($is-sunk);
    }

    method visit-children(Code $visitor) {
        $visitor($!condition);
        $visitor($!body);
        self.visit-labels($visitor);
    }

    method IMPL-IMMEDIATELY-USES(RakuAST::Node $node) {
        nqp::eqaddr($node,$!body)
    }
}

# A without statement control.
class RakuAST::Statement::Without
  is RakuAST::Statement
  does RakuAST::ImplicitLookups
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::IMPL::ImmediateBlockUser
{
    has RakuAST::Expression $.condition;
    has RakuAST::Block      $.body;

    method new(
      RakuAST::Expression :$condition!,
           RakuAST::Block :$body!,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Without,
          '$!condition',$condition
        );
        nqp::bindattr($obj,RakuAST::Statement::Without,'$!body',$body);
        $obj.set-labels($labels);
        $obj
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(True, :required);
        $!body.set-immediate-block-user-body;
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('Empty') ]
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<without>,
          $!condition.IMPL-TO-QAST($context),
          $!body.IMPL-TO-QAST($context, :immediate),
          nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context)
        )
    }

    method propagate-sink(Bool $is-sunk) {
        $!condition.apply-sink(False);
        $!body.apply-sink($is-sunk);
    }

    method visit-children(Code $visitor) {
        $visitor($!condition);
        $visitor($!body);
        self.visit-labels($visitor);
    }

    method IMPL-IMMEDIATELY-USES(RakuAST::Node $node) {
        nqp::eqaddr($node,$!body)
    }
}

# The base for various kinds of loop. Used directly for the loop construct,
# and subclassed with assorted defaults for while/until/repeat.
class RakuAST::Statement::Loop
  is RakuAST::Statement
  does RakuAST::ImplicitLookups
  does RakuAST::Sinkable
  does RakuAST::SinkPropagator
  does RakuAST::BlockStatementSensitive
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::BeginTime
  does RakuAST::IMPL::ImmediateBlockUser
  does RakuAST::IMPL::Optimizable
{
    # Set by the optimize pass, allowing a native-int condition to be
    # tested directly.
    has int $!native-condition;

    # Set at BEGIN time for a loop without an increment whose condition is
    # a constant that always runs a body that does not take it, so its
    # from-loop call need not test it.
    has int $!unconditional;

    # The setup expression for the loop.
    has RakuAST::Expression $.setup;

    # The condition of the loop.
    has RakuAST::Expression $.condition;

    # The body of the loop.
    has RakuAST::Block $.body;

    # The increment expression for the loop.
    has RakuAST::Expression $.increment;

    has RakuAST::ExpressionThunk $.condition-thunk;
    has RakuAST::ExpressionThunk $.increment-thunk;

    method new(
           RakuAST::Block :$body!,
      RakuAST::Expression :$condition,
      RakuAST::Expression :$setup,
      RakuAST::Expression :$increment,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Loop,'$!body',$body);
        nqp::bindattr($obj,RakuAST::Statement::Loop,'$!condition',$condition);
        nqp::bindattr($obj,RakuAST::Statement::Loop,'$!setup',$setup);
        nqp::bindattr($obj,RakuAST::Statement::Loop,'$!increment',$increment);
        $obj.set-labels($labels);
        $obj
    }

    # Is the condition negated?
    method IMPL-NEGATE() { 0 }

    # Is the loop always executed once?
    method IMPL-REPEAT() { 0 }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(False, :local);
        $!body.set-immediate-block-user-body;
    }

    method IMPL-SET-NATIVE-CONDITION() {
        nqp::bindattr_i(self,RakuAST::Statement::Loop,'$!native-condition',1);
    }

    method IMPL-ON-BLOCK-STATEMENT() {
        self.IMPL-UNTHUNK() unless self.IMPL-SUNK-WITH-ITERATOR;
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Nil'),
          RakuAST::Type::Setting.from-identifier('Seq'),
        ]
    }

    method IMPL-DISCARD-RESULT() {
        self.is-block-statement || self.sunk
    }

    # Whether the body takes the value of the condition, which the loop then
    # passes to it.
    method IMPL-BODY-TAKES-CONDITION() {
        my $signature := $!body.signature || $!body.placeholder-signature;
        $signature && nqp::istrue($signature.count)
    }

    # Whether the loop runs through a from-loop iterator even when sunk. The
    # iterator runs UNDO phasers, and it fires LAST and passes the condition
    # without testing the condition twice.
    method IMPL-SUNK-WITH-ITERATOR() {
        self.IMPL-HAS-UNDO-PHASERS
          || (self.IMPL-GUARD-LAST && self.IMPL-BODY-TAKES-CONDITION)
    }

    method IMPL-HAS-UNDO-PHASERS() {
        my $phasers := nqp::getattr($!body.meta-object,Block,'$!phasers');
        nqp::ishash($phasers)
          && nqp::existskey($phasers,'UNDO')
    }

    # We need to thunk condition and increment but crucially, only if we're not
    # a block statement and we're not sunk. The problem is that at BEGIN time
    # we don't know that yet. But BEGIN time is the latest that we can thunk
    # those expressions. We may not even get a CHECK time if this statement is
    # executed at BEGIN time. Thus we thunk just in case and if it turns out
    # we're sunk, we have to undo that thunking again.
    method IMPL-UNTHUNK() {
        if nqp::defined($!condition-thunk) {
            $!condition.IMPL-REMOVE-THUNK($!condition-thunk);
            nqp::bindattr(self,RakuAST::Statement::Loop,
              '$!condition-thunk',RakuAST::ExpressionThunk
            );
        }
        if nqp::defined($!increment-thunk) {
            $!increment.IMPL-REMOVE-THUNK($!increment-thunk);
            nqp::bindattr(self,RakuAST::Statement::Loop,
              '$!increment-thunk',RakuAST::ExpressionThunk
            );
        }
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # See IMPL-UNTHUNK for important information
        my int $while := nqp::not_i(self.IMPL-NEGATE);
        my $value := $!condition && !$!increment
          ?? self.IMPL-TRUSTED-COMPILE-TIME-VALUE($!condition)
          !! nqp::null;
        my int $unconditional := nqp::not_i(nqp::isnull($value))
          && nqp::istrue($value) == $while
          && !self.IMPL-BODY-TAKES-CONDITION ?? 1 !! 0;

        nqp::bindattr_i(self,RakuAST::Statement::Loop,
          '$!unconditional',$unconditional
        );

        unless $unconditional {
            if $!condition {
                my $thunk := RakuAST::ExpressionThunk.new;

                # A body taking the condition gets its value, so from-loop
                # negates it for an until loop instead.
                $thunk.IMPL-SET-NEGATED
                  if self.IMPL-NEGATE
                  && !self.IMPL-BODY-TAKES-CONDITION;
                $!condition.wrap-with-thunk($thunk);
                $thunk.ensure-begin-performed($resolver, $context);
                nqp::bindattr(self,RakuAST::Statement::Loop,
                  '$!condition-thunk',$thunk
                );

                # A `repeat` loop has no afterwards slot, but it checks its
                # condition after each iteration (and on an explicit `next`),
                # so fold the body's NEXT phasers into the condition thunk
                # there.
                $thunk.IMPL-SET-PRELUDE-PRODUCER(-> $ctx {
                    self.IMPL-NEXT-PHASER-QAST($ctx)
                }) if self.IMPL-REPEAT;
            }

            if ($!increment) {
                my $thunk := RakuAST::ExpressionThunk.new;
                $!increment.wrap-with-thunk($thunk);
                $thunk.ensure-begin-performed($resolver, $context);
                nqp::bindattr(self,RakuAST::Statement::Loop,
                  '$!increment-thunk',$thunk
                );

                # Fold the body's NEXT phasers into the increment thunk so they
                # run each iteration, including on an explicit `next`.
                $thunk.IMPL-SET-PRELUDE-PRODUCER(-> $ctx {
                    self.IMPL-NEXT-PHASER-QAST($ctx)
                });
            }
        }
    }

    # QAST that calls each of the body's NEXT phasers, or Mu if there are none.
    method IMPL-NEXT-PHASER-QAST(RakuAST::IMPL::QASTContext $context) {
        my $phasers := nqp::getattr($!body.meta-object,Block,'$!phasers');
        my $next-phasers := nqp::ishash($phasers)
          ?? nqp::atkey($phasers,'NEXT')
          !! nqp::null;

        if nqp::isnull($next-phasers) {
            Mu
        }
        else {
            my $qast := QAST::Stmts.new;
            for $next-phasers {
                $context.ensure-sc($_);
                $qast.push(QAST::Op.new(:op<call>, QAST::WVal.new(:value($_))));
            }
            $qast
        }
    }

    # The Code that runs each of the body's NEXT phasers, for use as a
    # from-loop afterwards argument. It is made at runtime, so precompilation
    # never has to keep a closure made here.
    method IMPL-NEXT-PHASER-AFTERWARDS-QAST(
      RakuAST::IMPL::QASTContext $context
    ) {
        my $body := $!body.meta-object;
        $context.ensure-sc($body);
        QAST::Op.new(:op<callmethod>, :name<callable_for_phaser>,
          QAST::WVal.new(:value($body)),
          QAST::SVal.new(:value<NEXT>)
        )
    }

    # A pre-test loop (while/until, or a C-style loop with a condition) that
    # never runs its body must not fire LAST; FIRST already behaves this way. A
    # repeat loop always runs its body once, so it keeps firing LAST. This is
    # only for the eager (statement-level) loop; a lazy from-loop fires LAST
    # from its iterator instead.
    method IMPL-GUARD-LAST() {
        my $phasers := nqp::getattr($!body.meta-object,Block,'$!phasers');
        my $last := nqp::ishash($phasers)
          ?? nqp::atkey($phasers,'LAST')
          !! nqp::null;

        nqp::not_i(nqp::isnull($last))
          && nqp::isconcrete($!condition)
          && nqp::not_i(self.IMPL-REPEAT)
    }

    # Fold a did-run flag into a pre-test loop condition so LAST can tell
    # whether the body ran. Binds the flag lexical when an iteration is about to
    # run (before the body, so an immediate `last` still counts). $while is true
    # for a while-style loop (body runs on a true condition), false for until.
    method IMPL-LAST-GUARD-CONDITION(Mu $cond-qast, int $while, str $ran) {
        my $set := QAST::Op.new(:op<bind>,
          QAST::Var.new(:name($ran), :scope<lexical>, :returns(int)),
          QAST::IVal.new(:value(1)));

        $while
          ?? QAST::Op.new(:op<if>, $cond-qast,
               QAST::Stmts.new($set, QAST::IVal.new(:value(1))),
               QAST::IVal.new
             )
          !! QAST::Op.new(:op<if>, $cond-qast,
               QAST::IVal.new(:value(1)),
               QAST::Stmts.new($set, QAST::IVal.new)
             )
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my $phasers := nqp::getattr($!body.meta-object, Block, '$!phasers');
        my $next-phasers := nqp::ishash($phasers)
          ?? nqp::atkey($phasers,'NEXT')
          !! nqp::null;

        my $last-phasers := nqp::ishash($phasers)
          ?? nqp::atkey($phasers,'LAST')
          !! nqp::null;

        my $body       := $!body;
        my $condition  := $!condition;
        my $increment  := $!increment;
        my int $negate := self.IMPL-NEGATE;

        my @labels := self.IMPL-UNWRAP-LIST(self.labels);
        my sub get-label-qast() {
            my $qast := nqp::atpos(@labels,0).IMPL-LOOKUP-QAST($context);
            $qast.named('label');
            $qast
        }

        my sub qast-phasers($qast, $phasers) {
            for $phasers {
                $context.ensure-sc($_);
                $qast.push(
                  QAST::Op.new(:op<call>, QAST::WVal.new(:value($_)))
                );
            }
        }

        if self.IMPL-DISCARD-RESULT && !self.IMPL-SUNK-WITH-ITERATOR {

            # Select correct node type for the loop and produce it.
            my str $op := self.IMPL-REPEAT
              ?? ($negate ?? 'repeat_until' !! 'repeat_while')
              !! ($negate ?? 'until' !! 'while');

            my $cond-qast := $condition
              ?? $condition.IMPL-TO-QAST($context)
              !! QAST::IVal.new(:value(1));

            my $body-qast := $body.IMPL-FLATTEN-APPROVED
              ?? $body.IMPL-QAST-FLATTENED($context)
              !! $body.IMPL-TO-QAST($context, :immediate);

            $cond-qast := self.IMPL-NATIVE-CONDITION-QAST(
              $cond-qast, $body-qast
            ) if $!native-condition && $condition;

            my int $guard-last := self.IMPL-GUARD-LAST;
            my str $ran;
            if $guard-last {
                $ran       := QAST::Node.unique('LOOP_LAST_RAN');
                $cond-qast := self.IMPL-LAST-GUARD-CONDITION(
                  $cond-qast, nqp::not_i($negate), $ran
                );
            }
            my $loop-qast := QAST::Op.new(:$op, $cond-qast, $body-qast);

            my @post;
            qast-phasers(@post, $next-phasers)
              unless nqp::isnull($next-phasers);
            @post.push($increment.IMPL-TO-QAST($context))
              if $increment;

            $loop-qast.push(nqp::elems(@post) == 1
              ?? nqp::atpos(@post,0)
              !! QAST::Stmts.new(|@post)
            );

            # Add a label if there is one.
            $loop-qast.push(get-label-qast()) if nqp::elems(@labels);

            # Prepend setup code and evaluate to Nil if not sunk.
            my $wrapper := self.IMPL-SET-NODE(QAST::Stmt.new(), :key);

            $wrapper.push($!setup.IMPL-TO-QAST($context))
              if $!setup;

            $wrapper.push(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:name($ran), :scope<lexical>, :decl<var>,
                  :returns(int)
                ),
                QAST::IVal.new
              )
            ) if $guard-last;

            $wrapper.push($loop-qast);

            unless nqp::isnull($last-phasers) {
                my $last-qast := QAST::Stmts.new;
                qast-phasers($last-qast, $last-phasers);
                $wrapper.push($guard-last
                  ?? QAST::Op.new(:op<if>,
                       QAST::Var.new(:name($ran), :scope<lexical>,
                         :returns(int)
                       ),
                       $last-qast
                     )
                  !! $last-qast
                );
            }

            $wrapper.push(
              nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context)
            ) unless self.sunk;

            $wrapper
        }

        elsif $condition || $increment {
            my $qast := QAST::Op.new(:op<callmethod>, :name<from-loop>,
              nqp::atpos(self.get-implicit-lookups,1).IMPL-TO-QAST($context),
              $body.IMPL-TO-QAST($context),
            );

            # No real condition or increment, so pass the "no condition"
            # sentinel to make room for a phaser-running afterwards thunk.
            if $!unconditional {
                unless nqp::isnull($next-phasers) {
                    $qast.push(QAST::WVal.new(:value(Code)));
                    $qast.push(
                      self.IMPL-NEXT-PHASER-AFTERWARDS-QAST($context)
                    );
                }
            }

            else {
                $qast.push($condition
                  ?? $condition.IMPL-TO-QAST($context)
                  !! QAST::WVal.new(:value(Code))
                );

                $qast.push($increment.IMPL-TO-QAST($context))
                  if $increment;

                # A plain while or until has no increment or condition
                # thunk to fold the NEXT phasers into, so here they become
                # a dedicated afterwards thunk, which the iterator runs
                # each iteration and on an explicit `next`.
                $qast.push(self.IMPL-NEXT-PHASER-AFTERWARDS-QAST($context))
                  unless nqp::isnull($next-phasers)
                  || $increment
                  || self.IMPL-REPEAT;

                $qast.push(QAST::IVal.new(:value(1), :named<repeat>))
                  if self.IMPL-REPEAT;

                if self.IMPL-BODY-TAKES-CONDITION {
                    $qast.push(
                      QAST::IVal.new(:value(1), :named<pass-condition>)
                    );
                    $qast.push(
                      QAST::IVal.new(:value(1), :named<until>)
                    ) if $negate;
                }
            }

            $qast.push(get-label-qast()) if nqp::elems(@labels);

            # No LAST call here: this loop is lazy, so its from-loop
            # iterator runs the body's LAST phaser at exhaustion (only
            # if the body ran).
            $qast.push(QAST::IVal.new(:value(1), :named<fire-last>))
              unless nqp::isnull($last-phasers);

            self.IMPL-VALUE-LOOP-QAST($context, $qast)
        }

        # In theory we could use the from-loop candidate without condition
        # for plain loop but that would create a lazy loop and for unknown
        # reason the old implementation didn't go that route.
        else {
            my $qast := QAST::Op.new(:op<callmethod>, :name<from-loop>,
              nqp::atpos(self.get-implicit-lookups,1).IMPL-TO-QAST($context),
              $body.IMPL-TO-QAST($context),
              QAST::WVal.new(:value(Code))
            );

            $qast.push(get-label-qast()) if nqp::elems(@labels);

            $qast.push(self.IMPL-NEXT-PHASER-AFTERWARDS-QAST($context))
              unless nqp::isnull($next-phasers);

            # No LAST call here: this loop is lazy, so its from-loop iterator
            # runs the body's LAST phaser at exhaustion (only if the body ran).
            $qast.push(QAST::IVal.new(:value(1), :named<fire-last>))
              unless nqp::isnull($last-phasers);

            self.IMPL-VALUE-LOOP-QAST($context, $qast)
        }
    }

    # A loop compiled to a from-loop call runs its setup first, and is sunk
    # when it discards its value, which only one with UNDO phasers does here.
    method IMPL-VALUE-LOOP-QAST(RakuAST::IMPL::QASTContext $context, Mu $qast) {
        $qast := QAST::Op.new(:op('p6sink'), $qast) if self.IMPL-DISCARD-RESULT;
        $!setup
          ?? QAST::Stmt.new($!setup.IMPL-TO-QAST($context), $qast)
          !! $qast
    }

    method propagate-sink(Bool $is-sunk) {
        self.IMPL-UNTHUNK() if $is-sunk && ! self.IMPL-SUNK-WITH-ITERATOR;
        $!condition.apply-sink(False) if nqp::isconcrete($!condition);
        $!body.apply-sink(self.IMPL-DISCARD-RESULT ?? True !! False);
        $!setup.apply-sink(True)      if nqp::isconcrete($!setup);
        $!increment.apply-sink(True)  if nqp::isconcrete($!increment);
    }

    method visit-children(Code $visitor) {
        $visitor($!setup)     if nqp::isconcrete($!setup);
        $visitor($!condition) if nqp::isconcrete($!condition);
        $visitor($!increment) if nqp::isconcrete($!increment);
        $visitor($!body);
        self.visit-labels($visitor);
    }

    method IMPL-IMMEDIATELY-USES(RakuAST::Node $node) {
        self.sunk && !self.IMPL-SUNK-WITH-ITERATOR && $node =:= $!body
    }
}

# A while loop.
class RakuAST::Statement::Loop::While
  is RakuAST::Statement::Loop
{ }

# An until loop.
class RakuAST::Statement::Loop::Until
  is RakuAST::Statement::Loop
{
    method IMPL-NEGATE() { 1 }
}

# A repeat while loop.
class RakuAST::Statement::Loop::RepeatWhile
  is RakuAST::Statement::Loop
{
    method IMPL-REPEAT() { 1 }
}

# A repeat until loop.
class RakuAST::Statement::Loop::RepeatUntil
  is RakuAST::Statement::Loop
{
    method IMPL-NEGATE() { 1 }
    method IMPL-REPEAT() { 1 }
}

# A given statement.
class RakuAST::Statement::Given
  is RakuAST::Statement
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
{
    # The thing to topicalize.
    has RakuAST::Expression $.source;

    # The body of the given statement.
    has RakuAST::Block $.body;

    has int $!is-sunk;

    method new(
      RakuAST::Expression :$source!,
           RakuAST::Block :$body!,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Given,'$!source',$source);
        nqp::bindattr($obj,RakuAST::Statement::Given,'$!body',$body);
        $obj.set-labels($labels);
        $obj
    }

    method propagate-sink(Bool $is-sunk) {
        nqp::bindattr_i(self, RakuAST::Statement::Given, '$!is-sunk',
          $is-sunk ?? 1 !! 0);
        $!source.apply-sink(False);
        $!body.apply-sink($is-sunk);
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(True, :required);
    }

    # Whether the body is eligible to flatten. A parameter carrying a
    # nominal type compiles its check as a worklist loop, which
    # produces no value and does not collect autothreaded results into
    # a Junction the way a call does, so such a body only flattens
    # when the statement is sunk.
    method IMPL-CAN-FLATTEN-BODY() {
        if $!is-sunk {
            1
        }
        else {
            my $param := $!body.IMPL-FLATTEN-ARG-PARAMETER;
            nqp::isnull($param)
              || nqp::eqaddr(
                   nqp::getattr($param.meta-object,Parameter,'$!type'),
                   Mu
                 )
        }
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        if $!body.IMPL-FLATTEN-APPROVED {
            my str $name := QAST::Node.unique('given_source');
            QAST::Stmts.new(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:$name, :scope<local>, :decl<var>),
                $!source.IMPL-TO-QAST($context)
              ),
              $!body.IMPL-QAST-FLATTENED-WITH-ARG($context,
                QAST::Var.new(:$name, :scope<local>)
              )
            )
        }
        else {
            QAST::Op.new(:op<call>,
              $!body.IMPL-TO-QAST($context),
              $!source.IMPL-TO-QAST($context)
            )
        }
    }

    method visit-children(Code $visitor) {
        $visitor($!source);
        $visitor($!body);
        self.visit-labels($visitor);
    }
}

# A when statement, smart-matching the topic against the specified expression,
# with `succeed`/`proceed` handling.
class RakuAST::Statement::When
  is RakuAST::Statement
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::ImplicitLookups
  does RakuAST::BeginTime
  does RakuAST::IMPL::Optimizable
{
    has RakuAST::Expression   $.condition;
    has RakuAST::Block        $.body;
    has RakuAST::LexicalScope $!succeed-scope;

    # Set by the optimize pass when the matcher reduces to a type check:
    # the type matched against, and the Junction type for the runtime
    # topic guard, or null when the matcher is Junction itself.
    has int $!typematch;
    has Mu  $!typematch-type;
    has Mu  $!typematch-junction;

    # Set by the optimize pass when the matcher reduces to a literal
    # comparison against the topic.
    has int $!litmatch;
    has Mu  $!litmatch-data;

    # Set by the optimize pass when the matcher is a compile-time Pair
    # that reduces to asking the topic the method its key names.
    has int $!pairmatch;
    has Mu  $!pairmatch-data;

    # Set by the optimize pass when the matcher is a junction of types
    # that reduces to a chain of type checks on the topic.
    has int $!juncmatch;
    has Mu  $!juncmatch-data;
    has Mu  $!juncmatch-junction;

    method new(
      RakuAST::Expression :$condition!,
           RakuAST::Block :$body!,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::When,'$!condition',$condition);
        nqp::bindattr($obj,RakuAST::Statement::When,'$!body',$body);
        $obj.set-labels($labels);
        $obj
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(False);
    }

    method propagate-sink(Bool $is-sunk) {
        $!condition.apply-sink(False);

        # The body's value is the succeed payload, so it is only sunk when
        # the scope taking that payload discards it.
        $!body.apply-sink(
          nqp::isconcrete($!succeed-scope)
            && $!succeed-scope.nil-on-succeed
        );
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if (my $block := $resolver.find-attach-target('block', :or-compunit)) {
            $block.require-succeed-handler;
            nqp::bindattr(self,RakuAST::Statement::When,
              '$!succeed-scope',$block
            );
        }
        else {
            nqp::die('when found no enclosing block to attach to');
        }
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Var::Lexical.new('$_') ]
    }

    method IMPL-SET-TYPEMATCH(Mu $type, Mu $junction) {
        nqp::bindattr_i(self,RakuAST::Statement::When,'$!typematch',1);
        nqp::bindattr(self,RakuAST::Statement::When,'$!typematch-type',$type);
        nqp::bindattr(self,RakuAST::Statement::When,
          '$!typematch-junction',$junction
        );
    }

    method IMPL-SET-LITMATCH(Mu $data) {
        nqp::bindattr_i(self,RakuAST::Statement::When,'$!litmatch', 1);
        nqp::bindattr(self,RakuAST::Statement::When,'$!litmatch-data',$data);
    }

    method IMPL-SET-PAIRMATCH(Mu $data) {
        nqp::bindattr_i(self,RakuAST::Statement::When,'$!pairmatch',1);
        nqp::bindattr(self,RakuAST::Statement::When,'$!pairmatch-data',$data);
    }

    method IMPL-SET-JUNCTION-TYPEMATCH(Mu $data, Mu $junction) {
        nqp::bindattr_i(self,RakuAST::Statement::When,'$!juncmatch',1);
        nqp::bindattr(self,RakuAST::Statement::When,'$!juncmatch-data',$data);
        nqp::bindattr(self,RakuAST::Statement::When,
          '$!juncmatch-junction',$junction
        );
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my $topic-qast :=
          nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context);
        my $sm-qast := $!typematch
          ?? self.IMPL-WHEN-TYPEMATCH-QAST($context, $topic-qast,
               $!typematch-type, $!typematch-junction
             )
          !! $!litmatch
            ?? self.IMPL-LITMATCH-QAST(
                 $context, $topic-qast, $!litmatch-data, 0
               )
            !! $!pairmatch
              ?? self.IMPL-PAIRMATCH-QAST(
                   $context, $topic-qast, $!pairmatch-data, 0
                 )
              !! $!juncmatch
                ?? self.IMPL-JUNCTION-TYPEMATCH-QAST($context, $topic-qast,
                     $!juncmatch-data, $!juncmatch-junction, 0
                   )
                !! QAST::Op.new(:op<callmethod>, :name<ACCEPTS>,
                     $!condition.IMPL-TO-QAST($context),
                     $topic-qast
                   );

        QAST::Op.new(:op<if>,
          $sm-qast,
          self.IMPL-WRAP-WHEN-OR-DEFAULT($context,
            QAST::Op.new(:op<call>, $!body.IMPL-TO-QAST($context))
          )
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!condition);
        $visitor($!body);
        self.visit-labels($visitor);
    }
}

# A whenever statement.
class RakuAST::Statement::Whenever
  is RakuAST::Statement
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::ParseTime
{
    has RakuAST::Expression $.trigger;
    has RakuAST::Block      $.body;

    method new(
      RakuAST::Expression :$trigger!,
           RakuAST::Block :$body!,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Whenever,'$!trigger',$trigger);
        nqp::bindattr($obj,RakuAST::Statement::Whenever,'$!body',$body);
        $obj.set-labels($labels);
        $obj
    }

    method propagate-sink(Bool $is-sunk) {
        $!trigger.apply-sink(False);
        $!body.apply-sink($is-sunk);
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(True, :required);
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $wheneverable := $resolver.find-attach-target('wheneverable');
        $wheneverable.IMPL-ADD-WHENEVER(self)
          if nqp::isconcrete($wheneverable);
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<call>, :name<&WHENEVER>,
          QAST::Op.new(:op<hllize>,
            $!trigger.IMPL-TO-QAST($context)
          ),
          $!body.IMPL-TO-QAST($context)
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!trigger);
        $visitor($!body);
        self.visit-labels($visitor);
    }
}

# A default statement.
class RakuAST::Statement::Default
  is RakuAST::Statement
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::BeginTime
{
    has RakuAST::Block        $.body;
    has RakuAST::LexicalScope $!succeed-scope;

    method new(RakuAST::Block :$body!, List :$labels) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Default,'$!body',$body);
        $obj.set-labels($labels);
        $obj
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(True);
    }

    method propagate-sink(Bool $is-sunk) {
        # The body's value is the succeed payload, so it is only sunk when
        # the scope taking that payload discards it.
        $!body.apply-sink(nqp::isconcrete($!succeed-scope)
          && $!succeed-scope.nil-on-succeed);
    }

    method PERFORM-BEGIN(
      RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if (my $block := $resolver.find-attach-target('block', :or-compunit)) {
            $block.require-succeed-handler();
            nqp::bindattr(self, RakuAST::Statement::Default, '$!succeed-scope', $block);
        }
        else {
            nqp::die('default found no enclosing block to attach to');
        }
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        self.IMPL-WRAP-WHEN-OR-DEFAULT($context,
            QAST::Op.new( :op<call>, $!body.IMPL-TO-QAST($context) )
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!body);
        self.visit-labels($visitor);
    }
}

# The commonalities of exception handlers (CATCH and CONTROL).
class RakuAST::Statement::ExceptionHandler
  is RakuAST::Statement
  does RakuAST::ProducesNil
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
{
    has RakuAST::Block $.body;

    method new(RakuAST::Block :$body!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Statement::ExceptionHandler, '$!body', $body);
        $obj.set-labels(List);
        $obj
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(True, :exception);
        $!body.set-fresh-variables(:match, :exception);
    }

    method propagate-sink(Bool $is-sunk) {
        $!body.apply-sink(True);
    }

    method visit-children(Code $visitor) {
        $visitor($!body);
        self.visit-labels($visitor);
    }
}

# A CATCH statement.
class RakuAST::Statement::Catch
  is RakuAST::Statement::ExceptionHandler
  does RakuAST::BeginTime
{
    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        (my $block := $resolver.find-attach-target('block', :or-compunit))
          ?? $block.attach-catch-handler(self)
          !! nqp::die('CATCH found no enclosing block to attach to');
    }
}

# A CONTROL statement.
class RakuAST::Statement::Control
  is RakuAST::Statement::ExceptionHandler
  does RakuAST::BeginTime
{
    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        (my $block := $resolver.find-attach-target('block', :or-compunit))
          ?? $block.attach-control-handler(self)
          !! nqp::die('CONTROL found no enclosing block to attach to');
    }
}

class RakuAST::Categorical {
    has Str $.category;
    has Str $.opname;
    has Str $.subname;
    has RakuAST::Declaration $.declarand;

    method new(
                       Str :$category!,
                       Str :$opname!,
                       Str :$subname!,
      RakuAST::Declaration :$declarand!
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Categorical,'$!category',$category);
        nqp::bindattr($obj,RakuAST::Categorical,'$!opname',$opname);
        nqp::bindattr($obj,RakuAST::Categorical,'$!subname',$subname);
        nqp::bindattr($obj,RakuAST::Categorical,'$!declarand',$declarand);
        $obj
    }

    method canname {
        $!category ~ ':sym' ~ RakuAST::ColonPair.IMPL-QUOTE-VALUE($!opname);
    }
}

role RakuAST::ModuleLoading {
    has List $!categoricals;
    has Hash $!superseded-declarators;
    has Hash $!declarators;
    has Hash $!unchecked-declarators;

    method categoricals() {
        $!categoricals
          // nqp::bindattr(self,RakuAST::ModuleLoading,
               '$!categoricals',nqp::list
             )
    }

    method superseded-declarators() {
        $!superseded-declarators
          // nqp::bindattr(self,RakuAST::ModuleLoading,
               '$!superseded-declarators',nqp::hash
             )
    }

    method added-declarators() {
        $!declarators
          // nqp::bindattr(self,RakuAST::ModuleLoading,
               '$!declarators',nqp::hash
             )
    }

    method unchecked-declarators() {
        $!unchecked-declarators
          // nqp::bindattr(self,RakuAST::ModuleLoading,
               '$!unchecked-declarators',nqp::hash
             )
    }

    method IMPL-LOAD-MODULE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
                   RakuAST::Name $module-name
    ) {
        # Build dependency specification for the module.
        my $dependency-specification := $resolver.type-from-setting(
          'CompUnit', 'DependencySpecification'
        );
        my %opts;
        my @colonpairs := self.IMPL-UNWRAP-LIST($module-name.colonpairs);

        if nqp::elems(@colonpairs) {
            my $Failure := $resolver.type-from-setting('Failure');
            for @colonpairs {
                nqp::bindkey(
                  %opts,
                  $_.key,
                  $_.IMPL-EVAL-COLONPAIR-VALUE-OR-RETHROW(
                    $resolver, $context, $Failure
                  )
                );
            }
        }

        my $spec := $dependency-specification.new(
          :short-name($module-name.canonicalize(:colonpairs(0))),
          :from(           nqp::ifnull(nqp::atkey(%opts,'from'),'Raku')),
          :auth-matcher(   nqp::ifnull(nqp::atkey(%opts,'auth'),True)),
          :api-matcher(    nqp::ifnull(nqp::atkey(%opts,'api' ),True)),
          :version-matcher(nqp::ifnull(nqp::atkey(%opts,'ver' ),True))
        );

        # Load it using the registry.
        my $registry := $resolver.type-from-setting(
          'CompUnit', 'RepositoryRegistry'
        );
        my $compunit := $registry.head.need($spec);
        self.IMPL-IMPORT-ONE(
          $resolver,
          self.IMPL-STASH-HASH($compunit.handle.globalish-package),
          :globalish
        );
        $compunit
    }

    method IMPL-IMPORT(RakuAST::Resolver $resolver, Mu $handle, Mu $arglist, Str :$module) {
        my $EXPORT := $handle.export-package;
        if nqp::isconcrete($EXPORT) {
            $EXPORT := $EXPORT.FLATTENABLE_HASH;
            my @to-import := ['MANDATORY'];
            my @positional-imports;
            if nqp::isconcrete($arglist) {
                my $Pair := $resolver.setting-constant('Pair');
                for $arglist -> $tag {
                    if nqp::istype($tag, $Pair) {
                        my str $tag-name := nqp::unbox_s($tag.key);
                        unless nqp::existskey($EXPORT, $tag-name) {
                            $resolver.build-exception('X::Import::NoSuchTag', source-package => $module, :tag($tag-name)).throw;
                        }
                        nqp::push(@to-import, $tag-name);
                    }
                    else {
                        nqp::push(@positional-imports, $tag);
                    }
                }
            }
            else {
                nqp::push(@to-import, 'DEFAULT');
            }
            for @to-import -> str $tag {
                if nqp::existskey($EXPORT, $tag) {
                    self.IMPL-IMPORT-ONE($resolver, self.IMPL-STASH-HASH($EXPORT{$tag}.WHO));
                }
            }

            my &EXPORT := $handle.export-sub;
            if nqp::isconcrete(&EXPORT) {
                my $result := &EXPORT(|@positional-imports);
                if nqp::istype($result, Map) {
                    my $storage := $result.hash.FLATTENABLE_HASH();
                    self.IMPL-IMPORT-ONE(
                        $resolver,
                        $storage,
                        :need-decont(!(nqp::what($result) =:= Map)),
                    );
                }
                else {
                    nqp::die("&EXPORT sub did not return a Map");
                }
            }
        }
    }

    method IMPL-IMPORT-ONE(
      RakuAST::Resolver  $resolver,
                     Mu  $stash,
                   Bool :$need-decont,
                   Bool :$globalish
    ) {
        my $target-scope := $resolver.current-scope;

        for self.IMPL-SORTED-KEYS($stash) -> str $key {
            next if $key eq 'EXPORT';

            # A unit's GLOBALish can carry an EXPORTHOW entry aliasing the
            # setting's own EXPORTHOW module. EXPORTHOW is a compile-time
            # directive package read from a unit's lexical scope through its
            # handle, not an importable symbol: installing the alias as a
            # lexical would hand later my scoped EXPORTHOW declarations to
            # the merge machinery, which mutates the setting's table and
            # loses the declaration.
            next if $globalish && $key eq 'EXPORTHOW';

            my $value := nqp::atkey($stash,$key);
            $value := nqp::decont($value)
              if $need-decont
              && nqp::islt_i(nqp::index('$&',nqp::substr($key,0,1)),0);

            my $declarand := RakuAST::Declaration::Import.new(
              :lexical-name($key), :compile-time-value($value)
            );

            my $existing := nqp::isconcrete($declarand.compile-time-value)
              ?? Nil
              !! $resolver.resolve-lexical-constant($key, :current-scope-only);

            # If the incoming value is a stub package (e.g. the `Foo` namespace
            # carrying a nested `Foo::Bar`) and no local declaration exists,
            # fall back to an outer-scope lookup. That way the stub's WHO
            # merges into an enclosing same-named package (such as a class
            # being declared) instead of installing a new lexical that would
            # shadow it.
            $existing := $resolver.resolve-lexical-constant($key)
              if !$existing
              && nqp::can($declarand,'is-stub')
              && $declarand.is-stub;

            if $existing {
                $existing.merge($declarand, :$resolver)
                  unless nqp::eqaddr(
                           $existing.compile-time-value,
                           $declarand.compile-time-value
                         );
            }

            # An enclosing scope declares the name as a stub package, as
            # `class Foo::Bar { use Foo }` does. The lexical gets the incoming
            # package and GLOBAL keeps the stub, as in the legacy frontend.
            # Units importing this one then declare their packages in that
            # stub rather than in another unit's class, whose stash each
            # precompiled unit of a chain would record and restore.
            elsif $globalish
              && (my $stub := self.IMPL-ENCLOSING-STUB(
                                     $resolver, $key, $declarand
                              )
                 ) {
                nqp::gethllsym('Raku','ModuleLoader').merge_globals(
                  $declarand.compile-time-value.WHO,
                  $stub.compile-time-value.WHO
                );
                $target-scope.merge-generated-lexical-declaration(
                  $declarand, :$resolver
                );
            }
            # A unit's mainline can write through a GLOBAL-rooted name
            # as it loads, vivifying a stub package in the merged GLOBAL
            # under a name its GLOBALish also carries. A fresh lexical
            # would shadow that stub and hide its symbols.
            else {
                $declarand := self.IMPL-MERGE-GLOBAL-STUB(
                  $resolver, $key, $declarand
                ) if $globalish;

                $target-scope.merge-generated-lexical-declaration(
                  $declarand, :$resolver
                );
            }

            my $categorical :=
              $key ~~ /^ '&' (\w+) [ ':<' (.+) '>' | ':«' (.+) '»' ] $/;

            nqp::push(
              self.categoricals,
              RakuAST::Categorical.new(
                :category(~$categorical[0]),
                :opname(  ~$categorical[1]),
                :subname(nqp::substr($key,1)),
                :$declarand
              )
            ) if $categorical;
        }
    }

    # Reconcile an imported top-level GLOBALish package with a same-named
    # entry already in the merged GLOBAL, applying the conflict rules of
    # ModuleLoader's merge_globals. Returns the declaration to install,
    # which carries the surviving package.
    method IMPL-MERGE-GLOBAL-STUB(
      RakuAST::Resolver $resolver,
                    str $key,
                     Mu $declarand
    ) {
        my $global := $resolver.get-global;

        # The WHO is a plain hash rather than a Stash in some compilation
        # contexts, such as an EVAL against an NQP-created GLOBALish.
        unless nqp::eqaddr($global,Mu) {
            my $who := $global.WHO;
            my $storage := nqp::ishash($who)
              ?? $who
              !! nqp::istype($who,Map)
                ?? nqp::getattr($who,Map,'$!storage')
                !! nqp::null;

            # Nothing to merge into
            return $declarand
              if nqp::isnull($storage)
              || nqp::isnull(my $current := nqp::atkey($storage,$key));

            $current  := nqp::decont($current);
            my $value := nqp::decont($declarand.compile-time-value);

            unless nqp::eqaddr($current,$value) {
                my $loader := nqp::gethllsym('Raku','ModuleLoader');

                # A stub gives way: the package GLOBAL holds stays canonical.
                if self.IMPL-IS-STUB-PACKAGE($value) {
                    $loader.merge_globals($current.WHO, $value.WHO);
                    $declarand := RakuAST::Declaration::Import.new(
                      :lexical-name($key),
                      :compile-time-value($current)
                    )
                }

                # A real package displaces the stub GLOBAL holds.
                elsif self.IMPL-IS-STUB-PACKAGE($current) {
                    $loader.merge_globals($value.WHO, $current.WHO);
                    nqp::bindkey($storage,$key,$value);
                }
            }
        }
        $declarand
    }

    # The declaration of a stub package named $key in a scope enclosing the
    # import, when the imported value is a package that is not a stub.
    method IMPL-ENCLOSING-STUB(
      RakuAST::Resolver $resolver,
                    str $key,
                     Mu $declarand
    ) {
        my $value := nqp::decont($declarand.compile-time-value);
        nqp::not_i(nqp::isconcrete($value.WHO))
          || self.IMPL-IS-STUB-PACKAGE($value)
          ?? Nil
          !! (my $outer := $resolver.resolve-lexical-constant($key))
            && self.IMPL-IS-STUB-PACKAGE(nqp::decont($outer.compile-time-value))
            ?? $outer
            !! Nil
    }

    method IMPL-IS-STUB-PACKAGE(Mu $value) {
        my $how := $value.HOW;
        my str $name := $how.HOW.name($how);
        $name eq 'Metamodel::PackageHOW' || $name eq 'KnowHOW'
    }

    method IMPL-IMPORT-EXPORTHOW(RakuAST::Resolver $resolver, Mu $handle) {
        return Nil
          unless nqp::defined(my $EXPORTHOW := $handle.export-how-package);

        my $iter := nqp::iterator($EXPORTHOW.FLATTENABLE_HASH);
        while $iter {
            my str $key := nqp::iterkey_s(nqp::shift($iter));
            my $value   := nqp::decont(nqp::iterval($iter));

            if $key eq 'SUPERSEDE' {
                my $declarators := self.superseded-declarators;
                for self.IMPL-STASH-HASH($value.WHO) {
                    nqp::bindkey($declarators,$_.key,nqp::decont($_.value));
                }
            }
            elsif $key eq 'DECLARE' {
                my $declarators := self.added-declarators;
                for self.IMPL-STASH-HASH($value.WHO) {
                    nqp::bindkey($declarators,$_.key,nqp::decont($_.value));
                }
            }
            # The legacy API behaves like an unchecked supersede.
            # It was supposed to go away long ago according to this
            # original comment:
            # XXX Can give deprecation warning in the future, remove
            # before 6.0.0.
            # However, we also land here when one declares an our
            # scoped EXPORTHOW package instead of a my scoped. This
            # will pick up all declarators declared in the setting.
            # So unfortunately we cannot error out here. Maybe the
            # setting's EXPORTHOW can be adapted?
            # Also there even seem to be spectests still using this
            # old API.
            elsif $key eq nqp::lc($key) {
                nqp::bindkey(self.unchecked-declarators,$key,$value);
            }

            # eh?
            else {
                $resolver.build-exception('X::EXPORTHOW::InvalidDirective',
                  directive => $key
                ).throw;
            }
        }
    }

    method IMPL-STASH-HASH(Mu $pkg) {
        nqp::ishash(my $hash := $pkg)
          ?? $hash
          !! $hash.FLATTENABLE_HASH
    }
}

# A use statement.
class RakuAST::Statement::Use
  is RakuAST::Statement
  does RakuAST::ModuleLoading
  does RakuAST::ProducesNil
  does RakuAST::BeginTime
{
    has RakuAST::Name       $.module-name;
    has RakuAST::Expression $.argument;

    method new(
            RakuAST::Name :$module-name!,
      RakuAST::Expression :$argument,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Use,
          '$!module-name', $module-name
        );
        nqp::bindattr($obj,RakuAST::Statement::Use,
          '$!argument',$argument // RakuAST::Expression
        );
        $obj.set-labels($labels);
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        CATCH {
            my $ex := $resolver.convert-exception($_);
            self.IMPL-LOCATE-EXCEPTION($ex);
            $ex.rethrow;
        }

        # Evaluate the argument to the module load, if any.
        my $arglist := self.IMPL-BEGIN-TIME-ARGLIST(
          $!argument, $resolver, $context
        );

        my $compunit := self.IMPL-LOAD-MODULE(
          $resolver, $context, $!module-name
        );

        self.IMPL-IMPORT(
          $resolver, $compunit.handle, $arglist,
          :module($!module-name.canonicalize)
        );
        self.IMPL-IMPORT-EXPORTHOW($resolver, $compunit.handle);

        # A package built as a tree resolves its declarator through these,
        # as the parser resolves it through the language braid.
        for self.superseded-declarators,
            self.added-declarators,
            self.unchecked-declarators
        -> @declarators {
            for @declarators {
                $resolver.declare-exporthow($_.key, nqp::decont($_.value));
            }
        }
    }

    method visit-children(Code $visitor) {
        $visitor($!module-name);
        $visitor($!argument) if nqp::isconcrete($!argument);
        self.visit-labels($visitor);
    }
}

# A use statement that names a language version, such as
# `use v6.e.PREVIEW`. The version selects the language of a file before
# its statement list is parsed, so the statement compiles to Nil and
# records what was written. A tree that holds one is compiled in the
# language of its compilation unit, which the statement cannot raise,
# like an EVAL cannot.
class RakuAST::Statement::LanguageVersion
  is RakuAST::Statement
  does RakuAST::ProducesNil
  does RakuAST::BeginTime
  does RakuAST::CheckTime
{
    has Mu $.version;

    method new(Mu $version) {
        nqp::die("A language version statement needs a Version, got "
          ~ $version.HOW.name($version)
        ) unless nqp::isconcrete($version)
          && $version.HOW.name($version) eq 'Version';

        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::LanguageVersion,
          '$!version',$version
        );
        $obj.set-labels(List);
        $obj
    }

    method visit-children(Code $visitor) {
        self.visit-labels($visitor);
    }

    # The revision is the letter after the 6, a globbed version names none
    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my @parts := self.IMPL-UNWRAP-LIST($!version.parts);
        if nqp::elems(@parts) > 1 && nqp::istype(@parts[1],Str) {
            my str $letter := @parts[1];
            if nqp::chars($letter) == 1
              && nqp::iscclass(nqp::const::CCLASS_ALPHABETIC,$letter,0) {
                my int $revision :=
                  nqp::getcomp('Raku').lvs.internal-from-p6($letter);
                my int $unit := nqp::unbox_i($context.language-revision);
                self.add-sorry(
                  $resolver.build-exception('X::AdHoc',
                    :payload("Cannot up language revision $unit to $revision in an EVAL")
                  )
                ) if $revision > $unit;
            }
        }
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        True
    }
}

# A need statement.
class RakuAST::Statement::Need
  is RakuAST::Statement
  does RakuAST::ModuleLoading
  does RakuAST::ProducesNil
  does RakuAST::BeginTime
{
    has List $!module-names;

    method new(List :$module-names!, List :$labels) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Need,
          '$!module-names',self.IMPL-UNWRAP-LIST($module-names)
        );
        $obj.set-labels($labels);
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        for $!module-names {
            self.IMPL-LOAD-MODULE($resolver, $context, $_);
        }
    }

    method module-names() { self.IMPL-WRAP-LIST($!module-names) }

    method visit-children(Code $visitor) {
        for $!module-names {
            $visitor($_);
        }
        self.visit-labels($visitor);
    }
}

# An import statement.
class RakuAST::Statement::Import
  is RakuAST::Statement
  does RakuAST::ModuleLoading
  does RakuAST::Lookup
  does RakuAST::ProducesNil
  does RakuAST::ParseTime
  does RakuAST::BeginTime
{
    has RakuAST::Name       $.module-name;
    has RakuAST::Expression $.argument;

    method new(
            RakuAST::Name :$module-name!,
      RakuAST::Expression :$argument,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Import,
          '$!module-name', $module-name
        );
        nqp::bindattr($obj,RakuAST::Statement::Import,
          '$!argument',$argument // RakuAST::Expression
        );
        $obj.set-labels($labels);
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier-parts('CompUnit', 'Handle') ]
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $resolved := $resolver.resolve-name-constant($!module-name);
        self.set-resolution($resolved) if $resolved;
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Evaluate the argument to the import, if any.
        my $arglist :=
          self.IMPL-BEGIN-TIME-ARGLIST($!argument, $resolver, $context);

        my $module := self.resolved-value;
        my $CompUnitHandle :=
          nqp::atpos(self.get-implicit-lookups,0).compile-time-value;
        my $handle := $CompUnitHandle.from-unit($module.WHO);

        self.IMPL-IMPORT(
          $resolver, $handle, $arglist, :module($!module-name.canonicalize)
        );
        self.IMPL-IMPORT-EXPORTHOW($resolver, $handle);
    }

    method visit-children(Code $visitor) {
        $visitor($!module-name);
        $visitor($!argument) if nqp::isconcrete($!argument);
        self.visit-labels($visitor);
    }
}

# A require statement.
class RakuAST::Statement::Require
  is RakuAST::Statement
  does RakuAST::Sinkable
  does RakuAST::ImplicitLookups
  does RakuAST::BeginTime
{
    has RakuAST::Name       $.module-name;
    has RakuAST::Expression $.file;
    has RakuAST::Expression $.argument;
    has List                $!arglist;
    has RakuAST::Package    $!module;
    has RakuAST::Node       $!existing-lookup;

    method new(
           RakuAST::Name :$module-name,
     RakuAST::Expression :$file,
     RakuAST::Expression :$argument
    ) {
        nqp::die('Must specify a module-name or a file')
          unless $module-name || $file;

        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Statement::Require,
          '$!module-name',$module-name // RakuAST::Name
        );
        nqp::bindattr($obj,RakuAST::Statement::Require,
          '$!file', $file // RakuAST::Expression
        );
        nqp::bindattr($obj,RakuAST::Statement::Require,
          '$!argument',$argument // RakuAST::Expression
        );
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier-parts(
            'CompUnit', 'DependencySpecification'
          ),
          RakuAST::Type::Setting.from-identifier-parts(
            'CompUnit', 'RepositoryRegistry'
          )
        ]
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Evaluate the argument to the import, if any.
        my @arglist := self.IMPL-BEGIN-TIME-ARGLIST(
          $!argument, $resolver, $context
        );
        nqp::bindattr(self,RakuAST::Statement::Require,'$!arglist',@arglist);

        my $target-scope := $resolver.current-scope;
        my $stash := Stash.new;
        $context.ensure-sc($stash);
        $target-scope.merge-generated-lexical-declaration(
          RakuAST::VarDeclaration::Implicit::RequireSymbols.new(
            :name<%?REQUIRE-SYMBOLS>,
            :value($stash)
          ),
          :$resolver
        );

        if @arglist {
            for @arglist {
                $target-scope.merge-generated-lexical-declaration(
                  RakuAST::Type::Capture.from-identifier($_.Str),
                  :$resolver
                );
            }
        }

        my $module-name := $!module-name;
        if $module-name && !$module-name.is-indirect-lookup {
            my $top := nqp::atpos(self.IMPL-UNWRAP-LIST($module-name.parts),0);
            my $resolved := $resolver.resolve-name(RakuAST::Name.new($top));
            nqp::bindattr(self,RakuAST::Statement::Require,
              '$!existing-lookup',$resolved
            );

            my $module := RakuAST::Package.new(
              :name($module-name.without-colonpairs),
              :scope<my>,
              :is-require-stub
            );

            nqp::bindattr(self,RakuAST::Statement::Require,'$!module',$module);
            $module.to-begin-time($resolver, $context);
            $module.set-is-stub(True);
        }

        Nil
    }

    method IMPL-SHORT-NAME(RakuAST::IMPL::QASTContext $context) {
        my $module-name := $!module-name;
        if $module-name.is-indirect-lookup {
            if $module-name.is-multi-part {
                my $qast  := QAST::Op.new(:op<call>, :name('&infix:<,>'));
                my @parts := nqp::clone(
                  $module-name.IMPL-UNWRAP-LIST($module-name.parts)
                );
                # The leading `::` of `::('Foo')::('Bar')` is an empty part.
                nqp::shift(@parts) if nqp::istype(
                  nqp::atpos(@parts,0),RakuAST::Name::Part::EmptyEdge
                );
                for @parts {
                    $qast.push(
                      $_.IMPL-QAST-INDIRECT-LOOKUP-PART($context, Mu, 0)
                    );
                }
                QAST::Op.new(:op<callmethod>, :name<join>, # XXX why at runtime?
                  $qast,
                  QAST::SVal.new(:value<::>)
                )
            }
            else {
                $module-name.indirect-lookup-part.expr.IMPL-TO-QAST($context)
            }
        }
        else {
            QAST::SVal.new(:value($module-name.canonicalize(:colonpairs(0))))
        }
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        my $lookups  := self.get-implicit-lookups;
        my $depspec  := nqp::atpos($lookups,0).compile-time-value;
        my $registry := nqp::atpos($lookups,1).compile-time-value;

        my $module-name := $!module-name;
        my $head-qast :=
          QAST::Op.new(:op<callmethod>, :name<head>,
            QAST::WVal.new(:value($registry))
          );

        my $compunit-qast;
        my $file;
        my $spec;
        if $module-name
          && (my $file-cp := $module-name.first-colonpair('file')) {
            $file := $file-cp.IMPL-VALUE-QAST($context);
        }

        if $module-name && nqp::not_i(nqp::defined($file)) {
            my $short-name := self.IMPL-SHORT-NAME($context);
            $short-name.named('short-name');
            $spec := QAST::Op.new(:op<callmethod>, :name<new>,
              QAST::WVal.new(:value($depspec)),
              $short-name,
            );

            # Carry a `require Foo:ver(...):auth(...):api(...):from(...)`
            # constraint into the dependency specification. Without this the
            # adverbs stay in the short-name and the module is looked up under a
            # name like "Foo:ver<...>", which never resolves.
            my constant ADVERBS  := ['ver', 'auth', 'api', 'from'];
            my constant MATCHERS :=
              ['version-matcher', 'auth-matcher', 'api-matcher', 'from'];
            my int $i := -1;
            nqp::while(
              nqp::islt_i(++$i,4),
              nqp::if(
                (my $cp :=$module-name.first-colonpair(nqp::atpos(ADVERBS,$i))),
                nqp::stmts(
                  (my $matcher := $cp.IMPL-VALUE-QAST($context)),
                  $matcher.named(nqp::atpos(MATCHERS,$i)),
                  $spec.push($matcher)
                )
              )
            );

            $compunit-qast := QAST::Op.new(:op<callmethod>, :name<need>,
              $head-qast,
              $spec
            );
        }
        else {
            $compunit-qast := QAST::Op.new(:op<callmethod>, :name<load>,
              $head-qast,
              QAST::Op.new(:op<callmethod>, :name<IO>,
                ($file // $!file.IMPL-TO-QAST($context))
              )
            );
        }

        my $require-qast := QAST::Op.new(:op<call>, :name<&REQUIRE_IMPORT>,
          $compunit-qast
        );

        # A list of the components of pre-existing outer symbols name (if any)
        my $existing-path := QAST::Var.new(:name('Any'), :scope<lexical>);

        # The top level package object of pre-existing outer package (if any)
        my $top-existing := QAST::Var.new(:name('Any'), :scope<lexical>);

        # The name of the lexical stub we insert (if any)
        my $lexical-stub;
        if $module-name && !$module-name.is-indirect-lookup {
            my $current    := nqp::null;
            my @components := nqp::clone(
              self.IMPL-UNWRAP-LIST($module-name.parts)
            );
            my $top := @components.shift.name;
            $existing-path := QAST::Op.new(:op<call>, :name('&infix:<,>'));

            my $existing-lookup := $!existing-lookup;
            if $existing-lookup
              && nqp::istype($existing-lookup,RakuAST::CompileTimeValue) {
                my $existing := $existing-lookup.compile-time-value;
                $current := nqp::who($existing);
                $top-existing := QAST::WVal.new(:value($existing));
                $existing-path.push(QAST::SVal.new(:value($top)));
            }
            else {
                $lexical-stub := QAST::SVal.new(:value($top));
            }

            unless nqp::isnull($current) {
                for @components -> $component-part {
                    my $component := $component-part.name;
                    if nqp::existskey($current,$component) {
                        $existing-path.push(QAST::SVal.new(:value($component)));
                        $current := nqp::who(nqp::atkey($current,$component));
                    }
                    else {
                        last;
                    }
                }
            }
        }

        $require-qast.push($existing-path);
        $require-qast.push($top-existing);
        $require-qast.push(
          $lexical-stub // QAST::Var.new(:name<Any>, :scope<lexical>)
        );

        if $module-name && $!module {
            my $scalar := $!module.compile-time-value;
            $context.ensure-sc($scalar);
            $require-qast.push(QAST::WVal.new(:value($scalar)));

            my $name-parts := QAST::Op.new(:op<call>, :name('&infix:<,>'));
            for self.IMPL-UNWRAP-LIST($module-name.parts) {
                $name-parts.push: QAST::SVal.new(:value($_.name));
            }
            $context.ensure-sc($name-parts);
            $require-qast.push($name-parts);
        }
        else {
            $require-qast.push(QAST::WVal.new(:value(Any)));
            $require-qast.push(QAST::WVal.new(:value(Any)));
        }
        if $!argument {
            for $!arglist {
                $require-qast.push(QAST::SVal.new(:value($_.Str)));
            }
        }

        my $qast := QAST::Stmts.new;
        $qast.push($require-qast);
        unless self.sunk {
            $qast.push: $module-name
              ?? $module-name.without-colonpairs.IMPL-QAST-INDIRECT-LOOKUP(
                   $context
                 )
              !! $!file.IMPL-TO-QAST($context);
        }
        $qast
    }

    method visit-children(Code $visitor) {
        for $!module-name, $!file, $!argument, $!module {
            $visitor($_) if nqp::isconcrete($_);
        }
    }
}
