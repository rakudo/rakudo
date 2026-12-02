# A for loop.
class RakuAST::Statement::For
  is RakuAST::Statement
  is RakuAST::Term
  does RakuAST::ForLoopImplementation
  does RakuAST::SinkPropagator
  does RakuAST::BlockStatementSensitive
  does RakuAST::ImplicitBlockSemanticsProvider
  does RakuAST::ImplicitLookups
{
    # The thing to iterate over.
    has RakuAST::Expression $.source;

    # The body of the loop.
    has RakuAST::Block $.body;

    # The block to run if nothing to iterate over
    has RakuAST::Block $.otherwise;

    # The mode of evaluation, (defaults to serial, may be race or hyper also).
    has str $.mode;

    # Set when the optimize pass has approved lowering a CORE integer-range
    # source to a native counting loop.
    has int $!can-lower-range;

    method new(
      RakuAST::Expression :$source!,
           RakuAST::Block :$body!,
           RakuAST::Block :$otherwise,
                      str :$mode,
                     List :$labels
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Statement::For, '$!source', $source);
        nqp::bindattr($obj, RakuAST::Statement::For, '$!body', $body);
        nqp::bindattr($obj, RakuAST::Statement::For, '$!otherwise', $otherwise);
        nqp::bindattr_s($obj,RakuAST::Statement::For,'$!mode',
          $mode || 'serial'
        );
        $obj.set-labels($labels);
        $obj
    }

    method replace-mode(str $mode) {
        nqp::bindattr_s(self, RakuAST::Statement::For, '$!mode', $mode);
        Nil
    }

    method replace-otherwise(RakuAST::Block $otherwise) {
        nqp::bindattr(self, RakuAST::Statement::For, '$!otherwise', $otherwise);
        Nil
    }

    method propagate-sink(Bool $is-sunk) {
        $!source.apply-sink(False);
        $!body.apply-sink(self.IMPL-DISCARD-RESULT ?? True !! False);
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        $!body.set-implicit-topic(True, :required);
    }

    method visit-children(Code $visitor) {
        $visitor($!source);
        $visitor($!body);
        $visitor($!otherwise) if nqp::isconcrete($!otherwise);
        self.visit-labels($visitor);
    }

    method IMPL-DISCARD-RESULT() {
        self.is-block-statement || self.sunk
    }

    method IMPL-SET-CAN-LOWER-RANGE(int $on) {
        nqp::bindattr_i(self, RakuAST::Statement::For, '$!can-lower-range', $on)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Var::Lexical::Setting.new(
            :desigilname(RakuAST::Name.from-identifier('IterationEnd'))
          ),
          RakuAST::Type::Setting.from-identifier('Nil'),
        ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # Figure out the execution mode modifiers to apply.
        my str $mode := $!mode;
        my str $after-mode := '';
        if $!otherwise {
            $mode := 'serial';
            $after-mode := 'eager';
        }
        elsif $mode eq 'lazy' {
            $mode := 'serial';
            $after-mode := 'lazy';
        }
        else {
            $after-mode := self.IMPL-DISCARD-RESULT ?? 'sink' !! 'eager';
        }

        my $label := nqp::ifnull(
          nqp::atpos(self.IMPL-UNWRAP-LIST(self.labels),0),
          RakuAST::Label
        );

        # A sunk serial for loop with a simple enough body iterates its
        # source directly rather than delegating to its map method.
        if $mode eq 'serial' && $after-mode eq 'sink'
          && self.IMPL-CAN-USE-STATEMENT-FORM($!body) {
            my @lookups := self.get-implicit-lookups;
            my $Nil := nqp::atpos(@lookups,1).resolution.compile-time-value;

            my int $flatten  := $!body.IMPL-FLATTEN-APPROVED;
            my $flatten-body := $flatten ?? $!body !! Mu;
            my $body-qast    := $flatten ?? Mu !! $!body.IMPL-TO-QAST($context);

            # An integer range or sequence source the optimize pass
            # approved becomes a native counting loop, unless a bound
            # turns out not to be a native-friendly integer.
            if $!can-lower-range
              && nqp::not_i(nqp::isconcrete($label))
              && !$!body.has-any-phasers {
                my $qast := self.IMPL-TO-QAST-RANGE(
                  $context, $!source, $body-qast, $Nil, :$flatten-body
                );
                return $qast unless nqp::eqaddr($qast,Mu);
            }

            self.IMPL-TO-QAST-STATEMENT(
              $context,
              $!source.IMPL-TO-QAST($context),
              $body-qast,
              $label,
              nqp::atpos(@lookups,0).resolution.compile-time-value,
              $Nil,
              :$flatten-body
            );
        }

        # Delegate to the for loop compilation helper (which we pass various
        # attributes to in order to make it callable for the statement modifier
        # form also).
        else {
            my $qast := self.IMPL-FOR-QAST(
              $context,
              $mode,
              $after-mode,
              $!source.IMPL-TO-QAST($context),
              $!body.IMPL-TO-QAST($context),
              $label
            );

            $!otherwise
              ?? QAST::Op.new(:op<unless>,
                   $qast,
                   QAST::Op.new(:op<call>, $!otherwise.IMPL-TO-QAST($context))
                 )
              !! $qast
        }
    }
}
