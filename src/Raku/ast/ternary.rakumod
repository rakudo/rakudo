#-------------------------------------------------------------------------------
# Ternaries

# The ternary conditional operator (?? !!).
class RakuAST::Ternary
  is RakuAST::Expression
  does RakuAST::SinkPropagator
{
    has RakuAST::Expression $.condition;
    has RakuAST::Expression $.then;
    has RakuAST::Expression $.else;

    method new(RakuAST::Expression :$condition!, RakuAST::Expression :$then!,
            RakuAST::Expression :$else!) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Ternary,'$!condition',$condition);
        nqp::bindattr($obj,RakuAST::Ternary,'$!then',$then);
        nqp::bindattr($obj,RakuAST::Ternary,'$!else',$else);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!condition);
        $visitor($!then);
        $visitor($!else);
    }

    method properties() { OperatorProperties.infix('?? !!') }

    method needs-sink-call() { False }

    method propagate-sink(Bool $is-sunk) {
        $!condition.apply-sink(False);
        $!then.apply-sink($is-sunk);
        $!else.apply-sink($is-sunk);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<if>,
          $!condition.IMPL-TO-QAST($context),
          $!then.IMPL-TO-QAST($context),
          $!else.IMPL-TO-QAST($context)
        )
    }

    # An evaluation at BEGIN time runs only the branch the condition picks,
    # as the compiled conditional does. A branch such as a WhateverCode comes
    # out as the value it is, beside a condition that needs compiling.
    method IMPL-CAN-INTERPRET() {
        self.IMPL-CAN-INTERPRET-OPERAND($!condition, :compile)
          && self.IMPL-CAN-INTERPRET-OPERAND($!then, :compile)
          && self.IMPL-CAN-INTERPRET-OPERAND($!else, :compile)
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.IMPL-INTERPRET-OR-COMPILE($ctx, -> {
            self.IMPL-INTERPRET-OPERAND($ctx,
              self.IMPL-INTERPRET-OPERAND($ctx, $!condition)
                ?? $!then
                !! $!else
            )
        })
    }

    method IMPL-FRAME-OPERANDS() { [$!condition, $!then, $!else] }
}
