# The base of all statement prefixes.
class RakuAST::StatementPrefix
  is RakuAST::Term
{
    has RakuAST::Blorst $.blorst;

    method new(RakuAST::Blorst $blorst) {
        my $obj := nqp::create(self);
        unless self.allowed-on-for-statement {
            if nqp::istype($blorst, RakuAST::Statement::For) {
                nqp::die('Do not use this statement prefix on a RakuAST::Statement::For; ' ~
                    'instead, set the mode on that node');
            }
        }
        nqp::bindattr($obj,RakuAST::StatementPrefix,'$!blorst',$blorst);
        $obj
    }

    method allowed-on-for-statement() { True }

    method IMPL-CALLISH-QAST(RakuAST::IMPL::QASTContext $context) {
        my $qast := $!blorst.IMPL-TO-QAST($context);

        if nqp::istype($!blorst,RakuAST::Block) {
            $!blorst.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);
            QAST::Op.new(:op<call>, $qast)
        }
        else {
            $qast
        }
    }

    method visit-children(Code $visitor) { $visitor($!blorst) }
}

# The `do` statement prefix.
class RakuAST::StatementPrefix::Do
  is RakuAST::StatementPrefix
  does RakuAST::SinkPropagator
{
    method type() { "do" }

    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink($is-sunk);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        self.IMPL-CALLISH-QAST($context)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }
}

# The `quietly` statement prefix.
class RakuAST::StatementPrefix::Quietly
  is RakuAST::StatementPrefix
  does RakuAST::SinkPropagator
{
    method type() { "quietly" }

    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink($is-sunk);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<handle>,
          self.IMPL-CALLISH-QAST($context),
          'WARN', QAST::Op.new(:op<resume>, QAST::Op.new(:op<exception>))
        )
    }
}

# Base class for statement prefixes that call a method by "type" name
class RakuAST::StatementPrefix::CallMethod
  is RakuAST::StatementPrefix
{
    method type() { nqp::die('Must have a type specified') }

    # default for these cases is False
    method allowed-on-for-statement() { False }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<callmethod>, :name(self.type),
          self.IMPL-CALLISH-QAST($context),
        )
    }
}

# The `race` statement prefix.
class RakuAST::StatementPrefix::Race
  is RakuAST::StatementPrefix::CallMethod
{
    method type() { "race" }
}

# The `hyper` statement prefix.
class RakuAST::StatementPrefix::Hyper
  is RakuAST::StatementPrefix::CallMethod
{
    method type() { "hyper" }
}

# The `lazy` statement prefix.
class RakuAST::StatementPrefix::Lazy
  is RakuAST::StatementPrefix::CallMethod
{
    method type() { "lazy" }
}

# The `eager` statement prefix.
class RakuAST::StatementPrefix::Eager
  is RakuAST::StatementPrefix::CallMethod
{
    method type() { "eager" }
    method allowed-on-for-statement() { True }
}

# The `sink` statement prefix.
class RakuAST::StatementPrefix::Sink
  is RakuAST::StatementPrefix::CallMethod
{
    method type() { "sink" }
    method allowed-on-for-statement() { True }
}

# Done by statement prefixes that insist on thunking expressions into a code
# object.
role RakuAST::StatementPrefix::Thunky
  does RakuAST::Code
  does RakuAST::Meta
  does RakuAST::BeginTime
{
    method creates-block() {
        nqp::istype(self.blorst, RakuAST::Block) ?? False !! True;
    }

    # A phaser that the block around it fires belongs to that block, which
    # declares it.
    method IMPL-DECLARED-BY-ITS-SCOPE() {
        nqp::istype(self,RakuAST::StatementPrefix::Phaser::Block)
          || nqp::istype(self,RakuAST::StatementPrefix::Phaser::Enter)
    }

    # A compilation of the prefix on its own declares the code and the state in
    # it that a scope around it declares too.
    method IMPL-EXTRA-BEGIN-TIME-DECLS(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my @decls := self.IMPL-SCOPE-OWNED-CODE-WITHIN;
        nqp::push(@decls,$_) for self.IMPL-STATE-FOR-SCOPE-AROUND;
        @decls
    }

    # The state in the prefix, which the scope around it declares.
    method IMPL-STATE-FOR-SCOPE-AROUND() { self.IMPL-STATE-WITHIN }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        # Block, already has a meta-object.
        if nqp::istype(self.blorst,RakuAST::Block) {
            self.blorst.meta-object
        }

        # Create code object with default empty signature.
        else {
            my $signature := nqp::create(Signature);
            nqp::bindattr($signature,Signature,'@!params',nqp::list);
            my $code := nqp::create(Code);
            nqp::bindattr($code,Code,'$!signature',$signature);
            $code
        }
    }

    # True for a thunk that runs once per program (a compile or init phaser).
    method IMPL-THUNK-RUNS-ONCE() { False }

    # Gather the state variables the thunked statement declares, without
    # descending into a nested block, which keeps its own state.
    method IMPL-COLLECT-THUNK-STATE-DECLS($node, @decls) {
        unless nqp::istype($node, RakuAST::Block) {
            if nqp::istype($node,RakuAST::ImplicitDeclarations) {
                for $node.get-implicit-declarations -> $decl {
                    nqp::push(@decls,$decl)
                      if nqp::istype(
                        $decl,RakuAST::VarDeclaration::Implicit::State
                    ) && $decl.is-simple-lexical-declaration;
                }
            }
            $node.visit-children(-> $child {
                self.IMPL-COLLECT-THUNK-STATE-DECLS($child, @decls) if nqp::isconcrete($child);
            });
        }
        Nil
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        if nqp::istype(self.blorst, RakuAST::Block) {
            self.blorst.IMPL-QAST-FORM-BLOCK(
              $context, :$blocktype, :$expression
            )
        }
        else {
            my $stmts := QAST::Stmts.new;
            my $block := QAST::Block.new(:blocktype<declaration_static>,
              $stmts
            );

            # A frame's location comes from its first annotation, and only
            # a statement node carries one, so stamp the statements: with
            # no annotation a backtrace leaves the thunk's frame out. The
            # prefix node itself carries no origin; the thunked code does.
            self.blorst.IMPL-SET-NODE($stmts, :key);

            if nqp::istype(self,RakuAST::ImplicitDeclarations) {
                for self.get-implicit-declarations -> $decl {
                    nqp::push($stmts,$decl.IMPL-QAST-DECL($context))
                      if $decl.is-simple-lexical-declaration;
                }
            }

            if nqp::istype($expression,RakuAST::ImplicitDeclarations) {
                for $expression.get-implicit-declarations -> $decl {
                    nqp::push($stmts,$decl.IMPL-QAST-DECL($context))
                      if nqp::istype(
                        $decl,RakuAST::VarDeclaration::Implicit::State
                    ) && $decl.is-simple-lexical-declaration;
                }
            }
            # Declare that state here. Left in the enclosing scope, its
            # p6stateinit never fires for the thunk call and `once` is skipped.
            if self.IMPL-THUNK-RUNS-ONCE {
                self.IMPL-COLLECT-THUNK-STATE-DECLS(
                  self.blorst, my @state-decls
                );
                for @state-decls -> $decl {
                    nqp::push($stmts,$decl.IMPL-QAST-DECL($context));
                }
            }
            $stmts.push(self.IMPL-QAST-NESTED-BLOCK-DECLS($context));
            $stmts.push(self.blorst.IMPL-TO-QAST($context));
            $block.arity(0);
            $block
        }
    }

    method IMPL-CODE-CARRIER() {
        nqp::istype(self.blorst, RakuAST::Block) ?? self.blorst !! self
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        nqp::istype(self.blorst, RakuAST::Block)
             # Block already, so we need add nothing.
          ?? QAST::Op.new(:op<null>)
          !! self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>)
    }

    # Since we thunk statements, we must not use their QAST directly anymore
    # and instead generate a call to the block we created.
    method IMPL-CALLISH-QAST(RakuAST::IMPL::QASTContext $context) {
        my $blorst := self.blorst;

        if nqp::istype($blorst, RakuAST::Block) {
            $blorst.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);
            QAST::Op.new(:op<call>, $blorst.IMPL-TO-QAST($context))
        }
        else {
            QAST::Op.new(:op<call>, self.IMPL-CLOSURE-QAST($context))
        }
    }
}

# The `try` statement prefix. Thunky, so the statement form runs its
# expression in a called code object like the traditional grammar, where
# a backtrace shows the call as a frame.
class RakuAST::StatementPrefix::Try
  is RakuAST::StatementPrefix
  does RakuAST::StatementPrefix::Thunky
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitLookups
{
    method new(RakuAST::Blorst $blorst) {

        # A try block throws a Failure produced inside it, then catches it here,
        # rather than letting it leak out as a value (for example as the
        # argument of a `return`). This is the runtime half of `use fatal`;
        # it does not turn the block's compile-time worries into sorries the
        # way `use fatal` does, so code that merely warns still compiles.
        # An explicit `use fatal`/`no fatal` in the block sets its own flag
        # and is left alone.
        $blorst.set-fatalize-failures(True)
          if nqp::istype($blorst,RakuAST::Block)
          && !nqp::isconcrete($blorst.fatal);

        nqp::findmethod(RakuAST::StatementPrefix,'new')(self, $blorst)
    }

    method type() { "try" }

    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink(False);
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Nil'),
          RakuAST::Var::Lexical.new('$!'),
          RakuAST::Type::Setting.from-identifier('Failure'),
        ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # If it's a block that already has a CATCH handler, just run it.
        my $blorst := self.blorst;
        if nqp::istype($blorst,RakuAST::Block)
          && $blorst.IMPL-HAS-CATCH-HANDLER {
            self.IMPL-CALLISH-QAST($context)
        }

        # Otherwise, need to wrap it in exception handler logic.
        else {
            my $lookups := self.get-implicit-lookups;
            my $nil     := nqp::atpos($lookups,0).IMPL-TO-QAST($context);
            my $bang    := nqp::atpos($lookups,1).IMPL-TO-QAST($context);
            my $Failure := nqp::atpos($lookups,2).IMPL-TO-QAST($context);

            my str $name := QAST::Node.unique('fatalizee');
            my $qast     := self.IMPL-CALLISH-QAST($context);

            # Success path puts Nil into $! and evaluates to the block.
            my $success := QAST::Stmts.new(:resultchild(0),
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:$name, :scope<local>, :decl<var>),
                  $qast
                )
            );

            # A block result that is a Failure is sunk, so the block evaluates
            # to it without it going off later. Under an explicit `no fatal`
            # the block keeps soft Failures as values, so leave the result be.
            $success.push(
              QAST::Op.new(:op<if>,
                QAST::Op.new(:op<istype>,
                  QAST::Var.new(:$name, :scope<local>),
                  $Failure,
                ),
                QAST::Op.new(:op<callmethod>, :name<sink>,
                  QAST::Var.new(:$name, :scope<local>)
                )
              )
            ) unless nqp::istype($blorst,RakuAST::Block)
              && nqp::isconcrete($blorst.fatal)
              && !$blorst.fatal;

            QAST::Op.new(:op<handle>,
              QAST::Stmt.new(:resultchild(0),
                $success,
                QAST::Op.new(:op<p6store>, $bang, $nil)
              ),

              # On failure, capture the exception object into $!.
              'CATCH',
              QAST::Stmts.new(
                QAST::Op.new(:op<p6store>,
                  $bang,
                  QAST::Op.new(:op<call>, :name<&EXCEPTION>,
                    QAST::Op.new(:op<exception>)
                  ),
                ),
                $nil
              )
            )
        }
    }
}


# The `gather` statement prefix.
class RakuAST::StatementPrefix::Gather
  is RakuAST::StatementPrefix
  does RakuAST::StatementPrefix::Thunky
  does RakuAST::SinkPropagator
{
    method type() { "gather" }

    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink(True);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<call>, :name<&GATHER>,
          self.IMPL-CLOSURE-QAST($context)
        )
    }
}

# Statement prefix base class for generic blorst handling
class RakuAST::StatementPrefix::Blorst
  is RakuAST::StatementPrefix
  does RakuAST::StatementPrefix::Thunky
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitBlockSemanticsProvider
{
    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink(False);
    }

    method apply-implicit-block-semantics(:$resolver, :$context) {
        self.blorst.set-fresh-variables(:match, :exception)
          if nqp::istype(self.blorst,RakuAST::Block);
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.blorst.to-begin-time($resolver, $context);
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        if nqp::istype(self.blorst, RakuAST::Block) {
            self.blorst.IMPL-QAST-FORM-BLOCK(
              $context, :$blocktype, :$expression
            )
        }
        else {
            my $block := QAST::Block.new(:blocktype<declaration_static>,
              QAST::Stmts.new(
                RakuAST::VarDeclaration::Implicit::Special.new(
                  :name('$/')
                ).IMPL-QAST-DECL($context),
                RakuAST::VarDeclaration::Implicit::Special.new(
                  :name('$!')
                ).IMPL-QAST-DECL($context),
                self.IMPL-QAST-NESTED-BLOCK-DECLS($context),
                self.blorst.IMPL-TO-QAST($context)
              )
            );
            $block.arity(0);
            $block
        }
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Op.new(:op<call>, :name('&' ~ nqp::uc(self.type)),
          self.IMPL-CLOSURE-QAST($context)
        )
    }
}

# The `once` statement prefix.
class RakuAST::StatementPrefix::Once
  is RakuAST::StatementPrefix::Blorst
  does RakuAST::ImplicitDeclarations
{
    has str $!state-name;
    has RakuAST::VarDeclaration::Implicit::State $!state-decl;

    method type() { "once" }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        my $state-name := QAST::Node.unique('once_');
        nqp::bindattr_s(self,RakuAST::StatementPrefix::Once,
          '$!state-name',$state-name
        );
        my $state-decl := RakuAST::VarDeclaration::Implicit::State.new(
          $state-name, :sentinel
        );
        nqp::bindattr(self,RakuAST::StatementPrefix::Once,
          '$!state-decl', $state-decl
        );

        [
            $state-decl
        ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {

        # A once in a sub in a role body reaches code generation before the
        # enclosing scope has produced this once's implicit state declaration,
        # so produce it now. The declaration itself is emitted afterwards, when
        # the block gathers its declarations.
        self.get-implicit-declarations unless nqp::isconcrete($!state-decl);

        # The state variable starts out holding a private sentinel. Testing
        # its value rather than nqp::p6stateinit makes the once fire exactly
        # once per clone of the frame that owns the variable, even when the
        # once runs inside a phaser or other thunk with a frame of its own.
        QAST::Op.new(:op<decont>,
          QAST::Op.new(:op<if>,
            $!state-decl.IMPL-SENTINEL-TEST-QAST($context),
            QAST::Op.new(:op<p6store>,
              QAST::Var.new(:name($!state-name), :scope<lexical>),
              QAST::Op.new(:op<call>, self.IMPL-CLOSURE-QAST($context))
            ),
            QAST::Var.new(:name($!state-name), :scope<lexical>)
          )
        )
    }
}

# The `start` statement prefix.
class RakuAST::StatementPrefix::Start
  is RakuAST::StatementPrefix::Blorst
  does RakuAST::ImplicitLookups
{
    method type() { "start" }

    # Nothing can observe the result of a discarded Promise. So a sunk start
    # sinks its code, which runs a loop eagerly and throws a Failure.
    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink($is-sunk);
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Promise'),
          RakuAST::Type::Setting.from-identifier('True'),
        ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $lookups := self.get-implicit-lookups;
        my $qast := QAST::Op.new(:op<callmethod>, :name<start>,
          nqp::atpos($lookups,0).IMPL-TO-QAST($context),
          self.IMPL-CLOSURE-QAST($context)
        );
        unless $context.lang-version eq 'c' {
            my $true := nqp::atpos($lookups,1).IMPL-TO-QAST($context);
            $true.named('report-broken-if-sunk');
            $qast.push($true);
        }
        $qast
    }
}

# # Base class for prefixes that can have whenevers in them
class RakuAST::StatementPrefix::Wheneverable
  is RakuAST::StatementPrefix::Blorst
  does RakuAST::AttachTarget
{
    has List $!whenevers;

    method new(RakuAST::Blorst $blorst?) {
        my $obj := nqp::create(self);
        unless self.allowed-on-for-statement {
            if nqp::istype($blorst, RakuAST::Statement::For) {
                nqp::die('Do not use this statement prefix on a RakuAST::Statement::For; ' ~
                    'instead, set the mode on that node');
            }
        }
        nqp::bindattr($obj,RakuAST::StatementPrefix,
          '$!blorst', $blorst // RakuAST::Blorst
        );
        $obj
    }

    method replace-blorst(RakuAST::Blorst $blorst) {
        nqp::bindattr(self,RakuAST::StatementPrefix,'$!blorst',$blorst);
    }

    method attach-target-names() {
        ['wheneverable']
    }

    method IMPL-WHENEVER-COUNT() {
        nqp::isconcrete($!whenevers) && nqp::elems($!whenevers)
    }

    method IMPL-ADD-WHENEVER(RakuAST::Statement::Whenever $whenever) {
        nqp::push(
          $!whenevers
            // nqp::bindattr(self,RakuAST::StatementPrefix::Wheneverable,
                 '$!whenevers',[]
               ),
          $whenever
        )
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my str $name := '&' ~ nqp::uc(self.type);
        my $blorst   := self.blorst;

        if $context.language-revision > 1
          && self.IMPL-WHENEVER-COUNT == 1 {
            $name := $name ~ '-ONE-WHENEVER'
              if nqp::istype($blorst,RakuAST::Statement::Whenever)
              || (nqp::istype($blorst,RakuAST::Block)
                    && $blorst.body.statement-list.single-last-whenever
                  );
        }

        QAST::Op.new(:op<call>, :$name,
          self.IMPL-CLOSURE-QAST($context)
        )
    }
}

# The `react` statement prefix.
class RakuAST::StatementPrefix::React
  is RakuAST::StatementPrefix::Wheneverable
{
    method type() { "react" }
}

# The `supply` statement prefix.
class RakuAST::StatementPrefix::Supply
  is RakuAST::StatementPrefix::Wheneverable
{
    has int $!one-emit;

    method type() { "supply" }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-LOWER-ONE-EMIT;
        nqp::findmethod(RakuAST::StatementPrefix::Blorst,'PERFORM-BEGIN')(
          self, $resolver, $context
        )
    }

    # A supply whose whole body is a single `emit EXPR` doesn't need the
    # supply concurrency machinery: rewrite the body to just EXPR and route
    # it to &SUPPLY-ONE-EMIT, whose tappable evaluates the block and emits
    # its return value, quitting on a thrown or failed evaluation.
    method IMPL-LOWER-ONE-EMIT() {

        unless self.IMPL-WHENEVER-COUNT {
            my $blorst := self.blorst;
            my $stmt;
            if nqp::istype($blorst,RakuAST::Block) {
                my @stmts := $blorst.body.statement-list.code-statements;
                $stmt := nqp::atpos(@stmts,0) if nqp::elems(@stmts) == 1;
            }
            else {
                $stmt := $blorst;
            }

            if nqp::istype($stmt,RakuAST::Statement::Expression)
              && !$stmt.condition-modifier
              && !$stmt.loop-modifier {
                my $call := $stmt.expression;
                if nqp::istype($call,RakuAST::Call::Name)
                  && $call.name.is-identifier
                  && $call.name.canonicalize eq 'emit'
                  && $call.arglist.IMPL-IS-ONE-POS-ARG {
                    $stmt.set-expression($call.arglist.arg-at-pos(0));
                    nqp::bindattr_i(self,RakuAST::StatementPrefix::Supply,
                      '$!one-emit',1
                    );
                }
            }
        }
        Nil
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $!one-emit
          ?? QAST::Op.new(:op<call>, :name<&SUPPLY-ONE-EMIT>,
               self.IMPL-CLOSURE-QAST($context)
             )
          !! nqp::findmethod(
               RakuAST::StatementPrefix::Wheneverable,'IMPL-EXPR-QAST'
             )(self, $context)
    }
}

# Done by all phasers. Serves as little more than a marker for phasers, for
# easing locating them all.
class RakuAST::StatementPrefix::Phaser
  is RakuAST::StatementPrefix {
    method dump-markers() { '🛸' }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Avoid worries about sink context
    }
}

# Done by all phasers that don't produce a result.
class RakuAST::StatementPrefix::Phaser::Sinky
  is RakuAST::StatementPrefix::Phaser
  does RakuAST::ImplicitLookups
  does RakuAST::SinkPropagator
{
    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink(True);
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('Nil') ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context);
    }
}

# The BEGIN phaser.
class RakuAST::StatementPrefix::Phaser::Begin
  is RakuAST::StatementPrefix::Phaser
  does RakuAST::StatementPrefix::Thunky
{
    has Mu  $!value;
    has int $!has-value;

    method type() { "BEGIN" }

    method IMPL-THUNK-RUNS-ONCE() { True }

    # Perform BEGIN-time evaluation.
    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-STUB-CODE($resolver, $context);

        self.blorst.propagate-sink(False)
          if nqp::istype(self.blorst,RakuAST::Block);

        self.IMPL-MARK-BEGIN-PERFORMED; # avoid infinite loop
        my $producer := self.meta-object;

        # Compile the block now, so an error in compiling it is reported
        # as itself rather than as a failure of running the BEGIN.
        my $compstuff := nqp::getattr($producer,Code,'@!compstuff');
        nqp::atpos($compstuff,1)() if $compstuff;

        {
            CATCH {
                my $ex := $resolver.convert-begin-time-exception($_);
                self.IMPL-LOCATE-EXCEPTION($ex);
                $ex.rethrow;
            }
            nqp::bindattr(self,RakuAST::StatementPrefix::Phaser::Begin,
              '$!value',self.IMPL-BOX-VM-VALUE($producer())
            );
            nqp::bindattr_i(self,RakuAST::StatementPrefix::Phaser::Begin,
              '$!has-value',1
            );
        }
        Nil
    }

    method IMPL-EXTRA-BEGIN-TIME-DECLS(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if nqp::istype(self.blorst, RakuAST::Block) {
            []
        }
        else {

            # The scope's own declarations go in as what they hold, so the code
            # of a proto among them stays with the scope declaring it.
            my @decls;
            for $resolver.current-scope.generated-lexical-declarations {
                if nqp::istype($_,RakuAST::Code)
                  && nqp::istype($_,RakuAST::CompileTimeValue) {
                    my $value := $_.compile-time-value;
                    $context.ensure-sc($value);
                    nqp::push(
                      @decls,
                      QAST::Var.new(:name($_.lexical-name), :scope<lexical>,
                        :decl<static>, :$value)
                    );
                }
                else {
                    nqp::push(@decls,$_);
                }
            }
            nqp::push(@decls,$_) for self.IMPL-SCOPE-OWNED-CODE-WITHIN;
            nqp::push(@decls,$_) for self.IMPL-STATE-WITHIN;
            @decls
        }
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $value := $!value;
        $context.ensure-sc($value);
        QAST::WVal.new(:$value)
    }

    # `$!has-value` (vs `$!begin-performed`) avoids two false positives:
    # the recursion-break window where begin-performed is set but `$!value`
    # is not yet stored, and BEGIN values that are type objects (which
    # would fail an `nqp::isconcrete` test).
    method IMPL-CAN-INTERPRET() { $!has-value }
    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) { $!value }
}

# The CHECK phaser.
class RakuAST::StatementPrefix::Phaser::Check
  is RakuAST::StatementPrefix::Phaser
  does RakuAST::StatementPrefix::Thunky
{
    has Mu $!value;

    method type() { "CHECK" }

    method IMPL-THUNK-RUNS-ONCE() { True }

    method new(RakuAST::Blorst $blorst) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::StatementPrefix,'$!blorst',$blorst);
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-STUB-CODE($resolver, $context);
        $resolver.find-attach-target('compunit').add-check-phaser(self);
        Nil
    }

    method run(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr(self,RakuAST::StatementPrefix::Phaser::Check,'$!value',
          RakuAST::Node.IMPL-BEGIN-TIME-EVALUATE(self, $resolver, $context)()
        );
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $value := $!value;
        $context.ensure-sc($value);
        QAST::WVal.new(:$value)
    }
}

# The INIT phaser.
class RakuAST::StatementPrefix::Phaser::Init
  is RakuAST::StatementPrefix::Phaser
  does RakuAST::StatementPrefix::Thunky
{
    has Scalar $.container;

    method type() { "INIT" }

    method IMPL-THUNK-RUNS-ONCE() { True }

    method new(RakuAST::Blorst $blorst) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::StatementPrefix,'$!blorst',$blorst);
        nqp::bindattr($obj,RakuAST::StatementPrefix::Phaser::Init,
          '$!container',nqp::create(Scalar)
        );
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $resolver.find-attach-target('compunit').add-init-phaser(self);
        self.IMPL-STUB-CODE($resolver, $context);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $container := $!container;
        $context.ensure-sc($container);

        # The cached result lives in a Scalar; hand back its value, not the
        # container itself, so `my $x = INIT $y` sees the value like the
        # unphased expression does. A block that bound nothing (e.g. it read a
        # variable not yet bound at INIT time) leaves a null, so map that to Mu
        # rather than leak a raw VMNull.
        QAST::Op.new(:op<ifnull>,
          QAST::Op.new(:op<decont>,
            QAST::WVal.new(:value($container))
          ),
          QAST::WVal.new(:value(Mu))
        )
    }

    method IMPL-CALLISH-QAST(RakuAST::IMPL::QASTContext $context) {
        my $block := self.meta-object;
        $context.ensure-sc($block);
        QAST::Op.new(:op<call>,
          QAST::WVal.new(:value($block))
        )
    }
}

# The ENTER phaser.
class RakuAST::StatementPrefix::Phaser::Enter
  is RakuAST::StatementPrefix::Phaser
  does RakuAST::StatementPrefix::Thunky
{
    has str $!result-name;

    method type() { "ENTER" }

    method new(RakuAST::Blorst $blorst) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::StatementPrefix, '$!blorst', $blorst);
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context) {
        $resolver.find-attach-target(
          'block', :or-compunit
        ).add-enter-phaser(self);
        self.IMPL-STUB-CODE($resolver, $context);
    }

    # The name of the lexical the enclosing scope declares for this
    # phaser's result, handed over when the scope takes the phaser.
    method result-name() { $!result-name }

    method set-result-name(str $name) {
        nqp::bindattr_s(self,RakuAST::StatementPrefix::Phaser::Enter,
          '$!result-name',$name
        );
        Nil
    }

    # Call the phaser's code object directly rather than a fresh clone per
    # entry, so state a `once` or `state` in the body holds persists across
    # entries. The outer frame is resolved from the running enclosing frame,
    # so the body still sees the current entry's lexicals.
    method IMPL-CALLISH-QAST(RakuAST::IMPL::QASTContext $context) {
        my $block := self.meta-object;
        $context.ensure-sc($block);
        QAST::Op.new(:op<call>,
          QAST::WVal.new(:value($block)) 
        )
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        $!result-name
          ?? QAST::Var.new(:name($!result-name), :scope<lexical>)
          !! nqp::die("ENTER phaser not attached but result accessed")
    }
}

# The END phaser.
class RakuAST::StatementPrefix::Phaser::End
  is RakuAST::StatementPrefix::Phaser::Sinky
  does RakuAST::StatementPrefix::Thunky
{
    method type() { "END" }

    method IMPL-THUNK-RUNS-ONCE() { True }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $resolver.find-attach-target(
          'compunit'
        ).add-end-phaser(self.meta-object);
        self.IMPL-STUB-CODE($resolver, $context);
    }
}

# The QUIT phaser.
class RakuAST::StatementPrefix::Phaser::Quit
  is RakuAST::StatementPrefix::Phaser::Sinky
  does RakuAST::BeginTime
{
    method type() { "QUIT" }

    # Like CATCH, QUIT takes the exception as its topic, so it needs a block.
    method new(RakuAST::Block $blorst) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::StatementPrefix,'$!blorst',$blorst);
        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $resolver.find-attach-target('block').add-phaser("QUIT", self);

        my $blorst := self.blorst;
        $blorst.IMPL-SET-FIRED-BY-ITS-SCOPE;
        $blorst.set-needs-result(True);
        $blorst.set-nil-on-succeed;
        $blorst.set-topic-on-fallthrough;
    }

    method meta-object() { self.blorst.meta-object }
}

# base class for all other phasers that are connect to the current block
class RakuAST::StatementPrefix::Phaser::Block
  is RakuAST::StatementPrefix::Phaser::Sinky
  does RakuAST::StatementPrefix::Thunky
{
    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $target := $resolver.find-attach-target('block', :or-compunit);
        $target.add-phaser(
          self.type, self, :has-exit-handler(self.exit-handler)
        );
        self.IMPL-ATTACHED($target);
        self.IMPL-STUB-CODE($resolver, $context);
    }

    # What a phaser does with the scope it is attached to.
    method IMPL-ATTACHED(RakuAST::LexicalScope $target) { Nil }

    method exit-handler() { False }
}

# A phaser that runs its statement in a block of its own while the scope
# it is attached to declares the statement's variables, as it would for a
# statement of its own.
role RakuAST::StatementPrefix::Phaser::HoistsStatement {

    # The blorst as given, kept for the deparse and .raku of the phaser
    # once a block made around it has taken its place.
    has RakuAST::Blorst $!original-blorst;

    method original-blorst() {
        $!original-blorst
          // nqp::getattr(self,RakuAST::StatementPrefix,'$!blorst')
    }

    # The statement whose declarations the attach scope holds, or Mu for a
    # block, which keeps its own.
    method IMPL-HOISTED-STATEMENT() {
        my $blorst := self.original-blorst;
        nqp::istype($blorst,RakuAST::Block) ?? Mu !! $blorst
    }

    # An evaluated tree resolves the statement before the phaser attaches,
    # so a scope that gathered by then gathers again now that the
    # declarations have their owner.
    method IMPL-ATTACHED(RakuAST::LexicalScope $target) {
        my $statement := self.IMPL-HOISTED-STATEMENT;

        if nqp::isconcrete($statement) {
            $_.set-hoisted-to($target, :by-phaser)
              for $statement.IMPL-HOISTABLE-DECLARATIONS;
            $target.IMPL-DROP-DECLARATION-CACHES;
            self.blorst.IMPL-DROP-DECLARATION-CACHES
              if nqp::istype(self.blorst,RakuAST::LexicalScope);
        }
        Nil
    }

    # A bound list's variables live in the frame binding them, which the
    # attach scope cannot reach.
    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $statement := self.IMPL-HOISTED-STATEMENT;

        if nqp::isconcrete($statement) {
            $statement.visit-dfs: -> $node {
                if nqp::istype($node,RakuAST::VarDeclaration::Signature)
                  && nqp::isconcrete($node.initializer)
                  && $node.initializer.is-binding {
                    my str $type := self.type;
                    self.add-sorry(
                      $resolver.build-exception('X::Comp::AdHoc',
                        :payload("Cannot bind a list of variables in a $type statement, only in a $type block")
                      )
                    );
                    0
                }
                else {
                    nqp::not_i(nqp::istype($node,RakuAST::LexicalScope))
                }
            }
        }
        Nil
    }
}

# The FIRST phaser.
class RakuAST::StatementPrefix::Phaser::First
  is RakuAST::StatementPrefix::Phaser::Block
  does RakuAST::StatementPrefix::Phaser::HoistsStatement
{
    method type() { "FIRST" }

    # To give it return value semantics (my $once = FIRST unique-id),
    # we need to use two lexical state variables attached to the surrounding
    # (attach) block. Two are required because the return value of the FIRST
    # blorst could very well be undefined, meaning that the truthiness (or
    # even defined-ness) of the blorst's value cannot be used to record the
    # 'triggered' # state.
    # Though we use two, only one's name needs to be remembered outside of the
    # synthetic AST generation in PERFORM-BEGIN.
    has str $!value-var-name;

    # We do a lot of things like other RakuAST::StatementPrefix::Phaser::Block
    # nodes, but being sinky isn't one of those things.
    method propagate-sink(Bool $is-sunk) {
        self.blorst.apply-sink(False)
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-STUB-CODE($resolver, $context);

        my $blorst := nqp::getattr(self,RakuAST::StatementPrefix,'$!blorst');
        nqp::bindattr(self,RakuAST::StatementPrefix::Phaser::HoistsStatement,
          '$!original-blorst',$blorst
        );

        my $True := RakuAST::Term::Name.new(
          RakuAST::Name.from-identifier('True')
        );

        my $attach-block := $resolver.find-attach-target('block', :or-compunit);
        my $value-name := QAST::Node.unique('!first_block_value');
        my $value-var :=
          RakuAST::VarDeclaration::Implicit::State.new($value-name);

        my $value-lookup := $value-var.generate-lookup;
        $attach-block.add-generated-lexical-declaration($value-var);
        nqp::bindattr_s(self,RakuAST::StatementPrefix::Phaser::First,
          '$!value-var-name', $value-name
        );

        # The blocks made here report the place of the FIRST code. A key
        # origin spares their statement lists a search for the key node.
        my $origin := $blorst.origin;
        if nqp::isconcrete($origin) && !$origin.is-key {
            $origin := RakuAST::Origin.new(
              $origin.from, $origin.to, $origin.source
            );
        }

        my $as-block := -> $statement {
            my $block := $statement.as-block;
            if nqp::isconcrete($origin) {
                $statement.set-origin($origin)
                  unless nqp::isconcrete($statement.origin);
                $block.set-origin($origin);
                $block.body.set-origin($origin);
                $block.body.statement-list.set-origin($origin);
            }
            $block
        };
        $blorst := $as-block($blorst)
          unless nqp::istype($blorst, RakuAST::Block);

        $blorst := $as-block(
          RakuAST::Statement::Expression.new(
            expression => RakuAST::ApplyInfix.new(
              infix => RakuAST::Assignment.new(:item),
              left  => $value-lookup,
              right => RakuAST::ApplyPostfix.new(
                postfix => RakuAST::Call::Term.new,
                operand => $blorst # 🛸 ... the actual FIRST code
              )
            )
          )
        );

        $blorst.IMPL-BEGIN($resolver, $context);
        nqp::bindattr(self,RakuAST::StatementPrefix,'$!blorst',$blorst);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        QAST::Var.new(:name($!value-var-name), :scope<lexical>)
    }
}

# The NEXT phaser.
class RakuAST::StatementPrefix::Phaser::Next
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "NEXT" }
}

# The LAST phaser.
class RakuAST::StatementPrefix::Phaser::Last
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "LAST" }
}

# The LEAVE phaser.
class RakuAST::StatementPrefix::Phaser::Leave
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "LEAVE" }
    method exit-handler() { True }
    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $resolver.find-attach-target(
          'block', :or-compunit
        ).add-leave-phaser(self);
        self.IMPL-STUB-CODE($resolver, $context);
    }
}

# The KEEP phaser.
class RakuAST::StatementPrefix::Phaser::Keep
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "KEEP" }
    method exit-handler() { True }
    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $resolver.find-attach-target(
          'block', :or-compunit
        ).add-keep-phaser(self);
        self.IMPL-STUB-CODE($resolver, $context);
    }
}

# The PRE phaser.
class RakuAST::StatementPrefix::Phaser::Pre
  is RakuAST::StatementPrefix::Phaser::Block
{

    method type() { "PRE" }

    method new(RakuAST::Blorst $blorst, Str $condition?) {
        my $obj := nqp::create(self);

        # The PRE phaser needs extra code to get the required
        # functionality, so this converts a given
        #     foo
        # into
        #     X::Phaser::PrePost.new(:value(~foo)).throw unless foo
        nqp::bindattr($obj,RakuAST::StatementPrefix,'$!blorst',
          RakuAST::Statement::Expression.new(
            expression => RakuAST::ApplyPostfix.new(
              operand => RakuAST::ApplyPostfix.new(
                operand => RakuAST::Type::Simple.from-identifier-parts(
                  'X','Phaser','PrePost'
                ),
                postfix => RakuAST::Call::Method.new(
                  name    => RakuAST::Name.from-identifier('new'),
                  arglist => RakuAST::ArgList.new(
                    RakuAST::ColonPair::Value.new(
                      key   => 'condition',
                      value => RakuAST::StrLiteral.new(
                        $condition
                          ?? nqp::hllizefor($condition, 'Raku')
                          !! $blorst.origin
                            ?? $blorst.origin.Str
                            !! $blorst.DEPARSE
                      )
                    )
                  )
                )
              ),
              postfix => RakuAST::Call::Method.new(
                name => RakuAST::Name.from-identifier('throw')
              )
            ),
            condition-modifier => RakuAST::StatementModifier::Unless.new(
              nqp::istype($blorst,RakuAST::Block)
                ?? RakuAST::ApplyPostfix.new(
                     operand => $blorst,
                     postfix => RakuAST::Call::Term.new
                   )
                !! nqp::istype($blorst,RakuAST::Statement::Expression)
                  ?? $blorst.expression
                  !! $blorst
            )
          )
        );

        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.blorst.IMPL-BEGIN($resolver, $context);
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }
}

# The POST phaser.
class RakuAST::StatementPrefix::Phaser::Post
  is RakuAST::StatementPrefix::Phaser::Block
  does RakuAST::StatementPrefix::Phaser::HoistsStatement
{
    method type() { "POST" }
    method exit-handler() { True }

    method new(RakuAST::Blorst $blorst, Str $condition?) {
        my $obj  := nqp::create(self);
        nqp::bindattr($obj,RakuAST::StatementPrefix::Phaser::HoistsStatement,
          '$!original-blorst',$blorst
        );

        # The POST phaser needs extra code to get the required
        # functionality, so this converts a given
        #     foo
        # into
        #     {
        #         X::Phaser::PrePost.new(:value(~foo), :phaser<POST>).throw
        #           unless foo
        #     }
        nqp::bindattr($obj, RakuAST::StatementPrefix, '$!blorst',
          RakuAST::Block.new(
            body => RakuAST::Blockoid.new(
              RakuAST::StatementList.new(
                RakuAST::Statement::Expression.new(
                  expression => RakuAST::ApplyPostfix.new(
                    operand => RakuAST::ApplyPostfix.new(
                      operand => RakuAST::Type::Simple.from-identifier-parts(
                        'X','Phaser','PrePost'
                      ),
                      postfix => RakuAST::Call::Method.new(
                        name    => RakuAST::Name.from-identifier('new'),
                        arglist => RakuAST::ArgList.new(
                          RakuAST::ColonPair::Value.new(
                            key   => 'phaser',
                            value => RakuAST::StrLiteral.new(
                              nqp::hllizefor("POST", 'Raku')
                            )
                          ),
                          RakuAST::ColonPair::Value.new(
                            key   => 'condition',
                            value => RakuAST::StrLiteral.new(
                              $condition
                                ?? nqp::hllizefor($condition, 'Raku')
                                !! $blorst.origin
                                  ?? $blorst.origin.Str
                                  !! $blorst.DEPARSE
                            )
                          )
                        )
                      )
                    ),
                    postfix => RakuAST::Call::Method.new(
                      name => RakuAST::Name.from-identifier('throw')
                    )
                  ),
                  condition-modifier => RakuAST::StatementModifier::Unless.new(
                    nqp::istype($blorst, RakuAST::Block)
                      ?? RakuAST::ApplyPostfix.new(
                           operand => $blorst,
                           postfix => RakuAST::Call::Term.new
                         )
                      !! nqp::istype($blorst, RakuAST::Statement::Expression)
                           && !nqp::isconcrete($blorst.condition-modifier)
                           && !nqp::isconcrete($blorst.loop-modifier)
                        ?? $blorst.expression
                        # a modifier stays in force as part of a do
                        !! RakuAST::StatementPrefix::Do.new($blorst)
                  )
                )
              )
            )
          )
        );

        $obj
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.blorst.IMPL-BEGIN($resolver, $context);
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }
}

# The UNDO phaser.
class RakuAST::StatementPrefix::Phaser::Undo
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "UNDO" }
    method exit-handler() { True }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $resolver.find-attach-target(
          'block', :or-compunit
        ).add-undo-phaser(self);
        self.IMPL-STUB-CODE($resolver, $context);
    }
}

# The CLOSE phaser.
class RakuAST::StatementPrefix::Phaser::Close
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "CLOSE" }
}

# The TEMP phaser.
class RakuAST::StatementPrefix::Phaser::Temp
  is RakuAST::StatementPrefix::Phaser::Block
{
    method type() { "TEMP" }
}
