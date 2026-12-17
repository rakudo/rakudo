# Escape analysis for lexical-to-local lowering. Walks a checked and
# optimized compilation unit and decides, per `my` declaration, whether
# every access is confined to the frame that declares it. A confined
# declaration is marked so QAST emission can use a frame-local register
# slot instead of a by-name lexical entry. The walk mirrors the frame
# structure QAST emission produces: every node that creates a block (a
# lexical scope, or an expression carrying thunks) is a frame boundary.

# Per-frame bookkeeping made while the walk is inside that frame.
class RakuAST::IMPL::VarLoweringFrame {
    has RakuAST::Node $!node;
    has int           $!is-scope;
    has int           $!poisoned;
    has int           $!slurpy-reachable;
    has Mu            $!candidates;
    has Mu            $!candidate-ids;
    has Mu            $!candidate-names;
    has Mu            $!implicit-ids;
    has Mu            $!implicit-names;
    has int           $!implicit-used;
    has int           $!flatten-candidate;
    has int           $!flatten-arg;
    has int           $!flatten-blocked;
    has int           $!flatten-loop-body;
    has int           $!loop-finished;
    has Mu            $!deferred-uses;
    has str           $!implicit-slurpy-id;
    has int           $!makes-calls;
    has Mu            $!names-reached;

    method new(RakuAST::Node $node, int $is-scope) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,'$!node',$node);
        nqp::bindattr_i($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!is-scope',$is-scope
        );
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!candidates',nqp::list
        );
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!candidate-ids',nqp::hash
        );
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!candidate-names', nqp::hash
        );
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!implicit-ids',nqp::hash
        );
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!implicit-names',nqp::hash
        );
        nqp::bindattr($obj,RakuAST::IMPL::VarLoweringFrame,
          '$!deferred-uses',nqp::list
        );
        $obj
    }

    method node() { $!node }
    method is-scope(--> Bool) { $!is-scope }

    # Poisoning a frame says its lexicals stay addressable by name, %_
    # among them. A construct that reaches the lexicals without being
    # able to name %_ poisons the frame except for the slurpy hash,
    # which may then still be dropped where nothing uses it.
    method poison() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!poisoned',1
        );
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!slurpy-reachable',1
        );
        Nil
    }
    method poison-except-slurpy() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,'$!poisoned',1);
        Nil
    }
    method is-poisoned(--> Bool) { $!poisoned }
    method slurpy-reachable() { $!slurpy-reachable }

    method note-call() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,'$!makes-calls',1);
        Nil
    }
    method makes-calls() { $!makes-calls }

    method register-implicit(str $id, Mu $decl) {
        my $record := nqp::hash('decl',$decl);
        nqp::bindkey($!implicit-ids,$id,$record);
        nqp::bindkey($!implicit-names,$decl.lexical-name,$record);
        Nil
    }
    method implicit-record-for-id(str $id) {
        nqp::atkey($!implicit-ids,$id)
    }
    method implicit-record-for-name(str $name) {
        nqp::atkey($!implicit-names,$name)
    }
    method implicit-records() { $!implicit-ids }
    method mark-implicit-used(Mu $record) {
        nqp::bindkey($record,'used',1);
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!implicit-used',1
        );
        Nil
    }
    method implicit-used() { $!implicit-used }

    method mark-flatten-candidate() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!flatten-candidate',1
        );
        Nil
    }
    method is-flatten-candidate(--> Bool) { $!flatten-candidate }

    method mark-flatten-arg() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!flatten-arg',1
        );
        Nil
    }
    method flatten-arg() { $!flatten-arg }

    method block-flatten() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!flatten-blocked',1
        );
        Nil
    }
    method flatten-blocked() { $!flatten-blocked }

    method mark-flatten-loop-body() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!flatten-loop-body',1
        );
        Nil
    }
    method is-flatten-loop-body(--> Bool) { $!flatten-loop-body }

    method note-loop-finished() {
        nqp::bindattr_i(self,RakuAST::IMPL::VarLoweringFrame,
          '$!loop-finished',1
        );
        Nil
    }
    method loop-finished() { $!loop-finished }

    method set-implicit-slurpy-id(str $id) {
        nqp::bindattr_s(self,RakuAST::IMPL::VarLoweringFrame,
          '$!implicit-slurpy-id',$id
        );
        Nil
    }
    method implicit-slurpy-id() { $!implicit-slurpy-id }

    # A use inside this frame that resolved past it is emitted by name, so the
    # backend binds it to the innermost declaration of that name. A
    # declaration this frame makes after the use can be that one.
    method note-name-reached(str $name) {
        nqp::bindattr(self,RakuAST::IMPL::VarLoweringFrame,'$!names-reached',
            nqp::hash()) unless nqp::isconcrete($!names-reached);
        nqp::bindkey(
          ($!names-reached
            // nqp::bindattr(self,RakuAST::IMPL::VarLoweringFrame,
                 '$!names-reached',nqp::hash
               )
          ),
          $name,
          1
        );
        Nil
    }
    method name-reached(str $name) {
        nqp::isconcrete($!names-reached)
          && nqp::existskey($!names-reached,$name)
    }

    method add-deferred(str $id) {
        nqp::push($!deferred-uses,$id);
        Nil
    }
    method deferred-uses() { $!deferred-uses }

    method register(Mu $decl, str $declined) {
        my $record := nqp::hash('decl', $decl, 'declined', $declined);

        # Redeclarations of one name in one scope share a runtime symbol,
        # so neither copy can own a private register slot.
        my str $name := $decl.lexical-name;
        if nqp::isnull(my $clash := nqp::atkey($!candidate-names,$name)) {
            nqp::bindkey($!candidate-names,$name,$record);
        }
        else {
            nqp::bindkey($clash,'declined','duplicate')
              unless nqp::atkey($clash,'declined');
            nqp::bindkey($record,'declined','duplicate')
              unless $declined;
        }
        nqp::push($!candidates,$record);
        nqp::bindkey($!candidate-ids,nqp::objectid($decl),$record);
        $record
    }

    # An extra identity a use-site's resolution may carry for this
    # candidate, such as the parameter target wrapping a declaration.
    method alias(str $id, Mu $record) {
        nqp::bindkey($!candidate-ids,$id,$record);
        Nil
    }
    method record-for-id(str $id)     { nqp::atkey($!candidate-ids,  $id)   }
    method record-for-name(str $name) { nqp::atkey($!candidate-names,$name) }

    method candidates() { $!candidates }
}

# Drives the analysis. One instance analyzes one compilation unit.
class RakuAST::IMPL::VarLowering {
    has Mu  $!frames;
    has Mu  $!sentinel;
    has int $!debug;
    has int $!begin-context;
    has int $!suspended-begin-context;
    has int $!early-formed-depth;
    has int $!topic-not-dynamic;
    has int $!scoped;

    method IMPL-MAKE-ANALYZER(RakuAST::Resolver $resolver) {
        my $analyzer := nqp::create(self);
        nqp::bindattr($analyzer,RakuAST::IMPL::VarLowering,
          '$!frames',nqp::list
        );
        nqp::bindattr_i($analyzer,RakuAST::IMPL::VarLowering,
          '$!debug',
          nqp::istrue(nqp::atkey(nqp::getenvhash,'RAKUDO_LOWERING_DEBUG'))
        );

        # From 6.d the topic is not a dynamic variable, so a callee
        # cannot reach an unused one and its declaration can go.
        nqp::bindattr_i($analyzer,RakuAST::IMPL::VarLowering,
          '$!topic-not-dynamic',
          nqp::isge_i(RakuAST::Node.IMPL-LANGUAGE-REVISION,2)
        );

        # The sentinel type that stands in for a lowered lexical's
        # by-name symbol. Without it (very early bootstrap) nothing is
        # marked, since the emitted placeholder could not be produced.
        my $sentinel-name := RakuAST::Name.from-identifier-parts(
          'Rakudo', 'Internals', 'LoweredAwayLexical'
        );
        my $found := $resolver.resolve-name-constant-in-setting($sentinel-name);
        $found := $resolver.resolve-name-constant($sentinel-name)
          unless nqp::isconcrete($found);

        nqp::bindattr($analyzer, RakuAST::IMPL::VarLowering,
          '$!sentinel',
          nqp::isconcrete($found) && nqp::can($found,'compile-time-value')
            ?? $found.compile-time-value
            !! nqp::null
        );
        $analyzer
    }

    # Scoped analysis for a code object compiled ahead of the unit's
    # optimize phase, or for the node walked in its place, since its QAST
    # is emitted and cached before the unit wide analysis runs.
    method analyze-routine(
      RakuAST::Node $routine,
      RakuAST::Resolver $resolver
    ) {
        return Nil if nqp::atkey(nqp::getenvhash(), 'RAKUDO_NO_LEX2LOCAL');

        my $analyzer := self.IMPL-MAKE-ANALYZER($resolver);
        nqp::bindattr_i($analyzer,RakuAST::IMPL::VarLowering,'$!scoped',1);
        $analyzer.IMPL-WALK($routine);
        Nil
    }

    method analyze-compunit(
      RakuAST::CompUnit  $compunit,
      RakuAST::Resolver  $resolver,
                        :$interactive
    ) {
        # Escape hatch while the lowering is young: skip the analysis
        # entirely, leaving every lexical emitted by name.
        return Nil if nqp::atkey(nqp::getenvhash(), 'RAKUDO_NO_LEX2LOCAL');

        my $analyzer := self.IMPL-MAKE-ANALYZER($resolver);

        # The mainline Block is an empty shell for the mainline code
        # object; the compilation unit's statements live in the statement
        # list, which QAST emission places directly in the mainline frame.
        # So the compilation unit and the mainline share one frame here,
        # and the shell is skipped to visit each node exactly once.
        my $mainline := $compunit.mainline;
        $analyzer.IMPL-ENTER($compunit, 1);

        # Each interactive (REPL) line must leave its lexicals reachable
        # by name for the lines compiled after it.
        $analyzer.IMPL-POISON-ALL() if $interactive;
        $compunit.visit-children(-> $child {
            $analyzer.IMPL-WALK($child) unless nqp::eqaddr($child,$mainline);
        });
        $analyzer.IMPL-LEAVE;
        Nil
    }

    method IMPL-WALK(RakuAST::Node $node) {
        self.IMPL-CHECK-NAME-REACHERS($node);
        self.IMPL-CHECK-FLATTEN-BLOCKERS($node);
        self.IMPL-NOTE-FRAME-CALL if self.IMPL-NODE-MAKES-CALL($node);

        # Trait arguments, type parameterizations, and constant
        # initializers are evaluated at BEGIN time by dynamically
        # compiled code that reaches lexicals by name, which neither the
        # frame nesting nor the resolutions here can show. A use in such
        # a subtree escapes unless a code node the unit alone forms
        # declares what it names.
        if nqp::istype($node,RakuAST::Trait)
          || nqp::istype($node,RakuAST::Type::Parameterized)
          || nqp::istype($node,RakuAST::VarDeclaration::Constant) {
            nqp::bindattr_i(self, RakuAST::IMPL::VarLowering,
              '$!begin-context',$!begin-context + 1
            );
            self.IMPL-WALK-INNER($node);
            nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
              '$!begin-context',$!begin-context - 1
            );
        }
        else {
            self.IMPL-WALK-INNER($node);
            self.IMPL-NOTE-LOOP-FINISHED() if self.IMPL-EMITS-LOOP($node);
        }
        Nil
    }

    # Whether a for statement iterates its source in the frame around
    # it rather than handing its body to the map method.
    method IMPL-FOR-ITERATES-IN-PLACE(RakuAST::Statement::For $node) {
        $node.mode eq 'serial'
          && $node.IMPL-DISCARD-RESULT
          && !nqp::isconcrete($node.otherwise)
          && $node.IMPL-CAN-USE-STATEMENT-FORM($node.body)
    }

    # Whether the statement compiles to a loop in the frame around it.
    # A for that delegates to map does not, and neither does a given.
    method IMPL-EMITS-LOOP(RakuAST::Node $node) {
        nqp::unless(
          nqp::istype($node,RakuAST::Statement::Loop),
          nqp::if(
            nqp::istype($node,RakuAST::Statement::For),
            nqp::istrue(self.IMPL-FOR-ITERATES-IN-PLACE($node)),
            nqp::if(
              nqp::istype($node,RakuAST::Statement::Expression),
              nqp::unless(
                nqp::istype(
                  (my $loop := $node.loop-modifier),
                  RakuAST::StatementModifier::WhileUntil
                ),
                nqp::istype($loop, RakuAST::StatementModifier::For)
                  && nqp::istrue($node.IMPL-DISCARD-RESULT)
              )
            )
          )
        )
#        return 1 if nqp::istype($node, RakuAST::Statement::Loop);
#        return self.IMPL-FOR-ITERATES-IN-PLACE($node) ?? 1 !! 0
#            if nqp::istype($node, RakuAST::Statement::For);
#        if nqp::istype($node, RakuAST::Statement::Expression) {
#            my $loop := $node.loop-modifier;
#            return 1 if nqp::istype($loop, RakuAST::StatementModifier::WhileUntil);
#            return 1 if nqp::istype($loop, RakuAST::StatementModifier::For)
#                && $node.IMPL-DISCARD-RESULT;
#        }
#        0
    }

    # The VM specializes a running frame only once, from inside its
    # first hot loop, so a loop starting later in it runs unspecialized.
    # The scope a loop ends in records it for the flatten verdict.
    method IMPL-NOTE-LOOP-FINISHED() {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        nqp::until(
          nqp::islt_i(--$i,0)
            || (my $frame := nqp::atpos($frames, $i)).is-scope,
          nqp::null
        );
        $frame.note-loop-finished if nqp::isge_i($i,0);
        Nil
    }

    # Whether a loop has finished in the frame the candidate popped last
    # would flatten into. Enclosing candidates still pending count too,
    # since an approval joins them to that frame.
    method IMPL-LOOP-FINISHED-IN-HOST() {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        nqp::while(
          nqp::isge_i(--$i,0),
          nqp::if(
            (my $frame := nqp::atpos($frames, $i)).is-scope,
            nqp::if(
              $frame.loop-finished,
              (return 1),
              nqp::unless(
                $frame.is-flatten-candidate,
                (return 0)
              )
            )
          )
        );
        0
    }

    # Whether this node's emission invokes a routine. The contextual
    # magicals only drop from a frame that makes no calls, since a
    # callee can reach them by name. A native step or increment mark
    # compiles to a raw op and makes no call, and neither do assignments
    # and binds, whose stores the legacy optimizer also never counts. A
    # quoted string with interpolation stringifies its pieces through
    # method calls, so only one with a compile time value is free.
    method IMPL-NODE-MAKES-CALL(Mu $node) {
        my constant BINDERS := nqp::hash(
          '=', 0, ':=', 0, ':==', 0
        );

        if nqp::istype($node,RakuAST::QuotedString) {
            nqp::isfalse($node.has-compile-time-value)
        }
        elsif nqp::istype($node,RakuAST::Call)
          || nqp::istype($node,RakuAST::ApplyDottyInfix)
          || nqp::istype($node,RakuAST::ApplyListInfix)
          || nqp::istype($node,RakuAST::StatementPrefix)
          || nqp::istype($node,RakuAST::Statement::For)
          || nqp::istype($node,RakuAST::Statement::Given)
          || nqp::istype($node,RakuAST::Statement::When)
          || nqp::istype($node,RakuAST::Statement::Whenever
          || nqp::istype($node,RakuAST::QuotedRegex)
          || nqp::istype($node,RakuAST::Term::Reduce)) {
            1
        }
        elsif nqp::istype($node,RakuAST::ApplyInfix) {
            nqp::istype((my $infix := $node.infix),RakuAST::Infix)
              && nqp::existskey(BINDERS,$infix.operator)
              ?? 0
              !! nqp::not_i(
                   nqp::istype($infix,RakuAST::MetaInfix::Assign)
                     && $infix.IMPL-NATIVE-STEP-SET
                 )
        }
        elsif nqp::istype($node,RakuAST::ApplyPrefix) {
            nqp::not_i($node.IMPL-NATIVE-INCDEC-SET)
        }
        elsif nqp::istype($node,RakuAST::ApplyPostfix) {
            nqp::not_i(
              nqp::istype($node.postfix,RakuAST::Postfix)
                && $node.IMPL-NATIVE-INCDEC-SET
            )
        }
        else {
            0
        }
    }

    # Every enclosing scope notes the call: the legacy optimizer folds a
    # child block's call count into its parent, so a call anywhere below
    # a routine keeps that routine's contextual magicals reachable.
    method IMPL-NOTE-FRAME-CALL() {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        nqp::while(
          nqp::isge_i(--$i,0),
          nqp::if(
            (my $frame := nqp::atpos($frames,$i)).is-scope,
            $frame.note-call
          )
        );
        Nil
    }

    method IMPL-WALK-INNER(RakuAST::Node $node) {

        # The sunk body of a loop statement is a flatten candidate: if
        # everything it does proves frame-independent, the loop emits its
        # statements inline and uses of enclosing lexicals from it do not
        # count as captures.
        if nqp::istype($node,RakuAST::Statement::Loop)
          && $node.IMPL-DISCARD-RESULT
          && nqp::isconcrete(my $body := $node.body) {
            self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
            $node.visit-children(-> $child {
                self.IMPL-WALK($child) unless nqp::eqaddr($child, $body);
            });
            self.IMPL-WALK-FLATTEN-CANDIDATE($body, :loop);
            return Nil;
        }

        # A conditional statement's branch bodies flatten the same way,
        # sunk or value-producing: an inlined branch evaluates to its
        # last statement just as the immediate block call did. A branch
        # that topicalizes, as with and orwith do, keeps its frame,
        # which its required topic enforces in the verdict.
        if nqp::istype($node,RakuAST::Statement::IfWith) {
            self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
            self.IMPL-WALK($node.condition);
            self.IMPL-WALK-FLATTEN-CANDIDATE($node.then);
            for $node.IMPL-UNWRAP-LIST($node.elsifs) {
                self.IMPL-WALK($_.condition);
                self.IMPL-WALK-FLATTEN-CANDIDATE($_.then);
            }

            my $else := $node.else;
            self.IMPL-WALK-FLATTEN-CANDIDATE($else) if nqp::isconcrete($else);

            $node.visit-labels(-> $label { self.IMPL-WALK($label) });
            return Nil;
        }
        if nqp::istype($node,RakuAST::Statement::Unless) {
            self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
            self.IMPL-WALK($node.condition);
            self.IMPL-WALK-FLATTEN-CANDIDATE($node.body);
            $node.visit-labels(-> $label { self.IMPL-WALK($label) });
            return Nil;
        }

        # A sunk serial for statement drives its body directly, and a
        # given calls its body with the topicalized value, so each may
        # walk its body as a flatten candidate that takes an argument:
        # a plain body flattens when its topic goes unused, and a
        # pointy body with one plain parameter has the value bound to
        # the parameter's local instead.
        if nqp::istype($node,RakuAST::Statement::For)
            && self.IMPL-FOR-ITERATES-IN-PLACE($node) {
            self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
            self.IMPL-WALK($node.source);
            self.IMPL-WALK-FLATTEN-CANDIDATE($node.body, :arg, :loop);
            $node.visit-labels(-> $label { self.IMPL-WALK($label) });
            return Nil;
        }
        if nqp::istype($node,RakuAST::Statement::Given) {
            self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
            self.IMPL-WALK($node.source);
            $node.IMPL-CAN-FLATTEN-BODY
              ?? self.IMPL-WALK-FLATTEN-CANDIDATE($node.body, :arg)
              !! self.IMPL-WALK($node.body);

            $node.visit-labels(-> $label { self.IMPL-WALK($label) });
            return Nil;
        }

        # A bare block statement is called where it stands, so it
        # flattens under the same rules as a loop body. A loop modifier
        # keeps the block a per-iteration frame, and a topicalizing
        # condition modifier passes the block an argument.
        if nqp::istype($node, RakuAST::Statement::Expression)
          && nqp::not_i(nqp::isconcrete($node.loop-modifier)) {
            my $expression := $node.expression;
            my $cond := $node.condition-modifier;
            if nqp::eqaddr($expression.WHAT,RakuAST::Block)
              && $expression.bare-block
              && (nqp::not_i(nqp::isconcrete($cond))
                   || nqp::istype($cond,RakuAST::StatementModifier::IfUnless)) {
                self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
                self.IMPL-WALK($cond) if nqp::isconcrete($cond);
                self.IMPL-WALK-FLATTEN-CANDIDATE($expression);

                $node.visit-labels(-> $label { self.IMPL-WALK($label) });
                return Nil;
            }
        }

        # A variable declaration belongs to the enclosing scope's frame,
        # not to any frame the node itself creates. A parameter's uses
        # resolve to the target node while emission delegates to the
        # declaration it wraps, so the target registers the declaration
        # under both identities, and the wrapped declaration itself is
        # skipped when the walk reaches it as a child.
        # A %_ appearing in a method body is what makes the signature's
        # implicit slurpy hash matter. The first one parses to a slurpy
        # hash placeholder, and once that name is taken a later one is
        # an ordinary lookup, which counts the same way.
        if nqp::istype($node,RakuAST::VarDeclaration::Placeholder::SlurpyHash)
          || (nqp::istype($node,RakuAST::Var::Lexical)
               && $node.name eq '%_') {
            my $frames := $!frames;
            my int $i  := nqp::elems($frames);
            nqp::until(
              nqp::islt_i(--$i,0)
                || (my $frame := nqp::atpos($frames,$i)).implicit-slurpy-id,
              nqp::null
            );
            if nqp::isge_i($i,0) {
                my $record := $frame.record-for-id($frame.implicit-slurpy-id);
                nqp::bindkey($record,'used',1) unless nqp::isnull($record);
            }
        }

        if nqp::istype($node, RakuAST::ParameterTarget::Var) {
            my $decl := $node.declaration;
            self.IMPL-REGISTER-DECL($decl, ~nqp::objectid($node))
              if nqp::isconcrete($decl)
              && nqp::istype($decl,RakuAST::VarDeclaration::Simple);
        }
        elsif nqp::istype($node,RakuAST::Parameter)
          && nqp::istype($node.target,RakuAST::ParameterTarget::Term) {
            self.IMPL-REGISTER-TERM-PARAM($node);
        }
        elsif nqp::istype($node,RakuAST::VarDeclaration::Simple) {

            # A declaration that names the scope's own lexical rather than
            # making one is a use of that lexical.
            self.IMPL-MARK-MAGICAL-USED($node.name)
              if $node.already-declared || $node.shares-implicit;
            self.IMPL-REGISTER-DECL($node)
              unless nqp::getattr(
                       $node,RakuAST::VarDeclaration::Simple,'$!is-parameter'
                     );
        }
        elsif nqp::istype($node,RakuAST::VarDeclaration::Term) {
            self.IMPL-REGISTER-TERM-DECL($node);
        }

        # A list declaration bound with := goes through the runtime
        # signature binder, which writes into the frame's lexicals by
        # name.
        if nqp::istype($node,RakuAST::VarDeclaration::Signature)
          && nqp::isconcrete($node.initializer)
          && $node.initializer.is-binding {
            self.IMPL-POISON-CURRENT-SCOPE;
        }

        # Feed stages are emitted inside blocks the tree does not show,
        # so anything a stage references stays a by-name lexical.
        if nqp::istype($node,RakuAST::ApplyListInfix)
          && nqp::istype($node.infix.IMPL-UNBRACKETED,RakuAST::Feed) {
            $node.visit-children(-> $child {
                self.IMPL-ENTER($child, 0);
                self.IMPL-WALK($child);
                self.IMPL-LEAVE;
            });
            return Nil;
        }

        # An nqp::handle handler is code-generated in an implicit block
        # of its own, so a lexical referenced from a handler must stay
        # addressable by name. The protected expression, the first
        # argument, runs in the current frame.
        if nqp::istype($node, RakuAST::Nqp)
          && ($node.op eq 'handle' || $node.op eq 'handlepayload') {
            my int $first := 1;
            $node.visit-children(-> $child {
                if $first {
                    $first := 0;
                    self.IMPL-WALK($child);
                }
                else {
                    self.IMPL-ENTER($child, 0);
                    self.IMPL-WALK($child);
                    self.IMPL-LEAVE();
                }
            });
            return Nil;
        }

        # A loop statement modifier's thunk wraps the statement
        # expression, and a condition modifier's test is compiled inside
        # that same thunk, while the loop source stays outside. Mirror
        # that frame placement rather than walking the modifiers in the
        # statement's own frame.
        if nqp::istype($node,RakuAST::Statement::Expression)
          && nqp::isconcrete($node.loop-modifier) {
            my $expression := $node.expression;
            if nqp::istype($expression,RakuAST::Expression)
              && $expression.creates-block {
                self.IMPL-ENTER($node, 0);
                self.IMPL-WALK($expression);
                self.IMPL-WALK($node.condition-modifier)
                  if nqp::isconcrete($node.condition-modifier);
                self.IMPL-LEAVE();
                self.IMPL-WALK($node.loop-modifier);

                $node.visit-labels(-> $label { self.IMPL-WALK($label) });
                return Nil;
            }
        }

        my int $pushed;
        my int $suspended-begin-context;
        my int $early-formed;
        my int $resumed-begin-context;
        if nqp::istype($node,RakuAST::MayCreateBlock)
          && $node.creates-block {
            self.IMPL-ENTER($node, nqp::istype($node,RakuAST::LexicalScope));

            $pushed := 1;
            # A signature that needs the runtime binder binds by name
            # into the frame, so its lexicals must stay addressable.
            nqp::atpos($!frames,-1).poison
              if nqp::istype($node, RakuAST::Code) && $node.custom-args;

            self.IMPL-REGISTER-PRIME-PARAMS($node)
              if nqp::istype($node, RakuAST::Expression);

            if nqp::istype($node, RakuAST::Code) {
                my int $formed-early := $node.IMPL-BEGIN-TIME-CACHED
                  || $node.IMPL-DYNAMICALLY-COMPILED;

                # A code node an early compilation formed keeps every use
                # under it escaping, and so does every block inside it,
                # whether or not a code node above it lifted the rule.
                if $formed-early
                  && ($!begin-context || $!suspended-begin-context) {
                    $early-formed := 1;
                    nqp::bindattr_i(self, RakuAST::IMPL::VarLowering,
                      '$!early-formed-depth',$!early-formed-depth + 1);
                    unless $!begin-context {
                        $resumed-begin-context := $!suspended-begin-context;
                        nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
                          '$!begin-context',$resumed-begin-context
                        );
                        nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
                          '$!suspended-begin-context',0
                        );
                    }
                }

                # A code node in a BEGIN-time subtree that no early
                # compilation formed has only the frame the unit emits,
                # so its own declarations lower as usual.
                elsif $!begin-context
                  && !$formed-early
                  && !$!early-formed-depth {
                    $suspended-begin-context := $!begin-context;
                    nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
                      '$!begin-context',0
                    );
                    nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
                      '$!suspended-begin-context',$suspended-begin-context
                    );
                }
            }

            # A block's or routine's placeholder parameters live in a
            # signature only a pointy block visits as a child, so the walk
            # takes that signature first, ahead of the body.
            if nqp::istype($node,RakuAST::Block)
              && nqp::not_i(nqp::istype($node, RakuAST::PointyBlock))
              || nqp::istype($node,RakuAST::Routine) {
                my $placeholder-signature := $node.placeholder-signature;
                self.IMPL-WALK($placeholder-signature) if $placeholder-signature;
            }
        }

        # Every occurrence of a placeholder name stands in the tree as
        # a declaration node, and each reads the parameter the block
        # generated for the name, so it counts as a use of that parameter.
        if nqp::istype($node,RakuAST::VarDeclaration::Placeholder) {
            my $declaration := $node.IMPL-LOWERING-DECLARATION;
            self.IMPL-REGISTER-USE-ID(~nqp::objectid($declaration))
              if nqp::isconcrete($declaration);
        }

        if nqp::istype($node,RakuAST::Lookup)
          && $node.is-resolved {
            self.IMPL-REGISTER-USE($node);

            # These resolutions compile to a read of the lexical self
            # by name: an attribute reached through its aliasing
            # declaration, and a self resolution the walk does not
            # track. An attribute declared in a `has (...)` list is
            # reached through the parameter target wrapping it.
            my $resolution := $node.resolution;
            $resolution := $resolution.declaration
              if nqp::istype($resolution,RakuAST::ParameterTarget::Var)
              && nqp::isconcrete($resolution.declaration);

            self.IMPL-MARK-SELF-USED-BY-NAME
              if nqp::istype(
                   $resolution,RakuAST::VarDeclaration::AttributeAlias
                 )
              || (nqp::istype($resolution, RakuAST::VarDeclaration::Simple)
                    && $resolution.is-attribute
                 )
              || (nqp::istype(
                   $resolution,RakuAST::VarDeclaration::Implicit::Self
                 ) && !self.IMPL-SELF-RESOLUTION-TRACKED($resolution)
                 );
        }
        self.IMPL-REGISTER-IMPLICIT-LOOKUPS($node);
        self.IMPL-CHECK-POISON($node);

        $node.visit-children(-> $child { self.IMPL-WALK($child) });

        if $suspended-begin-context {
            nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
              '$!begin-context',$suspended-begin-context
            );
            nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
              '$!suspended-begin-context',0
            );
        }

        if $early-formed {
            nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
              '$!early-formed-depth',$!early-formed-depth - 1
            );
            if $resumed-begin-context {
                nqp::bindattr_i(self,RakuAST::IMPL::VarLowering,
                  '$!begin-context',0
                );
                nqp::bindattr_i(self, RakuAST::IMPL::VarLowering,
                  '$!suspended-begin-context',$resumed-begin-context
                );
            }
        }
        self.IMPL-LEAVE() if $pushed;
        Nil
    }

    method IMPL-ENTER(RakuAST::Node $node, int $is-scope) {
        my $frame := RakuAST::IMPL::VarLoweringFrame.new($node, $is-scope);
        nqp::push($!frames,$frame);

        # Uses can resolve to a scope's implicit declarations, whose
        # identities decide whether the implicits go unused.
        if $is-scope {
            if nqp::istype($node,RakuAST::ImplicitDeclarations) {
                for $node.get-implicit-declarations {
                    if nqp::istype($_,RakuAST::VarDeclaration::Implicit) {
                        $frame.register-implicit(~nqp::objectid($_), $_);
                        # The invocant is bound once at frame entry and only
                        # read after, so it is a lowering candidate like a
                        # term parameter.
                        $frame.register($_, '') if nqp::istype(
                          $_,RakuAST::VarDeclaration::Implicit::Self
                        );
                    }
                }
            }
            if nqp::istype($node,RakuAST::Routine)
              && nqp::isconcrete($node.signature) {
                my $slurpy := nqp::getattr(
                  $node.signature,RakuAST::Signature,'$!implicit-slurpy-hash'
                );
                $frame.set-implicit-slurpy-id(
                  ~nqp::objectid($slurpy.target.declaration)
                ) if nqp::isconcrete($slurpy)
                  && nqp::isconcrete($slurpy.target)
                  && nqp::isconcrete($slurpy.target.declaration);
            }
        }
        $frame
    }

    # Whether the frame sits under a code object whose cached block the
    # unit emission will re-form. A code object that declines the
    # re-formation emits its cache verbatim, so an approval there never
    # reaches the emitted QAST.
    method IMPL-IN-BEGIN-TIME-CACHED-CODE($frame) {
        if nqp::istype((my $node := $frame.node),RakuAST::Code)
          && $node.IMPL-BEGIN-TIME-CACHED
          && $node.IMPL-REBUILD-ELIGIBLE {
            1
        }
        else {
            my $frames := $!frames;
            my int $n := nqp::elems($frames);
            my int $i := -1;
            nqp::until(
              nqp::iseq_i(++$i,$n)
                || (nqp::istype(
                     (my $node := nqp::atpos($frames,$i).node),
                     RakuAST::Code
                   ) && $node.IMPL-BEGIN-TIME-CACHED
                     && $node.IMPL-REBUILD-ELIGIBLE
                   ),
              nqp::null
            );
            nqp::isne_i($i,$n)
        }
    }

    method IMPL-LEAVE() {
        my $frame := nqp::pop($!frames);
        if $frame.is-scope {
            self.IMPL-DECIDE($frame);
            my int $flattened;
            if $frame.is-flatten-candidate {
                # A frame under a code object compiled for a BEGIN-time
                # use keeps every lexical name that compilation
                # serialized, and flattening dissolves the frame and
                # takes the names with it. An approval here would
                # flatten the emitted frame away from the names the
                # serialized contexts rebind at load. The analysis that
                # ran ahead of the unit already settled which frames
                # under it flatten, and that decision stands since
                # nothing withdraws an approval.
                my int $approved := self.IMPL-IN-BEGIN-TIME-CACHED-CODE($frame)
                  ?? 0
                  !! self.IMPL-FLATTEN-VERDICT($frame);

                $flattened := $approved;
                if $approved {
                    $frame.node.IMPL-SET-FLATTEN-APPROVED();
                    # A loop that finished in an approved body finished
                    # in the scope it joins.
                    self.IMPL-NOTE-LOOP-FINISHED() if $frame.loop-finished;
                    if $!debug {
                        my str $where := '';
                        my $origin := $frame.node.origin;
                        if nqp::isconcrete($origin) {
                            my $source := $origin.source;
                            $where := ' at ' ~ $source.original-file
                                ~ ':' ~ $source.original-line($origin.from);
                        }
                        RakuAST::Node.note(
                          'lex2local: flatten ',
                          $frame.node.HOW.name($frame.node),
                          $where
                        );
                    }
                }
                # A use that crossed only this pending body settles now:
                # an approved body is part of its parent's frame, so the
                # use re-evaluates from the parent's viewpoint, while a
                # declined body was a real frame boundary after all.
                for $frame.deferred-uses -> $id {
                    $approved
                      ?? self.IMPL-REGISTER-USE-ID($id)
                      !! self.IMPL-MARK-CAPTURED-ID($id);
                }
            }
            self.IMPL-DECIDE-IMPLICITS($frame) unless $flattened;
        }
        else {
            self.IMPL-DECIDE($frame);
        }
        Nil
    }

    # An unused implicit whose declaring scope nothing reaches by name
    # need not be set up at all. The topic only goes from 6.d, where it
    # is not dynamic, so a callee cannot reach it either. A kept topic
    # that aliases the enclosing one still emits its getlexouter, which
    # is a by-name use of the enclosing topic, so elimination cascades
    # outward only through scopes whose own topic went unused.
    method IMPL-DECIDE-IMPLICITS(Mu $frame) {
        my int $poisoned  := $frame.is-poisoned;
        my str $slurpy-id := $frame.implicit-slurpy-id;

        if $slurpy-id && !$frame.slurpy-reachable {
            my $record := $frame.record-for-id($slurpy-id);
            nqp::atkey($record,'decl').IMPL-SET-UNUSED-SLURPY
              unless nqp::isnull($record) || nqp::existskey($record,'used');
        }
        my $it := nqp::iterator($frame.implicit-records);
        while $it {
            my $record    := nqp::iterval(nqp::shift($it));
            my $decl      := nqp::atkey($record,'decl');
            my int $used  := nqp::existskey($record,'used');
            my int $clean := nqp::not_i($used) && nqp::not_i($poisoned);

            if nqp::istype(
                 $decl,RakuAST::VarDeclaration::Implicit::BlockTopic
               ) {
                if $decl.exception {
                    self.IMPL-MARK-MAGICAL-USED('$!');
                }
                elsif $decl.parameter {
                    # A parameter-form topic cannot go: without its param
                    # declaration the block would no longer accept the
                    # argument its callers pass. Only a non-required
                    # parameter defaults from the enclosing topic.
                    self.IMPL-MARK-MAGICAL-USED('$_') unless $decl.required;
                }
                elsif $clean && $!topic-not-dynamic {
                    # A non-parameter topic binds from the enclosing one
                    # whether or not it is marked required, so an unused
                    # one is dropped whole.
                    $decl.IMPL-SET-UNUSED();
                }
                else {
                    # And a kept one reads the enclosing topic by name.
                    self.IMPL-MARK-MAGICAL-USED('$_');
                }
            }

            elsif nqp::istype(
                    $decl,RakuAST::VarDeclaration::Implicit::BlockMatch
                  ) {
                $used || $poisoned
                     # A kept block match reads the enclosing $/ by name
                     # at entry.
                  ?? self.IMPL-MARK-MAGICAL-USED('$/')
                     # Unlike a routine's $/, a block only sets its own
                     # match variable up when the block itself mentions
                     # it, so a callee reaching $/ by name sees the
                     # nearest frame that kept one. Keeping it whenever
                     # the frame makes a call would cost a container
                     # clone and an initialization on almost every block
                     # entry.
                  !! $decl.IMPL-SET-UNUSED;
            }

            elsif nqp::istype(
                    $decl,RakuAST::VarDeclaration::Implicit::Special
                  ) {
                my str $name := $decl.name;
                if $name eq '$_' {
                    $decl.IMPL-SET-UNUSED if $clean && $!topic-not-dynamic;
                }
                elsif $name eq '$/' || $name eq '$!' {
                    # Contextual and dynamic in every language revision:
                    # a callee can reach them by name, so only a frame
                    # that makes no calls at all may drop an unused one,
                    # the same rule the legacy optimizer applies.
                    $decl.IMPL-SET-UNUSED
                      if $clean && !$frame.makes-calls;
                }
            }

            elsif nqp::istype(
                    $decl,RakuAST::VarDeclaration::Implicit::Cursor
                  ) {
                $decl.IMPL-SET-UNUSED if $clean;
            }

            elsif nqp::istype(
                    $decl,RakuAST::VarDeclaration::Implicit::Routine
                  ) {
                # The &?BLOCK subclass must keep its declaration: its
                # reader always reads it by name and is not a Lookup,
                # so no use of it can register here.
                $decl.IMPL-SET-UNUSED
                  if $clean
                  && nqp::not_i(nqp::istype(
                       $decl,RakuAST::VarDeclaration::Implicit::CurrentBlock
                     ));
            }
        }
        Nil
    }

    # Whether a flatten-candidate body proved frame-independent: not
    # poisoned, no construct that reaches lexicals by name, no handlers,
    # unused implicit topic only, and every declaration of its own a
    # lowered local.
    method IMPL-FLATTEN-VERDICT(Mu $frame) {
        if $frame.is-poisoned
          || $frame.flatten-blocked
          || $frame.implicit-used {
            0
        }
        # A loop body after a finished loop keeps its frame, which
        # specializes from its calls.
        elsif $frame.is-flatten-loop-body
          && self.IMPL-LOOP-FINISHED-IN-HOST {
            0
        }
        else {
            my $block := $frame.node;
            if $block.IMPL-HAS-CATCH-HANDLER
              || $block.IMPL-HAS-CONTROL-HANDLER {
                0
            }
            elsif nqp::elems($block.IMPL-UNWRAP-LIST(
                    $block.generated-lexical-declarations
                  )) {
                0
            }
            else {
                for $block.ast-lexical-declarations {
                    # The emission's own predicate is the deciding one: the
                    # analysis mark alone is not enough, since emission declines
                    # some marked declarations, natives among them, and such a
                    # declaration still needs the frame.
                    unless (nqp::istype($_,RakuAST::VarDeclaration::Simple)
                             || nqp::istype($_,RakuAST::VarDeclaration::Term)
                           )
                       && $_.IMPL-LOWERED-LOCAL-NAME {
                        # Before 6.d the topic is dynamic, so a called
                        # routine can reach it by name with no use this
                        # analysis could see, and a body declaring one
                        # must stay a frame.
                        return 0
                          if nqp::isnull($frame.implicit-record-for-id(
                               ~nqp::objectid($_)
                             ))
                            || nqp::not_i(nqp::istype(
                                 $_,
                                 RakuAST::VarDeclaration::Implicit::BlockTopic
                               ))
                            || ($_.required && !$frame.flatten-arg)
                            || !$!topic-not-dynamic
                            || $_.exception;
                    }
                }
                1
            }
        }
    }

    method IMPL-MARK-CAPTURED-ID(str $id) {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        nqp::while(
          nqp::isge_i(--$i,0)
            && nqp::isnull(
                 my $record := nqp::atpos($frames,$i).record-for-id($id)
               ),
          nqp::null
        );
        nqp::bindkey($record,'captured',1) if nqp::isge_i($i,0);
        Nil
    }

    # Register a sigilless term parameter with its scope's frame. The
    # target is its own declaration and every use resolves straight to
    # it. A bindable one keeps its container semantics, a native one
    # has no local form for its l-values, and one declared under a
    # thunk of its scope crosses a frame boundary the nesting does not
    # show.
    method IMPL-REGISTER-TERM-PARAM(Mu $param) {
        my $target := $param.target;
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);

        nqp::until(
          nqp::islt_i(--$i,0)
            || (my $frame := nqp::atpos($frames,$i)).is-scope,
          nqp::null
        );

        $frame.register(
          $target,
          $target.can-be-bound-to
            ?? 'bindable'
            !! nqp::objprimspec($target.IMPL-OF-TYPE)
              ?? 'native'
              !! nqp::isne_i($i,nqp::elems($frames) - 1)
                ?? 'thunked'
                !! ''
        ) if nqp::isge_i($i,0);

        Nil
    }

    # The frame of the scope providing a declaration's slot, which for a
    # hoisted declaration is the scope it was hoisted to. A redeclaration
    # of its name in that scope must not lower either.
    method IMPL-DECLARING-SCOPE-INDEX(Mu $decl) {
        my $owner         := $decl.hoisted-to;
        my int $ownerless := nqp::not_i(nqp::isconcrete($owner));

        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        nqp::until(
          nqp::islt_i(--$i,0)
            || (my $frame := nqp::atpos($frames,$i)).is-scope
                  && ($ownerless || nqp::eqaddr($frame.node,$owner)),
          nqp::null
        );

        if nqp::islt_i($i,0) {
            nqp::isconcrete($owner) && !$!scoped
              # A scoped walk stops at its root, so a declaration hoisted past
              # the root stays a lexical for the unit's walk to decide.
              ?? nqp::die('The scope holding '
                             ~ $decl.lexical-name
                             ~ ' is outside the lowering walk')
              !! -1
        }
        else {
            $i
        }
    }

    # Register a sigilless term declaration with its scope's frame. One
    # emitted in another frame, hoisted or under a thunk, stays a lexical.
    method IMPL-REGISTER-TERM-DECL(RakuAST::VarDeclaration::Term $decl) {
        if $decl.scope eq 'my'
          && (my int $i := self.IMPL-DECLARING-SCOPE-INDEX($decl)) >= 0 {
            nqp::atpos($!frames,$i).register(
              $decl,
              $decl.is-hoisted-to-outer
                ?? 'hoisted'
                !! nqp::isne_i($i,nqp::elems($!frames) - 1)
                     || $decl.creates-block
                  ?? 'thunked'
                  !! ''
            );
        }
        Nil
    }

    # A WhateverCode's parameters hang off its thunk, which the walk does
    # not visit. They can only lower when that thunk's block is the one
    # evaluating the expression, so that their uses share it.
    method IMPL-REGISTER-PRIME-PARAMS(RakuAST::Expression $node) {
        if (my $thunk := $node.IMPL-PRIMED)
          && $thunk.IMPL-EVALUATES-EXPRESSION {
            my $frame := nqp::atpos($!frames,-1);
            for $thunk.IMPL-PARAMETERS {
                $frame.register($_.target,'');
            }
        }
        Nil
    }

    # Register a `my` declaration with the frame of its declaring scope,
    # along with any reason it must stay a lexical that is knowable from
    # the declaration alone.
    method IMPL-REGISTER-DECL(
      RakuAST::VarDeclaration::Simple $decl,
                                  str $alias-id?
    ) {
        if $decl.scope eq 'my'
          && (my int $i := self.IMPL-DECLARING-SCOPE-INDEX($decl)) >= 0 {
            my $frame := nqp::atpos($!frames,$i);
            my $record := $frame.register(
              $decl,
              $decl.is-hoisted-to-outer
                # The declaration's lexpad slot is provided by an outer scope,
                # as -n/-p do with the compunit mainline, so every access from
                # the declaring scope crosses a frame boundary.
                ?? 'hoisted'
                !! $decl.twigil
                  ?? 'twigil'
                  !! $decl.forced-dynamic
                       || (nqp::isconcrete($decl.container-descriptor)
                            && $decl.container-descriptor.dynamic)
                    # An `is dynamic` trait reaches the descriptor by
                    # mutation, not through the declaration's own attributes.
                    ?? 'dynamic'
                    !! (my str $sigil := $decl.sigil) ne '$'
                         && $sigil ne '@'
                         && $sigil ne '%'
                      # A callable is looked up by name as the callee of
                      # emitted call ops, so a `&`-sigiled lexical must
                      # keep its symbol.
                      ?? 'callable'
                      !! nqp::not_i(nqp::istype(
                           $decl,RakuAST::VarDeclaration::Anonymous
                         )) && nqp::not_i(nqp::iscclass(
                                 nqp::const::CCLASS_ALPHABETIC,
                                 $decl.desigilname.canonicalize,
                                 0
                               ))
                        # This keeps punctuation variables such as $/
                        # addressable by name. An anonymous variable reports
                        # an empty desigilname, but nothing can look one up,
                        # so it is exempt.
                        ?? 'name'
                        !! nqp::isconcrete($decl.shape)
                          ?? 'shaped'
                          !! $decl.num-traits
                            # A variable trait applies through a Variable
                            # meta-object whose phaser helper looks the
                            # variable up by name in the calling frame at
                            # run time (Variable.willdo), and a custom
                            # trait_mod can do the same with any variable
                            # it is handed.
                            ?? 'trait'
                            !! nqp::isne_i($i,nqp::elems($!frames) - 1)
                                 || $decl.creates-block
                              # The declaration is emitted under a thunk of
                              # its scope, so its accesses cross a frame
                              # boundary the scope nesting does not show.
                              ?? 'thunked'
                              !! ''
            );
            $frame.alias($alias-id, $record) if $alias-id;
        }
        Nil
    }

    # Some nodes reach lexicals through implicit lookups that
    # visit-children does not hand out, such as the topic a bare method
    # call resolves. They count as uses like any other.
    method IMPL-REGISTER-IMPLICIT-LOOKUPS(RakuAST::Node $node) {
        if nqp::istype($node, RakuAST::ImplicitLookups) {
            for $node.get-implicit-lookups {
                unless nqp::isnull($_) {
                    self.IMPL-CHECK-NAME-REACHERS($_);
                    self.IMPL-REGISTER-USE($_)
                      if nqp::istype($_,RakuAST::Lookup)
                      && $_.is-resolved;
                }
            }
        }
        Nil
    }

    # Walk the body of a sunk loop statement as a flatten candidate when
    # its shape allows flattening at all: a plain block, or a pointy
    # block with one plain parameter, with no placeholders, no phasers,
    # and no signature that needs the runtime binder. Everything else
    # about eligibility is decided from what the walk observes, when
    # the frame pops.
    method IMPL-WALK-FLATTEN-CANDIDATE(RakuAST::Node $body, :$arg, :$loop) {
        if (nqp::eqaddr($body.WHAT,RakuAST::Block)
             || ($arg
                  && nqp::eqaddr($body.WHAT,RakuAST::PointyBlock)
                  && nqp::not_i(nqp::isnull($body.IMPL-FLATTEN-ARG-DECLARATION))
                )
           )
          && nqp::not_i(nqp::isconcrete($body.placeholder-signature))
          && !$body.has-any-phasers
          && !$body.custom-args {
            my $frame := self.IMPL-ENTER($body, 1);
            $frame.mark-flatten-candidate;
            $frame.mark-flatten-arg       if $arg;
            $frame.mark-flatten-loop-body if $loop;
            self.IMPL-REGISTER-IMPLICIT-LOOKUPS($body);

            $body.visit-children(-> $child { self.IMPL-WALK($child) });
            self.IMPL-LEAVE;
        }
        else {
            self.IMPL-WALK($body);
        }
        Nil
    }

    # Constructs that reach the topic, or other lexicals, by name at run
    # time without a resolved lookup this walk could see. Any of them in
    # a candidate body's flat extent keeps the body a real frame.
    method IMPL-CHECK-FLATTEN-BLOCKERS(RakuAST::Node $node) {
        my $frames := $!frames;

        if (my int $n := nqp::elems($frames))
          && (my $top := nqp::atpos($frames,-1)).is-flatten-candidate
          && !$top.flatten-blocked {
            if nqp::istype($node,RakuAST::ApplyPrefix) {
                # temp and let register their restore on the frame of the
                # code that runs them.
                if nqp::istype((my $prefix := $node.prefix),RakuAST::Prefix) {
                    my str $operator := $prefix.operator;
                    $top.block-flatten
                      if $operator eq 'temp' || $operator eq 'let';
                }
            }
            elsif nqp::istype($node,RakuAST::Nqp) {
                # Ops that observe the identity of the running frame, or of
                # its caller or outer, mean something else once the frame is
                # gone.
                my constant FRAME-OPS := nqp::hash(
                  'ctx', 0, 'ctxcaller', 0, 'ctxcallerskipthunks', 0,
                  'ctxouter', 0, 'ctxouterskipthunks', 0,
                  'curcode', 0, 'callercode', 0,
                  'getlexouter', 0, 'getlexcaller', 0, 'getlexdyn', 0,
                  'getlexrel', 0, 'getlexreldyn', 0, 'getlexrelcaller', 0,
                  'savecapture', 0, 'usecapture', 0, 'takedispatcher', 0
                );
                $top.block-flatten if nqp::existskey(FRAME-OPS,$node.op);
            }
            elsif nqp::istype($node,RakuAST::Var::Dynamic) {
                # A dynamic lookup that did not resolve lexically walks the
                # caller chain at run time, and that walk starts at the
                # frame's caller, so removing the frame skips one link.
                $top.block-flatten;
            }
        }
        Nil
    }

    # Reaching a magical by name, or running a construct that reads and
    # writes the topic by name, counts as a use of the innermost
    # declaration of that name: magicals are emitted as by-name
    # lexicals, so at run time they bind innermost even when their
    # compile-time resolution points at an outer declaration.
    method IMPL-CHECK-NAME-REACHERS(RakuAST::Node $node) {
        if nqp::istype($node, RakuAST::Var::Lexical) {
            my constant MAGICALS := nqp::hash(
             '$_', 0, '$/', 0, '$!', 0, '$¢', 0
            );

            my str $name := $node.name;
            self.IMPL-MARK-MAGICAL-USED($name)
              if nqp::existskey(MAGICALS,$name);
        }
        elsif nqp::istype($node,RakuAST::Statement::When)
          || nqp::istype($node,RakuAST::Statement::Default) {
            self.IMPL-MARK-MAGICAL-USED('$_');
        }
        elsif nqp::istype($node,RakuAST::Statement::Expression) {
            self.IMPL-MARK-MAGICAL-USED('$_')
              if (nqp::isconcrete(my $cond := $node.condition-modifier)
                   && nqp::not_i(nqp::istype(
                        $cond,RakuAST::StatementModifier::IfUnless
                      ))
                 )
                || (nqp::isconcrete(my $loop := $node.loop-modifier)
                    && nqp::not_i(nqp::istype(
                         $loop,RakuAST::StatementModifier::WhileUntil
                       ))
                   );
        }
        elsif nqp::istype($node,RakuAST::ApplyInfix)
          || nqp::istype($node,RakuAST::ApplyListInfix) {
            my constant MAGICALS := nqp::hash(
              '~~', 0, '!~~', 0, 'andthen', 0, 'orelse', 0, 'notandthen', 0
            );

            my $infix := $node.infix.IMPL-UNBRACKETED;
            self.IMPL-MARK-MAGICAL-USED('$_')
              if nqp::istype($infix,RakuAST::Infix)
              && nqp::existskey(MAGICALS,$infix.operator);
        }
        Nil
    }

    # A self resolution not registered with any frame of this walk
    # belongs to a scope outside it, and its emission cannot follow a
    # lowering decision made here.
    method IMPL-SELF-RESOLUTION-TRACKED(Mu $resolution) {
        my str $id := ~nqp::objectid($resolution);
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        nqp::while(
          nqp::isge_i(--$i,0)
            && nqp::isnull(
                 (my $frame := nqp::atpos($frames,$i)).record-for-id($id)
               )
            && nqp::isnull($frame.implicit-record-for-id($id)),
          nqp::null
        );

        nqp::isge_i($i,0)
    }

    # A use that compiles to a read of the lexical self by name keeps
    # the innermost self declaration a lexical, since a lowered one
    # would leave the by-name symbol holding the sentinel.
    method IMPL-MARK-SELF-USED-BY-NAME() {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);

        nqp::until(
          nqp::islt_i(--$i,0)
            || ((my $frame := nqp::atpos($frames,$i)).is-scope
                  && nqp::not_i(nqp::isnull(
                       my $record := $frame.record-for-name('self')
                     ))
               ),
          nqp::null
        );

        if nqp::isge_i($i,0) {
            nqp::bindkey($record,'used',1);
            nqp::bindkey($record,'declined','by-name')
              unless nqp::atkey($record,'declined');
        }
        Nil
    }

    method IMPL-MARK-MAGICAL-USED(str $name) {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);

        nqp::until(
          nqp::islt_i(--$i,0)
            || ((my $frame := nqp::atpos($frames,$i)).is-scope
                  && nqp::not_i(nqp::isnull(
                       my $record := $frame.implicit-record-for-name($name)
                     ))
               ),
          nqp::null
        );

        $frame.mark-implicit-used($record) if nqp::isge_i($i,0);
        Nil
    }

    # A resolved lookup whose resolution is a tracked declaration marks
    # that declaration as captured when the lookup lives in any frame
    # other than the declaring one. A use separated from its declaration
    # only by pending flatten-candidate bodies is deferred instead, since
    # an approved body dissolves into its parent's frame.
    method IMPL-REGISTER-USE(RakuAST::Node $node) {
        my $resolution := $node.resolution;

        # A lookup of a placeholder's name reads the parameter generated
        # for it, as the placeholder itself does.
        if nqp::istype($resolution,RakuAST::VarDeclaration::Placeholder) {
            my $declaration := $resolution.IMPL-LOWERING-DECLARATION;
            $resolution := $declaration if nqp::isconcrete($declaration);
        }
        self.IMPL-REGISTER-USE-ID(~nqp::objectid($resolution),$resolution);
    }

    # The name a use notes on each frame it reaches past. A callable is never
    # lowered, so its name is left out.
    method IMPL-NAME-REACHED-BY(Mu $resolution) {
        nqp::istype($resolution,RakuAST::Code)
          || nqp::not_i(nqp::can($resolution,'lexical-name'))
          ?? ''
          !! nqp::isconcrete(my $name := $resolution.lexical-name)
               && nqp::not_i(nqp::eqat($name,'&',0))
            ?? $name
            !! ''
    }

    method IMPL-REGISTER-USE-ID(str $id, Mu $resolution?) {
        my $frames  := $!frames;
        my int $i   := nqp::elems($frames);
        my int $top := $i - 1;
        my str $name;
        while --$i >= 0 {
            my $frame := nqp::atpos($frames, $i);
            my $record := $frame.record-for-id($id);
            unless nqp::isnull($record) {
                nqp::bindkey($record, 'used', 1);
                if $!begin-context {
                    nqp::bindkey($record, 'captured', 1);
                }
                elsif $i != $top {
                    my int $j := $top;
                    my int $only-candidates := 1;
                    while $j > $i {
                        unless nqp::atpos($frames, $j).is-flatten-candidate {
                            $only-candidates := 0;
                            last;
                        }
                        $j--;
                    }
                    $only-candidates
                        ?? nqp::atpos($frames, $top).add-deferred($id)
                        !! nqp::bindkey($record, 'captured', 1);
                }
                last;
            }
            my $implicit := $frame.implicit-record-for-id($id);
            unless nqp::isnull($implicit) {
                $frame.mark-implicit-used($implicit);
                last;
            }
            $name := self.IMPL-NAME-REACHED-BY($resolution)
              if $i == $top && nqp::isconcrete($resolution);
            $frame.note-name-reached($name) if $name;
        }
        Nil
    }

    # Constructs that can reach lexicals by name at runtime. Any of them
    # poisons every frame the walk is currently inside: the lexicals of
    # those frames must stay addressable by name.
    method IMPL-CHECK-POISON(RakuAST::Node $node) {
        my constant POISON-CALLS := nqp::hash(
          'EVAL', 0, 'EVALFILE', 0,
          'callwith', 0, 'callsame', 0,
          'nextwith', 0, 'nextsame', 0,
          'samewith', 0,
          'throws-like', 0, 'repl', 0
        );
        my constant POISON-VARS := nqp::hash(
          '&EVAL', 0, '&EVALFILE', 0,
          '&callwith', 0, '&callsame', 0,
          '&nextwith', 0, '&nextsame', 0,
          '&samewith', 0,
          '&throws-like', 0, '&repl', 0
        );

        if nqp::istype($node, RakuAST::Call::Name) {
            my $name := $node.name;
            if $name.is-pseudo-package || $name.is-indirect-lookup
                || nqp::existskey(POISON-CALLS, $name.canonicalize) {
                self.IMPL-POISON-ALL();
            }
        }
        elsif nqp::istype($node, RakuAST::Var::Lexical) {
            if $node.desigilname.is-indirect-lookup
                || nqp::existskey(POISON-VARS, $node.name) {
                self.IMPL-POISON-ALL();
            }
        }
        elsif nqp::istype($node, RakuAST::Call::Method) {
            # A method named EVAL reaches enclosing lexicals the same way
            # the sub form does, for example a string or AST's .EVAL.
            my $name := $node.name;
            if nqp::istype($name, RakuAST::Name)
                && !$name.is-indirect-lookup
                && nqp::existskey(POISON-CALLS, $name.canonicalize) {
                self.IMPL-POISON-ALL();
            }
        }
        elsif nqp::istype($node, RakuAST::Var::Package)
            || nqp::istype($node, RakuAST::Term::Name)
            || nqp::istype($node, RakuAST::Type::Simple) {
            my $name := $node.name;
            if nqp::istype($name, RakuAST::Name)
                && ($name.is-pseudo-package || $name.is-indirect-lookup) {
                self.IMPL-POISON-ALL();
            }
        }
        elsif nqp::istype($node, RakuAST::QuotedRegex)
            || nqp::istype($node, RakuAST::RegexDeclaration)
            || nqp::istype($node, RakuAST::Substitution)
            || nqp::istype($node, RakuAST::Transliteration) {
            # Regex code reaches lexicals of its enclosing frames late,
            # through the cursor, not through resolved lookups this walk
            # can see. Substitutions and transliterations carry regex
            # and replacement code the same way. The one lexical the
            # cursor cannot reach is %_, and a regex declaration is the
            # one of these carrying an implicit slurpy hash of its own,
            # so a body of one that never names %_ may still drop it.
            # Enclosing frames keep theirs.
            nqp::istype($node, RakuAST::RegexDeclaration)
              ?? self.IMPL-POISON-ALL-EXCEPT-SLURPY($node)
              !! self.IMPL-POISON-ALL();
        }
        Nil
    }

    method IMPL-POISON-ALL() {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        while --$i >= 0 {
            nqp::atpos($frames, $i).poison();
        }
        Nil
    }

    # The frame the given node made, if it made one, may still drop an
    # unused implicit slurpy hash. Every frame around it is poisoned
    # outright.
    method IMPL-POISON-ALL-EXCEPT-SLURPY(RakuAST::Node $node) {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        while --$i >= 0 {
            my $frame := nqp::atpos($frames, $i);
            $frame.node =:= $node
              ?? $frame.poison-except-slurpy()
              !! $frame.poison();
        }
        Nil
    }

    method IMPL-POISON-CURRENT-SCOPE() {
        my $frames := $!frames;
        my int $i  := nqp::elems($frames);
        while --$i >= 0 {
            my $frame := nqp::atpos($frames, $i);
            if $frame.is-scope {
                $frame.poison();
                last;
            }
        }
        Nil
    }

    method IMPL-DECIDE(Mu $frame) {
        my $candidates := $frame.candidates;
        return Nil unless nqp::elems($candidates);
        my int $poisoned := $frame.is-poisoned;
        for $candidates -> $record {
            my $decl := nqp::atkey($record, 'decl');
            my str $declined := nqp::atkey($record, 'declined');
            if $declined eq '' && $poisoned {
                $declined := 'poisoned';
            }
            if $declined eq '' && nqp::existskey($record, 'captured') {
                $declined := 'captured';
            }
            if $declined eq '' && $frame.name-reached($decl.lexical-name) {
                $declined := 'reached-by-name';
            }
            nqp::bindkey($record, 'final', $declined);
            if $declined eq '' {
                $decl.IMPL-SET-LOWERED-TO-LOCAL($!sentinel);
            }
            if $!debug {
                my str $where := $frame.node.HOW.name($frame.node);
                my str $name   := $decl.lexical-name;
                RakuAST::Node.note($declined eq ''
                  ?? "lex2local: lower '$name' in $where"
                  !! "lex2local: keep '$name' in $where ($declined)"
                );
            }
        }
        Nil
    }
}
