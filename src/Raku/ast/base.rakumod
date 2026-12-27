# The base of all RakuAST nodes.
class RakuAST::Node {
    has RakuAST::Origin $.origin;

    # What type does evaluating this node produce, if known?
    method return-type() { Mu }

    # Is evaluating this pure (that is, if its evaluation is elided due to
    # not being used, then the program will behave the same)?
    method pure() { False }

    # Visits all child nodes of this one, applying the selected block.
    # This is a non-recursive operation.
    method visit-children($visitor) {
        # Default is that we have no children to visit.
        Nil
    }

    # Recursively applies sinking up until a sink boundary.
    method apply-sink(Bool $is-sunk) {
        # If we are sunk and this is a sinkable node, apply that.
        self.mark-sunk
          if $is-sunk && nqp::istype(self,RakuAST::Sinkable);

        # If this node knows how to propagate sinks itself, ask it to do so.
        if nqp::istype(self, RakuAST::SinkPropagator) {
            self.propagate-sink($is-sunk);
        }

        # Otherwise, we assume it's a wanted child, and just walk its children,
        # unless it is a sink boundary.
        elsif nqp::not_i(nqp::istype(self,RakuAST::SinkBoundary)) {
            self.visit-children: -> $child {
                $child.apply-sink(False);
            }
        }
    }

    # Checks if this node needs the sink method calling on it in the event
    # that it appears in a sink context.
    method needs-sink-call() { True }

    # Returns True if the expression is something that can be bound to,
    # and False otherwise.
    method can-be-bound-to() { False }

    # Compiles a bind to this node, checking the source against the
    # target's bind constraint. The default performs no check, so a node
    # whose target carries a constraint must override this.
    method IMPL-CHECKED-BIND-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast) {
        self.IMPL-BIND-QAST($context, $qast)
    }

    # Builds the exception thrown when this cannot be bound to, but someone
    # tries to do so anyway.
    method build-bind-exception(RakuAST::Resolver $resolver) {
        $resolver.build-exception('X::Bind')
    }

    method set-origin(RakuAST::Origin $origin) {
        nqp::bindattr(self,RakuAST::Node,'$!origin',$origin);
    }

    # Attaches this node's file, line and source excerpt, at its locus or with
    # $at-start at its start, to an exception that can carry them. A node
    # without a sourced origin, or a type object, leaves the exception as is.
    method IMPL-LOCATE-EXCEPTION(Mu $exception, Bool :$at-start) {
        if nqp::isconcrete(self)
          && nqp::isconcrete(my $origin := $!origin)
          && nqp::isconcrete($origin.source)
          && nqp::can($exception, 'SET_FILE_LINE') {
            my $source := $origin.source;
            my int $pos := $at-start ?? $origin.from !! $origin.locus;
            my @location := $source.location-of-pos($pos);

            $exception.SET_FILE_LINE(
              nqp::atpos(@location,2), nqp::atpos(@location,0)
            );
            if nqp::can($exception,'SET_PRE_POST') {
                my @prepost := $source.prepost-of-pos($pos);
                $exception.SET_PRE_POST(
                  nqp::atpos(@prepost,0), nqp::atpos(@prepost,1)
                );
            }
        }
        Nil
    }

    # Locates an exception that has no line yet. One that already has a line,
    # such as from an EVAL, keeps it, as does a group of located errors.
    method IMPL-LOCATE-UNLOCATED-EXCEPTION(Mu $exception) {
        self.IMPL-LOCATE-EXCEPTION($exception)
          unless nqp::can($exception,'sorrows')
            || nqp::can($exception,'line')
                 && nqp::isconcrete($exception.line);
        Nil
    }

    # While compiling, throws the typed error located at this node.
    method IMPL-THROW-IF-COMPILING(Str $type-name, *%opts) {
        my $resolver := nqp::getlexdyn('$*R');
        if nqp::isconcrete($resolver) {
            my $ex := $resolver.build-exception($type-name, |%opts);
            self.IMPL-LOCATE-EXCEPTION($ex);
            $ex.throw;
        }
        Nil
    }

    # Find the narrowest key origin node for an original position
    method locate-node(int $pos, Int $to?, :$key) {
        if nqp::isconcrete(my $origin := $!origin)
          && $pos >= $origin.from
          && $pos < $origin.to
          && (nqp::not_i(nqp::isconcrete($to)) || $to <= $origin.to) {
            if $key {
                nqp::die("Only a key node can search for key nodes")
                  unless $origin.is-key;

                my @nestings := $origin.nestings;
                for @nestings {
                    my $cand := $_.locate-node($pos, $to, :key);
                    return $cand if nqp::isconcrete($cand);
                }
            }
            else {
                self.visit-children(-> $child {
                    my $cand := $child.locate-node($pos, $to);
                    return $cand if nqp::isconcrete($cand);
                });
            }

            # If no nested key node gave a match then we are the one.
            self
        }

        # alas, nothing to look for
        else {
            Nil
        }
    }

    # Bring the node up to parse time. Returns the node itself.
    method to-parse-time(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.implicit-lookups-to-begin-time($resolver, $context)
          if nqp::istype(self,RakuAST::ImplicitLookups);

        self.ensure-parse-performed($resolver, $context)
          if nqp::istype(self,RakuAST::ParseTime);

        self
    }

    # Bring the node up to begin time. Returns the node itself.
    method to-begin-time(
              RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.implicit-lookups-to-begin-time($resolver, $context)
          if nqp::istype(self,RakuAST::ImplicitLookups);

        self.ensure-parse-performed($resolver, $context)
          if nqp::istype(self, RakuAST::ParseTime);

        self.apply-implicit-block-semantics(:$resolver, :$context)
          if nqp::istype(self, RakuAST::ImplicitBlockSemanticsProvider);

        self.ensure-begin-performed($resolver, $context)
          if nqp::istype(self, RakuAST::BeginTime);

        self
    }

    # Drive parse-time and BEGIN-time actitivites on this node and its
    # children. In the context of the compiler, this is done while parsing
    # takes place. For a synthetic AST, however, it needs to be performed.
    method IMPL-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Ensure implicit lookups are driven to their begin state ahead
        # of the node's parse time (in that sense, they are a bit like
        # implicit children of the node).
        self.implicit-lookups-to-begin-time($resolver, $context)
          if nqp::istype(self, RakuAST::ImplicitLookups);

        # Apply implicit block semantics.
        self.apply-implicit-block-semantics(:$resolver, :$context)
          if nqp::istype(self, RakuAST::ImplicitBlockSemanticsProvider);

        # Ensure parse time was performed already before visiting children,
        # when it is a lexical scope that we are entering.
        my int $is-scope      := nqp::istype(self,RakuAST::LexicalScope);
        my int $is-parse-time := nqp::istype(self,RakuAST::ParseTime);
        if $is-scope && $is-parse-time {
            self.ensure-parse-performed($resolver, $context);
            $is-parse-time := 0;
        }

        # Visit children.
        my int $is-package := nqp::istype(self,RakuAST::Package);
        $resolver.push-scope(self)   if $is-scope;
        $resolver.push-package(self) if $is-package;
        $is-scope
          ?? self.IMPL-VISIT-CHILDREN-RESOLVING(-> $child {
                 $child.IMPL-BEGIN($resolver, $context)
             })
          !! self.visit-children(-> $child {
                 $child.IMPL-BEGIN($resolver, $context)
             });
        $resolver.pop-scope   if $is-scope;
        $resolver.pop-package if $is-package;

        # Perform parse time and BEGIN time as needed.
        self.ensure-parse-performed($resolver, $context)
          if $is-parse-time;

        self.ensure-begin-performed($resolver, $context)
          if nqp::istype(self,RakuAST::BeginTime);

        Nil
    }

    # Drive CHECK-time activities on this node and its children. Assumes
    # that BEGIN time and parse time has already completely happened.
    method IMPL-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.calculate-sink
          if nqp::istype(self,RakuAST::SinkBoundary)
          && nqp::not_i(self.sink-calculated);

        # Visit children and do their CHECK time.
        my int $is-scope   := nqp::istype(self, RakuAST::LexicalScope);
        my int $is-package := nqp::istype(self, RakuAST::Package);
        $resolver.push-scope(self)   if $is-scope;
        $resolver.push-package(self) if $is-package;
        $is-scope
          ?? self.IMPL-VISIT-CHILDREN-RESOLVING(-> $child {
                 $child.IMPL-CHECK($resolver, $context)
             })
          !! self.visit-children(-> $child {
                 $child.IMPL-CHECK($resolver, $context)
             });
        $resolver.pop-scope   if $is-scope;
        $resolver.pop-package if $is-package;

        if nqp::istype(self,RakuAST::CheckTime) {
            self.PERFORM-CHECK($resolver, $context);

            if self.has-check-time-problems {
                self.promote-worries-to-sorries
                  if $resolver.find-scope-property(-> $scope {
                         $scope.fatal
                     });

                my $worries := $resolver.find-scope-property(-> $scope {
                                   $scope.tell-worries
                               });

                self.clear-worries
                  if nqp::isconcrete($worries) && !$worries;

                $resolver.add-node-with-check-time-problems(self)
                  if self.has-check-time-problems;  # may have changed
            }
        }
        # A name a heredoc body may not use is reported as such instead.
        $resolver.add-node-unresolved-after-check-time(self)
          if nqp::istype(self,RakuAST::Lookup)
          && !self.is-resolved
          && !self.IMPL-HEREDOC-REPORT($resolver)
          && self.needs-resolution;

        self.IMPL-SETTLE-ARGUMENT-PASSING($resolver);

        Nil
    }

    # Make the marks that decide what a callee binds a native argument as.
    # They answer to the tree as parsed, not to any rewrite, so the check
    # walk settles them and the optimize walk settles them again.
    method IMPL-SETTLE-ARGUMENT-PASSING(RakuAST::Resolver $resolver) {
        my int $is-infix := nqp::istype(self,RakuAST::ApplyInfix);

        if $is-infix {
            self.IMPL-WITHDRAW-NEGATE-NOT(self);
            self.IMPL-WITHDRAW-LONE-LINK(self);
            self.IMPL-POISON-NATIVE-INDEX-BIND(self);
        }

        self.IMPL-WITHDRAW-IDENTITY-MARKS(self)
          if self.IMPL-IN-SOFT-SCOPE($resolver);

        self.IMPL-MARK-VALUE-ARGS($resolver, self)
          if $is-infix
          || nqp::istype(self,RakuAST::ApplyPrefix)
          || nqp::istype(self,RakuAST::ApplyPostfix)
          || nqp::istype(self,RakuAST::Call::Name);

        if $is-infix {
            self.IMPL-MARK-CHAIN-LINKS($resolver, self);
            self.IMPL-MARK-NEGATE-NOT($resolver, self);
        }
        Nil
    }

    method IMPL-CALCULATE-SINK() {
        self.calculate-sink
          if nqp::istype(self,RakuAST::SinkBoundary)
          && nqp::not_i(self.sink-calculated);

        self.visit-children(-> $child { $child.IMPL-CALCULATE-SINK() });

        Nil
    }

    # Drives the optimize phase, an AST-to-AST pass that runs after check (which
    # only analyses) and before QAST generation. The walk is post-order: a
    # node's children are optimized before the node itself. Each child the node
    # visits is then offered to IMPL-OPTIMIZE-EXPRESSION and a differing result
    # replaces the child in place, so every node that exposes a child through
    # visit-children gets the expression-level optimizations without any code
    # of its own. A node may be replaced by its parent this way, never by
    # itself. The resolver tracks scopes and packages the same way the check
    # walk does, so a rewrite may resolve names in the scope of the node it is
    # looking at. The replacement pass for a node's children runs in the scope
    # the node lives in, not the scope it defines.
    method IMPL-OPTIMIZE(RakuAST::Resolver $resolver) {
        if nqp::istype(self,RakuAST::LexicalScope) {
            if nqp::istype(self,RakuAST::Package) {
                $resolver.push-scope(self);
                $resolver.push-package(self);
                self.visit-children(
                  -> $child { $child.IMPL-OPTIMIZE($resolver) }
                );
                $resolver.pop-scope;
                $resolver.pop-package;
            }
            else {
                $resolver.push-scope(self);
                self.visit-children(
                  -> $child { $child.IMPL-OPTIMIZE($resolver) }
                );
                $resolver.pop-scope;
            }
        }
        elsif nqp::istype(self,RakuAST::Package) {
            $resolver.push-package(self);
            self.visit-children(
              -> $child { $child.IMPL-OPTIMIZE($resolver) }
            );
            $resolver.pop-package;
        }
        else {
            self.visit-children(
              -> $child { $child.IMPL-OPTIMIZE($resolver) }
            )
        }

        my @children;
        self.visit-children(-> $child {
            nqp::push(@children,$child)
              if nqp::istype($child,RakuAST::IMPL::Optimizable);
        });

        for @children -> $child {
            my $result := self.IMPL-OPTIMIZE-EXPRESSION($resolver, $child);
            self.IMPL-REPLACE-CHILD($child, $result)
              unless nqp::eqaddr($result,$child);
        }
        Nil
    }

    # Notify the result of an optimization, with the invocant being the
    # original node, and the positional argument the optimized AST
    method IMPL-DEBUG-OPTIMIZE($result, $method) {
        if (my $from := try self."$method"()) {
            if (my $to := try $result."$method"()) {
                self.note("<<<<<<<<<\n$from\n>>>>>>>>\n$to\n")
                  if $to ne $from;
            }
        }
    }

    # A rewrite takes the thunks over, unless its value can stand in for them
    # and they can give way to it. The original stays when the rewrite cannot
    # take them, or when a thunk is already compiled around the original.
    method IMPL-REPLACE-THUNKED(
      RakuAST::Resolver $resolver,
                     Mu $expr,
                     Mu $result
    ) {
        !(nqp::istype($expr,RakuAST::Expression) && $expr.outer-most-thunk)
          ?? $result
          # A where keeps its thunk, which declarations it constrains hold to
          !! $expr.IMPL-WHERE-THUNK || $expr.IMPL-THUNK-COMPILED
            ?? $expr
            !! $expr.IMPL-THUNKS-GIVE-WAY-TO-VALUE
                 && self.IMPL-VALUE-STANDS-FOR-THUNK($resolver, $result)
              ?? $result
              !! nqp::not_i(nqp::istype($result,RakuAST::Expression))
                   || $result.outer-most-thunk
                ?? $expr
                !! $result.IMPL-TAKE-THUNKS($expr)
    }

    # Whether a node's compile time value can stand in for a thunk whose user
    # takes a value in its place. Code in the node needs the thunk as its outer,
    # a user calls a Callable value, and xx flattens a Slip only from a thunk.
    method IMPL-VALUE-STANDS-FOR-THUNK(RakuAST::Resolver $resolver, Mu $node) {
        if nqp::isnull(my $value := self.IMPL-LITERAL-VALUE($node)) {
            0
        }
        else {
            for <Callable Slip> {
                my $type := self.IMPL-SETTING-TYPE($resolver, $_);
                return 0 if nqp::isnull($type) || nqp::istype($value,$type);
            }
            1
        }
    }

    # A type of the setting, which a lexical of the same name does not
    # shadow, or null during early bootstrap.
    method IMPL-SETTING-TYPE(RakuAST::Resolver $resolver, str $name) {
        my $decl := $resolver.resolve-lexical-constant-in-setting($name);
        nqp::isconcrete($decl) ?? $decl.compile-time-value !! nqp::null
    }

    # The anonymous state and the state guards in the node, its own included,
    # which a compilation of the node on its own declares, as a scope around it
    # would.
    method IMPL-STATE-WITHIN() {
        my @decls;
        my sub collect($node) {
            nqp::push(@decls, $node)
              if nqp::istype($node,RakuAST::VarDeclaration::Anonymous)
              && $node.scope eq 'state';

            if nqp::istype($node,RakuAST::ImplicitDeclarations) {
                for self.IMPL-UNWRAP-LIST($node.get-implicit-declarations) {
                    nqp::push(@decls, $_)
                      if nqp::istype(
                           $_,RakuAST::VarDeclaration::Implicit::State
                         )
                      && $_.is-simple-lexical-declaration;
                }
            }
        }

        collect(self);
        my @todo := [self];
        while @todo {
            @todo.shift.visit-children: -> $node {
                collect($node);
                @todo.push($node)
                  unless nqp::istype($node,RakuAST::LexicalScope);
            }
        }
        @decls
    }

    # Replace a directly held child node with another node, locating the slot
    # that holds it by identity: any object attribute bound to the child, and
    # any element of any list attribute. All occurrences are replaced. A child
    # that is visited but not stored on the node itself (for example one a
    # visit reaches through a computed value) has no slot to find, and the
    # replacement is then quietly skipped, which only costs the rewrite.
    method IMPL-REPLACE-CHILD(Mu $old, Mu $new) {
        my $debug := nqp::getenvhash<RAKUDO_OPTIMIZE_DEBUG>;
        $old.IMPL-DEBUG-OPTIMIZE($new, $debug) if $debug;

        # The scan introspects every node class the walk meets, so a surprise
        # from an unusual meta-object must not break compilation. Skipping the
        # replacement only costs the rewrite.
        CATCH { return Nil }
        for self.IMPL-UNWRAP-LIST(self.HOW.mro(self)) -> $class {
            for self.IMPL-UNWRAP-LIST($class.HOW.attributes($class, :local)) -> $attr {
                next if nqp::objprimspec($attr.type);
                my $package := $attr.package;
                my $value := nqp::getattr(self, $package, $attr.name);
                if nqp::eqaddr($value, $old) {
                    nqp::bindattr(self, $package, $attr.name, $new);
                }
                elsif nqp::islist($value) {
                    my int $i;
                    my int $n := nqp::elems($value);
                    while $i < $n {
                        nqp::bindpos($value, $i, $new)
                            if nqp::eqaddr(nqp::atpos($value, $i), $old);
                        $i++;
                    }
                }
            }
        }
        Nil
    }

    method IMPL-QAST-NESTED-BLOCK-DECLS(RakuAST::IMPL::QASTContext $context) {
        my $stmts := QAST::Stmts.new;

        # A scope declares the code it binds the lexical of or fires,
        # wherever that code sits below it.
        if nqp::istype(self,RakuAST::LexicalScope) {
            for self.IMPL-OWNED-CODE -> $code {
                $stmts.push($code.IMPL-QAST-DECL-CODE($context));
            }
        }

        # The type of a variable's `of` trait is also its type, so a package
        # there is reached twice.
        my %packages-seen;

        # The nodes a regex thunk evaluates in a frame of its own.
        my %in-regex-frame;
        my @code-todo := [self];
        while @code-todo {
            my $visit := @code-todo.shift;
            my int $visit-in-regex :=
              nqp::existskey(%in-regex-frame,nqp::objectid($visit));

            $visit.visit-children(-> $node {
                my int $owned := self.IMPL-OWNED-BY-SCOPE($node);
                my int $in-regex := $visit-in-regex
                  || nqp::istype($visit,RakuAST::RegexThunk)
                       && nqp::istype($node,RakuAST::Regex);

                if nqp::istype($node,RakuAST::Code) {
                    if nqp::istype($visit,RakuAST::IMPL::ImmediateBlockUser)
                      && $visit.IMPL-IMMEDIATELY-USES($node) {
                        # immediate user, no action
                    }
                    elsif nqp::istype($node,RakuAST::Block)
                      && $node.IMPL-FLATTEN-APPROVED {
                        # A flattened loop body's statements are emitted
                        # inline by its loop; a block declaration for it
                        # would re-emit them referencing locals of the
                        # frame it flattened into.
                    }
                    elsif nqp::istype($node,RakuAST::RegexThunk)
                      && $node.IMPL-DECLS-PLACED-INLINE {
                        # Its declaration already lives in the containing
                        # regex's own block.
                    }
                    elsif $owned {
                        # The scope that binds its lexical or fires
                        # it declares it.
                    }
                    elsif nqp::istype($node,RakuAST::Expression)
                      && $node.IMPL-CODE-DECLARED-BY-THUNK {
                        # The thunk that evaluates it declares it.
                    }
                    else {
                        my $code := $node.IMPL-QAST-DECL-CODE($context);
                        $stmts.push($code);
                    }
                }
                elsif nqp::istype($node,RakuAST::FakeSignature)
                  && !$node.outer-most-thunk {
                    # A signature literal binds under the code of its block,
                    # which a thunked literal leaves to its thunk to declare.
                    $stmts.push($node.block.IMPL-QAST-DECL-CODE($context));
                }

                $node.IMPL-QAST-ADD-THUNK-DECL-CODE($context, $stmts)
                  if nqp::istype($node,RakuAST::Expression);

                if nqp::istype($node,RakuAST::LexicalScope) {
                    # A code object declares the blocks among its children,
                    # its traits' too. The block evaluating a package declares
                    # its body, unless a thunk or a regex evaluates the package.
                    if nqp::istype($node,RakuAST::Package)
                      && !$node.outer-most-thunk
                      && !$in-regex
                      && nqp::not_i(
                           nqp::existskey(%packages-seen,nqp::objectid($node))
                         ) {
                        nqp::bindkey(%packages-seen,nqp::objectid($node),1);  
                        $stmts.push(
                          $node.IMPL-QAST-DECLS-WHERE-EVALUATED($context)
                        );
                    }
                }
                elsif $owned {
                    # It declares what it holds when its scope declares it.
                }
                elsif nqp::istype($node,RakuAST::MayCreateBlock)
                  && $node.creates-block {
                    # A thunk or statement prefix declares the code in it.
                }
                else {
                    @code-todo.push($node);
                    nqp::bindkey(%in-regex-frame,nqp::objectid($node),1)
                      if $in-regex;
                }
            });
        }
        $stmts
    }

    # Whether a scope around the node declares it, as for a routine whose
    # lexical it binds, a phaser it fires and the block of a will trait.
    method IMPL-OWNED-BY-SCOPE(Mu $node) {
        nqp::istype($node, RakuAST::Code)
          && $node.IMPL-DECLARED-BY-ITS-SCOPE
    }

    # The code node to declare for code a scope declares, which for a phaser
    # with a block is that block.
    method IMPL-OWNED-CARRIER(Mu $node) {
        nqp::istype($node,RakuAST::StatementPrefix)
          && nqp::istype($node.blorst,RakuAST::Block)
          ?? $node.blorst
          !! $node
    }

    # The code in the node that a scope around it declares, which a compilation
    # of the node on its own has to declare as well.
    method IMPL-SCOPE-OWNED-CODE-WITHIN() {
        my @code;
        my @todo := [self];
        while @todo {
            @todo.shift.visit-children: -> $node {
                if self.IMPL-OWNED-BY-SCOPE($node) {
                    nqp::push(@code, self.IMPL-OWNED-CARRIER($node));
                }
                elsif nqp::not_i(nqp::istype($node, RakuAST::LexicalScope)) {
                    nqp::push(@todo, $node);
                }
            }
        }
        @code
    }

    # Recursively walks the tree finding nodes of the specified type that are
    # beneath this one. A node that matches the stopper type will be returned
    # if it satisfies the specified type, but its children shall not be
    # visited. The search is strict - that is to say, it starts at the children
    # of the current node, but doesn't consider the current one.
    method find-nodes(
        Mu  $type,       # type to select on
      Code :$condition,  # condition to perform (if concrete)
        Mu :$stopper,    # type/code to prevent going deeper
       int :$dontwrap    # don't HLLize result array
    ) {

        # Variables that need visibility from collectors
        my @visit-queue := [self];
        my @result;

        # Different types of collectors
        my sub collector-no-stopper-condition($node) {
            nqp::push(@result, $node)
              if nqp::istype($node,$type)
              && $condition($node);
            nqp::push(@visit-queue,$node);
        }
        my sub collector-no-stopper-no-condition($node) {
            nqp::push(@result, $node)
              if nqp::istype($node,$type);
            nqp::push(@visit-queue,$node);
        }
        my sub collector-run-stopper-condition($node) {
            unless $stopper($node) {
                nqp::push(@result,$node)
                  if nqp::istype($node,$type)
                  && $condition($node);
                nqp::push(@visit-queue, $node);
            }
        }
        my sub collector-run-stopper-no-condition($node) {
            unless $stopper($node) {
                nqp::push(@result,$node)
                  if nqp::istype($node,$type);
                nqp::push(@visit-queue,$node);
            }
        }
        my sub collector-is-stopper-condition($node) {
            nqp::push(@result, $node)
              if nqp::istype($node,$type)
              && $condition($node);
            nqp::push(@visit-queue,$node)
              unless nqp::istype($node,$stopper);
        }
        my sub collector-is-stopper-no-condition($node) {
            nqp::push(@result, $node)
              if nqp::istype($node,$type);
            nqp::push(@visit-queue,$node)
              unless nqp::istype($node,$stopper);
        }

        # Set up the collector
        my $collector := nqp::eqaddr($stopper,Mu)
          ?? $condition
            ?? &collector-no-stopper-condition
            !! &collector-no-stopper-no-condition
          !! nqp::isconcrete($stopper)
            ?? $condition
              ?? &collector-run-stopper-condition
              !! &collector-run-stopper-no-condition
            !! $condition
              ?? &collector-is-stopper-condition
              !! &collector-is-stopper-no-condition;

        # Walk the tree, also handling any elements added on the way
        nqp::while(
          nqp::elems(@visit-queue),
          nqp::shift(@visit-queue).visit-children($collector)
        );

        # Return the result, possibly in HLL format
        $dontwrap
          ?? @result
          !! self.IMPL-WRAP-LIST(@result)
    }

    # Visit the AST starting at the current node. Call the callback for each
    # AST node. If the callback returns a true value, then its children will
    # also be walked. The strict option, if set, will not visit the current
    # node.
    method visit(Code $callback, Bool :$strict) {
        my @visit-queue;
        nqp::push(@visit-queue,self)
          if $strict
          || $callback(self);

        nqp::while(
          nqp::elems(@visit-queue),
          nqp::shift(@visit-queue).visit-children(
            -> $node { nqp::push(@visit-queue,$node) if $callback($node) }
          )
        );

        Nil
    }

    method visit-dfs(Code $callback, Bool :$strict) {
        my $visitor;
        $visitor := -> $node {
            $node.visit-children($visitor) if $callback($node);
        }
        self.visit-children($visitor) if $strict || $callback(self);
        Nil
    }

    method IMPL-CAN-INTERPRET() { False }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        nqp::die(
          'Missing IMPL-INTERPRET implementation on ' ~ self.HOW.name(self)
        )
    }

    # The revision of the compilation unit in dynamic scope, or the
    # compiler's for a tree compiled outside one, as through the RakuAST
    # API at runtime
    method IMPL-LANGUAGE-REVISION() {
        nqp::ifnull(
          nqp::getlexdyn('$*LANGUAGE-REVISION'),
          nqp::getcomp('Raku').language_revision
        )
    }

    method IMPL-WRAP-LIST(Mu $vm-array) {
        if nqp::istype($vm-array,List) {
            # It already is a list
            $vm-array
        }
        else {
            nqp::bindattr(
              (my $result := nqp::create(List)),List,'$!reified',$vm-array
            );
            $result
        }
    }

    method IMPL-UNWRAP-LIST(Mu $list) {
        if nqp::islist($list) {
            # Wasn't wrapped anyway
            $list
        }
        elsif nqp::istype($list,List) {
            my $todo := nqp::getattr($list,List,'$!todo');
            if nqp::isconcrete($todo) {
                $todo.reify-all;
                nqp::getattr($list,List,'$!reified')
            }
            else {
                nqp::isconcrete(nqp::getattr($list,List,'$!reified'))
                  ?? nqp::getattr($list,List,'$!reified')
                  !! nqp::bindattr($list,List,'$!reified',
                       nqp::create(IterationBuffer)
                     );
            }
        }
        else {
            nqp::list($list)
        }
    }

    method IMPL-WRAP-MAP(Mu $vm-hash) {
        if nqp::istype($vm-hash,Map) {
            # It already is a map
            $vm-hash
        }
        else {
            nqp::bindattr(
              (my $result := nqp::create(Map)),Map,'$!storage',$vm-hash
            );
            $result
        }
    }

    method IMPL-UNWRAP-MAP(Mu $map) {
        if nqp::ishash($map) {
            # Wasn't wrapped anyway
            $map
        }
        elsif nqp::istype($map, Map) {
            nqp::getattr($map, Map, '$!storage');
        }
        else {
            nqp::die("Cannot hashify " ~ $map.HOW.name($map));
        }
    }

    method dump-markers() {
        my @markers;
        @markers.push('⚓')
          if nqp::istype(self,RakuAST::Sinkable)
          && self.sunk;

        @markers.push('▪')
          if nqp::istype(self,RakuAST::BlockStatementSensitive)
          && self.is-block-statement;

        @markers.push('𝄞')
          if nqp::isconcrete($!origin)
          && $!origin.is-key;

        nqp::join('', @markers)
    }

    # Dump any extra information about the node if there is any and when
    # it doesn't fit into the primary line. Extras are placed below the
    # line and are expected to respect the indentation level provided with
    # $indent and be terminated with a new line.
    # See RakuAST::Expression.dump-extras() as a reference implementation.
    method dump-extras(int $indent) { '' }

    method dump-children(int $indent) {
        my @chunks;
        self.visit-children(-> $child {
            @chunks.push($child.dump($indent));
        });
        nqp::join('', @chunks)
    }

    method dump-origin() {
        my @chunks;
        if nqp::isconcrete(my $origin := $!origin) {
            my $from := $origin.from;
            my $orig-source := $origin.source;
            if $origin.is-key {
                my @location := $orig-source.location-of-pos($from);
                @chunks.push(@location[2] ~ ':' ~ @location[0]);
            }

            my $src := nqp::escape(
              nqp::substr($orig-source.orig, $from, $origin.to - $from)
            );
            $src := nqp::substr($src, 0, 49) ~ '…'
              if nqp::chars($src) > 50;

            @chunks.push(' ⎡');
            @chunks.push($src ~ '⎤');
        }
        nqp::join('', @chunks)
    }

    method dump(int $indent?) {
        my @chunks :=
          nqp::x(' ', $indent),
          nqp::substr(self.HOW.name(self), nqp::chars('RakuAST::'))
        ;

        if (my $markers := self.dump-markers()) {
            @chunks.push(' ' ~ $markers);
        }

        if (my $origin := self.dump-origin()) {
            @chunks.push(' ' ~ $origin);
        }

        @chunks.push("\n");
        if (my $extras := self.dump-extras($indent + 2)) {
            @chunks.push($extras);
        }

        if (my $children := self.dump-children($indent + 2)) {
            @chunks.push($children);
        }

        nqp::join('', @chunks)
    }

    method mixin-role($base, $role) {
        my $class := nqp::clone($base);
        $class.HOW.mixin($class, $role).BUILD_LEAST_DERIVED({})
    }

    # Hook into the Raku RakuAST::Deparse class (by default) or any other
    # class that has been put into the hllsym hash for 'Raku'
    method DEPARSE(*@roles) {
        my $class := my $core := nqp::gethllsym('Raku','DEPARSE');
        for @roles {
            if nqp::istype($_, Str) {
                $class := self.mixin-role($class, $core.slang($_));
            }
            elsif nqp::can($_.HOW,'pun') {  # it's a role
                $class := self.mixin-role($class, $_);
            }
            else {
                $class := $_;
            }
        }

        $class.deparse(self)
    }

    method IMPL-SORTED-KEYS(Mu $hash) {
        # Due to these classes being pieced together at compile time we can't
        # reach the sorted_hash sub in the NQP setting, so it's copied here.
        my @keys;
        my $iter := nqp::iterator($hash);
        nqp::while(
          $iter,
          nqp::push(@keys,nqp::iterkey_s(nqp::shift($iter)))
        );

        if nqp::elems(@keys) > 2 {
            my int $count := +@keys;
            my int $start := $count / 2 - 1;
            while $start >= 0 {
                self.IMPL-SIFT-DOWN(@keys, $start, $count - 1);
                $start := $start - 1;
            }

            my int $end := +@keys - 1;
            while $end > 0 {
                my str $swap := @keys[$end];
                @keys[$end] := @keys[0];
                @keys[0] := $swap;
                $end := $end - 1;
                self.IMPL-SIFT-DOWN(@keys, 0, $end);
            }
        }
        elsif nqp::elems(@keys) == 2 {
            @keys := [nqp::atpos(@keys,1),nqp::atpos(@keys,0)]
              if nqp::atpos(@keys,0) gt nqp::atpos(@keys,1);
        }

        @keys
    }

    method IMPL-SIFT-DOWN(Mu $a, int $start, int $end) {
        my @a := $a;
        my int $root := $start;

        while (my int $child := 2 * $root + 1) <= $end {
            my int $swap := $root;

            $swap := $child
              if nqp::atpos(@a,$swap) gt nqp::atpos(@a,$child);

            $swap := $child + 1
              if $child + 1 <= $end
              && nqp::atpos(@a,$swap) ge nqp::atpos(@a,$child + 1);

            return Nil if $swap == $root;

            my str $tmp := nqp::atpos(@a,$root);
            nqp::bindpos(@a,$root,nqp::atpos(@a,$swap));
            nqp::bindpos(@a,$swap,$tmp);
            $root := $swap;
        }
    }

    method IMPL-TEMPORARIZE-TOPIC(Mu $new-topic-qast, Mu $with-topic-qast) {
        my str $name := QAST::Node.unique('save_topic');
        QAST::Stmt.new(
          :resultchild(2),
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            QAST::Var.new(:name('$_'), :scope<lexical>)
          ),
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name('$_'), :scope<lexical>),
            $new-topic-qast
          ),
          $with-topic-qast,
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name('$_'), :scope<lexical>),
            QAST::Var.new(:$name, :scope<local>)
          )
        )
    }

    # Set QAST .node() from the origin. With :key named argument the
    # narrowest parent key node would be used instead of node's own
    # .origin. With :start the node is at the start of the origin rather
    # than at its locus.  Origin information is not critical to the overall
    # compilation process. Therefore no exceptions are thrown and any
    # absence of information is treated as irrelevant. The only possible
    # case when this dies is when key node is not found. But this is only
    # possible as a side effect of a worse error somewhere else.
    method IMPL-SET-NODE(Mu $qast, :$key, :$start) {
        my $orig := self.origin;
        if nqp::isconcrete($orig) && nqp::isconcrete($orig.source) {
            if $key && !$orig.is-key {
                my $CU := $*CU;
                if nqp::isconcrete($CU) {
                    my $key-node := $CU.locate-node($orig.from, $orig.to, :key);
                    $orig := $key-node.origin if nqp::isconcrete($key-node);
                }
            }
            $qast.node($start ?? $orig.as-start-match !! $orig.as-match);
        }
        $qast
    }

    # If has-compile-time-value is True, the node must also have a
    # maybe-compile-time-value method.
    method has-compile-time-value() { False }

    # Optimize a child expression, returning a node to use in its place (the
    # same node if nothing applies). The optimize walk offers every visited
    # child to this method, and this is where the expression-level
    # optimizations are registered. Each is tried in turn and declines by
    # returning its input unchanged. The walk is post-order, so a child's own
    # subexpressions are already optimized when this runs.
    # A rewrite added here must honour three rules so it stays correct in every
    # context the phase runs in, including CORE setting compilation. It declines,
    # returning its input, whenever it is not certain the change preserves the
    # value. If it evaluates anything at compile time it resolves a setting type
    # with IMPL-OPTIMIZE-SETTING-TYPE first and declines when that is null, since
    # during early bootstrap the machinery it relies on is not ready. And it
    # removes a subtree only when IMPL-DROPPABLE is true of it, so a
    # declaration's lexical effect is never lost.
    method IMPL-OPTIMIZE-EXPRESSION(RakuAST::Resolver $resolver, Mu $expr) {
        return $expr unless nqp::isconcrete($expr);

        # The node's type is classified once, and each rewrite and mark
        # below only runs when the node is one its own gate could accept.
        # Every helper keeps its full gate: a flag here is a necessary
        # condition of that gate, never a replacement for it. The flags
        # come from istype, so a subclass reaches every helper its parent
        # class does.
        my int $apply-infix      := nqp::istype($expr, RakuAST::ApplyInfix);
        my int $apply-prefix     := nqp::istype($expr, RakuAST::ApplyPrefix);
        my int $apply-postfix    := nqp::istype($expr, RakuAST::ApplyPostfix);
        my int $call-name        := nqp::istype($expr, RakuAST::Call::Name);
        my int $stmt-expression  := nqp::istype($expr, RakuAST::Statement::Expression);
        my int $conditional-stmt := nqp::istype($expr, RakuAST::Statement::IfWith)
            || nqp::istype($expr, RakuAST::Statement::Unless);
        my int $loop-stmt        := nqp::istype($expr, RakuAST::Statement::Loop);
        my int $list-infix       := nqp::istype($expr, RakuAST::ApplyListInfix);
        my int $routine-lookup   := nqp::isconcrete(self.IMPL-ROUTINE-LOOKUP($expr));

        # The rewrites, and the marks the unit's walk cannot settle again,
        # wait for that walk when the resolver reports a walk ahead of
        # it. The compile time dispatch mark waits during a structural
        # one. Each helper gates itself as well.
        my int $ahead-of-unit := $resolver.IMPL-AHEAD-OF-UNIT-WALK;
        my int $structural    := $resolver.IMPL-STRUCTURAL-WALK;

        my $result := $expr;
        unless $ahead-of-unit {
            if nqp::istype($expr, RakuAST::Ternary) {
                $result := self.IMPL-COLLAPSE-TERNARY($resolver, $expr);
            }

            if $apply-infix && $result =:= $expr {
                $result := self.IMPL-COLLAPSE-SHORT-CIRCUIT($resolver, $expr);
            }

            if $result =:= $expr
                && ($apply-infix || $apply-prefix
                    || nqp::istype($expr, RakuAST::ApplyListInfix)
                    || nqp::istype($expr, RakuAST::Circumfix::Parentheses)) {
                $result := self.IMPL-FOLD-CONSTANT($resolver, $expr);
            }

            if $apply-infix {
                if $result =:= $expr {
                    $result := self.IMPL-COLLAPSE-TYPEMATCH($resolver, $expr);
                }
                if $result =:= $expr {
                    $result := self.IMPL-COLLAPSE-LITMATCH($resolver, $expr);
                }
                if $result =:= $expr {
                    $result := self.IMPL-COLLAPSE-PAIRMATCH($resolver, $expr);
                }
            }

            if ($conditional-stmt || $stmt-expression) && $result =:= $expr {
                $result := self.IMPL-COLLAPSE-DEAD-BRANCH($resolver, $expr);
            }

            if $apply-postfix && $result =:= $expr {
                $result := self.IMPL-UNROLL-SLICE($resolver, $expr);
            }

            $result := self.IMPL-REPLACE-THUNKED($resolver, $expr, $result)
              unless $result =:= $expr;
        }

        if $apply-infix {
            # The withdrawals run before the gated marks: each retracts an
            # operand's mark, so neither a rewrite having replaced this node
            # nor the soft pragma may skip them.
            self.IMPL-WITHDRAW-NEGATE-NOT($expr);
            self.IMPL-WITHDRAW-LONE-LINK($expr);

            # A bind statement replaces its target's container, so it
            # withdraws native subscript eligibility from the target's
            # declaration. A retraction rather than an optimization: it runs
            # whether or not a rewrite replaced this node and regardless of
            # the soft pragma.
            self.IMPL-POISON-NATIVE-INDEX-BIND($expr);
        }

        # Lowerings that direct code generation rather than replacing the
        # node register their marks here, gated on the optimize pass running.
        # They each drop a layer of operator dispatch or pin down a routine
        # lookup, so the `soft` pragma, which keeps routines wrappable, turns
        # them off. The soft scope walk only runs when the node's type
        # admits a mark at all.
        if $result =:= $expr {
            my int $dot-assign := nqp::istype($expr, RakuAST::ApplyDottyInfix)
                || nqp::istype($expr, RakuAST::Term::TopicCall);
            my int $stmt-for   := nqp::istype($expr, RakuAST::Statement::For);
            my int $term-name  := nqp::istype($expr, RakuAST::Term::Name);
            my int $routine    := nqp::istype($expr, RakuAST::Routine);
            my int $var-decl   := nqp::istype($expr, RakuAST::VarDeclaration::Simple);
            my int $stmt-when  := nqp::istype($expr, RakuAST::Statement::When);
            my int $parameter  := nqp::istype($expr, RakuAST::Parameter);
            if ($apply-infix || $apply-prefix || $apply-postfix || $call-name
                || $stmt-expression || $conditional-stmt || $loop-stmt
                || $dot-assign || $stmt-for || $term-name || $routine
                || $var-decl || $stmt-when || $parameter
                || $list-infix || $routine-lookup)
                && self.IMPL-IN-SOFT-SCOPE($resolver) {
                self.IMPL-WITHDRAW-IDENTITY-MARKS($expr);
            }
            elsif $apply-infix || $apply-prefix || $apply-postfix || $call-name
                || $stmt-expression || $conditional-stmt || $loop-stmt
                || $dot-assign || $stmt-for || $term-name || $routine
                || $var-decl || $stmt-when || $parameter
                || $list-infix || $routine-lookup {
                self.IMPL-MARK-NATIVE-INCDEC($resolver, $expr)
                    if $apply-postfix || $apply-prefix;
                if $apply-infix {
                    self.IMPL-MARK-NATIVE-METAOP($resolver, $expr);
                    self.IMPL-MARK-SCALAR-METAOP($resolver, $expr);
                }
                self.IMPL-MARK-DOT-ASSIGN($resolver, $expr)
                    if $dot-assign;
                self.IMPL-MARK-RANGE-FOR($resolver, $expr)
                    if $stmt-for || $stmt-expression;
                self.IMPL-MARK-STATIC-CALL($resolver, $expr)
                    if $call-name;
                if $apply-infix {
                    self.IMPL-MARK-STATIC-CHAIN($resolver, $expr);
                    self.IMPL-MARK-STATIC-INFIX($resolver, $expr);
                }
                self.IMPL-MARK-STATIC-PREFIX($resolver, $expr)
                    if $apply-prefix;
                self.IMPL-MARK-STATIC-POSTFIX($resolver, $expr)
                    if $apply-postfix;
                self.IMPL-MARK-STATIC-LIST-INFIX($resolver, $expr)
                    if $list-infix;
                self.IMPL-MARK-STATIC-LOOKUP($resolver, $expr)
                    if $routine-lookup;
                self.IMPL-MARK-CONSTANT-TERM($resolver, $expr)
                    if $term-name;
                if $apply-postfix {
                    self.IMPL-MARK-NATIVE-INDEX($resolver, $expr);
                    self.IMPL-MARK-DIRECT-POS($resolver, $expr);
                }
                self.IMPL-MARK-RETURN-DECONT($resolver, $expr)
                    if $routine;
                self.IMPL-MARK-ARRAY-INIT($resolver, $expr)
                    if $apply-infix || $var-decl;
                self.IMPL-MARK-CT-DISPATCH($resolver, $expr)
                    if ($call-name || $apply-infix) && !$structural;
                self.IMPL-MARK-NATIVE-CONDITION($resolver, $expr)
                    if $loop-stmt || $conditional-stmt || $stmt-expression;
                self.IMPL-MARK-WHEN-TYPEMATCH($resolver, $expr)
                    if ($stmt-when || $stmt-expression) && !$ahead-of-unit;
                self.IMPL-MARK-JUNCTION-FOLD($resolver, $expr)
                    if ($loop-stmt || $conditional-stmt || $stmt-expression
                        || $apply-prefix) && !$ahead-of-unit;
                self.IMPL-DROP-UNREACHABLE($resolver, $expr)
                    if $stmt-expression && !$ahead-of-unit;
                self.IMPL-MARK-PARAM-WHERE-JUNCTION($resolver, $expr)
                    if $parameter && !$ahead-of-unit;
            }
        }

        self.IMPL-MARK-HOP-CONSTANT($resolver, $expr)
            if $result =:= $expr
            && ($apply-infix
                || nqp::istype($expr, RakuAST::ApplyListInfix)
                || nqp::istype($expr, RakuAST::Term::Reduce));
        self.IMPL-MARK-VALUE-ARGS($resolver, $expr)
            if $result =:= $expr
            && ($apply-infix || $apply-prefix || $apply-postfix || $call-name);
        self.IMPL-MARK-CHAIN-LINKS($resolver, $expr)
            if $result =:= $expr && $apply-infix;
        self.IMPL-MARK-NEGATE-NOT($resolver, $expr)
            if $result =:= $expr && $apply-infix;

        # A replacement stands where the original stood, so it must carry the
        # original's sunk state for any sink-sensitive code generation.
        if !($result =:= $expr)
          && nqp::istype($expr, RakuAST::Sinkable) && $expr.sunk
          && nqp::istype($result, RakuAST::Sinkable) && !$result.sunk {
            $result.mark-sunk();
        }
        $result
    }

    # Mark the base operator of a meta operator or a reduction for
    # forming the meta-op once at compile time, when the base resolves to
    # a setting routine the name still reaches from the node. The soft
    # pragma keeps the formation at run time. The mark is written on
    # every visit, so the unit's walk settles what a walk ahead of it
    # decided.
    method IMPL-MARK-HOP-CONSTANT(RakuAST::Resolver $resolver, Mu $expr) {
        my $base := $expr.infix;

        if nqp::istype($base,RakuAST::MetaInfix)
             || nqp::istype($expr,RakuAST::Term::Reduce) {

            nqp::while(
              nqp::istype($base,RakuAST::MetaInfix),
              $base := $base.infix
            );

            $base.IMPL-SET-HOP-CONSTANT(
               nqp::istype(
                 $base.resolution,
                 RakuAST::Declaration::External::Setting
               ) && !self.IMPL-IN-SOFT-SCOPE($resolver)
                 && self.IMPL-OPERATOR-RESOLUTION-CURRENT($resolver, $base)
            ) if nqp::istype($base, RakuAST::Infix) && $base.is-resolved;
        }
    }

    # Mark a lookup whose name still reaches the declaration it resolved
    # to, so a native argument may pass by value on that declaration's
    # word. The mark is written on every visit, so the unit's walk
    # settles what a walk ahead of it decided. It sits outside the soft
    # gate, since it pins no routine identity.
    method IMPL-MARK-VALUE-ARGS(RakuAST::Resolver $resolver, Mu $expr) {
        my $lookup;
        my int $current;

        if nqp::istype($expr,RakuAST::ApplyInfix) {
            $lookup := $expr.infix;
            nqp::while(
              nqp::istype($lookup,RakuAST::MetaInfix),
              $lookup := $lookup.infix
            );
            $current :=
              self.IMPL-OPERATOR-RESOLUTION-CURRENT($resolver, $lookup)
              if nqp::istype($lookup,RakuAST::Infix);
        }

        elsif nqp::istype($expr,RakuAST::ApplyPrefix) {
            $lookup := $expr.prefix;
            $current :=
              self.IMPL-OPERATOR-RESOLUTION-CURRENT($resolver, $lookup)
              if nqp::istype($lookup,RakuAST::Prefix);
        }

        elsif nqp::istype($expr, RakuAST::ApplyPostfix) {
            $lookup := $expr.postfix;
            $current :=
              self.IMPL-OPERATOR-RESOLUTION-CURRENT($resolver, $lookup)
              if nqp::istype($lookup,RakuAST::Postfix);
        }

        elsif nqp::istype($expr,RakuAST::Call::Name) {
            $lookup := $expr;
            $current := self.IMPL-DECLARATION-CURRENT(
              $resolver, '&' ~ $expr.name.canonicalize,
              $expr.resolution
            ) if $expr.is-resolved && $expr.name.is-identifier;
        }

        $lookup.IMPL-SET-VALUE-ARGS($current)
          if nqp::istype($lookup,RakuAST::Lookup);
        Nil
    }

    # Withdraw the marks that bind a routine by identity or pin its
    # lookup. The soft pragma keeps routines wrappable, and a walk ahead
    # of the unit may have set such a mark before the pragma was parsed.
    # The withdrawal reaches the frame the unit emits, which a
    # precompiled unit loads.
    method IMPL-WITHDRAW-IDENTITY-MARKS(Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyPrefix) {
            $expr.IMPL-SET-NATIVE-INCDEC(0);
            my $prefix := $expr.prefix;
            $prefix.IMPL-SET-CALLSTATIC(0) if nqp::istype($prefix, RakuAST::Prefix);
        }
        elsif nqp::istype($expr, RakuAST::ApplyPostfix) {
            $expr.IMPL-SET-NATIVE-INCDEC(0);
            my $postfix := $expr.postfix;
            $postfix.IMPL-SET-CALLSTATIC(0)
                if nqp::istype($postfix, RakuAST::Postfix)
                || nqp::istype($postfix, RakuAST::Postfix::Literal);
            if nqp::istype($postfix, RakuAST::Postcircumfix::ArrayIndex) {
                $postfix.IMPL-SET-NATIVE-INDEX(0, nqp::null);
                $postfix.IMPL-SET-DIRECT-POS(0);
            }
        }
        elsif nqp::istype($expr, RakuAST::ApplyInfix) {
            my $infix := $expr.infix;
            if nqp::istype($infix, RakuAST::MetaInfix::Assign) {
                $infix.IMPL-SET-NATIVE-STEP(0);
                $infix.IMPL-SET-INLINE(0);
            }
            $infix := $infix.infix while nqp::istype($infix, RakuAST::MetaInfix);
            if nqp::istype($infix, RakuAST::Infix) {
                $infix.IMPL-SET-CALLSTATIC(0);
                $infix.IMPL-SET-CHAINSTATIC(0);
                $infix.IMPL-SET-LOWERED-ARRAY-INIT(0);
                $infix.IMPL-CLEAR-CT-INLINE-CANDIDATE();
            }
        }
        elsif nqp::istype($expr, RakuAST::ApplyListInfix) {
            my $infix := $expr.infix;
            $infix.IMPL-SET-CALLSTATIC(0) if nqp::istype($infix, RakuAST::Infix);
        }
        elsif nqp::istype($expr, RakuAST::Call::Name) {
            $expr.IMPL-SET-CALLSTATIC(0);
            $expr.IMPL-CLEAR-CT-INLINE-CANDIDATE();
        }
        elsif nqp::istype($expr, RakuAST::Term::Name) {
            $expr.IMPL-SET-COMPILE-TO-VALUE(0);
        }
        elsif nqp::istype($expr, RakuAST::Statement::For) {
            $expr.IMPL-SET-CAN-LOWER-RANGE(0);
        }
        elsif nqp::istype($expr, RakuAST::Statement::Expression) {
            my $loop := $expr.loop-modifier;
            $loop.IMPL-SET-CAN-LOWER-RANGE(0)
                if nqp::isconcrete($loop)
                && nqp::istype($loop, RakuAST::StatementModifier::For);
        }
        elsif nqp::istype($expr, RakuAST::VarDeclaration::Simple) {
            $expr.IMPL-SET-LOWERED-ARRAY-INIT(0);
        }
        my $lookup := self.IMPL-ROUTINE-LOOKUP($expr);
        $lookup.IMPL-SET-STATIC-LOOKUP(0) if nqp::isconcrete($lookup);
        Nil
    }

    # Mark a native int or num increment or decrement on a simple lexical or
    # an attribute for lowering to a raw op at code generation. Both the
    # postfix (`$i++`) and prefix (`++$i`) forms qualify. Doing it here, in
    # the optimize pass, gates it on optimization being on. Only the CORE
    # operator is lowered; a user-redefined one must still run.
    method IMPL-MARK-NATIVE-INCDEC(RakuAST::Resolver $resolver, Mu $expr) {
        my int $is-postfix := nqp::istype($expr, RakuAST::ApplyPostfix);
        my $op-node;
        if $is-postfix {
            $op-node := $expr.postfix;
            return Nil unless nqp::istype($op-node, RakuAST::Postfix);
        }
        elsif nqp::istype($expr, RakuAST::ApplyPrefix) {
            $op-node := $expr.prefix;
            return Nil unless nqp::istype($op-node, RakuAST::Prefix);
        }
        else {
            return Nil;
        }
        my str $op := $op-node.operator;
        return Nil unless $op eq '++' || $op eq '--';
        my $operand := $expr.operand;
        return Nil unless (nqp::istype($operand, RakuAST::Var::Lexical) && $operand.is-resolved)
          || nqp::istype($operand, RakuAST::Var::Attribute);
        my $target-type := self.IMPL-NATIVE-STEP-TARGET-TYPE($operand);
        my int $spec := nqp::objprimspec($target-type);
        return Nil unless $spec == 1 || $spec == 2;
        # A post-increment recovers the original by reversing the step on the
        # assigned value, which round-trips only at the full native width. A
        # narrower type (int8, int16, num32) truncates on assignment, so the
        # reverse would not give the original back; leave those to the routine.
        # A prefix yields the stepped value directly, so it needs no such guard.
        return Nil if $is-postfix && nqp::objprimbits($target-type) != 64;
        $expr.IMPL-SET-NATIVE-INCDEC(self.IMPL-OPERATOR-IS-CORE($resolver, $op-node) ?? $spec !! 0);
        Nil
    }

    # Mark a native int or num add, subtract, or multiply compound assignment
    # on a simple lexical or an attribute with a native operand for lowering
    # to a raw op. Gated in the optimize pass like the increment case. Only
    # the CORE operator is lowered. A narrower target stores the truncated
    # step. No reverse step recovers a prior value here, so the width gate
    # the postfix reverse step needs has no place.
    method IMPL-MARK-NATIVE-METAOP(RakuAST::Resolver $resolver, Mu $expr) {
        return Nil unless nqp::istype($expr, RakuAST::ApplyInfix);
        my $infix := $expr.infix;
        return Nil unless nqp::istype($infix, RakuAST::MetaInfix::Assign);
        my $base := $infix.infix;
        return Nil unless nqp::istype($base, RakuAST::Infix);
        my str $op := $base.operator;
        return Nil unless $op eq '+' || $op eq '-' || $op eq '*';
        my $left := $expr.left;
        return Nil unless (nqp::istype($left, RakuAST::Var::Lexical) && $left.is-resolved)
          || nqp::istype($left, RakuAST::Var::Attribute);
        my int $spec := nqp::objprimspec(self.IMPL-NATIVE-STEP-TARGET-TYPE($left));
        return Nil unless $spec == 1 || $spec == 2;
        # The right operand must be a native value: a native variable of the
        # same flavour, or a float literal. An integer literal is an `Int`,
        # so `$i += 1` is left to the base operator, whose dispatch pairs the
        # literal with the native target. A float literal never overflows
        # that way.
        my $right := $expr.right;
        my int $rhs-ok;
        if nqp::istype($right, RakuAST::Var::Attribute)
          && nqp::objprimspec($right.return-type) == $spec {
            $rhs-ok := 1;
        }
        elsif self.IMPL-NATIVE-LEXICAL-PRIMSPEC($right) == $spec {
            $rhs-ok := 1;
        }
        elsif $spec == 2 && nqp::istype($right, RakuAST::NumLiteral) {
            $rhs-ok := 1;
        }
        return Nil unless $rhs-ok;
        $infix.IMPL-SET-NATIVE-STEP(self.IMPL-OPERATOR-IS-CORE($resolver, $base) ?? $spec !! 0);
        Nil
    }

    # Mark a compound assignment on a boxed scalar lexical for inlining to an
    # assignment of the operator's result, dropping the metaop dispatch. The
    # left may also be another compound assignment, so chains inline in full;
    # code generation binds the left to a temporary, so it is evaluated once.
    method IMPL-MARK-SCALAR-METAOP(RakuAST::Resolver $resolver, Mu $expr) {
        return Nil unless nqp::istype($expr, RakuAST::ApplyInfix);
        my $infix := $expr.infix;
        return Nil unless nqp::istype($infix, RakuAST::MetaInfix::Assign);
        return Nil if $infix.IMPL-WRAPS-LIST-META;
        my $base := $infix.infix;
        return Nil unless nqp::istype($base, RakuAST::Infix);
        # `orelse`, `andthen`, and `notandthen` compile to a call with a thunked
        # right, so the inline, which evaluates the right eagerly, cannot keep
        # them lazy. Leave them to the metaop.
        my str $op := $base.operator;
        return Nil if $op eq 'orelse' || $op eq 'andthen' || $op eq 'notandthen';
        # `^^` and `xor` compile to the `xor` QAST op, which yields a VMNull
        # when neither operand is the result. The metaop calls the routine,
        # which returns a Nil there, so leave them to it as well.
        return Nil if $op eq '^^' || $op eq 'xor';
        return Nil unless self.IMPL-SCALAR-METAOP-LHS-OK($expr.left);
        $infix.IMPL-SET-INLINE(self.IMPL-OPERATOR-IS-CORE($resolver, $base) ?? 1 !! 0);
        Nil
    }

    # True when the left of a compound assignment is a boxed scalar the inline
    # may assign through: a plain scalar lexical, or another compound assignment
    # whose result is itself such a scalar. Grouping parentheses are seen
    # through, so a parenthesized chain qualifies. A scalar declared by binding
    # holds no container, so it is left to the metaop, whose store reports the
    # immutability as an assignment does.
    method IMPL-SCALAR-METAOP-LHS-OK(Mu $lhs) {
        my $node := $lhs;
        while nqp::istype($node, RakuAST::Circumfix::Parentheses)
          && $node.semilist.IMPL-IS-SINGLE-EXPRESSION {
            my $stmt := self.IMPL-UNWRAP-LIST($node.semilist.code-statements)[0];
            return False if $stmt.condition-modifier || $stmt.loop-modifier;
            $node := $stmt.expression;
        }
        (nqp::istype($node, RakuAST::Var::Lexical) && $node.is-resolved
          && nqp::eqat($node.name, '$', 0) && nqp::objprimspec($node.return-type) == 0
          && !(nqp::istype($node.resolution, RakuAST::VarDeclaration::Simple)
              && nqp::istype($node.resolution.initializer, RakuAST::Initializer::Bind)))
        || (nqp::istype($node, RakuAST::ApplyInfix)
          && nqp::istype($node.infix, RakuAST::MetaInfix::Assign)
          && self.IMPL-SCALAR-METAOP-LHS-OK($node.left))
    }

    # The type a native step mark judges its write target by. A variable
    # answers its declared type through its resolution, but a parameter
    # target answers no type there, so the parameter's declaration is
    # asked directly. Only a writable non-`rw` parameter qualifies: a
    # read-only parameter must keep the routine call, which reports the
    # mutability error, and an `is rw` parameter writes through a
    # reference the raw ops do not follow.
    method IMPL-NATIVE-STEP-TARGET-TYPE(Mu $target) {
        if nqp::istype($target, RakuAST::Var::Lexical) && $target.is-resolved {
            my $resolution := $target.resolution;
            if nqp::istype($resolution, RakuAST::ParameterTarget::Var) {
                my $declaration := $resolution.declaration;
                return $declaration && !$declaration.is-ro && !$declaration.IMPL-IS-RW
                    ?? $declaration.return-type
                    !! Mu;
            }
        }
        $target.return-type
    }

    # The QAST var for a native step target the marks accepted: an
    # attribute compiles to its typed attributeref var, and a lexical
    # to the lookup its declaration provides. Every call site inserts
    # the node in both the read and the write position, so a target
    # kind must stay free of side effects.
    method IMPL-NATIVE-STEP-TARGET-QAST(RakuAST::IMPL::QASTContext $context, Mu $target) {
        nqp::istype($target, RakuAST::Var::Attribute)
            ?? $target.IMPL-TO-QAST($context)
            !! $target.resolution.IMPL-LOOKUP-QAST($context)
    }

    # Mark a dot-assignment for inlining the dispatcher away. It is always a
    # method call whose result is stored back, with no operator routine to
    # shadow, so unlike the numeric marks no core-operator guard applies.
    # Two forms reach it. An explicit target is an ApplyDottyInfix whose infix is
    # the call-assign operator. A bare call on the topic is a Term::TopicCall
    # whose call carries the `.=` dispatcher; only a plain Call::Method honors
    # the inline at code generation, so a quoted or private method is left out.
    method IMPL-MARK-DOT-ASSIGN(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyDottyInfix) {
            my $infix := $expr.infix;
            $infix.IMPL-SET-INLINE if nqp::istype($infix, RakuAST::DottyInfix::CallAssign);
        }
        elsif nqp::istype($expr, RakuAST::Term::TopicCall) {
            my $call := $expr.call;
            if nqp::istype($call, RakuAST::Call::Method) {
                my $dispatcher := $call.dispatcher;
                $call.IMPL-SET-INLINE if $dispatcher && $dispatcher eq 'dispatch:<.=>';
            }
        }
        Nil
    }

    # Mark a for loop whose source is an integer range or sequence built
    # by a CORE constructor (`..` and its exclusive variants, a two
    # operand `...`, prefix `^`, or `reverse` of one) for lowering to a
    # native counting loop at code generation. Both
    # the statement form and the statement modifier form qualify. Only the
    # source shape and the operator's origin are decided here; code generation
    # checks the loop itself (sunk, serial, simple body) and the bounds, and
    # falls back to the ordinary compilation when those disqualify.
    method IMPL-MARK-RANGE-FOR(RakuAST::Resolver $resolver, Mu $expr) {
        my $for;
        if nqp::istype($expr, RakuAST::Statement::For) {
            $for := $expr;
        }
        elsif nqp::istype($expr, RakuAST::Statement::Expression)
            && nqp::isconcrete($expr.loop-modifier)
            && nqp::istype($expr.loop-modifier, RakuAST::StatementModifier::For) {
            $for := $expr.loop-modifier;
        }
        else {
            return Nil;
        }
        my $source := nqp::istype($for, RakuAST::Statement::For)
            ?? $for.source
            !! $for.expression;
        my $operator := $for.IMPL-RANGE-FOR-OPERATOR($source);
        $for.IMPL-SET-CAN-LOWER-RANGE(
            nqp::isconcrete($operator)
            && self.IMPL-OPERATOR-IS-CORE($resolver, $operator) ?? 1 !! 0);
        Nil
    }

    # Mark a call to a named sub whose callee lexical is bound once for a
    # static callee lookup at code generation.
    method IMPL-MARK-STATIC-CALL(RakuAST::Resolver $resolver, Mu $expr) {
        $expr.IMPL-SET-CALLSTATIC(
          self.IMPL-RESOLUTION-BOUND-ONCE(
            $resolver,
            $expr.resolution,
            '&' ~ $expr.name.canonicalize
          )
        ) if nqp::istype($expr,RakuAST::Call::Name)
          && $expr.name.is-identifier
          && $expr.is-resolved;
        Nil
    }

    # A bind statement targeting a lexical with a simple declaration
    # marks that declaration, so the native subscript emission stands
    # down: the bound container need not be the declared one. An EVAL
    # cannot rebind an outer lexical on this frontend, so the statements
    # seen here are all the binds there are.
    method IMPL-POISON-NATIVE-INDEX-BIND(Mu $expr) {
        return Nil unless nqp::istype($expr, RakuAST::ApplyInfix);
        my $infix := $expr.infix;
        return Nil unless nqp::istype($infix, RakuAST::Infix)
            && ($infix.operator eq ':=' || $infix.operator eq '::=');
        my $left := $expr.left;
        $left.resolution.IMPL-SET-BIND-TARGETED()
            if nqp::istype($left, RakuAST::Var::Lexical)
            && $left.is-resolved
            && nqp::istype($left.resolution, RakuAST::VarDeclaration::Simple);
        Nil
    }

    # The native kind a read of this lexical is statically known to
    # yield, or 0. A plain declaration answers through its return
    # type. A parameter answers through the declaration its target
    # wraps. A bindable target need not keep its declared slot, and
    # an rw parameter reads through a reference rather than a native
    # slot, so both answer 0. The rw and bindable flags land when the
    # parameter produces its meta object, which runs before the
    # optimize pass reads them here.
    method IMPL-NATIVE-LEXICAL-PRIMSPEC(Mu $var) {
        return 0 unless nqp::istype($var, RakuAST::Var::Lexical)
            && $var.is-resolved;
        my $decl := $var.resolution;
        if nqp::istype($decl, RakuAST::ParameterTarget::Var) {
            return 0 if $decl.can-be-bound-to;
            my $wrapped := $decl.declaration;
            return 0 unless nqp::isconcrete($wrapped) && !$wrapped.IMPL-IS-RW;
            $decl := $wrapped;
        }
        nqp::objprimspec($decl.return-type)
    }

    # The native element kind a subscript of this application reads
    # with a raw op, or 0 when the general call must stay. Only the
    # simplest shape qualifies: a plain `my` declaration of an array
    # whose element type is a native int, num, or str kind, no shape,
    # no binding initializer and no traits, subscripted by an int
    # literal that is at or above zero and fits a native int, or by a
    # lexical whose read comes straight from a native int slot, with
    # the setting subscript routine in force and no adverbs. The emission also
    # declines when a bind statement targets the declaration, so the
    # raw op only ever touches the declared container.
    method IMPL-NATIVE-INDEX-SPEC(Mu $expr) {
        my $postfix := $expr.postfix;
        return 0 unless nqp::istype($postfix, RakuAST::Postcircumfix::ArrayIndex)
            && !$postfix.is-multislice
            && nqp::elems(self.IMPL-UNWRAP-LIST($postfix.colonpairs)) == 0
            && $postfix.is-resolved
            && nqp::istype($postfix.resolution, RakuAST::Declaration::External::Setting);
        my $operand := $expr.operand;
        return 0 unless nqp::istype($operand, RakuAST::Var::Lexical)
            && $operand.is-resolved;
        my $decl := $operand.resolution;
        return 0 unless nqp::istype($decl, RakuAST::VarDeclaration::Simple)
            && $decl.sigil eq '@'
            && $decl.twigil eq ''
            && $decl.scope eq 'my'
            && !nqp::isconcrete($decl.shape)
            && !nqp::isconcrete($decl.where)
            && !nqp::istype($decl.initializer, RakuAST::Initializer::Bind)
            && nqp::not_i($decl.num-traits);
        my int $spec := nqp::objprimspec($decl.IMPL-OF-TYPE);
        return 0 unless $spec == 1 || $spec == 2 || $spec == 3;
        my $statements := $postfix.index.code-statements;
        return 0 unless nqp::elems($statements) == 1
            && nqp::istype($statements[0], RakuAST::Statement::Expression);
        my $index := $statements[0].expression;
        if nqp::istype($index, RakuAST::IntLiteral) {
            return $index.IMPL-PRIMSPEC
                && !nqp::islt_I($index.compile-time-value, nqp::box_i(0, Int))
                ?? $spec
                !! 0;
        }
        self.IMPL-NATIVE-LEXICAL-PRIMSPEC($index) == 1
            ?? $spec
            !! 0
    }

    # Mark a native array subscript for compiling with a raw op. A read
    # emits the element reference the general call returns, so every
    # context that writes through the result keeps working. A subscript
    # carrying an assignment marks only when the statement is sunk, the
    # raw bind yields no assignment result, and only when the value is
    # a fitting literal or a native lexical of the element's kind, so
    # the bind stores exactly what the assignment coercion would have.
    method IMPL-MARK-NATIVE-INDEX(RakuAST::Resolver $resolver, Mu $expr) {
        return Nil unless nqp::istype($expr, RakuAST::ApplyPostfix);
        my int $spec := self.IMPL-NATIVE-INDEX-SPEC($expr);
        return Nil unless $spec;
        my $postfix := $expr.postfix;
        my $value := $postfix.assignee;
        if $value {
            return Nil unless nqp::istype($expr, RakuAST::Sinkable) && $expr.sunk;
            if $spec == 1 {
                return Nil unless nqp::istype($value, RakuAST::IntLiteral)
                    && $value.IMPL-PRIMSPEC
                    || self.IMPL-NATIVE-LEXICAL-PRIMSPEC($value) == 1;
            }
            elsif $spec == 2 {
                return Nil unless nqp::istype($value, RakuAST::NumLiteral)
                    || self.IMPL-NATIVE-LEXICAL-PRIMSPEC($value) == 2;
            }
            else {
                return Nil unless nqp::istype($value, RakuAST::StrLiteral)
                    || self.IMPL-NATIVE-LEXICAL-PRIMSPEC($value) == 3;
            }
        }
        $postfix.IMPL-SET-NATIVE-INDEX($spec, $expr.operand.resolution);
        Nil
    }

    # Mark an array variable subscripted by a native int lexical, a
    # setting operator's native int result, or a fitting non-negative int
    # literal, with no adverb, for calling AT-POS or ASSIGN-POS itself.
    method IMPL-MARK-DIRECT-POS(RakuAST::Resolver $resolver, Mu $expr) {
        return Nil unless nqp::istype($expr, RakuAST::ApplyPostfix);
        my $postfix := $expr.postfix;
        return Nil unless nqp::istype($postfix, RakuAST::Postcircumfix::ArrayIndex)
            && !$postfix.is-multislice
            && nqp::elems(self.IMPL-UNWRAP-LIST($postfix.colonpairs)) == 0
            && $postfix.is-resolved
            && nqp::istype($postfix.resolution, RakuAST::Declaration::External::Setting);
        # A scalar may hold a Failure, which the setting's subscript
        # answers with itself while Failure's own AT-POS does the same,
        # but a scalar may hold anything else too, so only an array qualifies.
        my $operand := $expr.operand;
        return Nil unless (nqp::istype($operand, RakuAST::Var::Lexical) && $operand.is-resolved
                || nqp::istype($operand, RakuAST::Var::Attribute))
            && $operand.sigil eq '@';
        my $statements := $postfix.index.code-statements;
        return Nil unless nqp::elems($statements) == 1
            && nqp::istype($statements[0], RakuAST::Statement::Expression)
            && !nqp::isconcrete($statements[0].condition-modifier)
            && !nqp::isconcrete($statements[0].loop-modifier);
        my $index := $statements[0].expression;
        if nqp::istype($index, RakuAST::IntLiteral) {
            return Nil unless $index.IMPL-PRIMSPEC
                && !nqp::islt_I($index.compile-time-value, nqp::box_i(0, Int));
        }
        else {
            # A variable qualifies by its slot, an operator application by
            # the native int static type its settled candidate gave it. A
            # user operator may hand back anything through a native return.
            if nqp::istype($index, RakuAST::Var) {
                my int $spec := self.IMPL-NATIVE-LEXICAL-PRIMSPEC($index);
                return Nil unless $spec == 1 || $spec == 10;
            }
            elsif nqp::istype($index, RakuAST::ApplyInfix) {
                return Nil unless nqp::objprimspec($index.IMPL-STATIC-ARG-TYPE) == 1
                    && nqp::istype($index.infix, RakuAST::Infix)
                    && self.IMPL-OPERATOR-IS-CORE($resolver, $index.infix);
            }
            elsif nqp::istype($index, RakuAST::ApplyPrefix) {
                return Nil unless nqp::objprimspec($index.IMPL-STATIC-ARG-TYPE) == 1
                    && nqp::istype($index.prefix, RakuAST::Prefix)
                    && self.IMPL-OPERATOR-IS-CORE($resolver, $index.prefix);
            }
            else {
                return Nil;
            }
        }
        $postfix.IMPL-SET-DIRECT-POS(
            self.IMPL-DECLARATION-CURRENT($resolver, '&postcircumfix:<[ ]>', $postfix.resolution)
                ?? 1 !! 0);
        Nil
    }

    # Mark a plain constant term whose lexical is bound once for
    # compiling as its value. A name read through the frame chain costs
    # on every evaluation, and a setting name's lookup op keeps the
    # surrounding frame from ever inlining. A container stays a lookup,
    # since the fold would change what identity the read produces.
    method IMPL-MARK-CONSTANT-TERM(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::Term::Name)
          && $expr.is-resolved
          && (my $name := $expr.name).is-identifier
          && !$name.is-pseudo-package
          && !$name.is-package-search
          && nqp::istype(
               (my $resolution := $expr.resolution),
               RakuAST::CompileTimeValue
             )
          && $resolution.has-compile-time-value {
            $expr.IMPL-SET-COMPILE-TO-VALUE(
              self.IMPL-RESOLUTION-BOUND-ONCE(
                $resolver, $resolution, $expr.name.canonicalize
              )
            ) unless nqp::iscont($resolution.compile-time-value);
        }
        Nil
    }

    # Mark a chaining comparison whose operator's lexical is bound once for a
    # static callee lookup at code generation. The operator beneath a
    # meta-op takes the mark, which the meta-ops that call it by name use.
    method IMPL-MARK-STATIC-CHAIN(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::ApplyInfix) {
            my $infix := $expr.infix;
            nqp::while(
              nqp::istype($infix,RakuAST::MetaInfix),
              $infix := $infix.infix
            );

            $infix.IMPL-SET-CHAINSTATIC(
              self.IMPL-RESOLUTION-BOUND-ONCE(
                $resolver,
                $infix.resolution,
                '&infix' ~ $resolver.IMPL-CANONICALIZE-PAIR($infix.operator)
              )
            ) if nqp::istype($infix,RakuAST::Infix)
              && $infix.is-resolved
              && $infix.properties.chain;
        }
        Nil
    }

    # Mark an infix operator whose lexical is bound once for a static
    # callee lookup at code generation. A chaining one is the chain mark's
    # business, which decides its static lookup whether it compiles to a
    # chain op or to a call.
    method IMPL-MARK-STATIC-INFIX(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::ApplyInfix) {
            my $infix := $expr.infix;
            nqp::while(
              nqp::istype($infix,RakuAST::MetaInfix),
              $infix := $infix.infix
            );
            $infix.IMPL-SET-CALLSTATIC(
              self.IMPL-RESOLUTION-BOUND-ONCE(
                $resolver,
                $infix.resolution,
                '&infix' ~ $resolver.IMPL-CANONICALIZE-PAIR($infix.operator)
              )
            ) if nqp::istype($infix, RakuAST::Infix)
              && $infix.is-resolved
              && !$infix.properties.chain;
        }
        Nil
    }

    # Mark a prefix operator whose lexical is bound once for a static callee
    # lookup at code generation.
    method IMPL-MARK-STATIC-PREFIX(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::ApplyPrefix) {
            my $prefix := $expr.prefix;

            $prefix.IMPL-SET-CALLSTATIC(
              self.IMPL-RESOLUTION-BOUND-ONCE(
                $resolver,
                $prefix.resolution,
                '&prefix' ~ $resolver.IMPL-CANONICALIZE-PAIR($prefix.operator)
              )
            ) if nqp::istype($prefix,RakuAST::Prefix)
              && $prefix.is-resolved;
        }
        Nil
    }

    # Mark a postfix operator whose lexical is bound once for a static callee
    # lookup at code generation. A literal postfix goes by its routine's name.
    method IMPL-MARK-STATIC-POSTFIX(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyPostfix) {
            my $postfix := $expr.postfix;
            my int $literal := nqp::istype($postfix,RakuAST::Postfix::Literal);
            if ($literal || nqp::istype($postfix,RakuAST::Postfix))
              && $postfix.is-resolved {
                my $resolution := $postfix.resolution;
                my $name := $literal
                  ?? $resolution.lexical-name
                  !! '&postfix'
                       ~ $resolver.IMPL-CANONICALIZE-PAIR($postfix.operator);

                $postfix.IMPL-SET-CALLSTATIC(
                  self.IMPL-RESOLUTION-BOUND-ONCE($resolver, $resolution, $name)
                );
            }
        }
        Nil
    }

    # Mark a list operator whose lexical is bound once for a static
    # callee lookup at code generation.
    method IMPL-MARK-STATIC-LIST-INFIX(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::ApplyListInfix)
          && nqp::istype((my $infix := $expr.infix),RakuAST::Infix)
          && $infix.is-resolved {
            my $resolution := $infix.resolution;
            $infix.IMPL-SET-CALLSTATIC(
              self.IMPL-RESOLUTION-BOUND-ONCE(
                $resolver, $resolution, $resolution.lexical-name
              )
            );
        }
        Nil
    }

    # The lookup of the routine an expression calls without a call node
    # of its own, or Nil. A capture variable reads the match through the
    # subscript its implicit lookup names.
    method IMPL-ROUTINE-LOOKUP(Mu $expr) {
        my $postfix := nqp::istype($expr,RakuAST::ApplyPostfix)
            ?? $expr.postfix
            !! nqp::istype($expr,RakuAST::ApplyDottyInfix)
                ?? $expr.right
                !! nqp::istype($expr,RakuAST::Term::TopicCall)
                    ?? $expr.call
                    !! Nil;

        if nqp::isconcrete($postfix) {
            nqp::istype($postfix,RakuAST::Postcircumfix)
              && nqp::istype($postfix,RakuAST::Lookup)
              ?? $postfix
              !! Nil
        }
        elsif nqp::istype($expr,RakuAST::Circumfix::ArrayComposer)
          || nqp::istype($expr,RakuAST::Circumfix::HashComposer)
          || nqp::istype($expr,RakuAST::Term::Named)
          || nqp::istype($expr,RakuAST::Term::EmptySet)
          || nqp::istype($expr,RakuAST::Term::Rand) {
            $expr
        }
        elsif nqp::istype($expr,RakuAST::Var::PositionalCapture)
          || nqp::istype($expr,RakuAST::Var::NamedCapture) {
            nqp::atpos($expr.get-implicit-lookups,0)
        }
        else {
            Nil
        }
    }

    # Mark the lookup IMPL-ROUTINE-LOOKUP yields, when its lexical is
    # bound once, for a static callee lookup at code generation.
    method IMPL-MARK-STATIC-LOOKUP(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::isconcrete(my $lookup := self.IMPL-ROUTINE-LOOKUP($expr))
          && $lookup.is-resolved {
            my $resolution := $lookup.resolution;
            $lookup.IMPL-SET-STATIC-LOOKUP(
              self.IMPL-RESOLUTION-BOUND-ONCE(
                $resolver, $resolution, $resolution.lexical-name
              )
            );
        }
        Nil
    }

    # Mark a negated operator for compiling as the setting prefix !
    # around the plain operator call, which is what the meta-op computes
    # for two arguments. An adverbed application keeps the meta-op,
    # since the adverb is pushed onto the emitted call and would land on
    # prefix ! instead of the operator. A link of a longer chain keeps
    # it too, since the chain protocol needs a callee, and the enclosing
    # link withdraws the mark its operand took. The mark sits outside
    # the soft gate: the operator is still looked up at run time and the
    # setting's prefix ! is the one the meta-op applies, so it pins
    # nothing the meta-op does not.
    method IMPL-MARK-NEGATE-NOT(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyInfix)
          && nqp::istype((my $infix := $expr.infix),RakuAST::MetaInfix::Negate)
          && nqp::not_i(nqp::elems($expr.colonpairs)) {
            if $infix.properties.chain {
                for $expr.left, $expr.right {
                    return Nil
                      if nqp::istype($_,RakuAST::ApplyInfix)
                      && $_.infix.properties.chain;
                }
            }
            my $not := $resolver.resolve-lexical-constant-in-setting(
              '&prefix:<!>'
            );
            nqp::isconcrete($not)
              && nqp::istype($not, RakuAST::CompileTimeValue)
              ?? $infix.IMPL-SET-NEGATE-NOT($not.compile-time-value)
              !! $infix.IMPL-CLEAR-NEGATE-NOT;
        }
        Nil
    }

    # Withdraw the standalone mark from a negated operand that turns out
    # to be a link of a longer chain. A retraction rather than an
    # optimization: it runs whether or not a rewrite replaced the
    # enclosing node and regardless of the soft pragma, since a link
    # must never emit as a standalone negation.
    method IMPL-WITHDRAW-NEGATE-NOT(Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyInfix)
          && nqp::istype((my $infix := $expr.infix),RakuAST::Infixish)
          && $infix.properties.chain {
            for $expr.left, $expr.right {
                $_.infix.IMPL-CLEAR-NEGATE-NOT
                  if nqp::istype($_,RakuAST::ApplyInfix)
                  && nqp::istype($_.infix,RakuAST::MetaInfix::Negate)
                  && $_.infix.properties.chain;
            }
        }
        Nil
    }

    # Withdraw the lone link mark from an operand that turns out to be a
    # link of a longer chain, since a link must never emit as a plain
    # call. Unconditional for the reason the negate withdrawal is.
    method IMPL-WITHDRAW-LONE-LINK(Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyInfix)
          && nqp::istype((my $infix := $expr.infix),RakuAST::Infixish)
          && $infix.properties.chain {
            for $expr.left, $expr.right {
                if nqp::istype($_,RakuAST::ApplyInfix)
                  && nqp::istype($_.infix,RakuAST::Infixish)
                  && $_.infix.properties.chain {
                    my $base := $_.infix;
                    nqp::while(
                      nqp::istype($base,RakuAST::MetaInfix),
                      $base := $base.infix
                    );
                    $base.IMPL-SET-LONE-LINK(0)
                      if nqp::istype($base,RakuAST::Infix);
                }
            }
        }
        Nil
    }

    # Allow a routine to skip its return decontainerization when code
    # generation can see the body's result is container-free. The shape
    # check happens at code generation, where the body QAST exists; the mark
    # only carries that the optimize pass ran.
    method IMPL-MARK-RETURN-DECONT(RakuAST::Resolver $resolver, Mu $expr) {
        $expr.IMPL-SET-ELIDE-RETURN-DECONT
          if nqp::istype($expr,RakuAST::Routine);
        Nil
    }

    # Mark the initialization of a plain array from a comma list, both the
    # declaration form and the assignment form, for lowering to a direct
    # build of the list internals at code generation, skipping the STORE
    # dispatch and the intermediate list the comma call builds.
    method IMPL-MARK-ARRAY-INIT(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr, RakuAST::ApplyInfix) {

            # The assignment form emits a runtime type guard with a STORE
            # fallback, and both branches compile the operands, so an operand
            # declaring a lexical must keep the plain STORE.
            if nqp::istype((my $infix := $expr.infix),RakuAST::Infix) {
                $infix.IMPL-SET-LOWERED-ARRAY-INIT(
                  $infix.operator eq '='
                    && nqp::istype($expr.left, RakuAST::Var::Lexical)
                    && $expr.left.is-resolved
                    && self.IMPL-PLAIN-ARRAY-DECL($expr.left.resolution)
                    && self.IMPL-CORE-COMMA-LIST($resolver, $expr.right)
                    && self.IMPL-DROPPABLE($expr.right)
                );
            }
        }
        elsif nqp::istype($expr,RakuAST::VarDeclaration::Simple) {
            $expr.IMPL-SET-LOWERED-ARRAY-INIT(
              self.IMPL-PLAIN-ARRAY-DECL($expr)
                && nqp::istype($expr.initializer, RakuAST::Initializer::Assign)
                && self.IMPL-CORE-COMMA-LIST(
                     $resolver, $expr.initializer.expression
                   )
            )
        }
        Nil
    }

    # A plain lexical array declaration: no type, shape, where, twigil, or
    # traits, so its container is the stock Array whose STORE the lowering
    # replicates. A bind initializer disqualifies it, since the bound value
    # replaces that container with anything, like a native array.
    method IMPL-PLAIN-ARRAY-DECL(Mu $decl) {
        nqp::istype($decl,RakuAST::VarDeclaration::Simple)
          && $decl.sigil eq '@'
          && $decl.twigil eq ''
          && $decl.scope eq 'my'
          && nqp::not_i(nqp::isconcrete($decl.type))
          && nqp::not_i(nqp::isconcrete($decl.shape))
          && nqp::not_i(nqp::isconcrete($decl.where))
          && nqp::not_i(
               nqp::istype($decl.initializer,RakuAST::Initializer::Bind)
             )
          && nqp::not_i($decl.num-traits)
    }

    # An application of the core comma operator with plain operands.
    method IMPL-CORE-COMMA-LIST(RakuAST::Resolver $resolver, Mu $expr) {
        nqp::istype($expr, RakuAST::ApplyListInfix)
          && nqp::istype($expr.infix, RakuAST::Infix)
          && $expr.infix.operator eq ','
          && nqp::not_i(nqp::elems(
               nqp::getattr($expr,RakuAST::ApplyListInfix,'$!adverbs')
             ))
          && nqp::elems(self.IMPL-UNWRAP-LIST($expr.operands)) > 0
          && self.IMPL-OPERATOR-IS-CORE($resolver, $expr.infix)
    }

    # Whether a QAST subtree tolerates being compiled twice in one frame.
    # The guarded array initialization places the same operand nodes in
    # both branches, and compiling a declaration a second time collides
    # ("Local ... already declared" for the locals a with modifier or an
    # inlined metaop declares), while a block registers its frame per
    # compilation. Such operands keep the plain STORE call.
    method IMPL-QAST-SAFE-TO-RECOMPILE(Mu $qast) {
        if nqp::istype($qast,QAST::Block)
          || (nqp::istype($qast,QAST::Var) && $qast.decl) {
            0
        }
        elsif nqp::istype($qast,QAST::Node) {
            for @($qast) {
                return 0 unless self.IMPL-QAST-SAFE-TO-RECOMPILE($_);
            }
            1
        }
        else {
            1
        }
    }

    # The lowered initialization of a plain array from a comma list: fill a
    # fresh reification buffer from a reifier whose future is the elements,
    # then install the buffer and reifier, the same layout and order the
    # STORE method builds through dispatch. The order matters for the
    # assignment form: an operand may read the target (@a = |@a, 1), so
    # nothing binds into the variable until the eager part of the
    # reification has run.
    # Null when the QAST is not the expected variable and core comma call
    # shape, or when an operand cannot compile in both guard branches, and
    # the caller then keeps the STORE call. A fallback, when given, guards
    # the build behind a runtime check that the variable holds the stock
    # Array: the declared container can be replaced by a bind, so the
    # assignment form cannot rely on the declaration's shape.
    method IMPL-ARRAY-INIT-QAST(Mu $var-qast, Mu $comma-qast, Mu $fallback?) {
        return nqp::null if $*COMPILING_CORE_SETTING;
        return nqp::null unless nqp::istype($var-qast,QAST::Var)
          && nqp::istype($comma-qast,QAST::Op)
          && ($comma-qast.op eq 'call' || $comma-qast.op eq 'callstatic')
          && $comma-qast.name eq '&infix:<,>';

        for @($comma-qast) {
            return nqp::null
              if $_.named
              || (nqp::isconcrete($fallback)
                   && !self.IMPL-QAST-SAFE-TO-RECOMPILE($_));
        }

        my $Reifier := nqp::atkey(nqp::who(List),'Reifier');
        my $future := QAST::Op.new(:op<list>);
        $future.set_children(@($comma-qast));

        my $buf    := QAST::Node.unique('array_init_buf');
        my $old    := QAST::Node.unique('array_init_old');
        my $target := QAST::Node.unique('array_init_target');
        my $todo   := QAST::Node.unique('array_init_todo');
        my $init := QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name($buf), :scope<local>, :decl<var>),
            QAST::Op.new(:op<create>,
              QAST::WVal.new(:value(IterationBuffer))
            ),
          ),
          # The reification target wraps whatever buffer the variable
          # holds, so the fresh buffer goes in just to mint it and the
          # old one comes right back.
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name($old), :scope<local>, :decl<var>),
            QAST::Op.new(:op<getattr>,
              $var-qast,
              QAST::WVal.new(:value(List)),
              QAST::SVal.new(:value('$!reified')),
            ),
          ),
          QAST::Op.new(:op<bindattr>,
            $var-qast,
            QAST::WVal.new(:value(List)),
            QAST::SVal.new(:value('$!reified')),
            QAST::Var.new(:name($buf), :scope<local>),
          ),
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name($target), :scope<local>, :decl<var>),
            QAST::Op.new(:op<callmethod>, :name<reification-target>,
              $var-qast,
            ),
          ),
          QAST::Op.new(:op<bindattr>,
            $var-qast,
            QAST::WVal.new(:value(List)),
            QAST::SVal.new(:value('$!reified')),
            QAST::Var.new(:name($old), :scope<local>),
          ),
          # The operands evaluate here, inside the future list, and the
          # eager part of the reification runs right after, both against
          # the variable's old content.
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name($todo), :scope<local>, :decl<var>),
            QAST::Op.new(:op<p6bindattrinvres>,
              QAST::Op.new(:op<p6bindattrinvres>,
                QAST::Op.new(:op<p6bindattrinvres>,
                  QAST::Op.new(:op<create>,
                    QAST::WVal.new(:value($Reifier))
                  ),
                  QAST::WVal.new(:value($Reifier)),
                  QAST::SVal.new(:value('$!reified')),
                  QAST::Var.new(:name($buf), :scope<local>),
                ),
                QAST::WVal.new(:value($Reifier)),
                QAST::SVal.new(:value('$!reification-target')),
                QAST::Var.new(:name($target), :scope<local>),
              ),
              QAST::WVal.new(:value($Reifier)),
              QAST::SVal.new(:value('$!future')),
              $future,
            ),
          ),
          QAST::Op.new(:op<callmethod>, :name<reify-until-lazy>,
            QAST::Var.new(:name($todo), :scope<local>),
          ),
          QAST::Op.new(:op<bindattr>,
            $var-qast,
            QAST::WVal.new(:value(List)),
            QAST::SVal.new(:value('$!todo')),
            QAST::Var.new(:name($todo), :scope<local>),
          ),
          QAST::Op.new(:op<p6bindattrinvres>,
            $var-qast,
            QAST::WVal.new(:value(List)),
            QAST::SVal.new(:value('$!reified')),
            QAST::Var.new(:name($buf), :scope<local>),
          ),
        );
        $init.nosink(1);

        if nqp::isconcrete($fallback) {
            $init := QAST::Op.new(:op<if>,
              QAST::Op.new(:op<eqaddr>,
                QAST::Op.new(:op<what_nd>, $var-qast),
                QAST::WVal.new(:value(Array)),
              ),
              $init,
              $fallback
            );
            $init.nosink(1);
        }
        $init
    }

    # Mark a conditional or loop statement so code generation may test a
    # native-int condition directly: the boolification over a native-int
    # computation is dropped, and a bare native-int variable is compared
    # against zero. Registering the mark here gates the rewrite on the
    # optimize pass running. A with or when part tests something other
    # than truth, so code generation only rewrites plain if parts.
    method IMPL-MARK-NATIVE-CONDITION(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::Statement::Loop)
          || nqp::istype($expr,RakuAST::Statement::IfWith)
          || nqp::istype($expr,RakuAST::Statement::Unless) {
            $expr.IMPL-SET-NATIVE-CONDITION;
        }
        elsif nqp::istype($expr,RakuAST::Statement::Expression) {
            my $loop := $expr.loop-modifier;
            $loop.IMPL-SET-NATIVE-CONDITION
              if nqp::isconcrete($loop)
              && nqp::istype($loop,RakuAST::StatementModifier::WhileUntil);

            my $cond := $expr.condition-modifier;
            $cond.IMPL-SET-NATIVE-CONDITION
              if nqp::isconcrete($cond)
              && nqp::istype($cond,RakuAST::StatementModifier::IfUnless);
        }
        Nil
    }

    # A condition rewritten to branch on the native int it computes. A
    # boolified native-int computation loses the boolification, and with
    # it a return-type check the boolification satisfied statically. A
    # bare native-int variable reference is read as a value and compared
    # against zero, which is what its boolification comes down to.
    method IMPL-NATIVE-CONDITION-QAST(Mu $cond, Mu $then, Mu $else?) {

        # The op passes the condition to a branch that is a block taking an
        # argument, so the condition stays as it is for one.
        if self.IMPL-BRANCH-TAKES-CONDITION($then)
          || self.IMPL-BRANCH-TAKES-CONDITION($else) {
            # no action
        }
        elsif nqp::not_i(nqp::isnull(
          my $stripped := self.IMPL-STRIP-BOOL-CONDITION($cond)
        )) {
            return $stripped;
        }
        elsif nqp::istype($cond,QAST::Var)
          && nqp::objprimspec($cond.returns) == 1 {
            my str $scope := $cond.scope;
            if $scope eq 'lexicalref' {
                $cond.scope('lexical');
            }
            elsif $scope eq 'attributeref' {
                $cond.scope('attribute');
            }
            elsif !($scope eq 'lexical' || $scope eq 'local') {
                return $cond;
            }
            $cond := QAST::Op.new(:op<isne_i>, $cond, QAST::IVal.new);
        }
        $cond
    }

    # Whether a conditional op passes its condition to this branch, the way
    # NQP decides it.
    method IMPL-BRANCH-TAKES-CONDITION(Mu $branch) {
        nqp::istype($branch,QAST::Block)
          && ($branch.arity > 0 || $branch.ann('count'))
          && ($branch.blocktype eq 'immediate'
                || $branch.blocktype eq 'immediate_static')
    }

    # Descend a condition's value path through statement wrappers, and
    # through a return-type check, to a boolification of a provably
    # native-int child, and return the condition with the boolification
    # dropped, or null when the shape is anything else. Only a child the
    # compiler already treats as a native int qualifies: the
    # boolification coerces any other operand itself, and dropping it
    # would change what the branch tests.
    method IMPL-STRIP-BOOL-CONDITION(Mu $node) {
        if nqp::istype($node,QAST::Op) {
            my str $op := $node.op;
            if $op eq 'hllbool' {
                my $child := nqp::atpos($node.list, 0);
                return $child
                    if nqp::istype($child,QAST::IVal)
                    || nqp::istype($child,QAST::Op)
                         && nqp::eqat($child.op,'_i',-2);
            }
            elsif $op eq 'p6typecheckrv' {
                return self.IMPL-STRIP-BOOL-CONDITION(nqp::atpos($node.list,0));
            }
        }
        elsif nqp::istype($node,QAST::Stmts) || nqp::istype($node,QAST::Stmt) {
            if (my int $n := $node.elems) {
                my $rc      := $node.resultchild;
                my int $idx := nqp::defined($rc) ?? $rc !! $n - 1;
                my $inner :=
                  self.IMPL-STRIP-BOOL-CONDITION(nqp::atpos($node.list,$idx));
                unless nqp::isnull($inner) {
                    nqp::bindpos($node.list,$idx,$inner);
                    return $node;
                }
            }
        }
        nqp::null
    }

    # Mark a call whose argument types decide the dispatch at compile time.
    # A named sub call and an infix operator application both qualify when
    # the callee resolves to a compile-time routine whose lexical is bound
    # once, and every argument is a plain positional with a known nominal
    # type. For an onlystar multi, the proto must trial-bind and the
    # candidate analysis must land on exactly one candidate; for a plain
    # sub, its own signature must trial-bind. The chosen routine is recorded
    # on the node, and code generation splices its inline info, when it has
    # any, in place of the call. A chaining operator only qualifies standing
    # alone: a link inside a longer chain takes part in the chain op
    # protocol, which an inlined body no longer would.
    method IMPL-MARK-CT-DISPATCH(RakuAST::Resolver $resolver, Mu $expr) {
        my $target;
        my @args;
        my str $lexname;

        return Nil
          if $resolver.IMPL-STRUCTURAL-WALK
          || nqp::getlexdyn('$*NO-CT-DISPATCH');

        if nqp::istype($expr,RakuAST::Call::Name) {
            return Nil unless $expr.name.is-identifier
              && $expr.is-resolved
              && !$expr.feed-stage;
            return Nil if nqp::isconcrete($expr.arglist.invocant);

            my $arglist := $expr.arglist;
            for self.IMPL-UNWRAP-LIST($arglist.args) {
                nqp::istype($_,RakuAST::NamedArg)
                  || $arglist.IMPL-IS-FLATTENING($_)
                  ?? (return Nil)
                  !!  nqp::push(@args, $_);
            }
            $target := $expr;
            $lexname := '&' ~ $expr.name.canonicalize;
            $target.IMPL-CLEAR-CT-INLINE-CANDIDATE();
        }

        elsif nqp::istype($expr,RakuAST::ApplyInfix) {
            my $infix := $expr.infix;
            # A native compound assignment compiles its base operator
            # itself, so the base is what takes the mark.
            if nqp::istype($infix, RakuAST::MetaInfix::Assign)
                && $infix.IMPL-COMPILES-BASE-OPERATOR($expr.left) {
                $infix := $infix.infix;
            }
            return Nil
              unless nqp::istype($infix,RakuAST::Infix)
              && $infix.is-resolved;
            return Nil if nqp::elems($expr.colonpairs);

            my $left  := $expr.left;
            my $right := $expr.right;
            if $infix.properties.chain {
                # An operand that is itself a chain link makes this a longer
                # chain. Its links take part in the chain op protocol, so
                # none of them may be inlined. The operands were visited,
                # and possibly marked, before this node was offered, so the
                # decision they took is withdrawn here.
                my int $linked;
                for $left, $right -> $node {
                    if nqp::istype($node,RakuAST::ApplyInfix)
                      && nqp::istype((my $ish := $node.infix),RakuAST::Infixish)
                      && $ish.properties.chain {
                        $ish.IMPL-CLEAR-CT-INLINE-CANDIDATE
                          if nqp::istype($ish,RakuAST::Infix);
                        $linked := 1;
                    }
                }
                return Nil if $linked;
            }
            nqp::push(@args,$left);
            nqp::push(@args,$right);
            $target := $infix;
            $lexname :=
              '&infix' ~ $resolver.IMPL-CANONICALIZE-PAIR($infix.operator);
            $target.IMPL-CLEAR-CT-INLINE-CANDIDATE();
        }
        else {
            return Nil;
        }

        # A routine declared after the use shadows the setting's the node
        # resolved to and dispatches every use in its scope, so the
        # dispatch is decided against the declaration the scope holds.
        my $resolution := $target.resolution;
        if nqp::istype($resolution,RakuAST::Declaration::External::Setting) {
            my $current := $resolver.resolve-lexical($lexname);
            $resolution := $current if nqp::isconcrete($current);
        }
        return Nil unless self.IMPL-RESOLUTION-BOUND-ONCE(
          $resolver, $resolution, $lexname
        );
        my $routine := self.IMPL-DECLARATION-VALUE($resolution);
        return Nil unless nqp::isconcrete($routine)
          && nqp::istype($routine,Routine)
          && nqp::can($routine,'signature');

        my @info := self.IMPL-CT-ARG-TYPES($resolver, @args);
        return Nil unless nqp::elems(@info);
        my @types := nqp::atpos(@info,0);
        my @flags := nqp::atpos(@info,1);

        my $chosen;
        if nqp::can($routine,'is_dispatcher') && $routine.is_dispatcher {
            return Nil
              unless nqp::can($routine,'onlystar')
              && $routine.onlystar;

            my int $proto-ok;
            my @multi-result;
            try {
                $proto-ok := nqp::p6trialbind($routine.signature,@types,@flags);
                @multi-result := $routine.analyze_dispatch(@types, @flags);
            }
            return Nil unless $proto-ok == 1
              && nqp::elems(@multi-result)
              && nqp::atpos(@multi-result,0) == 1;
            $chosen := nqp::atpos(@multi-result,1);
        }
        else {
            my int $ct-result;
            try $ct-result :=
              nqp::p6trialbind($routine.signature,@types,@flags);
            $ct-result == 1
              ?? ($chosen := $routine)
              !! (return Nil)
        }

        nqp::can($chosen,'soft') && $chosen.soft
          ?? Nil
          !! $target.IMPL-SET-CT-INLINE-CANDIDATE($chosen)
    }

    # The statically known type of this node in argument position: its
    # return-type, falling back to the nominal type of a resolved
    # parameter read, which reports no type of its own. A parameter
    # constrains its argument by a nominal type, with definedness and
    # subset refinements as run time checks on top of it, so those are
    # stripped from its declared type. A coercion type converts its
    # argument rather than constraining it, so it stays whole.
    method IMPL-STATIC-ARG-TYPE() {
        my $type := self.return-type;
        if nqp::eqaddr($type,Mu)
         && nqp::istype(self,RakuAST::Var::Lexical)
         && self.is-resolved
         && nqp::istype(
              (my $resolution := self.resolution),
              RakuAST::ParameterTarget::Var
            )
         && nqp::isconcrete(my $declaration := $resolution.declaration) {
            try $type := $declaration.return-type;
            my int $stripped := 1;
            while $stripped {
                $stripped := 0;
                if nqp::istype($type.HOW,Metamodel::DefiniteHOW) {
                    $type := $type.HOW.base_type($type);
                    $stripped := 1;
                }
                elsif nqp::istype($type.HOW,Metamodel::SubsetHOW) {
                    $type := $type.HOW.refinee($type);
                    $stripped := 1;
                }
            }
        }
        $type
    }

    # Whether this node in argument position yields a value rather than
    # a variable a callee could write through. Only a variable read,
    # possibly parenthesized, offers its variable.
    method IMPL-STATIC-ARG-IS-VALUE() { !nqp::istype(self, RakuAST::Var) }

    # The primspec of this node's constant value (0 for non-native value)
    method IMPL-PRIMSPEC() { 0 }

    # The native-paired-literal rule: given two argument nodes, the literal
    # that adopts the other argument's native representation, or null.
    method IMPL-NATIVE-PAIRED-LITERAL-OF(Mu $a, Mu $b) {
        if nqp::isconcrete($a)
          && nqp::istype($a,RakuAST::Node)
          && nqp::isconcrete($b)
          && nqp::istype($b,RakuAST::Node) {
            my int $a-primspec := $a.IMPL-PRIMSPEC;
            my int $b-primspec := $b.IMPL-PRIMSPEC;

            $a-primspec && nqp::not_i($b-primspec)
              ?? nqp::iseq_i(
                   nqp::objprimspec($b.IMPL-STATIC-ARG-TYPE),
                   $a-primspec
                 )
                ?? $a
                !! nqp::null
              !! $b-primspec && nqp::not_i($a-primspec)
                ?? nqp::iseq_i(
                     nqp::objprimspec($a.IMPL-STATIC-ARG-TYPE),
                     $b-primspec
                   )
                  ?? $b
                  !! nqp::null
            !! nqp::null
        }
        else {
            nqp::null
        }

    }

    # The QAST for this node in argument position: the native alternative of
    # the node's own Want when the node is a literal taking part in a native
    # pairing, and the ordinary QAST otherwise.
    method IMPL-TO-QAST-ARG(RakuAST::IMPL::QASTContext $context) {
        my $qast := self.IMPL-TO-QAST($context);
        self.IMPL-PRIMSPEC
          && nqp::istype($qast,QAST::Want)
          && $qast.elems >= 3
            ?? nqp::atpos($qast.list,2)
            !! $qast
    }

    # The nominal types and native flags of the given arguments, as trial
    # binding and candidate analysis expect them, or an empty list when any
    # argument's type is not known well enough for the answer to be final.
    # A native type is passed as its boxed counterpart carrying the native
    # flag. A literal is flagged as the value it is: native when it is
    # paired with a native argument of matching kind, which is exactly when
    # the call site passes its native form, and the boxed value otherwise.
    method IMPL-CT-ARG-TYPES(RakuAST::Resolver $resolver, Mu @args) {
        my int $ARG_IS_LITERAL := 32;
        my @types;
        my @flags;
        for @args {
            # A synthesized call may carry raw values rather than nodes.
            return [] unless nqp::isconcrete($_) && nqp::istype($_, RakuAST::Node);
            my $type := $_.IMPL-STATIC-ARG-TYPE;
            return [] if $type =:= Mu;
            my int $ok;
            try $ok := $type.HOW.archetypes.nominal && !$type.HOW.archetypes.generic;
            return [] unless $ok;
            return [] if nqp::istype($type.HOW, Metamodel::SubsetHOW);
            my int $ps := nqp::objprimspec($type);
            if $ps == 1 || $ps == 2 || $ps == 3 {
                $type := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver,
                    $ps == 1 ?? 'Int' !! $ps == 2 ?? 'Num' !! 'Str');
                return [] if nqp::isnull($type);
            }
            elsif $ps {
                return [];
            }
            nqp::push(@types, $type);
            # A literal with a native form is a value, never a container.
            # This mirrors what the legacy frontend knows of a literal
            # through its allomorphic Want, so the frontends rule out an
            # `is rw` candidate for the same arguments. A native result
            # of an operator or an assignment is a value the same way.
            nqp::push(
              @flags,
              $_.IMPL-PRIMSPEC || $ps && $_.IMPL-STATIC-ARG-IS-VALUE
                ?? $ps +| $ARG_IS_LITERAL
                !! $ps
            );
        }
        if nqp::elems(@types) == 2 {
            my $literal := self.IMPL-NATIVE-PAIRED-LITERAL-OF(
                nqp::atpos(@args, 0), nqp::atpos(@args, 1));
            unless nqp::isnull($literal) {
                my int $idx := nqp::eqaddr(nqp::atpos(@args, 0), $literal) ?? 0 !! 1;
                my int $prim := nqp::atpos(@flags, $idx == 0 ?? 1 !! 0) +& 0xF;
                nqp::bindpos(@flags, $idx, $prim +| $ARG_IS_LITERAL);
            }
        }
        [@types, @flags]
    }

    # Whether a resolution's lexical is bound once, so the VM may resolve a
    # lookup of $name a single time and treat the result as a constant. Two
    # kinds of binding qualify. A setting symbol the name still reaches from
    # the node: the setting binds each name once and user code cannot rebind
    # it, though a routine declaration parsed after the use shadows it. And a compile-time-valued
    # binding in the outermost scope of the compilation unit, such as a
    # sub declaration, a constant, an enum value, or an import, since that
    # scope's frame is entered once per load and such a binding cannot be
    # rebound. A declaration without a compile-time value, like `my &foo`,
    # does not qualify: its binding is free to be rebound at runtime. Nor
    # does a routine declared in a nested scope, since its enclosing frame
    # is entered many times and each entry may bind a fresh clone. Nor
    # does a Code value compiled under the soft pragma, so it stays
    # wrappable.
    method IMPL-RESOLUTION-BOUND-ONCE(
      RakuAST::Resolver $resolver,
                     Mu $decl,
                    str $name
    ) {
        # A routine's name is visible throughout its scope, so a user
        # declaration parsed after the use shadows the setting's. Any
        # other name is visible from its declaration on, so the stored
        # resolution stands.
        if nqp::istype($decl,RakuAST::Declaration::External::Setting) {
            return nqp::eqat($name,'&',0)
              ?? self.IMPL-DECLARATION-CURRENT($resolver, $name, $decl)
              !! 1;
        }

        my $routine := self.IMPL-DECLARATION-VALUE($decl);
        return 0 unless nqp::isconcrete($routine);

        # The check fails open like the other soft guards. A Code that
        # cannot answer soft cannot be wrapped either, and the
        # published method cache of a mixin type in the setting under
        # compilation can miss the methods the setting itself adds.
        # A structural walk skips the probe, since the setting's own
        # routines are never soft.
        if nqp::istype($routine,Code) && !$resolver.IMPL-STRUCTURAL-WALK {
            return 0 if nqp::can($routine,'soft') && $routine.soft;
        }

        # The nearest scope declaring the name must be the outermost one, and
        # the declaration found there must be the resolution itself, so a
        # shadowing declaration the resolution predates turns the mark off.
        $resolver.IMPL-DECLARED-ONLY-IN-OUTERMOST-SCOPE($name, $decl)
    }

    # A smartmatch against a compile-time-known type object reduces to a type
    # check. The setting's ACCEPTS for a type object is nqp::istype of the
    # topic against it, and istype itself runs a subset's refinement and
    # honors definite and coercion types, so the reduction preserves the
    # match. It is only valid when no user ACCEPTS candidate could dispatch
    # instead, which the setting's own IS-SETTING-ONLY answers, ignoring
    # candidates that need a defined invocant since the matcher here is a
    # type object. A concrete Junction topic autothreads over ACCEPTS, so
    # code generation guards the fast path with a runtime Junction test,
    # unless the matcher is Junction itself, which istype answers directly.
    # A topic that is itself a compile-time value decides the match here and
    # the whole expression becomes that constant; a subset is excluded from
    # that, since its refinement may depend on runtime state. Only a lone
    # match qualifies: a link of a longer comparison chain must stay a chain
    # op. The soft pragma turns the reduction off, since it bypasses the
    # operator and ACCEPTS routines that wrapping relies on.
    # The pieces a literal matcher's smartmatch reduces to, or null when
    # the matcher is anything else: the literal's value, the setting
    # routine that decides the match as the literal's ACCEPTS would, and
    # the Junction type the emission guards with. Only
    # an int, num, or str literal qualifies, since the reduction leans on
    # what the value's own ACCEPTS comes down to: numeric equality over
    # the topic's Numeric, or string equality over its Str. A NaN or
    # infinite literal compares by identity instead, and a user ACCEPTS
    # candidate that could take a concrete matcher keeps the dispatch.
    method IMPL-LITMATCH-DATA(RakuAST::Resolver $resolver, Mu $matcher) {
        CATCH { return nqp::null }
        my int $string;
        if nqp::istype($matcher, RakuAST::StrLiteral) {
            $string := 1;
        }
        elsif nqp::istype($matcher, RakuAST::IntLiteral) {
        }
        elsif nqp::istype($matcher, RakuAST::NumLiteral) {
            return nqp::null()
                if nqp::isnanorinf(nqp::unbox_n($matcher.value));
        }
        else {
            return nqp::null();
        }
        my $value := $matcher.maybe-compile-time-value;
        return nqp::null() unless nqp::isconcrete($value);
        my $accepts := nqp::tryfindmethod($value.WHAT, 'ACCEPTS');
        return nqp::null() unless nqp::isconcrete($accepts)
            && nqp::can($accepts, 'IS-SETTING-ONLY')
            && nqp::istrue($accepts.IS-SETTING-ONLY(
                nqp::const::SIG_ELEM_UNDEFINED_ONLY));
        my $eq-name := RakuAST::Name.from-identifier(
            $string ?? '&STR-LITERAL-ACCEPTS' !! '&NUMERIC-LITERAL-ACCEPTS');
        my $eq-res := $resolver.resolve-name-constant-in-setting($eq-name);
        return nqp::null() unless nqp::isconcrete($eq-res);
        my $eq := $eq-res.compile-time-value;
        return nqp::null() unless nqp::isconcrete($eq);
        my $Junction := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
        return nqp::null() if nqp::isnull($Junction);
        [$value, $eq, $Junction]
    }

    # A smartmatch against a literal comes down to an equality check. A
    # known topic decides the match now through the literal's own ACCEPTS.
    # Otherwise the reduced comparison is marked for code generation.
    method IMPL-COLLAPSE-LITMATCH(RakuAST::Resolver $resolver, Mu $expr) {
        CATCH { return $expr }

        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;
        return $expr unless nqp::istype($expr, RakuAST::ApplyInfix);
        my $infix := $expr.infix;
        return $expr unless nqp::istype($infix, RakuAST::Infix)
            && $infix.is-resolved;
        my str $op := $infix.operator;
        my int $negated := $op eq '!~~';
        return $expr unless $negated || $op eq '~~';
        my $left := $expr.left;
        return $expr if nqp::istype($left, RakuAST::ApplyInfix)
            && nqp::istype($left.infix, RakuAST::Infixish)
            && $left.infix.properties.chain;
        return $expr if nqp::istype(self, RakuAST::ApplyInfix)
            && nqp::istype(self.infix, RakuAST::Infixish)
            && self.infix.properties.chain
            && nqp::eqaddr(self.left, $expr);
        return $expr unless nqp::istype($expr.right, RakuAST::Literal);
        return $expr unless self.IMPL-OPERATOR-IS-CORE($resolver, $infix);
        return $expr if self.IMPL-IN-SOFT-SCOPE($resolver);
        return $expr if nqp::objprimspec($left.return-type);

        # Both sides known decides the match now, through the literal's
        # own ACCEPTS in case the equality it comes down to throws.
        my $right := $expr.right;
        if $left.has-compile-time-value
            && self.IMPL-FOLDABLE-OPERAND($left)
            && self.IMPL-DROPPABLE($left) && self.IMPL-DROPPABLE($right) {
            my $matcher-value := $right.maybe-compile-time-value;
            my $topic-value := $left.maybe-compile-time-value;
            my $accepts := nqp::tryfindmethod($matcher-value.WHAT, 'ACCEPTS');
            if nqp::isconcrete($accepts)
                && nqp::can($accepts, 'IS-SETTING-ONLY')
                && nqp::istrue($accepts.IS-SETTING-ONLY(
                    nqp::const::SIG_ELEM_UNDEFINED_ONLY))
                && nqp::can($topic-value.HOW, 'archetypes')
                && !$topic-value.HOW.archetypes($topic-value).generic {
                my $matched := nqp::null();
                try {
                    $matched := $matcher-value.ACCEPTS($topic-value);
                    $matched := $negated ?? $matched.not !! $matched.Bool;
                }
                return self.IMPL-SMARTMATCH-FOLD-RESULT($expr, $matched)
                    unless nqp::isnull($matched);
            }
        }

        my $data := self.IMPL-LITMATCH-DATA($resolver, $right);
        $infix.IMPL-SET-LITMATCH($data) unless nqp::isnull($data);

        $expr
    }

    # A reduced literal match: the topic, bound to a local so the guards
    # and the comparison evaluate it once, compared against the literal.
    # The comparison is the setting routine the data names, which coerces
    # the topic itself.
    # An undefined topic answers without comparing, since the coercions
    # would warn on it, and a topic that turns out to be a concrete
    # Junction autothreads over the literal's ACCEPTS instead.
    method IMPL-LITMATCH-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast,
                              Mu @data,
                             int $negated
    ) {
        $context.ensure-sc(my $value    := nqp::atpos(@data,0));
        $context.ensure-sc(my $eq       := nqp::atpos(@data,1));
        $context.ensure-sc(my $junction := nqp::atpos(@data,2));

        my $neg-bool := nqp::hllboolfor($negated ?? 1 !! 0, 'Raku');
        $context.ensure-sc($neg-bool);

        my str $name := QAST::Node.unique('litmatch_topic');
        my $topic    := QAST::Var.new(:$name, :scope<local>);
        my $cmp := QAST::Op.new(:op<call>,
          QAST::WVal.new(:value($eq) ),
          $topic,
          QAST::WVal.new(:$value)
        );
        $cmp := QAST::Op.new(:op<callmethod>, :name<not>,$cmp)
          if $negated;

        QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            $qast
          ),
          QAST::Op.new(:op<if>,
            QAST::Op.new(:op<if>,
              QAST::Op.new(:op<istype>,
                $topic,
                QAST::WVal.new(:value($junction))
              ),
              QAST::Op.new(:op<isconcrete>, $topic)
            ),
            QAST::Op.new(:op<callmethod>, :name<BOOLIFY-ACCEPTS>,
              $topic,
              QAST::WVal.new(:$value),
              QAST::WVal.new(:value($neg-bool))
            ),
            QAST::Op.new( :op<if>,
              QAST::Op.new(:op<isconcrete>, $topic),
              $cmp,
              QAST::WVal.new(:value($neg-bool))
            )
          )
        )
    }

    # Mark a chaining comparison in boolean position whose operand is a
    # junction for unfolding into a short-circuit chain of comparisons:
    # the boolean answer is the same, and the losing comparisons never
    # run. Only an any or all junction qualifies, only in a context that
    # wants plain truth, and only when every candidate of the comparison
    # takes Any or narrower, so no candidate could have bound the
    # junction itself in place of autothreading.
    method IMPL-MARK-JUNCTION-FOLD(RakuAST::Resolver $resolver, Mu $expr) {
        CATCH { return Nil }
        return Nil if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        if nqp::istype($expr,RakuAST::Statement::Loop) {
            self.IMPL-TRY-BOOLEAN-CONDITION($resolver, $expr.condition,
              self.IMPL-BLOCK-TAKES-CONDITION($expr.body)
            ) if nqp::isconcrete($expr.condition);
        }
        elsif nqp::istype($expr,RakuAST::Statement::IfWith) {
            my int $value-used := self.IMPL-BLOCK-TAKES-CONDITION($expr.then)
              || self.IMPL-BLOCK-TAKES-CONDITION($expr.else);

            for $expr.IMPL-UNWRAP-LIST($expr.elsifs) {
                $value-used := 1 if self.IMPL-BLOCK-TAKES-CONDITION($_.then);
            }

            self.IMPL-TRY-BOOLEAN-CONDITION(
              $resolver, $expr.condition, $value-used
            ) if $expr.IMPL-QAST-TYPE eq 'if';

            for $expr.IMPL-UNWRAP-LIST($expr.elsifs) {
                self.IMPL-TRY-BOOLEAN-CONDITION(
                  $resolver, $_.condition, $value-used
                ) if $_.IMPL-QAST-TYPE eq 'if';
            }
        }

        elsif nqp::istype($expr,RakuAST::Statement::Unless) {
            self.IMPL-TRY-BOOLEAN-CONDITION(
              $resolver,
              $expr.condition,
              self.IMPL-BLOCK-TAKES-CONDITION($expr.body)
            );
        }

        elsif nqp::istype($expr,RakuAST::Statement::Expression) {
            my $loop := $expr.loop-modifier;

            self.IMPL-TRY-BOOLEAN-CONDITION($resolver, $loop.expression, 0)
              if nqp::isconcrete($loop)
              && nqp::istype($loop,RakuAST::StatementModifier::WhileUntil);

            my $cond := $expr.condition-modifier;
            self.IMPL-TRY-BOOLEAN-CONDITION($resolver, $cond.expression, 0)
              if nqp::isconcrete($cond)
              && (nqp::istype($cond,RakuAST::StatementModifier::If)
                   && !nqp::istype($cond,RakuAST::StatementModifier::When)
                   || nqp::istype($cond,RakuAST::StatementModifier::Unless)
                 );
        }

        elsif nqp::istype($expr,RakuAST::ApplyPrefix) {
            self.IMPL-TRY-BOOLEAN-CONDITION($resolver, $expr.operand, 0)
              if nqp::istype((my $prefix := $expr.prefix),RakuAST::Prefix)
              && $prefix.IMPL-BOOLIFIES
              && self.IMPL-OPERATOR-IS-CORE($resolver, $prefix);
        }
        Nil
    }

    # A condition in boolean position may unfold a junction comparison,
    # unless a block takes its value and so expects the Junction, and may
    # reduce a smartmatch against a junction of types to type checks.
    method IMPL-TRY-BOOLEAN-CONDITION(
      RakuAST::Resolver $resolver,
                     Mu $cond,
                    int $value-used
    ) {
        self.IMPL-TRY-JUNCTION-FOLD($resolver, $cond) unless $value-used;
        self.IMPL-TRY-JUNCTION-TYPEMATCH($resolver, $cond);
        Nil
    }

    # Whether a block takes the value of the condition that guards it,
    # which for a junction comparison is the Junction it produces.
    method IMPL-BLOCK-TAKES-CONDITION(Mu $block) {
        if nqp::isconcrete($block) && nqp::istype($block, RakuAST::Block) {
            my $signature := $block.signature || $block.placeholder-signature;
            nqp::isconcrete($signature)
              && nqp::elems($block.IMPL-UNWRAP-LIST($signature.parameters))
        }
        else {
            0
        }
    }

    # A smartmatch against a junction of type objects, in a position that
    # only tests truth, comes down to whether the topic is any, or all,
    # of the types. The topic itself turning out to be a concrete
    # Junction takes the full match instead, which threads the matcher's
    # eigenstates over it.
    method IMPL-TRY-JUNCTION-TYPEMATCH(RakuAST::Resolver $resolver, Mu $cond) {
        CATCH { return Nil }

        # Qualifiers
        if nqp::istype($cond,RakuAST::ApplyInfix)
          && nqp::istype((my $infix := $cond.infix),RakuAST::Infix)
          && $infix.is-resolved
          && $infix.IMPL-IS-SMARTMATCHER
          && self.IMPL-OPERATOR-IS-CORE($resolver, $infix) {

            # Disqualifiers
            if (nqp::istype((my $left := $cond.left),RakuAST::ApplyInfix)
                 && nqp::istype((my $linfix := $left.infix),RakuAST::Infixish)
                 && $linfix.properties.chain
               )
              || self.IMPL-IN-SOFT-SCOPE($resolver)
              || nqp::objprimspec($left.return-type) {
                # no action
            }

            # Let's try
            else {
                my $data := self.IMPL-JUNCTION-OF-TYPES($resolver, $cond.right);
                unless nqp::isnull($data) {
                    my $Junction :=
                      self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
                    $infix.IMPL-SET-JUNCTION-TYPEMATCH($data, $Junction)
                      unless nqp::isnull($Junction);
                }
            }
        }
        Nil
    }

    # A reduced junction-of-types match: the topic, bound to a local so
    # the guard and the checks evaluate it once, tested against each type
    # in a short-circuit chain, disjunctive for an any junction and
    # conjunctive for an all one. A topic that turns out to be a
    # concrete Junction matches the junction matcher in full instead.
    method IMPL-JUNCTION-TYPEMATCH-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $topic-qast,
                              Mu @data,
                              Mu $Junction,
                             int $negated
    ) {
        my $matcher  := nqp::atpos(@data,0);
        my str $op   := nqp::atpos(@data,1) ?? 'if' !! 'unless';
        my @types    := nqp::atpos(@data,2);
        my $neg-bool := nqp::hllboolfor($negated ?? 1 !! 0, 'Raku');

        $context.ensure-sc($matcher);
        $context.ensure-sc($Junction);
        $context.ensure-sc($neg-bool);

        my str $name := QAST::Node.unique('juncmatch_topic');
        my $topic    := QAST::Var.new(:$name, :scope<local>);
        my $check    := nqp::null;

        my int $i := nqp::elems(@types);
        while --$i >= 0 {
            $context.ensure-sc(my $type := nqp::atpos(@types,$i));

            my $istype := QAST::Op.new(:op<istype>,
              $topic,
              QAST::WVal.new(:value($type))
            );
            $check := nqp::isnull($check)
              ?? $istype
              !! QAST::Op.new(:$op, $istype, $check);
        }

        $check := QAST::Op.new(:op<not_i>, $check) if $negated;

        QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            $topic-qast
          ),
          QAST::Op.new(:op<if>,
            QAST::Op.new(:op<if>,
              QAST::Op.new(:op<istype>,
                $topic,
                QAST::WVal.new(:value($Junction))
              ),
              QAST::Op.new(:op<isconcrete>, $topic)
            ),
            QAST::Op.new(:op<callmethod>, :name<BOOLIFY-ACCEPTS>,
              $topic,
              QAST::WVal.new(:value($matcher)),
              QAST::WVal.new(:value($neg-bool))
            ),
            QAST::Op.new(:op<hllbool>, $check)
          )
        )
    }

    method IMPL-TRY-JUNCTION-FOLD(RakuAST::Resolver $resolver, Mu $cond) {
        return Nil unless nqp::istype($cond,RakuAST::ApplyInfix);

        my $infix := $cond.infix;
        return Nil unless nqp::istype($infix,RakuAST::Infix)
          && $infix.is-resolved
          && $infix.properties.chain;

        my $left := $cond.left;
        return Nil if nqp::istype($left,RakuAST::ApplyInfix)
          && nqp::istype($left.infix,RakuAST::Infixish)
          && $left.infix.properties.chain;

        my $right := $cond.right;
        return Nil if nqp::istype($right,RakuAST::ApplyInfix)
          && nqp::istype($right.infix,RakuAST::Infixish)
          && $right.infix.properties.chain;

        return Nil unless self.IMPL-OPERATOR-IS-CORE($resolver, $infix);
        return Nil if self.IMPL-IN-SOFT-SCOPE($resolver);

        my int $negated := $infix.IMPL-IS-NEGATOR;
        my int $numeric := $infix.IMPL-IS-NUMERIC-COMPARATOR;
        return Nil unless $numeric || $infix.IMPL-IS-STRING-COMPARATOR;

        my $Junction := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
        return Nil if nqp::isnull($Junction);

        my @kinds := self.IMPL-JUNCTION-FOLD-KINDS($resolver);
        return Nil unless nqp::elems(@kinds) == 4;

        my int $side;
        $side := 1
          if self.IMPL-JUNCTION-FOLD-OPERAND($resolver, $left, $Junction);
        $side := 2
          if nqp::not_i($side)
          && self.IMPL-JUNCTION-FOLD-OPERAND($resolver, $right, $Junction);
        return Nil unless $side;

        # The other operand must not be junction-ish itself: two junctions
        # thread into each other rather than short-circuiting.
        my $other := $side == 1 ?? $right !! $left;
        return Nil
          if self.IMPL-JUNCTION-FOLD-OPERAND($resolver, $other, $Junction);
        return Nil if $other.has-compile-time-value
          && nqp::istype(
               nqp::decont($other.maybe-compile-time-value),
               $Junction
             );

        my $resolution := $infix.resolution;
        my $routine := nqp::istype($resolution,RakuAST::CompileTimeValue)
          ?? $resolution.compile-time-value
          !! nqp::can($resolution,'maybe-compile-time-value')
            ?? $resolution.maybe-compile-time-value
            !! Nil;
        return Nil unless nqp::isconcrete($routine);

        # A negated comparison binds a junction to its Mu candidate and
        # negates the collapsed comparison, so its chain joins the other
        # way round rather than standing in for autothreading.
        return Nil unless $negated
          || self.IMPL-JUNCTION-CHAIN-HANDLES-ANY($resolver, $routine);

        my @constants := self.IMPL-JUNCTION-FOLD-CONSTANTS(
          $side == 1 ?? $left !! $right, $Junction
        );
        my $type := self.IMPL-JUNCTION-FOLD-TYPE(
          $resolver, @constants, $numeric
        );
        my int $mask := self.IMPL-JUNCTION-FOLD-MASK(
          @kinds, @constants, $numeric
        );
        return Nil if nqp::isnull($type) && !$mask;

        my int $guard :=
          self.IMPL-JUNCTION-FOLD-GUARD(@kinds, $other, $type, $mask);
        if $guard >= 0 {
            if $guard == 2 {
                $type := nqp::null;
                $guard := 0;
            }
            elsif $guard == 3 {
                $mask := $guard := 0;
            }
            $infix.IMPL-SET-JUNCTION-FOLD(
              $side, $Junction, $guard, $type, $mask, @kinds, $negated
            );
        }
        Nil
    }

    # The compile-time values among the eigenstates of a junction operand,
    # out of a constant Junction or the constant arguments of the call
    # that builds one.
    method IMPL-JUNCTION-FOLD-CONSTANTS(Mu $operand, Mu $Junction) {
        my @constants;
        if $operand.has-compile-time-value {
            my $value := nqp::decont($operand.maybe-compile-time-value);
            for nqp::getattr($value,$Junction,'$!eigenstates') {
                nqp::push(@constants,$_);
            }
        }
        else {
            for nqp::istype($operand,RakuAST::ApplyListInfix)
                ?? $operand.IMPL-UNWRAP-LIST($operand.operands)
                !! [$operand.left, $operand.right] {
                nqp::push(@constants,nqp::decont($_.maybe-compile-time-value))
                  if $_.has-compile-time-value;
            }
        }
        @constants
    }

    # The type every value an unfolded comparison compares must be for
    # the chain to stand in for autothreading, or null. Such values reach
    # a core candidate that compares natively, so skipping one goes unseen.
    method IMPL-JUNCTION-FOLD-TYPE(
      RakuAST::Resolver $resolver, @constants, int $numeric
    ) {
        my $type := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver,
          $numeric ?? 'Int' !! 'Str'
        );
        if $numeric && nqp::elems(@constants) {
            my $Num := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Num');
            $type := $Num if nqp::istype(nqp::atpos(@constants,0),$Num);
        }

        unless nqp::isnull($type) {
            for @constants {
                return nqp::null
                  unless nqp::isconcrete($_) && nqp::istype($_,$type);
            }
        }

        $type
    }

    # The setting types Int, Num, Rat and Str, in the order of the bits
    # that name them as exact kinds, or fewer when one is not available.
    method IMPL-JUNCTION-FOLD-KINDS(RakuAST::Resolver $resolver) {
        my @kinds;
        for 'Int', 'Num', 'Rat', 'Str' {
            my $type := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, $_);
            nqp::isnull($type)
              ?? (last)
              !! nqp::push(@kinds,$type);
        }
        @kinds
    }

    # The bit for a value's exact type, 1 for Int, 2 for Num, 4 for Rat
    # and 8 for Str, or 0 for a type object or any other type.
    method IMPL-JUNCTION-FOLD-KIND(@kinds, Mu $value) {
        if nqp::isconcrete($value) {
            my $what := nqp::what($value);
            my int $i := -1;
            nqp::until(
              nqp::iseq_i(++$i,4)
                || nqp::eqaddr($what,nqp::atpos(@kinds,$i)),
              nqp::null
            );
            $i < 4 && nqp::bitshiftl_i(1,$i)
        }
        else {
            0
        }
    }

    # The exact kinds, as bits, that the values of an unfolded comparison
    # may mix while the chain still runs only core code, 7 for a numeric
    # comparison and 15 for a string one, or 0 when a constant is not one.
    method IMPL-JUNCTION-FOLD-MASK(@kinds, @constants, int $numeric) {
        my int $mask := $numeric ?? 7 !! 15;
        for @constants {
            return 0 unless self.IMPL-JUNCTION-FOLD-KIND(@kinds, $_) +& $mask;
        }
        $mask
    }

    # How the plain operand of an unfolded comparison gets checked. 1 is a
    # runtime check, 0 is known to pass the type and the kinds, 2 only the
    # kinds, 3 only the type, and -1 neither, which rules the chain out.
    method IMPL-JUNCTION-FOLD-GUARD(@kinds, Mu $operand, Mu $type, int $mask) {
        my int $typed;
        my int $kinded;
        if $operand.has-compile-time-value {
            my $value := nqp::decont($operand.maybe-compile-time-value);
            return -1 unless nqp::isconcrete($value);
            $typed := !nqp::isnull($type) && nqp::istype($value,$type);
            $kinded :=
              ($mask +& self.IMPL-JUNCTION-FOLD-KIND(@kinds, $value)) != 0;
        }
        elsif nqp::istype($operand,RakuAST::Var::Lexical)
          && $operand.is-resolved {
            my int $primspec := nqp::objprimspec($operand.return-type);
            return 1 unless $primspec;
            my int $index := $primspec == 2 ?? 1 !! $primspec == 3 ?? 3 !! 0;
            $typed := nqp::not_i(nqp::isnull($type))
              && nqp::istype(nqp::atpos(@kinds,$index),$type);
            $kinded := ($mask +& nqp::bitshiftl_i(1,$index)) != 0;
        }
        else {
            return 1;
        }
        $typed ?? ($kinded ?? 0 !! 3) !! ($kinded ?? 2 !! -1)
    }

    # Whether a comparison operand is a junction the unfolding handles: a
    # compile-time concrete any or all Junction of two or more
    # eigenstates, or a call to the core | or & constructor.
    method IMPL-JUNCTION-FOLD-OPERAND(
      RakuAST::Resolver $resolver,
                     Mu $operand,
                     Mu $Junction
    ) {
        if $operand.has-compile-time-value {
            my $value := nqp::decont($operand.maybe-compile-time-value);
            return nqp::isconcrete($value)
              && nqp::eqaddr($value.WHAT,$Junction)
              && (my str $type := nqp::getattr($value,$Junction,'$!type'))
              && ($type eq 'any' || $type eq 'all')
              && nqp::isge_i(
                   nqp::elems(nqp::getattr($value,$Junction,'$!eigenstates')),
                   2
                 );
        }

        my $constructor;
        my $operands;
        if nqp::istype($operand,RakuAST::ApplyListInfix) {
            $constructor := $operand.infix;
            $operands := $operand.IMPL-UNWRAP-LIST($operand.operands);
        }
        elsif nqp::istype($operand,RakuAST::ApplyInfix) {
            $constructor := $operand.infix;
            $operands := [$operand.left, $operand.right];
        }
        else {
            return 0;
        }

        nqp::istype($constructor,RakuAST::Infix)
          && ((my str $op := $constructor.operator) eq '|' || $op eq '&')
          && nqp::elems($operands) >= 2
          && self.IMPL-OPERATOR-IS-CORE($resolver, $constructor);
    }

    # Whether every candidate of the comparison takes Any or narrower for
    # every parameter, so a junction argument always autothreads rather
    # than binding to a candidate directly.
    method IMPL-JUNCTION-CHAIN-HANDLES-ANY(
      RakuAST::Resolver $resolver,
                     Mu $routine
    ) {
        CATCH { return 0 }

        my $Any := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Any');
        return 0 if nqp::isnull($Any);

        my @candidates;
        if nqp::can($routine,'is_dispatcher') && $routine.is_dispatcher {
            return 0 unless nqp::can($routine,'onlystar') && $routine.onlystar;

            for nqp::getattr($routine,Routine,'@!dispatchees') {
                nqp::push(@candidates,$_);
            }
        }
        else {
            nqp::push(@candidates,$routine);
        }

        for @candidates {
            my $sig := nqp::getattr($_,Code,'$!signature');
            return 0 unless nqp::isconcrete($sig);

            for nqp::getattr($sig,Signature,'@!params') {
                return 0
                  unless nqp::istype(nqp::getattr($_,Parameter,'$!type'),$Any);
            }
        }
        1
    }

    # An unfolded junction comparison, or null when the junction operand
    # is not one of the shapes after all. Operands are bound in source
    # order, and any value outside the checks takes the plain comparison.
    method IMPL-JUNCTION-FOLD-QAST(
      RakuAST::IMPL::QASTContext $context,
                             str $chain-op,
                             str $chain-name,
                              Mu $left-qast,
                              Mu $right-qast,
                             int $side,
                              Mu $Junction,
                             int $guard,
                              Mu $type,
                             int $mask,
                             @kinds,
                             int $negated
    ) {
        my $junction-qast := $side == 1 ?? $left-qast !! $right-qast;
        my $other-qast    := $side == 1 ?? $right-qast !! $left-qast;
        my int $typed := nqp::not_i(nqp::isnull($type));
        my @eigen;
        my @eigen-binds;
        my @containers;
        my @values;
        my @checks;
        my int $conjunctive;

        # A constant eigenstate rules out the type it is not of and the
        # kinds it is not one of, and the chain needs one of the two left.
        my $constant := -> $value {
            if nqp::isconcrete($value) {
                $typed := 0 unless $typed
                  && nqp::istype($value,$type);
                $mask  := 0 unless $mask
                  && (self.IMPL-JUNCTION-FOLD-KIND(@kinds, $value) +& $mask);
                $typed || $mask
            }
            else {
                0
            }
        };

        if nqp::istype($junction-qast, QAST::WVal) {
            my $value := $junction-qast.value;
            return nqp::null() unless nqp::isconcrete($value)
                && nqp::eqaddr($value.WHAT, $Junction);
            my str $junction-type := nqp::getattr($value, $Junction, '$!type');

            return nqp::null
              unless $junction-type eq 'any' || $junction-type eq 'all';
            $conjunctive := $junction-type eq 'all';

            my $states := nqp::getattr($value,$Junction,'$!eigenstates');
            my int $n := nqp::elems($states);
            return nqp::null() if $n < 2;
            my int $i := -1;
            while ++$i < $n {
                my $state := nqp::atpos($states, $i);
                return nqp::null() unless $constant($state);
                $context.ensure-sc($state);
                nqp::push(@eigen, QAST::WVal.new( :value($state) ));
            }
        }
        elsif nqp::istype($junction-qast, QAST::Op)
            && ($junction-qast.op eq 'call' || $junction-qast.op eq 'callstatic')
            && ($junction-qast.name eq '&infix:<|>' || $junction-qast.name eq '&infix:<&>') {
            $conjunctive := $junction-qast.name eq '&infix:<&>';
            my int $n := $junction-qast.elems;
            return nqp::null() if $n < 2;
            my int $i := -1;
            while ++$i < $n {
                my $child := nqp::atpos($junction-qast.list, $i);
                return nqp::null if $child.named || $child.flat;

                # Each eigenstate expression evaluates in source order into
                # a local, and its value is read once they all have, as
                # building the junction does. A constant stays inline.
                my $const := nqp::istype($child, QAST::Want)
                    ?? $child[0] !! $child;
                if nqp::istype($const, QAST::WVal) {
                    return nqp::null() unless $constant($const.value);
                    nqp::push(@eigen, $child);
                    nqp::push(@containers, QAST::WVal.new( :value($const.value) ));
                    nqp::push(@values, QAST::WVal.new( :value($const.value) ));
                }
                else {
                    my str $container := QAST::Node.unique('junction_eigenstate');
                    my str $value := QAST::Node.unique('junction_eigenvalue');
                    nqp::push(@eigen-binds, QAST::Op.new( :op<bind>,
                        QAST::Var.new( :name($container), :scope<local>, :decl<var> ),
                        $child));
                    nqp::push(@eigen, QAST::Var.new( :name($value), :scope<local> ));
                    nqp::push(@containers, QAST::Var.new( :name($container), :scope<local> ));
                    nqp::push(@values, QAST::Var.new( :name($value), :scope<local> ));
                    nqp::push(@checks, [$container, $value]);
                }
            }
        }
        else {
            return nqp::null();
        }

        # A comparison of an eigenstate, or the junction, against the other
        # operand's local, with the two in their source order.
        my $compare := -> $junction-side, str $local {
            my $operand := QAST::Var.new( :name($local), :scope<local> );
            $side == 1
                ?? QAST::Op.new( :op($chain-op), :name($chain-name),
                    $junction-side, $operand )
                !! QAST::Op.new( :op($chain-op), :name($chain-name),
                    $operand, $junction-side )
        };

        my str $tmp := QAST::Node.unique('junction_unfold');
        my str $chained := $guard ?? QAST::Node.unique('junction_unfold_value') !! $tmp;
        # A negated comparison negates the collapsed junction, so its chain
        # joins the other way round.
        my str $joiner := ($negated ?? !$conjunctive !! $conjunctive) ?? 'if' !! 'unless';
        my $result := nqp::null();
        my int $i := nqp::elems(@eigen);
        while --$i >= 0 {
            my $cmp := $compare(nqp::atpos(@eigen, $i), $chained);
            $result := nqp::isnull($result)
                ?? $cmp
                !! QAST::Op.new( :op($joiner), $cmp, $result );
        }

        my $stmts := QAST::Stmts.new();
        my $bind-other := QAST::Op.new( :op<bind>,
            QAST::Var.new( :name($tmp), :scope<local>, :decl<var> ),
            $other-qast);
        $stmts.push($bind-other) if $side == 2;
        for @eigen-binds {
            $stmts.push($_);
        }

        # The chain runs when every value it compares is a concrete one of
        # the type, or failing that when every one is an exact kind of the
        # mix. Anything else takes the plain comparison against the junction.
        if $guard || nqp::elems(@checks) {
            $context.ensure-sc($type) if $typed;
            my int $first := $typed ?? 1 !! 2;
            my int $second := $typed && $mask ?? 2 !! 0;
            my $junction := -> @args {
                if nqp::istype($junction-qast, QAST::WVal) {
                    QAST::WVal.new( :value($junction-qast.value) )
                }
                else {
                    my $call := QAST::Op.new( :op($junction-qast.op),
                        :name($junction-qast.name) );
                    for @args {
                        $call.push($_);
                    }
                    $call
                }
            };
            my $plain := -> @args { $compare($junction(@args), $tmp) };
            my $read := -> str $local, int $level {
                $level == 1
                  ?? QAST::Op.new(:op<dispatch>,
                       QAST::SVal.new(:value<raku-concrete-value-of>),
                       QAST::Var.new(:name($local), :scope<local> ),
                       QAST::WVal.new(:value($type))
                     )
                  !! QAST::Op.new(:op<dispatch>,
                       QAST::SVal.new(:value<raku-core-value-of>),
                       QAST::Var.new(:name($local), :scope<local>),
                       QAST::IVal.new(:value($mask))
                     )
            };

            # Whether the value read from a local at a level is missing,
            # binding what was read. The first level declares the value local.
            my $missing := -> str $from, str $to, int $level {
                my $target := QAST::Var.new(:name($to), :scope<local>);
                $target.decl('var') if $level == $first;

                QAST::Op.new(:op<isnull>,
                  QAST::Op.new(:op<bind>, $target, $read($from, $level))
                )
            };

            my $either := -> $a, $b {
                nqp::isnull($a)
                  ?? $b
                  !! nqp::isnull($b)
                  ?? $a
                    !! QAST::Op.new(:op<unless>, $a, $b)
            };

            my $eigen-missing := -> int $level, int $from-values {
                my $cond := nqp::null;
                for @checks {
                    $cond := $either(
                      $cond,
                      $missing($from-values ?? $_[1] !! $_[0], $_[1], $level)
                    );
                }
                $cond
            };

            my $other-missing := -> int $level, int $from-value {
                $guard
                  ?? $missing($from-value ?? $chained !! $tmp, $chained, $level)
                  !! nqp::null
            };

            my $local := -> str $name {
                QAST::Var.new(:$name, :scope<local>)
            };

            my $int-local := -> str $name {
                QAST::Var.new(:$name, :scope<local>, :decl<var>, :returns(int))
            };

            if !$second {
                my $eigen := $eigen-missing($first, 0);
                my $other := $other-missing($first, 0);
                if $side == 1 && !nqp::isnull($eigen) {
                    # A junction on the left is built before the right operand
                    # evaluates. When an eigenstate rules out the chain, the
                    # junction is built there and compared after that operand.
                    my str $built := QAST::Node.unique('junction_built');
                    $stmts.push(
                      QAST::Op.new(:op<bind>,
                        QAST::Var.new(:name($built), :scope<local>, :decl<var>),
                        QAST::Op.new(:op<if>,
                          $eigen,
                          $junction(@containers),
                          QAST::Op.new(:op<null>)
                        )
                      )
                    );
                    $result := QAST::Op.new(:op<if>,
                      $other,
                      $plain(@values),
                      $result
                    ) unless nqp::isnull($other);

                    $result := QAST::Op.new(:op<if>,
                      QAST::Op.new(:op<isnull>, $local($built)),
                      $result,
                      $compare($local($built), $tmp)
                    );
                }
                else {
                    $result := QAST::Op.new(:op<if>,
                      $either($eigen, $other),
                      $plain(@containers),
                      $result
                    );
                }
            }

            # Every operand has evaluated, so a value the type rules out
            # is read again for the kinds.
            elsif $side == 2 || !nqp::elems(@checks) {
                my $first-missing := $either(
                  $eigen-missing(1, 0), $other-missing(1, 0)
                );
                my $second-missing :=
                  $either($eigen-missing(2, 0), $other-missing(2, 0)
                );
                my $chain-ok := QAST::Op.new(:op<if>,
                  $first-missing,
                  QAST::Op.new(:op<not_i>, $second-missing),
                  QAST::IVal.new(:value(1))
                );
                $result := QAST::Op.new(:op<if>,
                  $chain-ok,
                  $result,
                  $plain(@containers)
                );
            }

            # A junction on the left is built before the right operand
            # evaluates, so its eigenstates are checked at both levels
            # there, and a junction they rule out is built there too.
            else {
                my str $first-missed  := QAST::Node.unique('junction_missing');
                my str $second-missed := QAST::Node.unique('junction_missing');
                my str $built         := QAST::Node.unique('junction_built');

                $stmts.push(
                  QAST::Op.new(:op<bind>,
                    $int-local($first-missed),
                    $eigen-missing(1, 0)
                  )
                );
                $stmts.push(
                  QAST::Op.new(:op<bind>,
                    $int-local($second-missed),
                    QAST::Op.new(:op<if>,
                      $local($first-missed),
                      $eigen-missing(2, 0),
                      QAST::IVal.new
                    )
                  )
                );
                $stmts.push(
                  QAST::Op.new(:op<bind>,
                    QAST::Var.new(:name($built), :scope<local>, :decl<var>),
                    QAST::Op.new(:op<if>,
                      QAST::Op.new(:op<bitand_i>,
                        $local($first-missed),
                        $local($second-missed)
                      ),
                      $junction(@containers),
                      QAST::Op.new(:op<null>)
                    )
                  )
                );

                my $first-missing := $local($first-missed);
                my $eigen-second := QAST::Op.new(:op<if>,
                  $local($first-missed),
                  $local($second-missed),
                  $eigen-missing(2, 1)
                );
                my $other-second := nqp::null;

                if $guard {
                    my str $other-missed :=
                      QAST::Node.unique('junction_missing');
                    $first-missing := QAST::Op.new(:op<bitor_i>,
                      $first-missing,
                      QAST::Op.new(:op<bind>,
                        $int-local($other-missed),
                        $other-missing(1, 0)
                      )
                    );
                    $other-second := QAST::Op.new(:op<if>,
                      $local($other-missed),
                      $other-missing(2, 0),
                      $other-missing(2, 1)
                    );
                }

                my $chain-ok := QAST::Op.new(:op<if>,
                  $first-missing,
                  QAST::Op.new(:op<not_i>,
                    $either($eigen-second, $other-second)
                  ),
                  QAST::IVal.new(:value(1))
                );

                $result := QAST::Op.new(:op<if>,
                  $chain-ok,
                  $result,
                  QAST::Op.new(:op<if>,
                    QAST::Op.new(:op<isnull>, $local($built)),
                    $plain(@values),
                    $compare($local($built), $tmp)
                  )
                );
            }
        }

        $stmts.push($bind-other) if $side == 1;
        $stmts.push($result);
        $stmts
    }

    # A junction of type objects a node reduces to, or null: either a
    # compile-time concrete any or all Junction whose eigenstates are all
    # reducible type matchers, or a core | or & construction over such
    # types, evaluated to the junction it builds. Returns the junction
    # value, whether it is conjunctive, and the types.
    method IMPL-JUNCTION-OF-TYPES(RakuAST::Resolver $resolver, Mu $node) {
        CATCH { return nqp::null }

        my $Junction := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
        return nqp::null() if nqp::isnull($Junction);

        my @types;
        my int $all;
        my $junction;

        if $node.has-compile-time-value {
            # The checks replace evaluating the node.
            $junction := self.IMPL-TRUSTED-COMPILE-TIME-VALUE($node);
            return nqp::null if nqp::isnull($junction);

            return nqp::null unless nqp::isconcrete($junction)
              && nqp::eqaddr($junction.WHAT,$Junction);
            my str $jtype := nqp::getattr($junction, $Junction, '$!type');
            return nqp::null unless $jtype eq 'any' || $jtype eq 'all';
            $all := $jtype eq 'all';

            my $states := nqp::getattr($junction,$Junction,'$!eigenstates');
            my int $n := nqp::elems($states);
            return nqp::null() if $n < 2;

            my int $i := -1;
            while ++$i < $n {
                my $state := nqp::atpos($states, $i);
                return nqp::null if nqp::isconcrete($state);

                my $how := $state.HOW;
                return nqp::null unless nqp::can($how,'archetypes')
                  && !$how.archetypes($state).generic;

                my $accepts := nqp::tryfindmethod($state,'ACCEPTS');
                nqp::isconcrete($accepts)
                  && nqp::can($accepts,'IS-SETTING-ONLY')
                  && nqp::istrue($accepts.IS-SETTING-ONLY(
                      nqp::const::SIG_ELEM_DEFINED_ONLY)
                     )
                  ?? nqp::push(@types,$state)
                  !! (return nqp::null);
            }
        }
        else {
            my $constructor;
            my $operands;
            if nqp::istype($node,RakuAST::ApplyListInfix) {
                $constructor := $node.infix;
                $operands := $node.IMPL-UNWRAP-LIST($node.operands);
            }
            elsif nqp::istype($node,RakuAST::ApplyInfix) {
                $constructor := $node.infix;
                $operands := [$node.left, $node.right];
            }
            else {
                return nqp::null;
            }

            return nqp::null() unless nqp::istype($constructor,RakuAST::Infix)
              && ((my str $op := $constructor.operator) eq '|' || $op eq '&')
              && nqp::elems($operands) >= 2
              && self.IMPL-OPERATOR-IS-CORE($resolver, $constructor);

            $all := $op eq '&';
            for $operands {
                nqp::isnull(my $type := self.IMPL-TYPEMATCH-MATCHER-TYPE($_))
                  ?? (return nqp::null)
                  !! nqp::push(@types,$type);
            }
            # The junction a topic that turns out to be a concrete
            # Junction falls back to matching against.
            my $routine := $constructor.resolved-value;
            return nqp::null() unless nqp::isconcrete($routine);

            my @args;
            for @types {
                nqp::push(@args,$_);
            }
            $junction := $routine(|@args);
        }
        [$junction, $all, @types]
    }

    # Mark a parameter whose where constraint is a junction of type
    # objects for an inline type check per eigenstate: the constraint
    # closure's ACCEPTS comes down to asking whether the argument is any,
    # or all, of the types. Only a parameter whose declared type keeps a
    # Junction argument autothreading qualifies, so the constraint never
    # sees a junction itself.
    method IMPL-MARK-PARAM-WHERE-JUNCTION(
      RakuAST::Resolver $resolver,
                     Mu $expr
    ) {
        CATCH { return Nil }

        return Nil if $resolver.IMPL-AHEAD-OF-UNIT-WALK;
        return Nil unless nqp::istype($expr, RakuAST::Parameter);

        # Only a constraint that is smartmatched rather than called can be
        # a junction of types
        my $written := $expr.where;
        return Nil unless nqp::isconcrete($written)
          && nqp::not_i(nqp::istype($written,RakuAST::Code))
          && !$written.IMPL-PRIMED;
        return Nil if self.IMPL-IN-SOFT-SCOPE($resolver);

        my $Junction := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
        return Nil if nqp::isnull($Junction);

        # A nominal type a Junction argument could bind to means the
        # constraint itself can see a junction, and a block parameter's
        # implicit Mu is such a type, so the meta-object's word is the
        # one that counts.
        my $nominal := nqp::getattr($expr.meta-object,Parameter,'$!type');
        return Nil if nqp::istype($Junction,nqp::decont($nominal));

        my $data := self.IMPL-JUNCTION-OF-TYPES($resolver, $written);
        $expr.IMPL-SET-WHERE-JUNCTION($data[2], $data[1])
          unless nqp::isnull($data);
        Nil
    }

    # The pieces a compile-time Pair matcher's smartmatch reduces to, or
    # null: the Pair, the method its key names, the Bool its value wants
    # back, and the types the emission guards with. Only a Pair whose
    # ACCEPTS no user candidate can intercept qualifies, and whose key
    # and boolified value are decided at compile time.
    method IMPL-PAIRMATCH-DATA(RakuAST::Resolver $resolver, Mu $matcher) {
        CATCH { return nqp::null }

        # The reduction replaces evaluating the matcher.
        my $pair := self.IMPL-TRUSTED-COMPILE-TIME-VALUE($matcher);
        return nqp::null if nqp::isnull($pair);

        my $Pair  := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Pair');
        my $Assoc := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Associative');
        return nqp::null if nqp::isnull($Pair) || nqp::isnull($Assoc);

        return nqp::null() unless nqp::isconcrete($pair)
          && nqp::eqaddr($pair.WHAT,$Pair);

        # A thunk claims its code object rather than its result, and a
        # mutable key or value can change before the match runs. A core
        # type object and a block written as the value have a fixed truth.
        my $value := nqp::getattr($pair, $Pair, '$!value');
        return nqp::null
          unless self.IMPL-IMMUTABLE-VALUE(
                   $resolver, nqp::getattr($pair,$Pair,'$!key')
        ) && (self.IMPL-IMMUTABLE-VALUE($resolver, $value)
                || !nqp::iscont($value) && !nqp::isconcrete($value)
                    && self.IMPL-CORE-VALUE-TYPE($resolver, $value.WHAT)
                || self.IMPL-BLOCK-VALUED-COLONPAIR($matcher)
             );

        my $accepts := nqp::tryfindmethod($Pair,'ACCEPTS');
        return nqp::null unless nqp::isconcrete($accepts)
          && nqp::can($accepts,'IS-SETTING-ONLY')  # XXX huh??
          && nqp::istrue($accepts.IS-SETTING-ONLY(
               nqp::const::SIG_ELEM_UNDEFINED_ONLY)
             );

        nqp::isconcrete(my $expected := $pair.value.Bool)
          ?? [$pair, $pair.key.Str, $expected, $Pair, $Assoc]
          !! nqp::null
    }

    # A smartmatch against a compile-time Pair asks the topic the method
    # the key names. Mark the reduced form for code generation.
    method IMPL-COLLAPSE-PAIRMATCH(RakuAST::Resolver $resolver, Mu $expr) {
        CATCH { return $expr }

        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;
        return $expr unless nqp::istype($expr, RakuAST::ApplyInfix);

        my $infix := $expr.infix;
        return $expr unless nqp::istype($infix,RakuAST::Infix)
          && $infix.is-resolved
          && $infix.IMPL-IS-SMARTMATCHER;

        my $left := $expr.left;
        return $expr if nqp::istype($left,RakuAST::ApplyInfix)
            && nqp::istype($left.infix, RakuAST::Infixish)
            && $left.infix.properties.chain;

        return $expr if nqp::istype(self,RakuAST::ApplyInfix)
            && nqp::istype(self.infix, RakuAST::Infixish)
            && self.infix.properties.chain
            && nqp::eqaddr(self.left, $expr);

        return $expr unless self.IMPL-OPERATOR-IS-CORE($resolver, $infix);
        return $expr if self.IMPL-IN-SOFT-SCOPE($resolver);
        return $expr if nqp::objprimspec($left.return-type);

        my $data := self.IMPL-PAIRMATCH-DATA($resolver, $expr.right);
        $infix.IMPL-SET-PAIRMATCH($data) unless nqp::isnull($data);

        $expr
    }

    # A reduced Pair match: the topic, bound to a local, answers the
    # method the Pair's key names, and matches when the boolified answer
    # is the Pair's boolified value. The reduction holds only for the
    # method-asking ACCEPTS candidate, so an Associative or Pair topic
    # takes the full match, whose candidates mean something else, and so
    # does a topic without the method, whose failure explains itself
    # better than a dispatch error would. A Junction topic autothreads in
    # the method dispatch just as it would in the ACCEPTS one.
    method IMPL-PAIRMATCH-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $topic-qast,
                              Mu @data,
                             int $negated
    ) {
        $context.ensure-sc(my $pair     := nqp::atpos(@data,0));
        $context.ensure-sc(my $expected := nqp::atpos(@data,2));
        $context.ensure-sc(my $Pair     := nqp::atpos(@data,3));
        $context.ensure-sc(my $Assoc    := nqp::atpos(@data,4));

        my str $meth := nqp::atpos(@data,1);
        my str $name := QAST::Node.unique('pairmatch_topic');
        my $topic    := QAST::Var.new(:$name, :scope<local>);

        my $eligible := QAST::Op.new(:op<if>,
          QAST::Op.new(:op<can>,
            $topic,
            QAST::SVal.new(:value($meth))
          ),
          QAST::Op.new(:op<if>,
            QAST::Op.new(:op<istype>,
              $topic,
              QAST::WVal.new(:value($Assoc))
            ),
            QAST::IVal.new,
            QAST::Op.new(:op<not_i>,
              QAST::Op.new(:op<istype>,
                $topic,
                QAST::WVal.new(:value($Pair))
              )
            )
          ),
          QAST::IVal.new
        );

        my $answer := QAST::Op.new(:op<eqaddr>,
          QAST::Op.new(:op<decont>,
            QAST::Op.new(:op<callmethod>, :name<Bool>,
              QAST::Op.new(:op<callmethod>, :name($meth),
                $topic
              )
            )
          ),
          QAST::WVal.new(:value($expected))
        );

        $answer := QAST::Op.new(:op<not_i>, $answer) if $negated;

        my $fallback := QAST::Op.new(:op<callmethod>,
          :name($negated ?? 'not' !! 'Bool'),
          QAST::Op.new(:op<callmethod>, :name<ACCEPTS>,
            QAST::WVal.new(:value($pair)),
            $topic
          )
        );

        QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            $topic-qast
          ),
          QAST::Op.new(:op<if>,
            $eligible,
            QAST::Op.new(:op<hllbool>, $answer),
            $fallback
          )
        )
    }

    # A decided smartmatch replaces the node with its answer, except in an
    # argument position: there the offering parent is the argument list,
    # which cannot tell a chain operand from any other argument, and a
    # replaced chain link would no longer take part in the chain op
    # protocol. In an argument position the answer is recorded on the
    # operator instead, code generation emits it as the constant, and an
    # enclosing chain can still withdraw it.
    method IMPL-SMARTMATCH-FOLD-RESULT(Mu $expr, Mu $value) {
        if nqp::istype(self,RakuAST::ArgList) {
            $expr.infix.IMPL-SET-SMARTMATCH-FOLD($value);
            $expr
        }
        else {
            RakuAST::Literal.from-value($value)
        }
    }

    # Whether a statement unconditionally leaves the surrounding code, so
    # nothing after it in its statement list can run. Only the setting's
    # return, return-rw, and exit qualify: their control transfer cannot
    # be resumed into the following statements. A thrown exception can,
    # since a handler's resume continues right after the throw, so die
    # and its relatives do not qualify, and neither do the loop controls,
    # whose control exceptions a CONTROL block can resume the same way.
    method IMPL-STATEMENT-TERMINATES(RakuAST::Resolver $resolver, Mu $stmt) {
        nqp::istype($stmt, RakuAST::Statement::Expression)
          && !(nqp::isconcrete($stmt.condition-modifier)
                || nqp::isconcrete($stmt.loop-modifier)
              )
          && nqp::istype((my $expr := $stmt.expression),RakuAST::Call::Name)
          && $expr.is-resolved
          && nqp::istype(
               $expr.resolution,
               RakuAST::Declaration::External::Setting
             )
          && $expr.name.is-identifier
          && (my str $name := $expr.name.canonicalize)
          && ($name eq 'return' || $name eq 'return-rw' || $name eq 'exit')
    }

    # Statements following one that unconditionally leaves never run, so
    # they are dropped from the list, each on its own: one that declares
    # stays, since its lexical is visible regardless, and so does a
    # phaser statement, whose begin-time registration outlives its
    # position but whose spot in the list is left alone all the same.
    method IMPL-DROP-UNREACHABLE(RakuAST::Resolver $resolver, Mu $expr) {
        CATCH { return Nil }

        if nqp::not_i($resolver.IMPL-AHEAD-OF-UNIT-WALK)
          && nqp::istype(self,RakuAST::StatementList)
          && self.IMPL-STATEMENT-TERMINATES($resolver, $expr) {
            self.IMPL-DROP-UNREACHABLE-IN(
              self.IMPL-UNWRAP-LIST(self.statements), $expr
            );
            self.IMPL-DROP-UNREACHABLE-IN(
              self.code-statements, $expr
            );
        }
        Nil
    }

    method IMPL-DROP-UNREACHABLE-IN(Mu $statements, Mu $expr) {
        my int $n := nqp::elems($statements);
        my int $i := -1;
        nqp::until(
          nqp::iseq_i(++$i,$n)
            || nqp::eqaddr(nqp::atpos($statements,$i),$expr),
          nqp::null
        );

        return Nil if $i == $n;

        my @kept;
        my int $dropped;
        my int $found := $i;
        while nqp::islt_i(++$i,$n) {
            my $following := nqp::atpos($statements,$i);

            # A phaser's registration, and a CATCH or CONTROL block's
            # installation as the scope's handler, hold wherever the
            # statement sits, so they stay.
            nqp::istype($following,RakuAST::Statement::Catch)
              || nqp::istype($following,RakuAST::Statement::Control)
              || nqp::istype($following,RakuAST::Statement::Expression)
                   && nqp::istype(
                        $following.expression,
                        RakuAST::StatementPrefix::Phaser
                      )
              || nqp::not_i(self.IMPL-DROPPABLE($following))
              ?? nqp::push(@kept,$following)
              !! ($dropped := 1);
        }

        if $dropped {
            nqp::setelems($statements,$found + 1);
            for @kept {  # XXX splice???
                nqp::push($statements,$_);
            }
        }

        Nil
    }

    # A conditional whose condition's truth is known at compile time
    # keeps only the code that could run. The taken branch, a block with
    # a scope of its own, stands as a bare block statement, which the
    # later analysis may flatten into the enclosing frame, and a false
    # condition with no other branch leaves the statement's Empty value.
    # The dropped branches are code the running program could never
    # reach, and a dropped block confines its declarations, but a
    # dropped condition is evaluated code, so every dropped condition
    # must be droppable. A with part tests definedness and topicalizes
    # its value, so only plain if parts collapse.
    method IMPL-COLLAPSE-DEAD-BRANCH(RakuAST::Resolver $resolver, Mu $expr) {
        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;
        CATCH {
            return $expr;
        }
        if nqp::istype($expr, RakuAST::Statement::IfWith) {
            return $expr if nqp::elems(self.IMPL-UNWRAP-LIST($expr.labels));
            return $expr unless $expr.IMPL-QAST-TYPE eq 'if';
            my int $truth := self.IMPL-CONSTANT-TRUTH($resolver, $expr.condition);
            return $expr if $truth < 0
                || !self.IMPL-DROPPABLE($expr.condition);
            if $truth {
                return $expr unless self.IMPL-BRANCH-COLLAPSIBLE($expr.then);
                for $expr.IMPL-UNWRAP-LIST($expr.elsifs) {
                    return $expr unless self.IMPL-DROPPABLE($_.condition)
                        && self.IMPL-NO-FORMED-CODE($_.then);
                }
                return $expr unless self.IMPL-NO-FORMED-CODE($expr.else);
                return self.IMPL-BRANCH-STATEMENT($expr.then);
            }
            return $expr if nqp::elems($expr.IMPL-UNWRAP-LIST($expr.elsifs))
                || !self.IMPL-NO-FORMED-CODE($expr.then);
            my $else := $expr.else;
            if nqp::isconcrete($else) {
                return $expr unless self.IMPL-BRANCH-COLLAPSIBLE($else);
                return self.IMPL-BRANCH-STATEMENT($else);
            }
            return self.IMPL-EMPTY-STATEMENT($resolver, $expr);
        }
        elsif nqp::istype($expr, RakuAST::Statement::Unless) {
            return $expr if nqp::elems(self.IMPL-UNWRAP-LIST($expr.labels));
            my int $truth := self.IMPL-CONSTANT-TRUTH($resolver, $expr.condition);
            return $expr if $truth < 0
                || !self.IMPL-DROPPABLE($expr.condition);
            unless $truth {
                return $expr unless self.IMPL-BRANCH-COLLAPSIBLE($expr.body);
                return self.IMPL-BRANCH-STATEMENT($expr.body);
            }
            return $expr unless self.IMPL-NO-FORMED-CODE($expr.body);
            return self.IMPL-EMPTY-STATEMENT($resolver, $expr);
        }
        elsif nqp::istype($expr, RakuAST::Statement::Expression) {
            return $expr if nqp::isconcrete($expr.loop-modifier)
                || nqp::elems(self.IMPL-UNWRAP-LIST($expr.labels));
            # A block statement under a condition modifier is invoked with
            # the condition's value, so the modifier stays.
            return $expr if nqp::istype($expr.expression, RakuAST::Block);
            my $cond := $expr.condition-modifier;
            return $expr unless nqp::isconcrete($cond);
            my int $negated := nqp::istype($cond, RakuAST::StatementModifier::Unless);
            return $expr unless $negated
                || nqp::istype($cond, RakuAST::StatementModifier::If)
                && !nqp::istype($cond, RakuAST::StatementModifier::When);
            my int $truth := self.IMPL-CONSTANT-TRUTH($resolver, $cond.expression);
            return $expr if $truth < 0
                || !self.IMPL-DROPPABLE($cond.expression);
            $truth := nqp::not_i($truth) if $negated;
            if $truth {
                # The statement runs unconditionally; only the test goes.
                $expr.replace-condition-modifier(
                    RakuAST::StatementModifier::Condition);
                return $expr;
            }
            return $expr unless self.IMPL-DROPPABLE($expr.expression);
            return self.IMPL-EMPTY-STATEMENT($resolver, $expr);
        }
        $expr
    }

    # Whether a surviving branch may stand alone: the if and unless
    # statements invoke a branch that takes arguments, a pointy or one
    # with placeholders, with the condition's value, so only a plain
    # parameterless block runs the same on its own.
    method IMPL-BRANCH-COLLAPSIBLE(Mu $block) {
        nqp::eqaddr($block.WHAT, RakuAST::Block)
          && !nqp::isconcrete($block.placeholder-signature)
          && (!nqp::isconcrete($block.signature)
               || nqp::elems($block.IMPL-UNWRAP-LIST(
                    $block.signature.parameters)
                  ) == 0)
    }

    # The taken branch as a statement of its own: a bare block statement
    # runs where it stands and yields its last statement's value, the
    # same way the branch would have.
    method IMPL-BRANCH-STATEMENT(Mu $block) {
        my $statement :=
          RakuAST::Statement::Expression.new(:expression($block));
        $statement.mark-block-statement;
        $statement
    }

    # A statement standing where dropped code stood, evaluating to the
    # Empty a branchless conditional evaluates to.
    method IMPL-EMPTY-STATEMENT(RakuAST::Resolver $resolver, Mu $expr) {
        nqp::isconcrete(
          my $empty := $resolver.resolve-name-constant-in-setting(
            RakuAST::Name.from-identifier('Empty')
          )
        ) ?? RakuAST::Statement::Expression.new(
               :expression(
                 RakuAST::Literal.from-value($empty.compile-time-value)
               )
             )
          !! $expr
    }

    # The links of a longer chain take part in the chain op protocol, so
    # none of them may compile to anything but a chain op, while a chain
    # of one link compiles as a call. The reduced smartmatch marks decide
    # per node and cannot see the enclosing chain, whose own visit comes
    # only after its operands were visited, so the enclosing chain
    # withdraws the smartmatch decision its operand links took. A chain
    # with no operand link is a chain of one link and takes the lone
    # link mark, on the operator beneath any meta-op layers, since a
    # reverse or sequence meta-op emits the operator's own call. The
    # marks sit outside the soft gate, since a lone link's call
    # dispatches the operator as the chain op does, and pins nothing.
    method IMPL-MARK-CHAIN-LINKS(RakuAST::Resolver $resolver, Mu $expr) {
        if nqp::istype($expr,RakuAST::ApplyInfix)
          && nqp::istype($expr.infix,RakuAST::Infixish)
          && $expr.infix.properties.chain {
            my int $lonelink := 1;
            for $expr.left, $expr.right -> $operand {
                if nqp::istype($operand,RakuAST::ApplyInfix)
                  && nqp::istype(
                       (my $infix := $operand.infix),
                       RakuAST::Infixish
                     )
                  && $infix.properties.chain {
                    $lonelink := 0;
                    $infix.IMPL-CLEAR-SMARTMATCH-MARKS
                      if nqp::istype($infix,RakuAST::Infix);
                }
            }
            my $base := $expr.infix;
            nqp::while(
              nqp::istype($base,RakuAST::MetaInfix),
              $base := $base.infix
            );

            $base.IMPL-SET-LONE-LINK($lonelink)
              if nqp::istype($base,RakuAST::Infix);
        }
        Nil
    }

    # The compile-time type object a matcher node reduces to a type check
    # against, or null when it is anything else: the matcher must carry a
    # compile-time type-object value, non-generic, whose ACCEPTS no user
    # candidate can intercept. The check replaces evaluating the matcher,
    # so the value comes from IMPL-TRUSTED-COMPILE-TIME-VALUE.
    method IMPL-TYPEMATCH-MATCHER-TYPE(Mu $matcher) {
        CATCH { return nqp::null }

        my $type := self.IMPL-TRUSTED-COMPILE-TIME-VALUE($matcher);
        return nqp::null if nqp::isnull($type) || nqp::isconcrete($type);

        my $how := $type.HOW;
        return nqp::null unless nqp::can($how,'archetypes');
        return nqp::null if $how.archetypes($type).generic;

        nqp::isconcrete(my $accepts := nqp::tryfindmethod($type, 'ACCEPTS'))
          && nqp::can($accepts,'IS-SETTING-ONLY')
          && nqp::istrue($accepts.IS-SETTING-ONLY(
               nqp::const::SIG_ELEM_DEFINED_ONLY)
             )
          ?? $type
          !! nqp::null
    }

    # Mark a when statement, or when statement modifier, whose matcher is
    # a compile-time type object for reduction to a type check on the
    # topic. A when only ever tests plain truth of its match, so the
    # check feeds the branch directly, with the same runtime guard a
    # reduced smartmatch takes for a topic that turns out to be a
    # concrete Junction.
    method IMPL-MARK-WHEN-TYPEMATCH(RakuAST::Resolver $resolver, Mu $expr) {
        CATCH { return Nil }

        return Nil if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        my $when := nqp::istype($expr,RakuAST::Statement::When)
          ?? $expr
          !! nqp::istype($expr,RakuAST::Statement::Expression)
               && nqp::isconcrete(my $cond := $expr.condition-modifier)
               && nqp::istype($cond,RakuAST::StatementModifier::When)
            ?? $cond
            !! (return Nil);

        my $matcher := nqp::istype($when,RakuAST::Statement::When)
          ?? $when.condition
          !! $when.expression;

        if nqp::isnull(my $type := self.IMPL-TYPEMATCH-MATCHER-TYPE($matcher)) {
            if nqp::istype($matcher,RakuAST::Literal) {
                my $data := self.IMPL-LITMATCH-DATA($resolver, $matcher);
                $when.IMPL-SET-LITMATCH($data) unless nqp::isnull($data);
            }
            elsif nqp::istype($matcher,RakuAST::ColonPair) {
                my $data := self.IMPL-PAIRMATCH-DATA($resolver, $matcher);
                $when.IMPL-SET-PAIRMATCH($data) unless nqp::isnull($data);
            }
            else {
                my $data := self.IMPL-JUNCTION-OF-TYPES($resolver, $matcher);
                unless nqp::isnull($data) {
                    my $Junction :=
                      self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
                    $when.IMPL-SET-JUNCTION-TYPEMATCH($data, $Junction)
                      unless nqp::isnull($Junction);
                }
            }
        }
        else {
            my $Junction :=
              self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
            $when.IMPL-SET-TYPEMATCH(
              $type,
              nqp::istype($type,$Junction) ?? nqp::null !! $Junction
            ) unless nqp::isnull($Junction);
        }
        Nil
    }

    # A when construct's reduced condition: the topic, bound to a local so
    # the guard and the check evaluate it once, tested with a plain istype
    # the branch reads directly. A topic that turns out to be a concrete
    # Junction autothreads over the matcher's ACCEPTS instead, as the full
    # match would.
    method IMPL-WHEN-TYPEMATCH-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $topic-qast,
                              Mu $type,
                              Mu $junction
    ) {
        $context.ensure-sc($type);

        my str $name := QAST::Node.unique('when_topic');
        my $topic    := QAST::Var.new(:$name, :scope<local>);
        my $check    := QAST::Op.new(:op<istype>,
          $topic,
          QAST::WVal.new(:value($type))
        );

        unless nqp::isnull($junction) {
            $context.ensure-sc($junction);
            $context.ensure-sc(my $negate-value := nqp::hllboolfor(0,'Raku'));

            $check := QAST::Op.new(:op<if>,
              QAST::Op.new(:op<if>,
                QAST::Op.new(:op<istype>,
                  $topic,
                  QAST::WVal.new(:value($junction))
                ),
                QAST::Op.new(:op<isconcrete>, $topic)
              ),
              QAST::Op.new(:op<callmethod>, :name<BOOLIFY-ACCEPTS>,
                $topic,
                QAST::WVal.new(:value($type)),
                QAST::WVal.new(:value($negate-value))
              ),
              $check
            );
        }

        QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            $topic-qast
          ),
          $check
        )
    }

    method IMPL-COLLAPSE-TYPEMATCH(RakuAST::Resolver $resolver, Mu $expr) {
        # The checks introspect meta-objects the walk has no say over, so a
        # surprise from an unusual one declines rather than breaks the build.
        CATCH { return $expr }

        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        # A lone application of the smartmatch operator.
        return $expr unless nqp::istype($expr, RakuAST::ApplyInfix);
        my $infix := $expr.infix;
        return $expr unless nqp::istype($infix, RakuAST::Infix)
            && $infix.is-resolved;
        my str $op := $infix.operator;
        my int $negated := $op eq '!~~';
        return $expr unless $negated || $op eq '~~';
        my $left := $expr.left;
        return $expr if nqp::istype($left, RakuAST::ApplyInfix)
            && nqp::istype($left.infix, RakuAST::Infixish)
            && $left.infix.properties.chain;
        return $expr if nqp::istype(self, RakuAST::ApplyInfix)
            && nqp::istype(self.infix, RakuAST::Infixish)
            && self.infix.properties.chain
            && nqp::eqaddr(self.left, $expr);

        # A matcher that reduces to a compile-time type check.
        my $right := $expr.right;
        my $type := self.IMPL-TYPEMATCH-MATCHER-TYPE($right);
        return $expr if nqp::isnull($type);
        my $how := $type.HOW;
        my $archetypes := $how.archetypes($type);

        my $Junction := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Junction');
        my $Bool     := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Bool');
        return $expr if nqp::isnull($Junction) || nqp::isnull($Bool);

        return $expr unless self.IMPL-OPERATOR-IS-CORE($resolver, $infix);
        return $expr if self.IMPL-IN-SOFT-SCOPE($resolver);

        # A native topic would need boxing the plain call already provides.
        return $expr if nqp::objprimspec($left.return-type);

        # A topic known to be a concrete Junction keeps the full smartmatch.
        my int $left-known := $left.has-compile-time-value;
        my $left-value;
        if $left-known {
            $left-value := $left.maybe-compile-time-value;
            return $expr if nqp::isconcrete($left-value)
                && nqp::istype($left-value, $Junction);
        }

        my int $is-subset := $archetypes.nominalizable
            && nqp::can($how, 'wrappee-lookup')
            && !nqp::isnull($how.wrappee-lookup($type, :subset));

        # A known topic decides the match now, unless a subset's refinement
        # would need to run. The topic must be a foldable operand, the same
        # bound constant folding uses: a name lookup may claim a compile-time
        # value that differs from what evaluating it produces, so only a
        # literal-like topic is trusted.
        if $left-known && !$is-subset
            && self.IMPL-FOLDABLE-OPERAND($left)
            && nqp::can($left-value.HOW, 'archetypes')
            && !$left-value.HOW.archetypes($left-value).generic
            && self.IMPL-DROPPABLE($left) {
            my int $matches := nqp::istype($left-value, $type);
            $matches := nqp::not_i($matches) if $negated;
            return self.IMPL-SMARTMATCH-FOLD-RESULT($expr,
                nqp::hllboolfor($matches, 'Raku'));
        }

        # A topic variable whose declared type already guarantees the match
        # decides it now: every value the container can hold passes the
        # check, and a declared type a Junction cannot satisfy rules out
        # autothreading, while a matcher wide enough to admit a Junction
        # does not autothread over one either. A failed guarantee proves
        # nothing about the runtime value, so only success folds, and a
        # subset's refinement must still run. A declared type is itself an
        # undefined type object, so a match against a definite or coercion
        # type proves nothing either.
        if !$is-subset && !$archetypes.definite && !$archetypes.coercive
            && nqp::istype($left, RakuAST::Var::Lexical) && $left.is-resolved {
            my $topic-type := $left.return-type;
            my $resolution := $left.resolution;
            if $topic-type =:= Mu
                && nqp::istype($resolution, RakuAST::ParameterTarget::Var)
                && nqp::isconcrete($resolution.declaration) {
                try $topic-type := $resolution.declaration.return-type;
            }
            my int $guaranteed;
            try $guaranteed := nqp::can($topic-type.HOW, 'archetypes')
                && !$topic-type.HOW.archetypes($topic-type).generic
                && nqp::istype($topic-type, $type);
            return self.IMPL-SMARTMATCH-FOLD-RESULT($expr,
                nqp::hllboolfor($negated ?? 0 !! 1, 'Raku'))
                if $guaranteed;
        }

        # Mark for code generation; the matcher being a Junction needs no
        # runtime guard.
        $infix.IMPL-SET-TYPEMATCH($type,
            nqp::istype($type, $Junction) ?? nqp::null() !! $Junction);
        $expr
    }

    # A slice of a plain variable by literal integer indexes becomes the
    # list of the AT-POS calls those indexes dispatch to, dropping the
    # postcircumfix call and the index list it builds. Only a value use
    # qualifies: as an assignment target the postcircumfix can extend the
    # array for an index past the end, where AT-POS cannot, so a slice that
    # is the left operand of any parent keeps the call. The comma and the
    # postcircumfix operator must be the core ones in the node's scope.
    method IMPL-UNROLL-SLICE(RakuAST::Resolver $resolver, Mu $expr) {
        CATCH { return $expr }

        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        return $expr unless nqp::istype($expr, RakuAST::ApplyPostfix);
        my $postfix := $expr.postfix;
        return $expr unless nqp::istype($postfix, RakuAST::Postcircumfix::ArrayIndex);
        return $expr if nqp::isconcrete($postfix.assignee);
        return $expr if nqp::elems(self.IMPL-UNWRAP-LIST($postfix.colonpairs));
        return $expr if nqp::can(self, 'left')
            && nqp::eqaddr(self.left, $expr);
        my $operand := $expr.operand;
        return $expr unless nqp::istype($operand, RakuAST::Var::Lexical)
            && $operand.is-resolved;

        my $semilist := $postfix.index;
        return $expr unless nqp::istype($semilist, RakuAST::SemiList)
            && $semilist.IMPL-IS-SINGLE-EXPRESSION;
        my $statement := self.IMPL-UNWRAP-LIST($semilist.statements)[0];
        return $expr if nqp::isconcrete($statement.condition-modifier)
            || nqp::isconcrete($statement.loop-modifier);
        my $list := $statement.expression;
        return $expr unless nqp::istype($list, RakuAST::ApplyListInfix)
            && nqp::istype($list.infix, RakuAST::Infix)
            && $list.infix.operator eq ','
            && nqp::elems(nqp::getattr($list, RakuAST::ApplyListInfix, '$!adverbs')) == 0
            && self.IMPL-OPERATOR-IS-CORE($resolver, $list.infix);
        my @indexes := self.IMPL-UNWRAP-LIST($list.operands);
        for @indexes {
            return $expr unless nqp::istype($_, RakuAST::IntLiteral);
        }

        return $expr if self.IMPL-IN-SOFT-SCOPE($resolver);
        my $pc := $resolver.resolve-lexical('&postcircumfix:<[ ]>');
        return $expr unless nqp::isconcrete($pc)
            && nqp::istype($pc, RakuAST::Declaration::External::Setting);
        my $comma := $resolver.resolve-lexical('&infix:<,>');
        return $expr unless nqp::isconcrete($comma)
            && nqp::istype($comma, RakuAST::Declaration::External::Setting);

        my @calls;
        for @indexes {
            nqp::push(
              @calls,
              RakuAST::ApplyPostfix.new(
                operand => $operand,
                postfix => RakuAST::Call::Method.new(
                  name    => RakuAST::Name.from-identifier('AT-POS'),
                  arglist => RakuAST::ArgList.new($_)
                )
              )
            );
        }
        my $comma-op := RakuAST::Infix.new(',');
        $comma-op.set-resolution($comma);
        my $unrolled := RakuAST::ApplyListInfix.new(
            :infix($comma-op), :operands(@calls));
        $unrolled.set-origin($expr.origin) if nqp::isconcrete($expr.origin);
        $unrolled
    }

    # Inline a dot-assignment to an assignment of the method call's result,
    # dropping the dispatcher. The call arrives as a `dispatch:<.=>` callmethod
    # whose first child is the target and whose second is the method name. The
    # method name is kept as that second child, so clearing the op name leaves
    # a plain method call whose result is stored back. A target that is not a
    # plain variable is bound to a temporary so it is evaluated once.
    method IMPL-INLINE-DOT-ASSIGN(Mu $call) {
        my $target := nqp::atpos($call,0);
        $call.name('');
        if nqp::istype($target,QAST::Var) {
            QAST::Op.new(:op<p6store>, $target, $call)
        }
        else {
            my str $name := QAST::Node.unique('dot_assign');
            nqp::bindpos($call,0,QAST::Var.new(:$name, :scope<local>));

            QAST::Stmt.new(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:$name, :scope<local>, :decl<var>),
                $target
              ),
              QAST::Op.new(:op<p6store>,
                QAST::Var.new(:$name, :scope<local>),
                $call
              )
            )
        }
    }

    # True when the `soft` pragma is in effect in the enclosing scope. It keeps
    # routines wrappable, so the lowerings stand down.
    method IMPL-IN-SOFT-SCOPE(RakuAST::Resolver $resolver) {
        $resolver.find-scope-property(-> $scope { $scope.soft })
    }

    # True when the operator resolves to the CORE routine itself, the one
    # the setting binds to the name, and the name still reaches it from
    # the node. An operator bound to a lexical variable has no compile-time
    # value, which declines the lowering. A user `multi` derives its proto
    # from the setting's, so the clone reports the setting's source file
    # and a check by origin takes it for the setting's. While a core
    # setting is itself being compiled there is no setting to compare
    # with, and any resolved operator the name still reaches is core.
    method IMPL-OPERATOR-IS-CORE(RakuAST::Resolver $resolver, Mu $operator) {
        CATCH { return False }

        if $operator.is-resolved
          && nqp::isconcrete(
               my $routine := self.IMPL-DECLARATION-VALUE($operator.resolution)
             ) {
            my str $name :=
              self.IMPL-OPERATOR-LEXICAL-NAME($resolver, $operator);
            unless nqp::getlexdyn('$*COMPILING_CORE_SETTING') {
                my $setting :=
                  $resolver.resolve-lexical-constant-in-setting($name);
                return False unless nqp::isconcrete($setting)
                  && nqp::eqaddr(
                       nqp::decont($routine),
                       nqp::decont($setting.compile-time-value)
                     );
            }
            self.IMPL-DECLARATION-CURRENT(
              $resolver, $name, $operator.resolution
            )
        }
        else {
            False
        }
    }

    # The lexical name an operator node spells from its category and symbol.
    method IMPL-OPERATOR-LEXICAL-NAME(
      RakuAST::Resolver $resolver,
                     Mu $operator
    ) {
        '&'
          ~ $operator.category
          ~ $resolver.IMPL-CANONICALIZE-PAIR($operator.operator)
    }

    # Whether an operator's name still resolves to the routine the operator
    # resolved to at parse time.
    method IMPL-OPERATOR-RESOLUTION-CURRENT(
      RakuAST::Resolver $resolver,
                     Mu $operator
    ) {
        $operator.is-resolved
          && self.IMPL-DECLARATION-CURRENT(
               $resolver,
               self.IMPL-OPERATOR-LEXICAL-NAME($resolver, $operator),
               $operator.resolution
             )
    }

    # Whether a name still resolves, in the scope of the node being
    # offered, to the value of the declaration stored on the node. A
    # lexical declaration is visible to that walk wherever it sits in
    # its block, so a user declaration parsed after the use, which the
    # stored resolution predates, turns the answer off. A name the walk
    # reaches no declaration for keeps the stored resolution. Asking a
    # declaration without a compile-time value throws, and declining
    # keeps the use at runtime.
    method IMPL-DECLARATION-CURRENT(
      RakuAST::Resolver $resolver,
                    str $name,
                     Mu $decl
    ) {
        CATCH { return 0 }

        nqp::isconcrete(my $value := self.IMPL-DECLARATION-VALUE($decl))
          ?? nqp::isconcrete(my $now := $resolver.resolve-lexical($name))
            ?? nqp::isconcrete(
                 my $now-value := self.IMPL-DECLARATION-VALUE($now)
               ) && nqp::eqaddr(nqp::decont($value),nqp::decont($now-value))
            !! 1
          !! 0
    }

    # The compile-time value a declaration offers, or Mu when it has none.
    method IMPL-DECLARATION-VALUE(Mu $decl) {
        nqp::istype($decl, RakuAST::CompileTimeValue)
          ?? $decl.compile-time-value
          !! nqp::can($decl,'maybe-compile-time-value')
            ?? $decl.maybe-compile-time-value
            !! Mu
    }

    # A ternary with a constant condition becomes the branch the condition
    # selects. The branches are expressions, so the value is preserved, and the
    # unselected branch is one the running program would not have evaluated. The
    # condition is removed as well, so it too must be droppable.
    method IMPL-COLLAPSE-TERNARY(RakuAST::Resolver $resolver, Mu $expr) {
        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        return $expr unless nqp::istype($expr, RakuAST::Ternary);
        my int $truth := self.IMPL-CONSTANT-TRUTH($resolver, $expr.condition);
        return $expr if $truth < 0;
        my $keep := $truth ?? $expr.then !! $expr.else;
        my $drop := $truth ?? $expr.else !! $expr.then;
        self.IMPL-DROPPABLE($expr.condition) && self.IMPL-DROPPABLE($drop)
          ?? $keep !! $expr
    }

    # A boolean short-circuit (&& and ||, or their loose forms `and` and `or`)
    # with a constant left operand becomes the side the operator yields: an
    # `and` gives the right side when the left is true and the left otherwise,
    # an `or` the mirror. The dropped side is one the running program would not
    # have evaluated, so its code is removed too. The left's constant truth
    # stands in for the runtime test only when the left is droppable.
    method IMPL-COLLAPSE-SHORT-CIRCUIT(RakuAST::Resolver $resolver, Mu $expr) {
        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        return $expr unless nqp::istype($expr, RakuAST::ApplyInfix);
        my $infix := $expr.infix;
        return $expr
            unless nqp::istype($infix, RakuAST::Infix)
            && $infix.is-resolved && $infix.short-circuit;
        my str $op := $infix.operator;
        my int $is-and := $op eq '&&' || $op eq 'and';
        return $expr unless $is-and || $op eq '||' || $op eq 'or';

        my $left  := $expr.left;
        my $right := $expr.right;
        return $expr unless nqp::isconcrete($left) && nqp::isconcrete($right);

        my int $truth := self.IMPL-CONSTANT-TRUTH($resolver, $left);
        return $expr if $truth < 0;

        my $keep := $is-and
            ?? ($truth ?? $right !! $left)
            !! ($truth ?? $left  !! $right);
        my $drop := $keep =:= $left ?? $right !! $left;
        self.IMPL-DROPPABLE($left) && self.IMPL-DROPPABLE($drop)
          ?? $keep !! $expr
    }

    # Raku truth value of a node, or -1 when it cannot be determined safely.
    # Folding only ever evaluates pure operators on foldable operands, while
    # truthiness has to consider any constant, so this is deliberately narrow:
    # the value must be one IMPL-IMMUTABLE-VALUE accepts, whose .Bool is pure
    # and whose content never changes. Type objects (not concrete) are
    # declined, since a type used here is not the instance the running
    # program would test. Resolving the value types also declines during
    # early bootstrap, before they are available.
    method IMPL-CONSTANT-TRUTH(RakuAST::Resolver $resolver, Mu $expr) {
        # A constant whose .Bool itself throws keeps that throw at runtime,
        # where the program put it, so the collapse declines.
        CATCH { return -1 }

        nqp::isnull(my $value := self.IMPL-TRUSTED-COMPILE-TIME-VALUE($expr))
          || !self.IMPL-IMMUTABLE-VALUE($resolver, $value)
          ?? -1
          !! nqp::istrue($value.Bool)
    }

    # Whether an expression may serve as an operand for compile-time
    # evaluation: a literal, an enumeration value such as True, a quoted
    # string whose value is known at compile time, which is how a plain
    # string literal parses, or a reference to a constant declaration. A
    # stash reference (a name with a trailing ::) is left out: it claims
    # the resolved package as its value where evaluating it produces that
    # package's stash.
    method IMPL-FOLDABLE-OPERAND(Mu $operand) {
        nqp::isconcrete($operand)
          ?? nqp::istype($operand, RakuAST::Literal)
            ?? 1
            !! nqp::istype($operand,RakuAST::QuotedString)
                 || nqp::istype($operand,RakuAST::Term::Enum)
              ?? $operand.has-compile-time-value
              !! nqp::istype($operand,RakuAST::Term::Name)
                ?? $operand.is-resolved
                     && self.IMPL-CONSTANT-RESOLUTION($operand.resolution)
                     && nqp::not_i($operand.name.is-package-lookup)
                !! nqp::istype($operand,RakuAST::Var::Lexical)
                     && $operand.is-resolved
                     && self.IMPL-CONSTANT-RESOLUTION($operand.resolution)
          !! 0
    }

    # Whether a resolution is a genuinely constant declaration, whose
    # compile-time value is the value evaluating a reference to it produces.
    # The compile-time-value protocol alone cannot vouch for that: a plain
    # variable declaration claims a value too, giving its container default.
    # A containerized value is no constant either: an our-scoped variable
    # imports as its Scalar container, whose value a later assignment can
    # replace.
    method IMPL-CONSTANT-RESOLUTION(Mu $decl) {
        (nqp::istype($decl,RakuAST::VarDeclaration::Constant)
          || nqp::istype($decl,RakuAST::VarDeclaration::Implicit::EnumValue)
          || nqp::istype($decl,RakuAST::Declaration::External::Constant)
          || nqp::istype($decl,RakuAST::Declaration::ResolvedConstant))
          && nqp::not_i(nqp::iscont($decl.compile-time-value))
    }

    # Whether a branch can be removed from the tree. The running program would
    # not evaluate a dropped branch, so its runtime code is safe to remove, but
    # a declaration in it has a lexical effect that outlives the branch and must
    # be kept, so a branch containing one is not dropped. The declaration test
    # comes first because a node can be both a declaration and a scope, the way
    # a named sub installs itself in the surrounding scope while its body is a
    # scope of its own. A node that is only a lexical scope confines anything
    # declared inside it, so there is no need to look further down for a
    # declaration.
    # Code compiled ahead of the unit, such as a role method or a BEGIN block,
    # has registered a code object for each block in it, and the unit must
    # still emit every one of them, so a branch holding such code is kept.
    method IMPL-DROPPABLE(Mu $node) {
        if nqp::isconcrete($node) {
            if nqp::istype($node, RakuAST::Declaration)
              || (nqp::istype($node,RakuAST::Code)
                   && $node.IMPL-HAS-QAST-BLOCK
                 ) {
                0
            }
            elsif nqp::istype($node, RakuAST::LexicalScope) {
                self.IMPL-NO-FORMED-CODE($node)
            }
            else {
                my int $droppable := 1;
                $node.visit-children(-> $child {
                    $droppable := 0
                      unless $droppable && self.IMPL-DROPPABLE($child);
                });
                $droppable
            }
        }
        else {
            1
        }
    }

    # The compile time value of a node, which evaluating the node gives or
    # clones, or null when it has none or may give something else, as a
    # container declaration, an enum declaration and a statement prefix do.
    method IMPL-EVALUATED-VALUE(Mu $node) {
        $node.has-compile-time-value
          && self.IMPL-GIVES-COMPILE-TIME-VALUE($node)
          ?? nqp::iscont(my $value := $node.maybe-compile-time-value)
            ?? nqp::null
            !! $value
          !! nqp::null
    }

    # Whether what the node holds outside its scopes is known to give its
    # compile time value. Of the declarations only a scope or a constant is,
    # and a statement prefix, which runs its code, is not.
    method IMPL-GIVES-COMPILE-TIME-VALUE(Mu $node) {
        if nqp::isconcrete($node) {
            if nqp::istype($node,RakuAST::StatementPrefix) {
                0
            }
            elsif $node.IMPL-EVALUATES-TO-COMPILE-TIME-VALUE {
                if nqp::istype($node,RakuAST::LexicalScope)
                  || nqp::istype($node,RakuAST::VarDeclaration::Constant) {
                    1
                }
                elsif nqp::istype($node,RakuAST::Declaration) {
                    0
                }
                else {
                    my int $gives := 1;
                    $node.visit-children(-> $child {
                        $gives := 0
                          if $gives
                          && !self.IMPL-GIVES-COMPILE-TIME-VALUE($child);
                    });
                    $gives
                }
            }
            else {
                0
            }
        }
        else {
            1
        }

    }

    # Whether evaluating the node itself gives its compile time value, as a
    # parameterization with an argument known only at runtime does not.
    method IMPL-EVALUATES-TO-COMPILE-TIME-VALUE() { True }

    # The compile time value of a node that gives it each time it is
    # evaluated and holds no code, or null.
    method IMPL-LITERAL-VALUE(Mu $node) {
        nqp::isnull(my $value := self.IMPL-EVALUATED-VALUE($node))
          || !self.IMPL-NO-CODE($node)
          ?? nqp::null
          !! $value
    }

    # Whether the node holds no code at all, formed or not.
    method IMPL-NO-CODE(Mu $node) {
        my int $none := 1;
        if nqp::isconcrete($node) {
            if nqp::istype($node, RakuAST::Code) {
                $none := 0;
            }
            else {
                $node.visit-children(-> $child {
                    $none := 0 if $none && !self.IMPL-NO-CODE($child);
                });
            }
        }
        $none
    }

    # Whether no code in the node has formed its block yet. A package counts
    # as formed code, as BEGIN time made the code objects of its methods.
    method IMPL-NO-FORMED-CODE(Mu $node) {
        my int $none := 1;
        if nqp::isconcrete($node) {
            if (nqp::istype($node,RakuAST::Code) && $node.IMPL-HAS-QAST-BLOCK)
              || nqp::istype($node,RakuAST::Package) {
                $none := 0;
            }
            else {
                $node.visit-children(-> $child {
                    $none := 0 if $none && !self.IMPL-NO-FORMED-CODE($child);
                });
            }
        }
        $none
    }

    # The compile-time value a node claims, or null when an optimization
    # may not use it in place of evaluating the node, which must give it and
    # be safe to remove. A container's content can change, so it never counts.
    method IMPL-TRUSTED-COMPILE-TIME-VALUE(Mu $node) {
        nqp::isnull(my $value := self.IMPL-EVALUATED-VALUE($node))
          || !self.IMPL-DROPPABLE($node)
          ?? nqp::null
          !! $value
    }

    # Whether a value is of a core value type, a core enum value, or a
    # reified List of such values, whose content never changes and whose
    # truth and string form no user code decides.
    method IMPL-IMMUTABLE-VALUE(RakuAST::Resolver $resolver, Mu $value is raw) {
        if nqp::iscont($value) || !nqp::isconcrete($value) {
            0
        }
        elsif self.IMPL-CORE-VALUE-TYPE($resolver,my $what := $value.WHAT) {
            1
        }
        elsif nqp::istype((my $how := $what.HOW),Metamodel::EnumHOW) {
            my $core := self.IMPL-OPTIMIZE-SETTING-TYPE(
              $resolver, $how.name($what)
            );
            nqp::not_i(nqp::isnull($core)) && nqp::eqaddr($core,$what)
        }
        else {
            my $List := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'List');
            if nqp::isnull($List)
              || nqp::not_i(nqp::eqaddr($what,$List))
              || nqp::isconcrete(nqp::getattr($value,$List,'$!todo')) {
                0
            }
            elsif nqp::isconcrete(
                 my $reified := nqp::getattr($value,$List,'$!reified')
               ) {
                my int $i := -1;
                my int $n := nqp::elems($reified);
                nqp::while(
                  nqp::islt_i(++$i,$n)
                    && self.IMPL-IMMUTABLE-VALUE(
                         $resolver, nqp::atpos($reified,$i)
                       ),
                  nqp::null
                );
                nqp::iseq_i($i,$n)
            }
            else {
                1
            }
        }
    }

    # Whether a type is exactly one of the core value types.
    method IMPL-CORE-VALUE-TYPE(RakuAST::Resolver $resolver, Mu $what) {
        for <Bool Int Str Num Rat Complex IntStr NumStr RatStr ComplexStr> {
            my $type := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, $_);
            return 1 if nqp::eqaddr($what,$type);
        }
        0
    }

    # Whether a matcher is a colonpair written with a block as its value.
    # The value evaluates to a code object, which is always true.
    method IMPL-BLOCK-VALUED-COLONPAIR(Mu $matcher) {
        my $pair := self.IMPL-UNWRAP-PARENS($matcher);
        nqp::istype($pair, RakuAST::ColonPair::Value)
          && nqp::istype(self.IMPL-UNWRAP-PARENS($pair.value),RakuAST::Block)
    }

    # The expression inside any grouping parentheses around a single
    # statement without a modifier, or the node itself.
    method IMPL-UNWRAP-PARENS(Mu $node) {
        while nqp::istype($node,RakuAST::Circumfix::Parentheses) {
            my $semilist := $node.semilist;
            return $node
              unless nqp::istype($semilist, RakuAST::SemiList)
              && $semilist.IMPL-IS-SINGLE-EXPRESSION;

            my $statement := nqp::atpos(
              self.IMPL-UNWRAP-LIST($semilist.statements),0
            );
            nqp::isconcrete($statement.condition-modifier)
              || nqp::isconcrete($statement.loop-modifier)
              ?? (return $node)
              !! ($node := $statement.expression);
        }
        $node
    }

    # Constant folding. Given a child expression, if it is a pure operator
    # applied to constant operands, evaluate it now and return a
    # RakuAST::Literal holding the result. Otherwise the expression is
    # returned unchanged. Operands must satisfy IMPL-FOLDABLE-OPERAND, so a
    # value only known at runtime never feeds an evaluation here.
    # The optimize walk is post-order, so a nested operator that has already
    # folded is itself a literal here, and nested constant arithmetic folds
    # up. Evaluation is guarded: a throw keeps the original runtime behaviour,
    # one-shot or failure-like results are not folded, and folding is declined
    # before the guard types are available (early bootstrap).
    method IMPL-FOLD-CONSTANT(RakuAST::Resolver $resolver, Mu $expr) {
        return $expr if $resolver.IMPL-AHEAD-OF-UNIT-WALK;

        return $expr unless nqp::isconcrete($expr);

        # Grouping parentheses around a single constant are transparent, so a
        # parenthesized literal folds into the expression that holds it.
        my $unparen := self.IMPL-FOLD-PARENS($expr);
        return $unparen unless nqp::eqaddr($unparen,$expr);

        my int $foldable;
        if nqp::istype($expr,RakuAST::ApplyInfix) {
            my $infix := $expr.infix;
            # A chaining comparison (a < b < c) means (a < b) && (b < c), so it
            # reuses the middle operand and is not the binary operation its
            # nesting suggests. Folding the inner comparison to a literal would
            # drop that operand and change the result, so chaining infixes are
            # left for runtime.
            # A chaining comparison folds too: the foldable-operand bound
            # already rules out a nested chain link as an operand, and when
            # this application is itself the link of a longer chain, the
            # argument-position delivery below leaves the node in place, so
            # the enclosing chain can withdraw the answer and keep its
            # middle-operand sharing.
            $foldable := nqp::istype($infix,RakuAST::Infix)
              && $infix.is-resolved
              && self.IMPL-PURE-ROUTINE($infix)
              && !nqp::isconcrete($expr.arglist.arg-at-pos(2))
              && self.IMPL-FOLDABLE-OPERAND($expr.left)
              && self.IMPL-FOLDABLE-OPERAND($expr.right)
              && self.IMPL-OPERATOR-RESOLUTION-CURRENT($resolver, $infix)
        }
        elsif nqp::istype($expr, RakuAST::ApplyPrefix) {
            my $prefix := $expr.prefix;
            # An adverb on the operator (zpre 4 :x(5)) is a named argument the
            # interpreter does not pass on, so an operator carrying one is left
            # for runtime. The infix case is covered by the arg-at-pos check
            # above, which sees the adverb as a further argument.
            $foldable := nqp::istype($prefix,RakuAST::Prefix)
              && $prefix.is-resolved
              && self.IMPL-PURE-ROUTINE($prefix)
              && nqp::elems($prefix.colonpairs) == 0
              && self.IMPL-FOLDABLE-OPERAND($expr.operand)
              && self.IMPL-OPERATOR-RESOLUTION-CURRENT($resolver, $prefix)
        }
        elsif nqp::istype($expr,RakuAST::ApplyListInfix) {
            my $infix := $expr.infix;
            # The comma is skipped without evaluating: it is marked pure, but
            # its list result would only be declined by the Iterable guard
            # below, after building a list for every literal list in the
            # program.
            if nqp::istype($infix, RakuAST::Infix)
              && $infix.operator ne ','
              && $infix.is-resolved
              && self.IMPL-PURE-ROUTINE($infix)
              && !$infix.properties.chain
              && nqp::not_i(nqp::elems(
                   nqp::getattr($expr,RakuAST::ApplyListInfix,'$!adverbs')
                 )) {
                my @operands := self.IMPL-UNWRAP-LIST($expr.operands);
                if nqp::elems(@operands) {
                    $foldable := 1;
                    for @operands {
                        $foldable := 0 unless self.IMPL-FOLDABLE-OPERAND($_);
                    }
                    $foldable := 0
                      if $foldable
                      && nqp::not_i(self.IMPL-OPERATOR-RESOLUTION-CURRENT(
                           $resolver, $infix
                         ));
                }
            }
        }
        return $expr unless $foldable;

        # Evaluation and the value checks rely on setting types, so during
        # early bootstrap, before Failure resolves, folding declines.
        return $expr
          if nqp::isnull(self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Failure'));

        my @result := self.IMPL-CONSTANT-FOLD-EVALUATE($expr);
        return $expr unless nqp::atpos(@result,0);
        my $value := nqp::atpos(@result,1);
        return $expr unless self.IMPL-FOLDABLE-VALUE($resolver, $value);

        if nqp::istype($expr,RakuAST::ApplyInfix)
          && nqp::istype($expr.infix,RakuAST::Infix)
          && $expr.infix.properties.chain {
            self.IMPL-SMARTMATCH-FOLD-RESULT($expr, $value);
        }
        else {
            my $literal := RakuAST::Literal.from-value($value);
            $literal.set-origin($expr.origin) if nqp::isconcrete($expr.origin);
            $literal
        }
    }

    # Interpret the expression at compile time, returning a (success, value)
    # pair. A throw means folding is declined and the original runtime behaviour
    # is kept. The handler is a block here rather than nqp::handle, which does
    # not lower cleanly in this source.
    method IMPL-CONSTANT-FOLD-EVALUATE(Mu $expr) {
        CATCH { return nqp::list(0,nqp::null) }
        nqp::list(1,$expr.IMPL-INTERPRET(RakuAST::IMPL::InterpContext.new))
    }

    # Whether a resolved operator's routine carries the `is pure` trait, the
    # declaration that calling it with the same arguments always gives the same
    # result and has no side effects. The trait mixes in an is-pure method, so
    # its presence is the signal, the same one the legacy optimizer uses. Only
    # such a routine may be evaluated at compile time. The operator node's own
    # is-pure is a name table that claims purity for any unknown operator, which
    # is fine for the sink warnings it serves but must not license running a
    # user-defined routine during compilation.
    method IMPL-PURE-ROUTINE(Mu $operator) {
        # Asking a resolution without a compile-time value, the way an
        # operator bound to a lexical variable resolves, throws. Declining
        # keeps such operators at runtime.
        CATCH { return 0 }

        nqp::can($operator.resolved-value,'is-pure')
    }

    # Whether an operator is pure. A pure operator has no effect, so the
    # sink-context warning flags discarding its result as useless. A resolved
    # simple operator answers from its routine's `is pure` trait, the basis
    # the legacy frontend uses, so a user-defined operator with side effects
    # is not flagged. A meta operator or one not yet resolved keeps the
    # operator node's own classification.
    method IMPL-SUNK-OPERATOR-PURE(Mu $operator) {
        $operator := $operator.IMPL-UNBRACKETED
          if nqp::istype($operator,RakuAST::Infixish);
        (nqp::istype($operator,RakuAST::Infix)
          || nqp::istype($operator,RakuAST::Prefix))
          && $operator.is-resolved
            ?? self.IMPL-PURE-ROUTINE($operator)
            !! $operator.is-pure
    }

    # Whether a computed value is reasonable to embed in the compilation
    # unit. Each restriction carries its own explanation, and a new one
    # belongs here with the same treatment.
    method IMPL-FOLDABLE-VALUE(RakuAST::Resolver $resolver, Mu $value) {
        CATCH { return 0 }

        my $Failure := self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Failure');
        if !nqp::isnull($Failure) && nqp::istype($value, $Failure) {
            $value.Bool;  # disarm Failure
            0
        }

        # An Iterable result is potentially lazy or one-shot, so consuming
        # it at compile time would not preserve the program.
        elsif nqp::istype(
             $value,self.IMPL-OPTIMIZE-SETTING-TYPE($resolver, 'Iterable')
           ) {
            0
        }

        # An oversized string stays a runtime computation: the runtime can
        # represent an enormous repetition cheaply, while a folded constant
        # is serialized flattened with the unit. This serves the same
        # purpose as the QAST optimizer's refusal to fold the x operator on
        # a large count, but measures the result rather than that one
        # operator's arguments, so any route to an oversized string
        # declines. The probes stay cheap at any size: the grapheme count
        # does not flatten a repetition strand, and the codepoint count,
        # which catches a repetition of bare combiners that is few graphemes
        # but arbitrarily many codepoints, only runs on strings the grapheme
        # limit already passed. 1024 is the threshold the QAST optimizer's
        # own check uses, described there as just a heuristic rather than a
        # measured boundary, and a larger value may well be fine.
        elsif nqp::istype($value,Str) {
            my str $str := nqp::unbox_s($value);
            nqp::not_i(nqp::chars($str) > 1024 || nqp::codes($str) > 1024)
        }
        else {
            1
        }
    }

    # Resolve a setting type by name for use as an optimization guard, or return
    # null when it is not available. A null result is how a compile-time rewrite
    # detects early bootstrap, where the type it would test against does not yet
    # exist, and declines rather than acting on incomplete information.
    method IMPL-OPTIMIZE-SETTING-TYPE(RakuAST::Resolver $resolver, str $name) {
        my $decl := $resolver.resolve-lexical($name);
        nqp::isconcrete($decl) && nqp::can($decl,'compile-time-value')
          ?? $decl.compile-time-value
          !! nqp::null
    }

    # If the expression is grouping parentheses around a single constant with
    # no statement modifier, return that constant. Otherwise return the
    # expression unchanged. A multi-element or comma list does not qualify, so
    # list parentheses are left alone. The optimize walk is post-order, so a
    # parenthesized constant expression has already folded by the time this
    # runs.
    method IMPL-FOLD-PARENS(Mu $expr) {
        # Some constructs build grouping parentheses around a bare expression
        # rather than a semilist, such as a regex assertion's argument, so the
        # payload's shape is checked rather than assumed.
        if nqp::istype($expr,RakuAST::Circumfix::Parentheses) {
            my $semilist := $expr.semilist;

            if nqp::istype($semilist, RakuAST::SemiList)
              && $semilist.IMPL-IS-SINGLE-EXPRESSION {
                my $statement := nqp::atpos(
                  self.IMPL-UNWRAP-LIST($semilist.statements),0
                );

                unless nqp::isconcrete($statement.condition-modifier)
                  || nqp::isconcrete($statement.loop-modifier) {
                    my $inner := $statement.expression;
                    $expr := $inner
                      if self.IMPL-FOLDABLE-OPERAND($inner);
                }
            }
        }
        $expr
    }

    # What a pseudo-stash lookup asks once the context chain it walks runs
    # out. Code run for a begin-time effect has the setting as its outer,
    # so that chain reaches setting symbols and stops short of what the
    # unit being compiled declares. The token restricts the answer to
    # frames this compilation produced: the lookup consults the resolver
    # only when the frame it runs in sees the same token, so foreign code
    # the effect merely runs is not answered for. Null without a context,
    # since no frame can then carry the token.
    method IMPL-BEGIN-TIME-LOOKUP-STATE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::isconcrete($context)
          ?? nqp::list($resolver,$context.begin-time-marker)
          !! nqp::null
    }

    # The declarations under this node a scope outside its frame can own,
    # along with the list declarations whose implicit declarations it can,
    # leaving out the topic, a nested scope's own, and a bound list.
    method IMPL-HOISTABLE-DECLARATIONS() {
        my @hoistable;
        self.visit-dfs: -> $node {
            if nqp::istype(
                 $node, RakuAST::StatementPrefix::Phaser::HoistsStatement
              )
              && nqp::isconcrete(my $stmt := $node.IMPL-HOISTED-STATEMENT) {
                for $stmt.IMPL-HOISTABLE-DECLARATIONS {
                    nqp::push(@hoistable,$_);  # XXX nqp::splice?
                }
                0
            }
            elsif nqp::istype($node,RakuAST::VarDeclaration::Signature)
              && nqp::isconcrete($node.initializer)
              && $node.initializer.is-binding {
                0
            }
            else {
                if nqp::istype($node,RakuAST::Declaration)
                  && nqp::not_i(
                       nqp::istype($node,RakuAST::VarDeclaration::Implicit)
                     ) {
                    if $node.is-simple-lexical-declaration {
                        nqp::push(@hoistable,$node)
                          if $node.lexical-name ne '$_';
                    }
                    elsif nqp::istype($node,RakuAST::ImplicitDeclarations)
                      && nqp::not_i(nqp::istype($node,RakuAST::LexicalScope)) {
                        nqp::push(@hoistable,$node);
                    }
                }
                nqp::eqaddr($node, self)
                  || nqp::not_i(nqp::istype($node,RakuAST::LexicalScope))
            }
        }
        @hoistable
    }

    # Called when a BEGIN-time construct needs to evaluate code. Tries to
    # interpret simple things to avoid the cost of compilation, unless told
    # to compile.
    method IMPL-BEGIN-TIME-EVALUATE(
                   RakuAST::Node $code,
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
                           Bool :$compile
    ) {
        # Handle any execution error appropriately
        CATCH { self.IMPL-BEGIN-TIME-FAILURE($_, $resolver, $code) }

        my $*IMPL-COMPILE-DYNAMICALLY := 1;
        my $*IMPL-DYNAMIC-COMPILATION := nqp::list;
        my $*BEGIN-TIME-LOOKUP :=
          self.IMPL-BEGIN-TIME-LOOKUP-STATE($resolver, $context);

        # Can interprete, so do that
        my $result;
        if !$compile && $code.IMPL-CAN-INTERPRET {
            $result := $code.IMPL-INTERPRET(
              RakuAST::IMPL::InterpContext.new(:$resolver, :$context)
            )
        }

        # A deferred phaser like INIT has not run at BEGIN time, so its value
        # is whatever its cache holds, which is undefined until it runs. Hand
        # that back rather than the block itself.
        elsif nqp::istype($code,RakuAST::StatementPrefix::Phaser::Init) {
            $result := nqp::ifnull(nqp::decont($code.container),Mu)
        }

        # A code literal's begin-time value is its own code object,
        elsif nqp::istype($code,RakuAST::Code)
          # unless it is a value-producing statement prefix (gather, start, and
          # friends), whose value is what running it produces, not the code,
          && (nqp::not_i(nqp::istype($code, RakuAST::StatementPrefix))
              # though a phaser is a statement prefix whose caller runs the
              # code object we hand back, so keep those.
              || nqp::istype($code,RakuAST::StatementPrefix::Phaser)) {
            $result := $code.meta-object
        }

        # Wrap an expression in a thunk
        elsif nqp::istype($code,RakuAST::Expression) {
            my $thunk := RakuAST::ExpressionThunk.new;
            $code.wrap-with-thunk($thunk);
            $thunk.IMPL-SET-COMPILED-ALONE;
            $thunk.IMPL-STUB-CODE($resolver, $context);
            $code.apply-sink(False);
            $thunk.IMPL-QAST-BLOCK($context, :expression($code));
            $result := $thunk.meta-object()()
        }
        else {
            nqp::die(
              'BEGIN time evaluation only supported for simple constructs'
            )
        }

        self.IMPL-BOX-VM-VALUE($result)
    }

    method IMPL-BEGIN-TIME-FAILURE(
                     Mu $exception,
      RakuAST::Resolver $resolver,
                     Mu $code?
    ) {
        my $ex := $resolver.convert-exception($exception);

        # A node evaluating code before it has an origin, such as a package
        # applying its traits, locates the error at that code instead.
        $code.IMPL-LOCATE-UNLOCATED-EXCEPTION($ex)
          if nqp::isconcrete($code)
          && nqp::not_i(nqp::isconcrete(self) && nqp::isconcrete(self.origin));

        # Can handle it properly
        if nqp::istype(self,RakuAST::CheckTime) {
            self.add-sorry: $ex;
            $resolver.note-deferred-begin-sorry;
        }

        # Alas, need to rethrow wil line info if possible
        else {
            self.IMPL-LOCATE-UNLOCATED-EXCEPTION($ex);
            $ex.rethrow;
        }
    }

    # Whether BEGIN time evaluation is inside a call that can compile what it
    # evaluates, which needs the QAST context of that call. The flag holds the
    # call's resolver, so a nested compilation, such as an EVAL, does not.
    method IMPL-IN-BEGIN-TIME-CALL(str $flag) {
        nqp::isconcrete(my $resolver := nqp::getlexdyn($flag))
          && nqp::eqaddr($resolver,nqp::getlexdyn('$*R'))
    }

    method IMPL-CAN-COMPILE-OPERANDS() {
        self.IMPL-IN-BEGIN-TIME-CALL('$*IMPL-INTERPRET-COMPILES')
    }

    # Whether an operand has a thunk other than a prime, which compiled code
    # passes in its place.
    method IMPL-THUNKED-OPERAND(Mu $operand) {
        my $thunk := nqp::istype($operand,RakuAST::Expression)
          ?? $operand.outer-most-thunk
          !! Mu;
        $thunk && nqp::not_i(nqp::istype($thunk,RakuAST::PrimeThunk))
    }

    # The block or routine literal an operand is, parenthesized or not, whose
    # BEGIN time value is its own code object.
    method IMPL-CODE-LITERAL(Mu $operand) {
        my $code := self.IMPL-UNWRAP-PARENS($operand);
        nqp::istype($code,RakuAST::Block)
          || nqp::istype($code,RakuAST::Routine)
          ?? $code
          !! Nil
    }

    # Whether IMPL-INTERPRET-OPERAND can give an operand the value compiled
    # code gives it. With $compile, an application whose operands the
    # interpreter cannot all run compiles whole instead.
    method IMPL-CAN-INTERPRET-OPERAND(Mu $operand, Bool :$compile) {
        $compile && self.IMPL-CAN-COMPILE-OPERANDS
          || !self.IMPL-THUNKED-OPERAND($operand)
            && ($operand.IMPL-CAN-INTERPRET
                 || $compile && self.IMPL-CODE-LITERAL($operand)
               )
    }

    method IMPL-INTERPRET-OPERAND(
      RakuAST::IMPL::InterpContext $ctx,
                                Mu $operand
    ) {
        (my $code := self.IMPL-CODE-LITERAL($operand))
          ?? $code.meta-object
          !! $operand.IMPL-INTERPRET($ctx)
    }

    # Runs an application at BEGIN time as compiled code runs it. Unless the
    # interpreter runs every operand, the application compiles whole, so its
    # operands share a frame as they do in compiled code.
    method IMPL-INTERPRET-OR-COMPILE(
      RakuAST::IMPL::InterpContext $ctx,
                                Mu $interpret
    ) {
        self.IMPL-CAN-COMPILE-OPERANDS
          ?? self.IMPL-INTERPRETS-EACH-OPERAND
            ?? self.IMPL-INTERPRET-WITHOUT-COMPILING($interpret)
            !! self.IMPL-COMPILE-APPLICATION($ctx)
          !! $interpret()
    }

    method IMPL-INTERPRETS-EACH-OPERAND() {
        my $*IMPL-INTERPRET-COMPILES := nqp::null;
        self.IMPL-CAN-INTERPRET
    }

    method IMPL-INTERPRET-WITHOUT-COMPILING(Mu $interpret) {
        my $*IMPL-INTERPRET-COMPILES := nqp::null;
        $interpret()
    }

    # The operands a compiled application needs no frame for, as they are a
    # WhateverCode or code literal, found through the applications it runs in
    # the same frame. None when a declared variable could reach one.
    method IMPL-STATIC-OPERANDS() {
        my @static;
        unless self.IMPL-DECLARES-VARIABLE(self) {
            my @applications := [self];
            while nqp::elems(@applications) {
                for nqp::shift(@applications).IMPL-FRAME-OPERANDS {
                    unless self.IMPL-THUNKED-OPERAND($_) {
                        my $operand := self.IMPL-UNWRAP-PARENS($_);
                        if self.IMPL-CODE-LITERAL($operand)
                          || nqp::istype($operand,RakuAST::WhateverApplicable)
                            && $operand.IMPL-PRIMED-CAN-INTERPRET {
                            nqp::push(@static,$operand);
                        }
                        elsif nqp::elems($operand.IMPL-FRAME-OPERANDS) {
                            nqp::push(@applications,$operand);
                        }
                    }
                }
            }
        }
        @static
    }

    # The operands an application evaluates in its own frame at BEGIN time.
    method IMPL-FRAME-OPERANDS() { [] }

    # Compiles an application on its own at BEGIN time, each static operand
    # standing for the code object the interpreter gives it, so the object
    # outlives the frame compiled here.
    method IMPL-COMPILE-APPLICATION(RakuAST::IMPL::InterpContext $ctx) {
        my @static := self.IMPL-STATIC-OPERANDS;
        my @thunks;
        my sub update-thunks() {
            my int $n := nqp::elems(@thunks);
            my int $i := -1;
            nqp::while(
              nqp::islt_i(++$i,$n),
              nqp::bindattr(
                nqp::atpos(@static,$i),
                RakuAST::Expression,
                '$!thunks',
                nqp::atpos(@thunks,$i)
              )
            );
        }

        CATCH {
            update-thunks();
            nqp::rethrow($_);
        }

        for @static -> $operand {
            my $code := self.IMPL-CODE-LITERAL($operand);
            my $value := $code
              ?? $code.meta-object
              !! $operand.IMPL-PRIMED-INTERPRET($ctx);

            nqp::push(
              @thunks,
              nqp::getattr($operand,RakuAST::Expression,'$!thunks')
            );
            nqp::bindattr(
              $operand,
              RakuAST::Expression,
              '$!thunks',
              RakuAST::IMPL::BeginTimeValue.new($value)
            );
        }

        my $value := self.IMPL-COMPILE-OPERAND($ctx, self);
        update-thunks();
        $value
    }

    # IMPL-BEGIN-TIME-EVALUATE wraps the operand in a thunk of its own, so the
    # operand's own thunks are put back afterwards.
    method IMPL-COMPILE-OPERAND(
      RakuAST::IMPL::InterpContext $ctx,
                                Mu $operand
    ) {
        my $thunks := nqp::getattr($operand,RakuAST::Expression,'$!thunks');
        CATCH {
            nqp::bindattr($operand,RakuAST::Expression,'$!thunks',$thunks);
            nqp::rethrow($_);
        }

        nqp::bindattr($operand,RakuAST::Expression,'$!thunks',nqp::null);
        my $value := RakuAST::Node.IMPL-BEGIN-TIME-EVALUATE(
          $operand,
          $ctx.resolver,
          $ctx.context,
          :compile
        );

        nqp::bindattr($operand,RakuAST::Expression,'$!thunks',$thunks);
        $value
    }

    # Calls what compiled code calls, with the operands it passes, evaluated
    # in the order it evaluates them. With $box, a VM value is passed as the
    # Raku value compiled code would see.
    method IMPL-INTERPRET-CALL(
      RakuAST::IMPL::InterpContext $ctx,
                                Mu $callee,
                                   @operands,
                             Bool :$box
    ) {
        my @values;
        if $box {
            for @operands {
                nqp::push(
                  @values,
                  self.IMPL-BOX-VM-VALUE(self.IMPL-INTERPRET-OPERAND($ctx, $_))
                );
            }
        }
        else {
            for @operands {
                nqp::push(@values,self.IMPL-INTERPRET-OPERAND($ctx, $_));
            }
        }

        $callee(|@values)
    }

    # This node runs in a block the tree does not show, as a feed stage or an
    # nqp::handle handler does, so a package in it calls its body through a
    # lexical rather than a local.
    method IMPL-MARK-PACKAGES-IN-HIDDEN-BLOCK() {
        self.visit-dfs(-> $node {
            if nqp::istype($node,RakuAST::Package) {
                $node.IMPL-SET-IN-HIDDEN-BLOCK;
                0
            }
            else {
                nqp::not_i(nqp::istype($node,RakuAST::LexicalScope))
                  && !(nqp::istype($node,RakuAST::MayCreateBlock)
                        && $node.creates-block)
            }
        });

        Nil
    }

    # Whether code declares a variable outside any scope of its own.
    method IMPL-DECLARES-VARIABLE(Mu $code) {
        my int $declares;
        $code.visit-dfs(-> $node {
            $declares := 1 if nqp::istype($node, RakuAST::VarDeclaration);
            nqp::not_i($declares)
              && nqp::not_i(nqp::istype($node,RakuAST::LexicalScope))
        });
        $declares
    }

    # A native-typed expression evaluates to a bare VM-level box (for
    # example a BOOTInt) where the same expression at run time would
    # produce an Int. Such a box has no Raku method table and a null
    # WHO, so letting it escape into a stash breaks stash consumers
    # like the compunit GLOBAL merge. Box VM-level scalars into their
    # Raku types; leave VM-level aggregates alone, as constants holding
    # nqp hashes and lists rely on staying unboxed.
    # The result parameter must stay raw: a begin-time value may be a
    # container, like a Proxy a constant binds, and the entry decont the
    # method compiler emits for a non-raw parameter would strip it.
    method IMPL-BOX-VM-VALUE(Mu $result is raw) {
        unless nqp::isnull($result) {
            # A native reference must not escape either. The frame
            # holding the referenced slot is gone once this evaluation
            # returns, and a reference cannot be serialized. Snapshot
            # the referenced value, leaving a VM-level box for the
            # code below.
            if nqp::iscont_i($result) {
                $result := nqp::box_i(nqp::decont_i($result),nqp::bootint);
            }
            elsif nqp::iscont_u($result) {
                $result := nqp::box_u(nqp::decont_u($result),nqp::bootint);
            }
            elsif nqp::iscont_n($result) {
                $result := nqp::box_n(nqp::decont_n($result),nqp::bootnum);
            }
            elsif nqp::iscont_s($result) {
                $result := nqp::box_s(nqp::decont_s($result),nqp::bootstr);
            }
            my $type := nqp::what($result);
            $result := nqp::hllizefor($result,'Raku')
              if nqp::eqaddr($type,nqp::bootint)
              || nqp::eqaddr($type,nqp::bootnum)
              || nqp::eqaddr($type,nqp::bootstr);
        }
        $result
    }

    # Evaluate the argument of a pragma, use, import, or require into an
    # argument list, boxing the result, which is consumed as a Raku List.
    method IMPL-BEGIN-TIME-ARGLIST(
                   RakuAST::Node $argument,
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $argument
          ?? nqp::hllizefor(
               self.IMPL-BEGIN-TIME-EVALUATE($argument, $resolver, $context),
               'Raku'
             ).List.FLATTENABLE_LIST
          !! Nil
    }

    # Called when a BEGIN-time construct wants to evaluate a resolved code
    # with a set of arguments.
    method IMPL-BEGIN-TIME-CALL(
                   RakuAST::Node  $callee,
                RakuAST::ArgList  $arglist,
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
                   RakuAST::Node :$locus
    ) {
        my $*IMPL-COMPILE-DYNAMICALLY := 1;
        my $*IMPL-DYNAMIC-COMPILATION := nqp::list();
        my $*BEGIN-TIME-LOOKUP :=
          self.IMPL-BEGIN-TIME-LOOKUP-STATE($resolver, $context);

        # A primed argument (a WhateverCode) may be interpreted here, as
        # its static block compiles against a real QAST context, and so may
        # an application whose operands the interpreter cannot all run.
        my $*IMPL-INTERPRET-PRIMED   :=
          my $*IMPL-INTERPRET-COMPILES := $resolver;

        # Ready to call
        if $callee.is-resolved
          && nqp::istype($callee.resolution,RakuAST::CompileTimeValue)
          && $arglist.IMPL-CAN-INTERPRET {
            my $resolved := $callee.resolved-value;
            return Nil if nqp::isnull(
              my $interpreted := self.IMPL-BEGIN-TIME-INTERPRET-ARGS(
                $arglist, $resolver, $context
              )
            );

            # Separate out positional and named args first before flattening
            # them, as NQP is not as smart as is sometimes expected
            my @pos   := nqp::atpos($interpreted,0);
            my %named := nqp::atpos($interpreted,1);
            $resolved(|@pos, |%named)
        }

        # Not ready, wrap in a call and evaluate that
        else {
            my $call := RakuAST::ApplyPostfix.new(
              postfix => RakuAST::Call::Term.new(arglist => $arglist),
              operand => $callee
            );
            # The call has no origin of its own, so an error in it reports at
            # the locus.
            $call.set-origin($locus.origin)
              if nqp::isconcrete($locus)
              && nqp::isconcrete($locus.origin);
            $call.to-begin-time($resolver, $context);
            self.IMPL-BEGIN-TIME-EVALUATE($call, $resolver, $context)
        }
    }

    # Interprets the arguments of a BEGIN time call, reporting an error as
    # IMPL-BEGIN-TIME-EVALUATE does. Null when an error was reported. An error
    # for code with no source position yet, such as a package, is rethrown.
    method IMPL-BEGIN-TIME-INTERPRET-ARGS(
                RakuAST::ArgList $arglist,
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        CATCH {
            nqp::rethrow($_) unless nqp::isconcrete(self.origin);
            self.IMPL-BEGIN-TIME-FAILURE($_, $resolver);
            return nqp::null;
        }
        $arglist.IMPL-INTERPRET(
          RakuAST::IMPL::InterpContext.new(:$resolver, :$context)
        )
    }

    # Create string for use in regexen given the "i" and "m" modifiers
    method IMPL-CASE-MARK(%mods) {
        my $parts := nqp::list_s;
        nqp::push_s($parts,'ignorecase') if nqp::atkey(%mods,'i');
        nqp::push_s($parts,'ignoremark') if nqp::atkey(%mods,'m');
        nqp::join('+',$parts)
    }

    # This code runs where the NQP setting's IO subs are not reachable,
    # so stderr output is spelled out in ops, including the byte buffer
    # type to encode into.
    method note(*@parts) {
        my str $message := nqp::join("",@parts);
        my $u8 := nqp::newtype(nqp::knowhow(), 'P6int');
        nqp::composetype(
          $u8,
          nqp::hash('integer', nqp::hash('unsigned', 1, 'bits', 8))
        );
        my $buf-type := nqp::newtype(nqp::knowhow,'VMArray');
        nqp::composetype($buf-type,nqp::hash('array',nqp::hash('type',$u8)));
        nqp::writefh(
          nqp::getstderr,
          nqp::encode($message ~ "\n",'utf8',nqp::create($buf-type))
        );
        Nil
    }
}

# Anything with a known compile time value does RakuAST::CompileTimeValue.
role RakuAST::CompileTimeValue {
    method compile-time-value() { ... }

    method has-compile-time-value() { True }

    method maybe-compile-time-value() { self.compile-time-value }
}

# Done by anything that may need a block of its own in the generated code.
role RakuAST::MayCreateBlock {
    method creates-block(--> Bool) { ... }
}
