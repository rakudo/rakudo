# Done by anything that implies a lexical scope.
role RakuAST::LexicalScope
  does RakuAST::MayCreateBlock
{
    # Caching of lexical declarations in this scope due to AST nodes.
    has List $!declarations-cache;
    has Mu $!lexical-lookup-hash;
    # Caching of lexical declarations and variables for checking order.
    has List $!variables-cache;

    # Generated lexical declarations thanks to BEGIN-time constructs
    # (from `use`, `import`, generated `proto` subs, etc.)
    has Mu $!generated-lexical-declarations;
    has Mu $!generated-lexical-lookup-hash;

    # The package whose header the scope holds, as the body of a package
    # holds what its traits declare.
    has Mu $!header;

    # The copies the body of a package keeps of compile-time variables from
    # around it, by the name looked up, for lookups that resolved past it.
    has Mu $!header-values;

    # Set while the application of the traits or a walk that resolves names
    # is in the header of the package whose body the scope is.
    has int $!visiting-header;

    # Handlers related to this scope.
    has int $!need-succeed-handler;
    has int $!nil-on-succeed;
    has int $!topic-on-fallthrough;
    has Mu $!catch-handlers;
    has Mu $!control-handlers;

    # Scope pragmas. Note that the default for these is undefined!
    has Bool $.fatal;
    has Bool $.tell-worries;
    has Bool $.soft;

    # Set by `try` to throw (and then catch) Failures produced in this scope,
    # the runtime half of `use fatal`, without the compile-time half that turns
    # worries into sorries. `use fatal` sets $!fatal, which does both.
    has Bool $.fatalize-failures;

    method set-fatal(Bool $on) {
        nqp::bindattr(self, RakuAST::LexicalScope, '$!fatal', $on);
    }

    method set-soft(Bool $on) {
        nqp::bindattr(self, RakuAST::LexicalScope, '$!soft', $on);
    }

    method set-fatalize-failures(Bool $on) {
        nqp::bindattr(self, RakuAST::LexicalScope, '$!fatalize-failures', $on);
    }

    method set-worries(Bool $on) {
        nqp::bindattr(self, RakuAST::LexicalScope, '$!tell-worries', $on);
    }

    method creates-block() { True }
    method IMPL-HEADER() { $!header }

    method IMPL-SET-HEADER(Mu $package) {
        nqp::bindattr(self, RakuAST::LexicalScope, '$!header', $package);
        Nil
    }

    method IMPL-SET-VISITING-HEADER(int $visiting) {
        nqp::bindattr_i(self, RakuAST::LexicalScope, '$!visiting-header', $visiting);
        Nil
    }

    # A lookup from the header of a package skips the meta-object lexicals
    # such as $?PACKAGE that the body declares for its package.
    method IMPL-HIDES-META-NAME(str $name) {
        $!visiting-header && RakuAST::Package.IMPL-IS-META-NAME($name)
    }

    method IMPL-HEADER-VALUE(str $key, Mu $value) {
        my $header-values := $!header-values;
        nqp::bindattr(self,RakuAST::LexicalScope,'$!header-values',
          $header-values := nqp::hash
        ) unless nqp::isconcrete($header-values);

        nqp::ifnull(
          nqp::atkey($header-values,$key),
          nqp::stmts(
            (my $decl := RakuAST::VarDeclaration::Implicit::HeaderValue.new(
              :name(QAST::Node.unique('!HEADER_VALUE_')),
              :$value,
              :looked-up($key)
            )),
            self.add-generated-lexical-declaration($decl),
            nqp::bindkey($header-values,$key,$decl)
          )
        )
    }

    # The traits of the package whose header the scope holds come ahead of its
    # statements among its children, so every walk takes them in its frame.
    method IMPL-VISIT-HEADER(Code $visitor) {
        $!header.visit-traits($visitor) if nqp::isconcrete($!header);
        Nil
    }

    # Visits the children for a walk that resolves names, with the meta-object
    # lexicals of the body hidden while in the header.
    method IMPL-VISIT-CHILDREN-RESOLVING(Code $visitor) {
        if nqp::isconcrete($!header) {
            my %in-header;
            $!header.visit-traits(-> $trait { %in-header{nqp::objectid($trait)} := 1 });
            self.visit-children(-> $child {
                self.IMPL-SET-VISITING-HEADER(
                  nqp::existskey(%in-header,nqp::objectid($child))
                );
                $visitor($child);
            });
            self.IMPL-SET-VISITING-HEADER(0);
        }
        else {
            self.visit-children($visitor);
        }
        Nil
    }

    # If this counts as a declaration, this is the declarator reported in error messages.
    method declarator() { Nil }

    # Register the original names of this scope's lowered declarations
    # on the block, so backtraces and debuggers can still name them.
    method IMPL-ADD-LOWERED-DEBUG-MAPPINGS(Mu $block) {
        for self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations()) {
            if (nqp::istype($_,RakuAST::VarDeclaration::Simple)
              || nqp::istype($_,RakuAST::VarDeclaration::Term)
              || nqp::istype($_,RakuAST::ParameterTarget::Term)
              || nqp::istype($_,RakuAST::VarDeclaration::Implicit::Self)
            ) && $_.IMPL-LOWERED-LOCAL-NAME {
                $block.add_local_debug_mapping(
                  $_.IMPL-LOWERED-LOCAL-NAME, $_.lexical-name
                );
            }
        }
        for self.IMPL-UNWRAP-LIST(self.generated-lexical-declarations()) {
            if nqp::istype($_, RakuAST::VarDeclaration::Placeholder) {
                my $declaration := $_.IMPL-LOWERING-DECLARATION;
                $block.add_local_debug_mapping(
                  $declaration.IMPL-LOWERED-LOCAL-NAME, $_.lexical-name
                ) if nqp::isconcrete($declaration)
                  && $declaration.IMPL-LOWERED-LOCAL-NAME;
            }
        }
        Nil
    }

    method IMPL-QAST-DECLS(RakuAST::IMPL::QASTContext $context) {
        my $stmts := QAST::Stmts.new();

        # Visit declarations and produce declaration QAST.
        my %seen-decl;
        for self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations()) {
            $stmts.push($_.IMPL-QAST-DECL($context))
              unless nqp::eqaddr($_,self);
            nqp::bindkey(%seen-decl,nqp::objectid($_),0);
        }
        for self.IMPL-UNWRAP-LIST(self.generated-lexical-declarations()) {
            $stmts.push($_.IMPL-QAST-DECL($context))
              unless nqp::eqaddr($_,self)
              || nqp::existskey(%seen-decl,nqp::objectid($_));
            nqp::bindkey(%seen-decl,nqp::objectid($_),0);
        }

        my $nested-blocks := self.IMPL-QAST-NESTED-BLOCK-DECLS($context);
        $stmts.push($nested-blocks) if $nested-blocks.elems;

        # If there's handler block declarations, add those.
        if $!catch-handlers {
            $stmts.push(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:name<__CATCH_HANDLER>,
                  :scope<lexical>, :decl<var>
                ),
                nqp::atpos($!catch-handlers,0).body.IMPL-CLOSURE-QAST($context)
              )
            );
        }
        if $!control-handlers {
            $stmts.push(
              QAST::Op.new(:op<bind>,
              QAST::Var.new(:name<__CONTROL_HANDLER>,
                :scope<lexical>, :decl<var>
              ),
              nqp::atpos($!control-handlers,0).body.IMPL-CLOSURE-QAST($context)
            ));
        }

        $stmts
    }

    # Find the lexical declarations due to AST nodes. This does not include
    # any generated ones thanks to BEGIN-time effects (for example, those
    # due to `import` or `use`). These are cached rather than walking the
    # tree every time.
    method ast-lexical-declarations() {
        unless nqp::isconcrete($!declarations-cache) {
            my @declarations;
            my %declarations-seen;
            my @variables;
            my %variables-seen;
            my @not-if-duplicate;
            my %implicit;
            my $declare := -> $decl {
                unless nqp::existskey(%declarations-seen,nqp::objectid($decl)) {
                    nqp::push(@declarations,$decl);
                    nqp::push(@variables,$decl)
                      unless nqp::istype($decl,RakuAST::Routine);
                    nqp::bindkey(%declarations-seen,nqp::objectid($decl),1);
                }
            };

            # A phaser's statement runs in a block of its own, and this scope
            # holds the declarations the phaser hoisted to it, along with
            # their implicit declarations.
            my $gather-hoisted;
            $gather-hoisted := -> $statement {
                $statement.visit-dfs: -> $inner {
                    if nqp::istype($inner, RakuAST::StatementPrefix::Phaser::HoistsStatement)
                      && nqp::isconcrete($inner.IMPL-HOISTED-STATEMENT) {
                        $gather-hoisted($inner.IMPL-HOISTED-STATEMENT);
                        0
                    }
                    else {
                        if nqp::istype($inner, RakuAST::Declaration)
                          && nqp::eqaddr($inner.hoisted-to, self) {
                            $declare($inner) if $inner.is-simple-lexical-declaration;
                            if nqp::istype($inner, RakuAST::ImplicitDeclarations)
                              && !nqp::istype($inner, RakuAST::LexicalScope) {
                                for self.IMPL-UNWRAP-LIST($inner.get-implicit-declarations()) {
                                    $declare($_) if $_.is-simple-lexical-declaration;
                                }
                            }
                        }
                        elsif nqp::istype($inner, RakuAST::Var::Lexical)
                            || nqp::istype($inner, RakuAST::Var::Dynamic)
                        {
                            nqp::push(@variables, $inner);
                        }
                        !nqp::istype($inner, RakuAST::LexicalScope)
                    }
                }
            };
            self.visit-dfs: -> $node {
                if nqp::istype($node, RakuAST::Declaration) && $node.is-simple-lexical-declaration
                  && !$node.is-hoisted-to-outer {
                    $declare($node);
                }
                elsif nqp::istype($node, RakuAST::Var::Lexical)
                    || nqp::istype($node, RakuAST::Var::Dynamic)
                {
                    nqp::push(@variables, $node);
                }
                elsif nqp::istype($node, RakuAST::VarDeclaration::Placeholder) {
                    nqp::push(@variables, $node) unless nqp::existskey(%variables-seen, $node.declared-name);
                    %variables-seen{$node.declared-name} := 1;
                }
                if nqp::istype($node, RakuAST::StatementPrefix::Phaser::HoistsStatement)
                  && nqp::isconcrete($node.IMPL-HOISTED-STATEMENT) {
                    $gather-hoisted($node.IMPL-HOISTED-STATEMENT);
                    0
                }
                elsif $node =:= self || !nqp::istype($node, RakuAST::LexicalScope) {
                    if nqp::istype($node, RakuAST::ImplicitDeclarations)
                      && !(nqp::istype($node, RakuAST::Declaration) && $node.is-hoisted-to-outer) {
                        for self.IMPL-UNWRAP-LIST($node.get-implicit-declarations()) -> $decl {
                            if $decl.is-simple-lexical-declaration {
                                if (nqp::istype($decl, RakuAST::VarDeclaration::Implicit::BlockTopic)
                                      && $decl.IMPL-NOT-IF-DUPLICATE)
                                  || nqp::istype($decl, RakuAST::VarDeclaration::Implicit::BlockMatch)
                                  || nqp::istype($decl, RakuAST::VarDeclaration::Implicit::Outer) {
                                    nqp::push(@not-if-duplicate, $decl);
                                }
                                elsif !%declarations-seen{nqp::objectid($decl)} {
                                    nqp::push(@declarations, $decl);
                                    nqp::push(@variables, $decl);
                                    %declarations-seen{nqp::objectid($decl)} := 1;
                                    %implicit{$decl.lexical-name} := 1
                                      if nqp::istype($decl, RakuAST::VarDeclaration::Implicit);
                                }
                            }
                        }
                    }
                    1 # visit children
                }
                else {
                    0 # it's an inner scope, don't visit its children
                }
            }
            for @not-if-duplicate -> $decl {
                my int $found;
                my str $name := $decl.lexical-name;
                for @declarations {
                    if $_.lexical-name eq $name && !($_ =:= $decl) {
                        $found := 1;
                        last;
                    }
                }
                unless $found {
                    # Implicits are declared right at the start of a lexical scope anyway,
                    # so it should be safe to unshift them. We need them to be declared before
                    # they are first used. A block's $/ instead goes at the end: its entry
                    # initialization reads the topic, so it must run after the topic
                    # parameter has bound.
                    if nqp::istype($decl, RakuAST::VarDeclaration::Implicit::BlockMatch) {
                        nqp::push(@declarations, $decl);
                        nqp::push(@variables, $decl);
                    }
                    else {
                        nqp::unshift(@declarations, $decl);
                        nqp::unshift(@variables, $decl);
                    }
                }
            }
            # A declaration of a name the scope declares for itself, such as
            # the topic, names that lexical rather than making one of its own.
            if %implicit {
                for @declarations {
                    $_.claim-implicit if nqp::existskey(%implicit, $_.lexical-name);
                }
            }
            nqp::bindattr(self, RakuAST::LexicalScope, '$!declarations-cache', @declarations);
            nqp::bindattr(self, RakuAST::LexicalScope, '$!variables-cache', @variables);
        }
        $!declarations-cache
    }

    # Drops the gathered declarations, so a declaration given to this scope
    # after it gathered is found on the next request.
    method IMPL-DROP-DECLARATION-CACHES() {
        nqp::bindattr(self, RakuAST::LexicalScope, '$!declarations-cache', Mu);
        nqp::bindattr(self, RakuAST::LexicalScope, '$!variables-cache', Mu);
        nqp::bindattr(self, RakuAST::LexicalScope, '$!lexical-lookup-hash', Mu);
        Nil
    }

    # Get a list of generated lexical declarations. These are symbols that are
    # produced thanks to BEGIN-time side-effects.
    method generated-lexical-declarations() {
        self.IMPL-WRAP-LIST($!generated-lexical-declarations // [])
    }

    # The code the scope declares wherever it sits below it, as the routines it
    # binds the lexicals of, the phasers it fires and the will traits' blocks.
    method IMPL-OWNED-CODE() {
        my @code;
        my %seen;
        my $add := -> $code {
            unless nqp::existskey(%seen, nqp::objectid($code)) {
                %seen{nqp::objectid($code)} := 1;
                nqp::push(@code, $code);
            }
        };
        my $add-will-blocks := -> $target {
            $target.visit-traits(-> $trait {
                $add($trait.block) if nqp::istype($trait, RakuAST::Trait::Will);
            });
        };
        for [self.ast-lexical-declarations, self.generated-lexical-declarations] -> $decls {
            for self.IMPL-UNWRAP-LIST($decls) -> $decl {
                unless $decl =:= self {
                    $add($decl)
                      if nqp::istype($decl, RakuAST::Routine) && $decl.IMPL-DECLARED-BY-ITS-SCOPE;
                    $add-will-blocks($decl) if nqp::istype($decl, RakuAST::TraitTarget);
                }
            }
        }
        # A multi candidate is not among the lexical declarations, so the walk
        # finds it. Code without a lexical, a package and an enum carry their will
        # traits themselves. A declaration hoisted to another scope is that scope's.
        my @todo := [self];
        while @todo {
            @todo.shift.visit-children: -> $node {
                if nqp::istype($node, RakuAST::Routine) && $node.multiness eq 'multi'
                  && $node.IMPL-DECLARED-BY-ITS-SCOPE {
                    $add($node);
                    $add-will-blocks($node);
                }
                $add-will-blocks($node)
                  if nqp::istype($node, RakuAST::TraitTarget)
                  && !(nqp::istype($node, RakuAST::Code) && $node.IMPL-DECLARED-BY-ITS-SCOPE)
                  && !(nqp::istype($node, RakuAST::Declaration) && $node.is-hoisted-to-outer);
                @todo.push($node) unless nqp::istype($node, RakuAST::LexicalScope);
            }
        }
        # A phaser only added to the scope, outside the tree, has its code
        # object from elsewhere.
        if nqp::istype(self, RakuAST::ScopePhaser) {
            for self.IMPL-FIRED-PHASERS -> $phaser {
                $add(self.IMPL-OWNED-CARRIER($phaser))
                  unless nqp::istype($phaser, RakuAST::Code) && !$phaser.IMPL-STUBBED;
            }
        }
        @code
    }

    # A scope that generates no code of its own hands the lexical fixups of the
    # roles declared in it to the scope around it, which then points the
    # role bodies at its frame.
    method IMPL-HAND-OVER-FIXUPS(RakuAST::LexicalScope $to) {
        for $!generated-lexical-declarations // [] {
            $to.add-generated-lexical-declaration($_) if nqp::istype($_, RakuAST::LexicalFixup);
        }
        Nil
    }

    method lexical-declarations() {
        my $declarations := nqp::clone(self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations));
        for ($!generated-lexical-declarations // []) {
            nqp::push($declarations, $_);
        }
        self.IMPL-WRAP-LIST($declarations)
    }

    # Add a generated lexical declaration.
    method add-generated-lexical-declaration(RakuAST::Declaration $declaration) {
        unless $!generated-lexical-declarations {
            nqp::bindattr(self, RakuAST::LexicalScope, '$!generated-lexical-declarations', []);
        }
        nqp::push($!generated-lexical-declarations, $declaration);
        nqp::bindattr(self, RakuAST::LexicalScope, '$!generated-lexical-lookup-hash', Mu);
        Nil
    }

    method merge-generated-lexical-declaration(RakuAST::Declaration $declaration, RakuAST::Resolver :$resolver!, :$force) {
        unless $!generated-lexical-declarations {
            nqp::bindattr(self, RakuAST::LexicalScope, '$!generated-lexical-declarations', []);
        }
        for $!generated-lexical-declarations {
            if ($_.lexical-name // '') eq $declaration.lexical-name {
                if $_.compile-time-value =:= $declaration.compile-time-value {
                    return Nil
                }
                elsif nqp::decont($_.compile-time-value) =:= nqp::decont($declaration.compile-time-value) {
                    return Nil
                }
                elsif $force {
                    $_.set-value($declaration.compile-time-value);
                    return Nil
                }
                else {
                    $_.merge($declaration, :$resolver);
                    return Nil;
                }
            }
        }
        nqp::push($!generated-lexical-declarations, $declaration);
        nqp::bindattr(self, RakuAST::LexicalScope, '$!generated-lexical-lookup-hash', Mu);
        Nil
    }

    # Find a lexical, only considering those that are declared by AST nodes.
    # The lookup table is cached.
    method find-ast-lexical(str $name) {
        my %lookup := $!lexical-lookup-hash;
        unless nqp::isconcrete(%lookup) {
            %lookup := nqp::hash;
            for self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations) {
                nqp::bindkey(%lookup,$_.lexical-name,$_);
            }
            nqp::bindattr(self,RakuAST::LexicalScope,'$!lexical-lookup-hash',
              %lookup
            );
        }
        nqp::ifnull(nqp::atkey(%lookup,$name),Nil)
    }

    # Find a lexical, only considering those that are generated at BEGIN time.
    # This will be up to date.
    method find-generated-lexical(str $name) {
        my %lookup := $!generated-lexical-lookup-hash;
        unless nqp::isconcrete(%lookup) {
            %lookup := nqp::hash;
            for self.IMPL-UNWRAP-LIST(self.generated-lexical-declarations) {
                my $lexical-name := $_.lexical-name;
                nqp::bindkey(%lookup,$lexical-name,$_) if $lexical-name;
            }
            nqp::bindattr(self,RakuAST::LexicalScope,
              '$!generated-lexical-lookup-hash',%lookup
            );
        }
        nqp::ifnull(nqp::atkey(%lookup,$name),Nil)
    }

    # Find a lexical, regardless of whether it is declared by an AST node or
    # generated by a BEGIN-time effect. The AST lexical lookup table will be
    # cached on first use.
    method find-lexical(Str $name) {
        my $found := self.find-ast-lexical($name)
          // self.find-generated-lexical($name);
        self.IMPL-HIDES-META-NAME($name) ?? Nil !! $found
    }

    method require-succeed-handler() {
        nqp::bindattr_i(self,RakuAST::LexicalScope,'$!need-succeed-handler',1);
        Nil
    }

    # Marks this scope as having no use for its succeed payload, either
    # because the scope's own outcome is sunk or because it must produce
    # Nil, as a QUIT phaser does to report the exception handled. The
    # succeed handler then sinks the payload and produces Nil instead of
    # evaluating to it, and when/default compile their bodies as sunk.
    method set-nil-on-succeed() {
        nqp::bindattr_i(self,RakuAST::LexicalScope,'$!nil-on-succeed',1);
        Nil
    }

    method nil-on-succeed() { $!nil-on-succeed }

    # Marks this scope as producing its topic when its statements run
    # to the end, as a QUIT phaser does to hand back the exception it
    # did not succeed on.
    method set-topic-on-fallthrough() {
        nqp::bindattr_i(self,RakuAST::LexicalScope,'$!topic-on-fallthrough',1);
        Nil
    }

    method attach-catch-handler(RakuAST::Statement::Catch $catch) {
        $!catch-handlers
          ?? nqp::push($!catch-handlers, $catch)
          !! nqp::bindattr(self,RakuAST::LexicalScope,'$!catch-handlers',
              [$catch]
             );
        Nil
    }

    method attach-control-handler(RakuAST::Statement::Control $control) {
        $!control-handlers
          ?? nqp::push($!control-handlers,$control)
          !! nqp::bindattr(self,RakuAST::LexicalScope,'$!control-handlers',
               [$control]
             );
        Nil
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-CHECK-DECLARATIONS($resolver, $context);
    }

    # Check the declarations of the scope, which a node with more to
    # check at CHECK time calls from its own PERFORM-CHECK.
    method IMPL-CHECK-DECLARATIONS(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my %lookup;
        for self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations) {
            my $lexical-name := $_.lexical-name;
            if $lexical-name && nqp::not_i(nqp::eqaddr($_,self)) {
                if nqp::existskey(%lookup, $lexical-name) {
                    my $prev := nqp::atkey(%lookup,$lexical-name);

                    # A routine that follows a stub of its name rebinds the
                    # stub's lexical rather than declaring a second one.
                    if nqp::istype($prev,RakuAST::Routine)
                      && $prev.is-stub {
                        $_.set-replace-stub(True)
                          if nqp::can($_,'set-replace-stub')
                          && $_.multiness ne 'multi';
                        nqp::bindkey(%lookup,$lexical-name,$_);
                    }

                    # The lexicals a scope declares for itself are not in
                    # scope as its body is parsed, so the parser cannot
                    # report a redeclaration of one and this does.
                    elsif nqp::istype($prev,RakuAST::VarDeclaration::Implicit)
                      && $_.report-redeclaration {
                        my $exception := $resolver.build-exception(
                          'X::Redeclaration', :symbol($lexical-name)
                        );

                        # This scope is popped by the time its own check
                        # runs, so its pragmas are read from it and the
                        # resolver is asked only for the outer ones.
                        my $fatal := $!fatal
                          // $resolver.find-scope-property(-> $scope {
                                 $scope.fatal
                             });

                        # A declaration that cannot name the lexical takes
                        # it, and the scope gives its own up. A block cannot
                        # give up a topic it takes as a parameter.
                        my int $refused := !$_.shares-implicit
                          && nqp::istype(
                               $prev,
                               RakuAST::VarDeclaration::Implicit::BlockTopic
                             )
                          && ($prev.parameter || $prev.exception);

                        $prev.IMPL-SET-UNUSED
                          if !$_.shares-implicit && nqp::not_i($refused);

                        if $fatal || $refused {
                            $_.add-sorry($exception);
                        }
                        else {
                            my $tell-worries := $!tell-worries
                              // $resolver.find-scope-property(-> $scope {
                                      $scope.tell-worries
                                 });
                            $_.add-worry($exception)
                              if nqp::not_i(nqp::isconcrete($tell-worries))
                              || $tell-worries;
                        }

                        $resolver.add-node-with-check-time-problems($_)
                          if $_.has-check-time-problems;
                        nqp::bindkey(%lookup,$lexical-name,$_);
                    }
                    else {
                        # It will be two worries for var declaration,
                        # so skip one, not sure about others.
                        self.add-worry(
                          $resolver.build-exception('X::Redeclaration',
                            :symbol($_.declaration-name),
                            :what($_.declaration-kind)
                          )
                        ) unless nqp::istype($_,RakuAST::VarDeclaration);
                    }
                }
                else {
                    nqp::bindkey(%lookup,$lexical-name,$_);
                }
            }
        }

        for self.IMPL-UNWRAP-LIST(self.generated-lexical-declarations) {
            my $lexical-name := $_.lexical-name;
            if $lexical-name {
                if nqp::existskey(%lookup,$lexical-name) {
                    my $shadower := nqp::atkey(%lookup,$lexical-name);
                    unless nqp::eqaddr($shadower,$_) {
                        my $imported := nqp::istype(
                          $_,RakuAST::Declaration::Import
                        ) ?? $_.compile-time-value
                          !! Nil;

                        if $imported
                          && nqp::can($imported,'yada')
                          && $imported.yada
                          && nqp::can($shadower,'set-replace-stub') {
                            # A routine declaration that shadows an imported
                            # stub of the same name reuses the imported lexical
                            # slot rather than declaring its own.
                            $shadower.set-replace-stub(True);
                        }
                        else {
                            # The parser reports a redeclaration it found
                            # already declared. What is left here is a
                            # placeholder that follows the declaration.
                            if nqp::istype(
                              $_,RakuAST::VarDeclaration::Placeholder
                            ) {
                                # A method takes no placeholder parameter
                                # other than the `%_` it always has.
                                self.add-sorry(
                                  $resolver.build-exception('X::Redeclaration',
                                    # A placeholder is named as it is
                                    # written, twigil and all.
                                    :symbol($_.declared-name),
                                    :what($_.declaration-kind),
                                    :postfix('as a placeholder parameter')
                                  )
                                ) if $shadower.report-redeclaration
                                  || nqp::istype(self,RakuAST::Method)
                                       && $_.lexical-name ne '%_';
                            }
                            else {
                                self.add-sorry(
                                  $resolver.build-exception('X::Redeclaration',
                                    :symbol($_.declaration-name),
                                    :what($_.declaration-kind),
                                    :postfix('')
                                  )
                                );
                            }
                        }
                    }
                }
                else {
                    nqp::bindkey(%lookup,$lexical-name,$_);
                }
            }
        }
        # Check for variables that are declared after they have already
        # been used.  That's possible with dynamics and with variables
        # also declared in outer scope.
        my %declarations;
        my $variables-cache := $!variables-cache;
        while nqp::elems($variables-cache) {
            my $var := nqp::pop($variables-cache);

            if nqp::istype($var,RakuAST::Declaration) {
                # A lexical the scope makes exists from its entry, so a use
                # above a declaration that names it is not a use before it.
                nqp::bindkey(%declarations,$var.lexical-name,$var)
                  if $var.report-redeclaration
                  && !$var.shares-implicit;
            }
            else {
                if $var.is-resolved
                  && nqp::existskey(%declarations,$var.name) {
                    my $decl := nqp::atkey(%declarations,$var.name);

                    if nqp::istype($decl,RakuAST::VarDeclaration::Placeholder) {
                        $decl.add-sorry(
                          $resolver.build-exception(
                            'X::Placeholder::NonPlaceholder',
                            :placeholder($decl.declared-name),
                            :variable_name($var.name),
                            :decl(self.declarator // '')
                          )
                        )
                    }
                    else {
                        $decl.add-sorry(
                          $resolver.build-exception(
                            $var.postdeclaration-exception-name,
                            :symbol($decl.lexical-name)
                          )
                        );
                    }
                    $resolver.add-node-with-check-time-problems($decl);
                }
            }
        }
    }

    # This is only accurate after resolution - but since we only need it at
    # code-gen time, that's fine.
    method IMPL-HAS-CATCH-HANDLER() {
        $!catch-handlers ?? True !! False
    }

    method IMPL-HAS-CONTROL-HANDLER() {
        $!control-handlers ?? True !! False
    }

    # Hand the exception handlers attached to this scope, and the succeed
    # handler it was asked for, to another scope. Returns whether the
    # succeed handler moved.
    method IMPL-MOVE-HANDLERS-TO(RakuAST::LexicalScope $scope) {
        for $!catch-handlers // [] {
            $scope.attach-catch-handler($_);
        }
        nqp::bindattr(self,RakuAST::LexicalScope,
          '$!catch-handlers',nqp::null
        );
        for $!control-handlers // [] {
            $scope.attach-control-handler($_);
        }
        nqp::bindattr(self,RakuAST::LexicalScope,
          '$!control-handlers',nqp::null
        );

        if $!need-succeed-handler {
            nqp::bindattr_i(self,RakuAST::LexicalScope,
              '$!need-succeed-handler',0
            );
            $scope.require-succeed-handler;
            True
        }
        else {
            False
        }
    }

    method IMPL-WRAP-SCOPE-HANDLER-QAST(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $statements,
                            Bool :$is-handler
    ) {
        if $!topic-on-fallthrough {
            $statements := QAST::Stmts.new(
              $statements,
              QAST::Var.new(:name('$_'), :scope<lexical>)
            );
        }

        # If it's an exception handler, add rethrow logic.
        if $is-handler {
            $statements := QAST::Stmts.new(
                # Set up a generic exception rethrow, so that exception
                # handlers from unwanted frames will get skipped if the
                # code in our handler throws an exception.
                QAST::Op.new(:op<handle>,
                  $statements,
                  'CATCH',
                  QAST::Op.new(:op<rethrow>,
                    QAST::Op.new(:op<exception>)
                  )
                ),
                # Otherwise, rethrow the exception if we reach the end of
                # the handler without `succeed`ing (that handler is
                # wrapped outside of this one, just below)
                QAST::Op.new(:op<rethrow>,
                  QAST::Var.new(:name<EXCEPTION>, :scope<local>)
                )
            );
        }

        # Now wrap our own handlers.
        if $!need-succeed-handler || $!catch-handlers || $!control-handlers {
            my $handle := QAST::Op.new(:op<handle>, $statements);

            if $!need-succeed-handler {
                $handle.push('SUCCEED');
                my $payload := QAST::Op.new(:op<getpayload>,
                  QAST::Op.new(:op<exception>)
                );

                $handle.push(
                  QAST::Op.new(:op<p6return>,
                  $!nil-on-succeed
                    ?? QAST::Stmts.new(
                         QAST::Op.new(:op<p6sink>, $payload),
                         QAST::WVal.new(:value(Nil))
                       )
                    !! $payload
                  )
                );
            }
            self.IMPL-ADD-HANDLER($handle, 'CATCH')
              if $!catch-handlers;
            self.IMPL-ADD-HANDLER($handle, 'CONTROL')
              if $!control-handlers;

            $handle
        }
        else {
            $statements
        }
    }

    method IMPL-ADD-HANDLER(Mu $handle, str $handler) {
        $handle.push($handler);
        $handle.push(
          QAST::Stmt.new(
            QAST::Op.new(:op<call>,
              QAST::Var.new(:name('__' ~ $handler ~ '_HANDLER'),
                :scope<lexical>
              ),
              QAST::Op.new(:op<exception>)
            ),
            QAST::WVal.new(:value(Nil))
          )
        );
    }

    # Should return the lookup result for Failure
    method IMPL-FATALIZE {
        nqp::die("IMPL-FATALIZE NYI on " ~ self.HOW.name(self));
    }

    # Whether the &FATALIZE lookup this scope would wrap calls with has been
    # resolved. In the setting a block compiled before &FATALIZE is declared
    # has no resolution to wrap with.
    method IMPL-FATALIZE-RESOLVED { 1 }

    method IMPL-MAYBE-FATALIZE-QAST($qast) {
        self.IMPL-FATALIZE-QAST($qast, 0)
          if $!fatal
          || $!fatalize-failures && self.IMPL-FATALIZE-RESOLVED;

        $qast
    }

    method IMPL-FATALIZE-QAST($qast, $bool-context) {
        my &FATALIZE := self.IMPL-FATALIZE;

        # comes from setting, so guaranteed to be in an SC
        my $FATALIZE := QAST::WVal.new(:value(&FATALIZE));

        my constant BOOLIFY_FIRST_CHILD_OPS := nqp::hash(
          'if',           0,
          'unless',       0,
          'defor',        0,
          'hllbool',      0,
          'while',        0,
          'until',        0,
          'repeat_while', 0,
          'repeat_until', 0,
        );
        my constant BOOLIFY_FIRST_CHILD_CALLS := nqp::hash(
          '&prefix:<?>',   0,
          '&prefix:<so>',  0,
          '&prefix:<!>',   0,
          '&prefix:<not>', 0,
          '&defined',      0
        );

        if nqp::istype($qast,QAST::Op) {
            my str $op := $qast.op;
            if $op eq 'call'
              && nqp::istype(nqp::atpos($qast,0),QAST::WVal)
              && nqp::eqaddr(nqp::atpos($qast,0).value,&FATALIZE) {
                # We've been here before (tree with shared bits, presumably).
            }

            elsif nqp::existskey(BOOLIFY_FIRST_CHILD_OPS,$op)
              || ($op eq 'call' || $op eq 'callstatic')
              && nqp::existskey(BOOLIFY_FIRST_CHILD_CALLS,$qast.name) {

                my int $first := 1;
                for @($qast) {
                    self.IMPL-FATALIZE-QAST($_, $first);
                    $first := 0;
                }
            }
            elsif $op eq 'hllize' || $op eq 'ifnull' {
                # Identity wrappers codegen puts around a single leaf value:
                # the result is exactly one operand, so a boolified context
                # reaches through unchanged. Only such internal wrappers belong
                # here (a dynamic-var read lowers to
                # ifnull(getlexdyn, &DYNAMIC-FALLBACK),
                # whose fallback Failure a surrounding `//` defuses).
                # A user-level transparent construct like the right of `//`
                # or a ternary branch is deliberately absent: fatal throws
                # a Failure there
                self.IMPL-FATALIZE-QAST($_, $bool-context) for @($qast);
            }
            else {
                 self.IMPL-FATALIZE-QAST($_, 0) for @($qast);

                 # Don't wrap a flattening arg (the synthetic FLATTENABLE_LIST/
                 # HASH calls): :flat must stay on the real result, not on a
                 # FATALIZE wrapper. The operand is still fatalized above.
                 if !$bool-context
                  && ($op eq 'call'
                       || $op eq 'callstatic'
                       || $op eq 'callmethod')
                  && !$qast.flat {

                    if $qast.name eq '&fail' {
                        $qast.name('&die');
                    }

                    else {
                        my $new-node := QAST::Op.new(:$op,
                          :name($qast.name),
                          :node($qast.node),
                          :returns($qast.returns)
                        );
                        $new-node.push($qast.shift) while @($qast);
                        $qast.op('call');
                        $qast.name('');
                        $qast.push($FATALIZE);
                        $qast.push($new-node);
                    }
                 }
            }
        }
        elsif nqp::istype($qast,QAST::Want) {

            # The alternates render the same computation as the primary in
            # native kinds, which can never be a Failure, so only the primary
            # is walked. The primary may appear again as an alternate, and
            # walking it once keeps the cost linear.
            self.IMPL-FATALIZE-QAST($qast[0], 0) if $qast.elems;
        }
        elsif nqp::istype($qast,QAST::Block)
          || nqp::istype($qast,QAST::Stmt)
          || nqp::istype($qast,QAST::Stmts) {
            self.IMPL-FATALIZE-QAST($_, 0) for @($qast);
        }
    }
}

# Done by anything that is a declaration - that is, declares a symbol.
role RakuAST::Declaration {
    has str $!scope;

    # The scope providing this declaration's lexpad slot when that is not
    # the scope holding it in the tree. -n and -p hoist to the compunit
    # mainline, FIRST and POST to the scope the phaser is attached to.
    has RakuAST::LexicalScope $!hoisted-to;
    has int                   $!hoisted-by-phaser;

    method set-hoisted-to(RakuAST::LexicalScope $scope, :$by-phaser) {
        nqp::bindattr(self,RakuAST::Declaration,'$!hoisted-to',$scope);
        nqp::bindattr_i(self,RakuAST::Declaration,'$!hoisted-by-phaser',
          $by-phaser
        );
        Nil
    }

    method hoisted-to() { $!hoisted-to }

    method is-hoisted-to-outer(--> Bool) {
        nqp::isconcrete($!hoisted-to)
    }

    # Returns the default scope of this kind of declaration.
    method default-scope() {
        nqp::die('default-scope is not implemented on ' ~ self.HOW.name(self))
    }

    # Returns the list of allowed scopes for this kind of declaration.
    method allowed-scopes() {
        nqp::die('allowed-scopes is not implemented on ' ~ self.HOW.name(self))
    }

    method check-scope(RakuAST::Resolver $resolver, str $declaration) {
        my $scope := self.scope;
        my int $ok;
        for self.IMPL-UNWRAP-LIST(self.allowed-scopes) {
            if $_ eq $scope {
                $ok := 1;
                last;
            }
        }
        self.add-sorry:
            $resolver.build-exception: 'X::Declaration::Scope', :$scope, :$declaration
            unless $ok;

        if $scope eq 'our'
                && nqp::istype($resolver.find-attach-target('package'), RakuAST::Role) {
            # A RakuAST::PackageInstaller (Package, Type::Subset, Type::Enum,
            # ...) with a non-installable name installs no symbol. For that
            # case 'our' has no observable effect and the check would be a
            # false positive. Routines and variables install through other
            # paths. The strict check applies to them.
            my $anonymous-package := False;
            if nqp::istype(self, RakuAST::PackageInstaller) {
                my $name := self.name;
                $anonymous-package := !(nqp::istype($name, RakuAST::Name)
                    && nqp::isconcrete($name)
                    && $name.is-installable);
            }
            unless $anonymous-package {
                self.add-sorry:
                    $resolver.build-exception: 'X::Declaration::OurScopeInRole', :$declaration;
            }
        }
    }

    # Gets the scope of this declaration.
    method scope() {
        my str $scope := $!scope;
        nqp::isnull_s($scope) || $scope eq ''
            ?? self.default-scope
            !! $scope
    }

    # Change the scope of this declaration. Passing the empty string will set
    # it back to the default scope for this element type.
    method replace-scope(str $scope) {
        nqp::bindattr_s(self,RakuAST::Declaration,'$!scope',
          $scope eq '' ?? nqp::null_s !! $scope
        );
        Nil
    }

    # Tests if this is a lexical declaration (`my` or `state` scope).
    method is-lexical(--> Bool) {
        my constant SCOPES := nqp::hash('my', 0, 'state', 0);
        nqp::existskey(SCOPES,self.scope)
    }

    # Tests if this declaration should be gathered as a lexical declaration.
    # By default, anything that is lexically scoped will be, however some
    # things (such as packages) perform their own, more imperative, logic
    # for doing installation.
    method is-simple-lexical-declaration() { self.is-lexical }

    method report-redeclaration() { True }

    # Whether the declaration names a lexical that an implicit declaration of
    # its scope already makes, rather than declaring one of its own.
    method shares-implicit() { False }

    # Offer the declaration that lexical. Most kinds of declaration have no
    # say, and one that needs a container of its own declines.
    method claim-implicit() { Nil }

    method declaration-kind() { 'symbol' }

    method declaration-name() { self.lexical-name }

    # Whether a FIRST or POST phaser moved the declaration out of the block it
    # makes of its statement.
    method IMPL-HOISTED-BY-PHASER() { $!hoisted-by-phaser }

    # Whether this declaration installs a symbol into the enclosing scope.
    # Used by the block-or-hash disambiguation: a `{ }` with a leading pair is
    # a block if it declares a symbol. An `anon`-scoped declaration installs
    # none, so it does not, unless it installs more than its own name (an enum
    # installs its values) and overrides this.
    method IMPL-INSTALLS-ENCLOSING-SYMBOL() { self.scope ne 'anon' }
}

# Done by anything that may make implicit declarations. For example, a package
# declares $?PACKAGE inside of it, a sub declares a fresh $_, $/, and $!, etc.
# While a declaration is considered something external to a node, and so exposed
# to the enclosing lexical scope, implicit declarations are considered as being
# on the inside; this makes a difference in the case the node is also doing
# RakuAST::LexicalScope and is thus a lexical scope boundary.
role RakuAST::ImplicitDeclarations {
    has List $!implicit-declarations-cache;

    # A node typically implements this to specify the implicit declarations
    # that it makes. This is called once per instance of a node and then
    # remains constant. Nodes that may be mutated must instead implement
    # get-implicit-declarations and handle the caching themselves.
    method PRODUCE-IMPLICIT-DECLARATIONS() {
        []
    }

    # Drop the implicit declarations so the next request produces them
    # anew.
    method IMPL-CLEAR-IMPLICIT-DECLARATIONS() {
        nqp::bindattr(self, RakuAST::ImplicitDeclarations, '$!implicit-declarations-cache', Mu);
    }

    # Get a list of the implicit declarations.
    method get-implicit-declarations() {
        $!implicit-declarations-cache //
            nqp::bindattr(self, RakuAST::ImplicitDeclarations,
                '$!implicit-declarations-cache',
                self.PRODUCE-IMPLICIT-DECLARATIONS())
    }
}

# A lexical declaration that comes from an external symbol (for example, the
# setting or an EVAL).
class RakuAST::Declaration::External
  is RakuAST::Node
  does RakuAST::Declaration
{
    has str $.lexical-name;
    has Mu $!native-type;

    # Must not be assumed constant in this base-class.
    has Mu $.maybe-compile-time-value;

    method new(
      str :$lexical-name,
       Mu :$native-type,
       Mu :$maybe-compile-time-value is raw
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Declaration::External,
          '$!lexical-name',$lexical-name
        );
        nqp::bindattr($obj,RakuAST::Declaration::External,
          '$!native-type',$native-type
        );
        nqp::bindattr($obj,RakuAST::Declaration::External,
          '$!maybe-compile-time-value',$maybe-compile-time-value
        );
        $obj
    }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context, Mu :$rvalue) {
        my $returns := $!native-type;
        QAST::Var.new(:name($!lexical-name),
          # Potentially l-value native lookups need a lexicalref.
          :scope(nqp::objprimspec($returns) && !$rvalue
            ?? 'lexicalref'
            !! 'lexical'
          ),
          :$returns
        )
    }

    method default-scope() { 'my' }

    method allowed-scopes() { self.IMPL-WRAP-LIST(['my']) }

    method generate-lookup() {
        my $lookup := RakuAST::Var::Lexical.new($!lexical-name);
        $lookup.set-resolution(self);
        $lookup
    }
}

role RakuAST::Declaration::Mergeable {
    method is-stub() {
        if nqp::istype(self,RakuAST::Declaration::LexicalPackage)
          && self.package-is-stub {
            True
        }
        else {
            my $how  := self.return-type.HOW;
            my $name := $how.HOW.name($how);
            ($name eq 'Metamodel::PackageHOW' || $name eq 'KnowHOW')
              ?? True
              !! False
        }
    }

    method merge(RakuAST::Declaration $other, RakuAST::Resolver :$resolver!) {
        my $target := self.compile-time-value;
        my $source := $other.compile-time-value;

        my $loader := nqp::gethllsym('Raku','ModuleLoader');

        if $other.is-stub {
            # Source is a stub. We can safely merge the symbols
            # from source into the target that's importing them.
            $other.defuse-stub if nqp::istype($other,RakuAST::Package);
            $loader.merge_globals($target.WHO, $source.WHO);
        }

        elsif self.is-stub {
            # The tricky case: here the interesting package is the
            # one in the module. So we merge the other way around
            # and install that as the result.
            $*COMPILING_CORE_SETTING
              ?? $loader.merge_globals(
                   nqp::getattr($source.WHO,Map,'$!storage'),
                   nqp::getattr($target.WHO,Map,'$!storage')
                 )
              !! $loader.merge_globals($source.WHO, $target.WHO);
            self.set-value($source);
        }

        elsif nqp::can(self,'lexical-name')
          && nqp::eqat(self.lexical-name,'&',0) {

            # There's already a symbol. However, we may be able to merge
            # if both are multis and have onlystar dispatchers.
            if nqp::can($target,'is_dispatcher') && $target.is_dispatcher
              && nqp::can($source,'is_dispatcher') && $source.is_dispatcher
              && $target.onlystar
              && $source.onlystar {
                # Replace installed one with a derived one, to avoid any
                # weird action at a distance.
                $target := $target.derive_dispatcher;
                self.set-value($target);

                # Incorporate dispatchees of foreign proto, avoiding
                # duplicates.
                my %seen;
                for $target.dispatchees {
                    nqp::bindkey(%seen,$_.static_id,$_);
                }
                for $source.dispatchees {
                    $target.add_dispatchee($_)
                      unless nqp::existskey(%seen,$_.static_id);
                }
                return;
            }

            # "Latest wins" semantics for functions
            self.set-value($source);
        }
        elsif nqp::can($other,'lexical-name')
          && $other.lexical-name eq '%?REQUIRE-SYMBOLS' {
            # Nothing to do - the existing symbol suffices
        }
        elsif nqp::istype($other,RakuAST::VarDeclaration::Implicit::EnumValue) {
            self.set-value(
              $resolver.build-exception('X::PoisonedAlias',
                :alias(self.lexical-name),
                :package-type<enum>,
                :package-name($other.value.HOW.name($other.value)),
              ).Failure
            );
        }
        else {
            $resolver.panic(
              $resolver.build-exception('X::Redeclaration',
                :symbol(nqp::can(self,'lexical-name')
                  ?? self.lexical-name
                  !! ''
                )
              )
            );
        }
    }

    method set-value(Mu $value) { ... }
}

# A lexical declaration that comes with an external symbol, which has a fixed
# value available during compilation.
class RakuAST::Declaration::External::Constant
  is RakuAST::Declaration::External
  does RakuAST::CompileTimeValue
  does RakuAST::Declaration::Mergeable
{
    has Mu $.compile-time-value;

    method new(str :$lexical-name!, Mu :$compile-time-value! is raw) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Declaration::External,
          '$!lexical-name',$lexical-name
        );
        nqp::bindattr($obj, RakuAST::Declaration::External::Constant,
          '$!compile-time-value',$compile-time-value
        );
        $obj
    }

    method set-value(Mu $compile-time-value is raw) {
        nqp::bindattr(self,RakuAST::Declaration::External::Constant,
          '$!compile-time-value', $compile-time-value
        );
    }

    method return-type() { $!compile-time-value.WHAT }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context, Mu :$rvalue) {
        my $value := $!compile-time-value;
        $context.ensure-sc($value);
        QAST::WVal.new(:$value)
    }
}

# A lexical declaration that comes with an external symbol, which has a fixed
# value available during compilation. A lookup happens at runtime, except
# where the optimize pass folds a bound once constant term to its value.
class RakuAST::Declaration::External::Setting
  is RakuAST::Declaration::External
  does RakuAST::CompileTimeValue
  does RakuAST::Declaration::Mergeable
{
    has Mu $.compile-time-value;

    method new(str :$lexical-name!, Mu :$compile-time-value! is raw) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Declaration::External,
          '$!lexical-name',$lexical-name
        );
        nqp::bindattr($obj, RakuAST::Declaration::External::Setting,
          '$!compile-time-value',$compile-time-value
        );
        $obj
    }

    method set-value(Mu $compile-time-value is raw) {
        nqp::bindattr(self, RakuAST::Declaration::External::Setting,
          '$!compile-time-value', $compile-time-value
        );
    }

    method return-type() { $!compile-time-value.WHAT }
}

# An imported lexical declaration. Has a compile-time value. Must create a
# lexical slot for itself in the scope it is installed in.
class RakuAST::Declaration::Import
  is RakuAST::Declaration::External::Constant
{
    method meta-object() { self.compile-time-value }

    method IMPL-QAST-DECL(RakuAST::IMPL::QASTContext $context) {
        my $value := self.compile-time-value;
        $context.ensure-sc($value);
        QAST::Var.new(:name(self.lexical-name), :scope<lexical>, :decl<static>,
          :$value
        )
    }
}

# A lexical declaration that points to a package. Generated as part of package
# installation in RakuAST::Package, and installed as a generated lexical in a
# RakuAST::LexicalScope.
class RakuAST::Declaration::LexicalPackage
  is RakuAST::Node
  does RakuAST::Declaration
  does RakuAST::CompileTimeValue
  does RakuAST::Declaration::Mergeable
{
    has str                  $.lexical-name;
    has Mu                   $.compile-time-value;
    has RakuAST::Declaration $.package;

    method new(
                        str :$lexical-name!,
                         Mu :$compile-time-value! is raw,
       RakuAST::Declaration :$package!
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Declaration::LexicalPackage,
          '$!lexical-name',$lexical-name
        );
        nqp::bindattr($obj,RakuAST::Declaration::LexicalPackage,
          '$!compile-time-value',$compile-time-value
        );
        nqp::bindattr($obj,RakuAST::Declaration::LexicalPackage,
          '$!package',$package
        );
        $obj
    }

    method set-value(Mu $compile-time-value is raw) {
        $!package.defuse-stub
          if !$!package.is-stub
          && nqp::not_i(
               nqp::istype($compile-time-value.HOW,Metamodel::PackageHOW)
             );
        nqp::bindattr(self,RakuAST::Declaration::LexicalPackage,
          '$!compile-time-value',$compile-time-value
        );
    }

    method package-is-stub() { $!package.is-stub }

    method return-type() { $!compile-time-value.WHAT }

    method IMPL-QAST-DECL(RakuAST::IMPL::QASTContext $context) {
        my $value := $!compile-time-value;
        $context.ensure-sc($value);
        QAST::Var.new(:name($!lexical-name), :scope<lexical>, :decl<static>,
          :$value
        )
    }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context, Mu :$rvalue) {
        my $value := $!compile-time-value;
        $context.ensure-sc($value);
        QAST::WVal.new(:$value)
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context, *%opts) {
        self.IMPL-LOOKUP-QAST($context)
    }
}

# A constant value that has been resolved. Has a compile time value, and the
# resolution always compiles into that. The name it was looked up under is
# not preserved.
class RakuAST::Declaration::ResolvedConstant
  is RakuAST::Node
  does RakuAST::Declaration
  does RakuAST::CompileTimeValue
{
    has Mu $.compile-time-value;

    method new(Mu :$compile-time-value! is raw) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Declaration::ResolvedConstant,
          '$!compile-time-value',$compile-time-value
        );
        $obj
    }

    method return-type() { $!compile-time-value.WHAT }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context) {
        self.IMPL-LOOKUP-QAST($context)
    }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context, Mu :$rvalue) {
        my $value := $!compile-time-value;
        $context.ensure-sc($value);
        QAST::WVal.new(:$value)
    }

    method default-scope() { 'package' }

    method allowed-scopes() { self.IMPL-WRAP-LIST(['package']) }

    method IMPL-CAN-INTERPRET() { True }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        $!compile-time-value
    }
}

# Done by anything that is a lookup of a symbol. May or may not need resolution
# at compile time.
role RakuAST::Lookup {
    has RakuAST::Declaration $!resolution;

    # Set by the optimize pass when the name still reaches the declaration
    # the lookup resolved to, so a native argument may pass by value on
    # that declaration's word. A declaration parsed after the use takes
    # the call at run time, and the reference stays without the mark.
    has int $!value-args;

    # Set by the optimize pass when the name is bound once, so a call
    # through this lookup finds its callee by a static lookup, which the
    # VM may resolve a single time. An operator or call lookup keeps its
    # own mark and answers the call op from that.
    has int $!static-lookup;

    # Set when a heredoc body may not use a name the lookup resolves, to 1
    # when it is hidden where the body is written, 2 when it is ambiguous, 3
    # when it is not declared where the heredoc starts and 4 once reported.
    has int $!heredoc-refused;
    has str $!heredoc-refused-name;

    method needs-resolution() { True }
    method is-resolved(--> Bool) { nqp::isconcrete($!resolution) }

    method resolution() {
        if nqp::isconcrete($!resolution) {
            $!resolution
        }
        else {
            my $prefix := nqp::istype(self,RakuAST::Type::Simple)
              ?? "'" ~ self.name.canonicalize ~ "'"
              !! "This element";

            nqp::die(
              $prefix ~ ' has not been resolved. Type: ' ~ self.HOW.name(self)
            );
        }
    }
    
    method resolved-value() { self.resolution.compile-time-value }

    method set-resolution(RakuAST::Node $resolution) {
        nqp::bindattr(self, RakuAST::Lookup,'$!resolution',$resolution)
          unless $!heredoc-refused;
    }

    # Notes why the heredoc body being parsed may not use a name the lookup
    # does not resolve itself, if so.
    method IMPL-NOTE-HEREDOC-REFUSAL(RakuAST::Resolver $resolver, str $name) {
        my str $refusal := $resolver.IMPL-HEREDOC-REFUSED($name);
        self.IMPL-HEREDOC-REFUSE($refusal, $name) if $refusal;
        Nil
    }

    method IMPL-SET-VALUE-ARGS(int $on) {
        nqp::bindattr_i(self,RakuAST::Lookup,'$!value-args',$on)
    }

    method IMPL-SET-STATIC-LOOKUP(int $on) {
        nqp::bindattr_i(self,RakuAST::Lookup,'$!static-lookup',$on)
    }

    method IMPL-CALL-OP() { $!static-lookup ?? 'callstatic' !! 'call' }

    # Notes why the heredoc body being parsed may not use the name. The
    # lookup then takes no resolution, also not at check time.
    method IMPL-HEREDOC-REFUSE(str $refusal, str $name) {
        unless $!heredoc-refused {
            nqp::bindattr_i(self,RakuAST::Lookup,'$!heredoc-refused',
              $refusal eq 'hidden' ?? 1 !! $refusal eq 'ambiguous' ?? 2 !! 3);
            nqp::bindattr_s(self,RakuAST::Lookup,'$!heredoc-refused-name',
              $name
            );
        }
        Nil
    }

    method IMPL-HEREDOC-SYMBOL(str $name) { $name }

    # Reports a name a heredoc body may not use. One that is not declared
    # where the heredoc starts is left to be reported as undeclared.
    method IMPL-HEREDOC-REPORT(RakuAST::Resolver $resolver) {
        my int $refused := $!heredoc-refused;
        if $refused == 1 || $refused == 2 {
            my $ex := $resolver.build-exception($refused == 1
                ?? 'X::Syntax::Heredoc::HiddenName'
                !! 'X::Syntax::Heredoc::AmbiguousName',
              :symbol(self.IMPL-HEREDOC-SYMBOL($!heredoc-refused-name))
            );
            self.IMPL-LOCATE-EXCEPTION($ex);
            $resolver.add-sorry($ex);
            nqp::bindattr_i(self,RakuAST::Lookup,'$!heredoc-refused',4);
        }
        $refused == 1 || $refused == 2 || $refused == 4
    }

    # Whether the lookup resolves to the value the name has in the setting.
    method IMPL-RESOLVES-TO-SETTING(str $name) {
        my $resolution := $!resolution;
        return False
          unless nqp::isconcrete($resolution)
          && nqp::istype($resolution,RakuAST::CompileTimeValue);

        return True
          if nqp::istype($resolution,RakuAST::Declaration::External::Setting)
          && $resolution.lexical-name eq $name;

        my $resolver := nqp::getlexdyn('$*R');
        return False if nqp::isnull($resolver)
          || nqp::not_i(nqp::isconcrete($resolver));

        my $setting := $resolver.resolve-lexical-constant-in-setting($name);
        nqp::isconcrete($setting)
          && nqp::istype($setting,RakuAST::CompileTimeValue)
          && nqp::eqaddr(
               $resolution.compile-time-value,
               $setting.compile-time-value
             )
    }

    # Given a resolved routine and the compile-time argument types and native
    # flags, return the native return type of the single candidate the call
    # settles on, or NQPMu when it settles on none or on a non-native one.
    # A literal-flagged argument is trusted here because the flags read a
    # literal exactly as the call site passes it: native when paired with a
    # native argument, the boxed value otherwise.
    method IMPL-NATIVE-RETURN-TYPE($routine, @types, @flags) {
        my $callee;  # defaults to NQPMu

        if nqp::can($routine,'is_dispatcher') && $routine.is_dispatcher {
            if $routine.onlystar {
                my @result := $routine.analyze_dispatch(@types, @flags);
                $callee := nqp::atpos(@result,1)
                  if nqp::iseq_i(nqp::atpos(@result,0),1);
            }
        }   

        elsif nqp::can($routine, 'signature') {
            $callee := $routine if nqp::iseq_i(
              nqp::p6trialbind($routine.signature,@types,@flags),1
            );
        }

        # An `is rw` routine yields an assignable container, not a value to
        # unbox. Leave its result alone so lvalue use keeps working.
        nqp::can($callee,'returns')  # fails for NQPMu
          ?? nqp::can($callee,'rw') && $callee.rw
            ?? NQPMu
            !! nqp::objprimspec(my $ret := $callee.returns)
              ?? $ret
              !! NQPMu
          !! NQPMu
    }

    # Attach a settled native return type to a call. The bare call stays the
    # default of a QAST::Want, so a context wanting the boxed object never
    # unboxes and escape values like a Failure or Nil flow through. Every
    # native want takes the typed alternative, which unboxes into the return
    # kind and lets the QAST compiler widen across native kinds from there.
    method IMPL-NATIVE-RETURN-WANT(Mu $call, Mu $type) {
        my $native := $call.shallow_clone;
        $native.returns($type);
        QAST::Want.new(:named($call.named),
          $call,
          'Ii', $native,
          'Nn', $native,
          'Ss', $native
        )
    }

    # Returns information to report in an X::Undeclared::Symbols exception.
    # Returns Nil if it should not be reported there, otherwise should be
    # an instance of RakuAST::UndeclaredSymbolDescription.
    method undeclared-symbol-details() { Nil }

    # Native variable arguments compile to lexicalref/attributeref scope so
    # a callee with an "is rw" parameter can write back through them. When
    # this lookup resolves to a routine the name still reaches and no
    # candidate the call can reach declares the matching parameter rw, the
    # argument is compiled as a value read instead, which spares the
    # reference object and lets the dispatch see the native. A container
    # argument is read when the callee binds it, after every argument
    # was evaluated, so a later argument that writes the variable is
    # seen by the callee. A value read where the argument
    # stands would not be, so an impure argument after the read is
    # evaluated into a temporary in the read's own slot, ahead of the
    # read. A chain op evaluates a later link's operand only when the
    # earlier links hold, so no operand may move across a link: a link
    # whose right operand is impure keeps its references instead, and
    # restores the reference of the middle operand it shares with the
    # link before it.
    method IMPL-SIMPLIFY-REF-ARGS(Mu $call) {
        return $call if $*COMPILING_CORE_SETTING || !$!value-args;

        return $call
          unless self.is-resolved
          && nqp::istype(self.resolution,RakuAST::CompileTimeValue);

        my $routine := self.resolved-value;
        return $call
          unless nqp::isconcrete($routine)
          && nqp::istype($routine,Code);

        # The callee is the first child when the call is not made by name.
        my int $start := $call.name ?? 0 !! 1;
        my int $n     := $call.elems;

        # The positional count decides which candidates the call can
        # reach. A flattened argument makes it, and the positions of the
        # arguments after it, unknowable at compile time.
        my int $positionals;
        my int $flat;
        my int $scan := $start;
        my @object-args;
        while $scan < $n {
            my $arg := $call.list[$scan];
            $flat := 1 if $arg.flat;
            unless $arg.named {
                nqp::push(
                  @object-args,
                  !$flat
                    && (nqp::istype($arg, QAST::WVal)
                         || nqp::istype($arg, QAST::Var)
                         && !$arg.decl
                         && nqp::not_i(nqp::objprimspec($arg.returns))
                       )
                );
                ++$positionals;
            }
            ++$scan;
        }
        $positionals := -1 if $flat;

        # The named arguments are evaluated after every positional one,
        # whatever their place in the list. A value read an earlier pass
        # settled counts as a read here, so the analysis may run again
        # when a later argument joins the call. The first argument needs
        # no impure note, as nothing reads before it.
        my @reads;
        my @hoist;
        my @named;
        my int $impure;
        my int $condition-read;
        my int $first-read := -1;
        my int $past-flat;
        my int $pos;
        my int $child := $start;
        while $child < $n {
            my $arg := $call.list[$child];
            $past-flat := 1 if $arg.flat;
            if $arg.named {
                nqp::push(@named, $child) unless self.IMPL-ARG-IS-PURE($arg);
            }
            else {
                if !$past-flat && nqp::istype($arg, QAST::Var)
                    && nqp::objprimspec($arg.returns) {
                    my str $scope := $arg.scope;
                    if ($scope eq 'lexicalref' || $scope eq 'attributeref')
                        && self.IMPL-PARAM-NEVER-RW($routine, $pos, $positionals) {
                        $arg.scope($scope eq 'lexicalref' ?? 'lexical' !! 'attribute');
                        $arg.annotate('native-value-read', 1);
                        nqp::push(@reads, $arg);
                        $first-read := $child if $first-read < 0;
                    }
                    elsif $scope eq 'lexical' || $scope eq 'attribute' {
                        nqp::push(@reads, $arg);
                        $first-read := $child if $first-read < 0;
                    }
                }
                elsif !$past-flat && self.IMPL-ARG-IS-SLOT($arg) {
                    nqp::push(@reads, $arg.list[$arg.elems - 1]);
                    $first-read := $child if $first-read < 0;
                }
                elsif !$past-flat
                    && nqp::isconcrete(my $cond := self.IMPL-ARG-CONDITION-READ($arg))
                    && ($cond.ann('native-value-read')
                        || self.IMPL-PARAM-NEVER-RW($routine, $pos, $positionals, :value, :@object-args)) {
                    unless $cond.ann('native-value-read') {
                        $cond.scope($cond.scope eq 'lexicalref' ?? 'lexical' !! 'attribute');
                        $cond.annotate('native-value-read', 1);
                    }
                    nqp::push(@reads, $cond);
                    $condition-read := 1;
                    $first-read := $child if $first-read < 0;
                }
                elsif $child > $start && !self.IMPL-ARG-IS-PURE($arg) {
                    # The hoist list notes what may move, while the note
                    # of impurity also serves a chain link whose read
                    # sits in the link before it.
                    $impure := 1;
                    nqp::push(@hoist, $child) if $first-read >= 0;
                }
                ++$pos;
            }
            ++$child;
        }
        my str $op := $call.op;
        my int $chained := $op eq 'chain' || $op eq 'chainstatic';
        if $chained && $impure {
            # No operand may move across a link, so the link keeps its
            # references, and takes back the middle operand it shares
            # with the link before it.
            for @reads {
                self.IMPL-RESTORE-REF($_);
            }
            my $left := $call.list[$start];
            if nqp::istype($left, QAST::Op)
                && ($left.op eq 'chain' || $left.op eq 'chainstatic') {
                self.IMPL-RESTORE-REF($left.list[$left.elems - 1]);
            }
        }
        elsif !$chained && $first-read >= 0 {
            nqp::splice(@hoist, @named, nqp::elems(@hoist), 0);
            # A conditional takes its branch where it stands and yields the
            # variable the callee reads as it binds. Only the reference gives
            # both, so a call moving an argument past one keeps its references.
            if $condition-read && nqp::elems(@hoist) {
                for @reads {
                    self.IMPL-RESTORE-REF($_);
                }
                return $call;
            }
            # A native reference cannot survive a value temporary, so a
            # call with one among the arguments to move keeps all its
            # references instead, and the callee reads them as it binds.
            for @hoist -> int $k {
                if self.IMPL-ARG-RESULT-REF($call.list[$k]) {
                    for @reads {
                        self.IMPL-RESTORE-REF($_);
                    }
                    return $call;
                }
            }
            if nqp::elems(@hoist) {
                # A slot an earlier pass built keeps its read last, so
                # the new temporaries go in ahead of it.
                my $slot;
                my $read;
                if self.IMPL-ARG-IS-SLOT($call.list[$first-read]) {
                    $slot := $call.list[$first-read];
                    $read := nqp::pop($slot.list);
                }
                else {
                    $slot := QAST::Stmts.new();
                    $read := $call.list[$first-read];
                }
                for @hoist -> int $k {
                    my $arg := $call.list[$k];
                    my $use := self.IMPL-BIND-TEMPORARY($slot, '_native_read_', $arg);
                    $use.named($arg.named) if $arg.named;
                    $use.flat(1) if $arg.flat;
                    $call.list[$k] := $use;
                }
                $slot.push($read);
                $call.list[$first-read] := $slot;
            }
        }
        $call
    }

    # Whether the given argument code may keep its place while another
    # moves across it: it writes nothing, and what it yields does not
    # depend on where it runs, as a variable argument is read when the
    # callee binds it anyway.
    method IMPL-ARG-IS-PURE(Mu $node) {
        if nqp::istype($node, QAST::Var) {
            !$node.decl
        }
        elsif nqp::istype($node,QAST::Stmts) || nqp::istype($node,QAST::Stmt) {
            for $node.list {
                return 0 unless self.IMPL-ARG-IS-PURE($_);
            }
            1
        }
        elsif nqp::istype($node,QAST::Want) {
            my @nodes := $node.list;
            my int $n := nqp::elems(@nodes);
            my int $i;
            nqp::while(
              nqp::islt_i($i,$n)
                && self.IMPL-ARG-IS-PURE(nqp::atpos(@nodes,$i)),
              ($i := $i + 2)
            );
            nqp::isge_i($i,$n)  # no non-pure args found?
        }
        else {
            nqp::istype($node,QAST::IVal)
              || nqp::istype($node,QAST::NVal)
              || nqp::istype($node,QAST::SVal)
              || nqp::istype($node,QAST::WVal)
        }
    }


    # Whether the given argument code is a temporary slot this pass built.
    # Such a slot ends in a settled value read, or in a two operand
    # conditional whose condition is one.
    method IMPL-ARG-IS-SLOT(Mu $node) {

        if nqp::istype($node,QAST::Stmts)
          && nqp::elems(my @nodes := $node.list) {
            my $last := nqp::atpos(@nodes,-1);
            $last := self.IMPL-ARG-CONDITION-READ($last)
              unless nqp::istype($last,QAST::Var);

            nqp::istype($last,QAST::Var)
              && nqp::istrue($last.ann('native-value-read'))
        }
        else {
            0
        }
    }

    # The native variable a two operand conditional argument yields when its
    # branch does not run, behind any wrapper of a single statement, or Mu.
    # Only a pure branch, as an impure one could write the variable first.
    method IMPL-ARG-CONDITION-READ(Mu $node) {
        nqp::while(
          (nqp::istype($node,QAST::Stmts) || nqp::istype($node,QAST::Stmt))
            && nqp::iseq_i($node.elems,1),
          ($node := nqp::atpos($node.list,0))
        );

        if nqp::istype($node,QAST::Op)
          && ($node.op eq 'if' || $node.op eq 'unless')
          && nqp::iseq_i(nqp::elems(my @nodes := $node.list),2)
          && self.IMPL-ARG-IS-PURE(nqp::atpos(@nodes,1))
          && nqp::istype((my $cond := nqp::atpos(@nodes,0)),QAST::Var)
          && !$cond.decl
          && nqp::objprimspec($cond.returns) {
            my str $scope := $cond.scope;
            $scope eq 'lexicalref'
              || $scope eq 'attributeref'
              || $cond.ann('native-value-read')
              ?? $cond
              !! Mu
        }
        else {
            Mu
        }
    }

    # Whether the given argument code's result may be a native reference,
    # behind any statement wrappers. A native assignment to a lexical
    # reference yields the reference unless the QAST compiler finds the
    # lexical declared and lowers the assignment to a bind. An assignment
    # to an attribute reference always lowers.
    method IMPL-ARG-RESULT-REF(Mu $node) {
        $node := self.IMPL-ARG-RESULT-NODE($node);
        if nqp::istype($node, QAST::Op) && nqp::eqat($node.op, 'assign_', 0) {
            my $target := $node.list[0];
            return nqp::istype($target, QAST::Var)
                ?? $target.scope eq 'lexicalref'
                !! self.IMPL-ARG-RESULT-REF($target);
        }
        nqp::istype($node, QAST::Var) && nqp::objprimspec($node.returns)
            && ($node.scope eq 'lexicalref' || $node.scope eq 'attributeref')
    }

    # Put a native variable read this pass settled back to its reference
    # form, reaching the condition of a conditional through its code. A
    # value read that never was a reference, the lookup of a read-only
    # native parameter among them, stays as it is.
    method IMPL-RESTORE-REF(Mu $node) {
        $node := self.IMPL-ARG-CONDITION-READ($node)
          unless nqp::istype($node,QAST::Var);
            
        if nqp::istype($node,QAST::Var) 
          && nqp::objprimspec($node.returns)
          && $node.ann('native-value-read') {
            my str $scope := $node.scope;
            $node.scope('lexicalref')   if $scope eq 'lexical';
            $node.scope('attributeref') if $scope eq 'attribute';
        }
        Nil
    }

    # Whether the parameter binding positional argument $i is known to be
    # non-rw in every candidate of $routine the call can reach. A call of
    # $positionals positional arguments reaches no candidate that requires
    # more or admits fewer, so such a candidate has no say. A count of -1
    # is one the call cannot know. Every candidate has its say then, and
    # one whose arity and count differ keeps the reference, since whether
    # the run time count reaches it cannot be checked. Any candidate
    # that cannot be introspected, or that has no positional parameter
    # at the position, means the reference must be kept. A slurpy positional
    # binds its own position and every one after it.
    # With :value the callee must bind a boxed value just as it binds the
    # reference, so no raw or container keeping parameter, and no candidate
    # within reach taking a native where @object-args knows of an object.
    method IMPL-PARAM-NEVER-RW(
       Mu  $routine,
      int  $i,
      int  $positionals,
          :$value,
          :@object-args
    ) {
        # The routine and its candidates are read through their attributes:
        # a method lookup on a mixin type, which a candidate with a typed
        # return has, can miss where its method cache is not published.
        # A dispatcher holds a dispatchee list, and the flag bit is the one
        # the onlystar method reads.
        my @candidates;
        my int $dispatcher;

        if nqp::istype($routine,Routine)
          && nqp::defined(nqp::getattr($routine,Routine,'@!dispatchees')) {
            return 0 unless nqp::getattr_i($routine,Routine,'$!flags') +& 0x04;

            $dispatcher := 1;
            for nqp::getattr($routine,Routine,'@!dispatchees') {
                nqp::push(@candidates,$_);
            }
        }
        else {
            nqp::push(@candidates,$routine);
        }

        for @candidates {
            return 0 unless nqp::istype($_,Code);

            my $sig := nqp::getattr($_,Code,'$!signature');
            return 0 unless nqp::isconcrete($sig);

            # The count is Inf for a slurpy, so the compares are numeric.
            my int $arity := nqp::getattr_i($sig,Signature,'$!arity');
            my $count := nqp::getattr($sig,Signature,'$!count');

            if $positionals >= 0 {
                next
                  if nqp::islt_n($positionals,$arity)
                  || nqp::isgt_n($positionals,$count);
            }
            else {
                return 0 unless nqp::iseq_n($arity,$count);
            }

            my $param;
            my int $pos;
            my int $object-miss;
            for nqp::getattr($sig,Signature,'@!params') {
                my int $flags := nqp::getattr_i($_,Parameter,'$!flags');
                unless nqp::getattr($_,Parameter,'@!named_names')
                  || $flags +& (nqp::const::SIG_ELEM_SLURPY_NAMED
                        +| nqp::const::SIG_ELEM_IS_CAPTURE) {

                    if $flags +& (nqp::const::SIG_ELEM_SLURPY_POS
                      +| nqp::const::SIG_ELEM_SLURPY_LOL
                      +| nqp::const::SIG_ELEM_SLURPY_ONEARG) {
                        $param := $_ unless nqp::isconcrete($param);
                        last;
                    }

                    if $pos == $i {
                        $param := $_;
                    }
                    elsif $pos < nqp::elems(@object-args)
                      && nqp::atpos(@object-args,$pos)
                      && nqp::objprimspec(nqp::getattr($_,Parameter,'$!type')) {
                        $object-miss := 1;
                    }
                    ++$pos;
                }
            }

            # A candidate with a native parameter where the call passes an
            # object is out of reach of the dispatch.
            next if $value && $dispatcher && $object-miss;

            return 0 unless nqp::isconcrete($param);

            my int $pflags := nqp::getattr_i($param,Parameter,'$!flags');
            return 0 if $pflags +& nqp::const::SIG_ELEM_IS_RW;

            return 0 if $value
              && $pflags
                +& (nqp::const::SIG_ELEM_IS_RAW
                     +| nqp::const::SIG_ELEM_SLURPY_LOL
                     +| nqp::const::SIG_ELEM_SLURPY_ONEARG
                   );

            return 0 if $value
              && $dispatcher
              && nqp::objprimspec(nqp::getattr($param,Parameter,'$!type'));

            # A slurpy that keeps its arguments' containers keeps the
            # reference, as a container argument stays a live view of the
            # variable there. A native sub's slurpy takes the value, since
            # the native call has no container to keep.
            return 0
              if ($pflags +& (nqp::const::SIG_ELEM_SLURPY_LOL
                             +| nqp::const::SIG_ELEM_SLURPY_ONEARG
                           )
                    || $pflags +& nqp::const::SIG_ELEM_SLURPY_POS
                         && $pflags +& nqp::const::SIG_ELEM_IS_RAW
                 )
              && nqp::isnull(
                   nqp::how_nd($_).find_method(
                     $_,'CUSTOM-DISPATCHER',:no_fallback
                   )
                 );
        }
        1
    }

    # The node the given argument code yields, behind any statement
    # wrappers.
    method IMPL-ARG-RESULT-NODE(Mu $node) {
        nqp::while(
         (nqp::istype($node,QAST::Stmts) || nqp::istype($node,QAST::Stmt))
            && $node.elems,
          $node := nqp::atpos($node.list,$node.resultchild // -1)
        );
        $node
    }

    # The native type the given code yields in argument position, or Mu
    # when it yields an object or the kind cannot be read off the code:
    # a declared return, the result of a statement list, or a raw op by
    # the kind its name ends in. A Want yields its object default there,
    # which carries a Failure or a Nil the native alternatives cannot.
    method IMPL-ARG-NATIVE-TYPE(Mu $node) {
        my $returns := $node.returns;
        return $returns if nqp::objprimspec($returns);
        my $result := self.IMPL-ARG-RESULT-NODE($node);
        return self.IMPL-ARG-NATIVE-TYPE($result)
            unless nqp::eqaddr($result, $node);
        if nqp::istype($node, QAST::Op) {
            # Only an op whose kind suffix names its result speaks for
            # the temporary: the raw assignment and arithmetic ops a
            # native assignment or an inlined operator body compiles to.
            # A comparison op's suffix names its operands, and a box or
            # reference op's result is an object, so anything else is
            # left to the boxed default.
            my str $op := $node.op;
            if nqp::eqat($op, 'assign_', 0) || nqp::eqat($op, 'add_', 0)
                || nqp::eqat($op, 'sub_', 0) || nqp::eqat($op, 'mul_', 0)
                || nqp::eqat($op, 'div_', 0) || nqp::eqat($op, 'mod_', 0)
                || nqp::eqat($op, 'neg_', 0) || nqp::eqat($op, 'pow_', 0) {
                return int  if nqp::eqat($op, '_i', -2);
                return uint if nqp::eqat($op, '_u', -2);
                return num  if nqp::eqat($op, '_n', -2);
                return str  if nqp::eqat($op, '_s', -2);
            }
        }
        Mu
    }

    # Bind the given argument code to a temporary in the given statement
    # list, and return the temporary's read, of the argument's native kind
    # where it has one.
    method IMPL-BIND-TEMPORARY(Mu $stmts, str $prefix, Mu $arg) {
        my str $name := QAST::Node.unique($prefix);
        my $type     := self.IMPL-ARG-NATIVE-TYPE($arg);
        my $returns  := nqp::objprimspec($type) ?? $type !! $arg.returns;
        $stmts.push(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>, :$returns),
            $arg
          )
        );
        QAST::Var.new(:$name, :scope<local>, :$returns);
    }

    # Splice the given routine's inline info in place of a call to it, with
    # the argument code standing in for the parameter placeholders, or null
    # when the routine carries no inline info. An argument used other than
    # exactly once in the body is bound to a temporary first, so its code
    # runs once regardless. A native reference argument bound to a
    # never-rw parameter is downgraded to a value read, as the reference
    # would only re-box on every use in the spliced body. A value read
    # followed by an impure argument puts every impure argument into a
    # temporary, in order, so the body reads the variable after them.
    method IMPL-CT-INLINE-QAST(RakuAST::IMPL::QASTContext $context, Mu $routine, Mu @args-qast) {
        my $info := nqp::getattr($routine, Routine, '$!inline_info');
        return nqp::null() unless nqp::isconcrete($info) && nqp::istype($info, QAST::Node);
        return nqp::null() if nqp::can($routine, 'soft') && $routine.soft;
        self.note("SPLICE ", $routine.name)
            if nqp::existskey(nqp::getenvhash(), 'RAKUDO_INLINE_DEBUG');
        my $sig := nqp::getattr($routine, Code, '$!signature');
        my @params := nqp::isconcrete($sig)
            ?? nqp::getattr($sig, Signature, '@!params')
            !! nqp::list();
        my @usages;
        $info.count_inline_placeholder_usages(@usages);
        my $inlined := QAST::Stmts.new();
        my @fillers;
        my @args;
        my int $n := nqp::elems(@args-qast);
        my int $i := -1;
        while ++$i < $n {
            my $arg := nqp::atpos(@args-qast, $i);
            # Every parameter of a routine with inline info is native. A
            # native variable argument already carries its native type,
            # but a literal's code offers the native form only where that
            # form is wanted, and falls back to the boxed value anywhere
            # else. The bound parameter would have been the native value
            # throughout, so its native form stands in.
            if $i < nqp::elems(@params) && nqp::istype($arg, QAST::Want) {
                my int $ps := nqp::objprimspec(nqp::getattr(
                    nqp::atpos(@params, $i), Parameter, '$!type'));
                if $ps {
                    my str $want := $ps == 1 ?? 'Ii' !! $ps == 2 ?? 'Nn' !! 'Ss';
                    my int $j := 1;
                    my int $alts := $arg.elems;
                    while $j < $alts {
                        if nqp::atpos($arg.list, $j) eq $want {
                            $arg := nqp::atpos($arg.list, $j + 1);
                            last;
                        }
                        $j := $j + 2;
                    }
                }
            }
            unless $*COMPILING_CORE_SETTING {
                if nqp::istype($arg, QAST::Var) && nqp::objprimspec($arg.returns) {
                    my str $scope := $arg.scope;
                    if ($scope eq 'lexicalref' || $scope eq 'attributeref')
                        && self.IMPL-PARAM-NEVER-RW($routine, $i, $n) {
                        $arg.scope($scope eq 'lexicalref' ?? 'lexical' !! 'attribute');
                    }
                }
            }
            nqp::push(@args, $arg);
        }
        # A native variable is read where the inlined op runs, whether
        # by value or through a reference under a statement wrapper.
        my int $reorder;
        my int $read;
        for @args {
            my $result := self.IMPL-ARG-RESULT-NODE($_);
            if nqp::istype($result, QAST::Var) && nqp::objprimspec($result.returns)
                && !$result.decl {
                $read := 1;
            }
            elsif $read && !self.IMPL-ARG-IS-PURE($_) {
                $reorder := 1;
            }
        }
        # An impure argument's temporary comes ahead of every other, so a
        # read bound to a temporary for its several uses still follows it.
        if $reorder {
            $i := -1;
            while ++$i < $n {
                my $arg := nqp::atpos(@args, $i);
                nqp::bindpos(@fillers, $i, self.IMPL-BIND-TEMPORARY($inlined, '_inline_arg_', $arg))
                    unless self.IMPL-ARG-IS-PURE($arg);
            }
        }
        $i := -1;
        while ++$i < $n {
            next unless nqp::isnull(nqp::atpos(@fillers, $i));
            my $arg := nqp::atpos(@args, $i);
            my $usage := nqp::atpos(@usages, $i);
            nqp::bindpos(@fillers, $i, !nqp::isnull($usage) && $usage == 1
                ?? $arg
                !! self.IMPL-BIND-TEMPORARY($inlined, '_inline_arg_', $arg));
        }
        $inlined.push($info.substitute_inline_placeholders(@fillers));
        # The routine's return type, read raw: a method dispatch on the
        # routine can not be made while the setting holding it is still
        # being compiled.
        if nqp::isconcrete($sig) {
            my $returns := nqp::getattr($sig, Signature, '$!returns');
            $inlined.returns($returns)
                unless nqp::isnull($returns) || nqp::isconcrete($returns);
        }
        $inlined
    }
}

# Details about an undeclared symbol.
class RakuAST::UndeclaredSymbolDescription {
    has str $.name;

    method new(str $name) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::UndeclaredSymbolDescription,
          '$!name',$name
        );
        $obj
    }
}

class RakuAST::UndeclaredSymbolDescription::Routine
  is RakuAST::UndeclaredSymbolDescription
{
    method IMPL-REPORT(
      RakuAST::Lookup $node,
                   Mu $types,
                   Mu $routines,
                   Mu $other
    ) {
        # A synthesized node has no origin to take a line number from, so
        # fall back to the first line rather than derailing the report.
        my $line := try $node.origin.as-match.line;
        nqp::bindkey($routines,self.name,[$line || 1]);
    }
}

class RakuAST::UndeclaredSymbolDescription::Type
  is RakuAST::UndeclaredSymbolDescription
{
    method IMPL-REPORT(
      RakuAST::Lookup $node,
                   Mu $types,
                   Mu $routines,
                   Mu $other
    ) {
        my $line := try $node.origin.as-match.line;
        nqp::bindkey($types,self.name,[$line || 1]);
    }
}

# Some program elements are not really lookups, but require the resolution
# of symbols as part of their compilation. For example, a positional regex
# access depends on `&postcircumfix:<[ ]>` and `$/`, while an `unless`
# statement depends on `Empty` (as that's what it evaluates to in the case
# there the condition is not matched). Implicit lookups are not children of
# the node, but they will receive their parse/begin time prior to the node's
# parse time.
role RakuAST::ImplicitLookups {
    has List $!implicit-lookups-cache;

    # A node typically implements this to specify the implicit lookups
    # that it needs. This is called once per instance of a node and then
    # remains constant. Nodes that may be mutated must instead implement
    # get-implicit-lookups and handle the caching themselves.
    method PRODUCE-IMPLICIT-LOOKUPS() { [] }

    # Get a list of the implicit lookups.
    method get-implicit-lookups() {
        nqp::isconcrete(self)
          ?? $!implicit-lookups-cache
               // nqp::bindattr(
                    self,
                    RakuAST::ImplicitLookups,
                    '$!implicit-lookups-cache',
                    self.PRODUCE-IMPLICIT-LOOKUPS
                  )
          !! []
    }

    # Take over the implicit lookups of another node.
    method IMPL-SET-IMPLICIT-LOOKUPS(List $lookups) {
        nqp::bindattr(self,RakuAST::ImplicitLookups,
          '$!implicit-lookups-cache',$lookups
        )
    }

    # Drive the implicit lookups to their begin time.
    method implicit-lookups-to-begin-time(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # We use null to pad out lookup lists so that they always
        # have the same number of elements regardless of whether
        # some lookups can only be conditionally included in the list
        for self.get-implicit-lookups {
            $_.to-begin-time($resolver, $context) unless nqp::isnull($_);
        }
    }
}

# Anything that needs to stub packages into existence -- or to fill in stubbed packages -- does RakuAST::PackageInstaller
role RakuAST::PackageInstaller {
    ### Consuming classes must define:
    #    method IMPL-GENERATE-LEXICAL-DECLARATION(str $name, Mu $type-object) { ... }

    # Worries from installing the symbol. Installation runs at BEGIN time,
    # before the parser has attached the node's origin, so a worry raised
    # right away could never carry the declaration's file and line. They
    # are kept here and reported at check time instead.
    has Mu $!install-worries;

    method add-install-worries() {
        if nqp::isconcrete($!install-worries) {
            self.add-worry($_) for $!install-worries;
        }
    }

    method is-stub() { False }
    method defuse-stub() { }

    # Install a symbol via the package's WHO rather than the underlying
    # storage hash. The serialization write barrier only marks the object
    # named in the write, and a Stash's storage hash may be a fresh clone
    # that belongs to no serialization context. Writing to the storage
    # directly can therefore leave a precompilation without a repossession
    # entry for a stash it modified, so modules loading it never see the
    # symbol and same-named packages diverge instead of merging.
    method IMPL-STASH-BIND(Mu $package, str $key, Mu $value) {
        nqp::bindkey($package.WHO, $key, $value);
    }

    method IMPL-INSTALL-PACKAGE(
        RakuAST::Resolver  $resolver,
                      str  $scope,
            RakuAST::Name  $name,
                       Mu  $current-package,
                       Mu :$meta-object
    ) {
        # Anonymous declarations install no symbol, whether the name itself
        # is anonymous or the declaration is `anon`-scoped.
        return Nil unless $name.is-installable;
        return Nil if $scope eq 'anon';

        my $orig-scope := $scope;
        my $target;
        my $final;
        my $lexical;
        my $lexical-stub;
        my $type-object := nqp::eqaddr($meta-object,Mu)
          ?? self.stubbed-meta-object
          !! $meta-object;

        # When the setting resolves the parent of a multi-part install,
        # the declaration is a cross-compunit reload. Capture which
        # parent that was and treat the install collision as silent
        # only when $target is still that exact parent at check time.
        # The chase loop below may reassign $target to a freshly
        # created intermediate stub, which is ours.
        my $setting-resolved-target;

        my $illegal-pseudo-package :=
          $name.contains-pseudo-package-illegal-for-declaration;
        $resolver.add-sorry(
          $resolver.build-exception('X::PseudoPackage::InDeclaration',
            :pseudo-package($illegal-pseudo-package),
            :action(self.dba ~ ' name')
          )
        ) if $illegal-pseudo-package;

        if $name.is-identifier {
            $final := $name.canonicalize(:colonpairs(0));
            $lexical := $resolver.resolve-lexical-constant($final);

            # Capture a stub package an import already installed under this
            # name. Resolving the name here finds this declaration itself,
            # and the lexical merge below rebinds the import to this
            # declaration's type object, so query the generated lexical and
            # do it before that merge. The stash upgrade further down needs
            # the stub itself so this package can adopt its WHO, which other
            # compilation units may already share and write to.
            my $generated :=
              $resolver.current-scope.find-generated-lexical($final);
            $lexical-stub := $generated.compile-time-value
              if $generated
              && nqp::istype($generated,RakuAST::CompileTimeValue)
              && nqp::istype(
                   $generated.compile-time-value.HOW,Metamodel::PackageHOW
                 );

            # `my package EXPORT` names a package the compunit already declares
            # implicitly. Reuse that lexical, pointing it at the new package,
            # rather than declaring a second of the same name and colliding.
            $scope eq 'my'
              && nqp::istype(
                   $lexical,RakuAST::VarDeclaration::Implicit::Constant
            ) && nqp::istype(
                   $lexical.compile-time-value.HOW, Metamodel::PackageHOW
            ) ?? $lexical.set-value($type-object)
              !! $resolver.current-scope.merge-generated-lexical-declaration(
                   :$resolver,
                   self.IMPL-GENERATE-LEXICAL-DECLARATION($final, $meta-object)
                 );

            # If `our`-scoped, also put it into the current package.
            if $scope eq 'our' {
                $target := $current-package;

                my $value := nqp::atkey(
                  $resolver.IMPL-STASH-HASH($target),$final
                );

                # An uncomposed existing type is an incomplete declaration
                # (a stub, or one whose body failed to compile); the new one
                # replaces it rather than colliding.
                $resolver.add-sorry(
                  $resolver.build-exception('X::Redeclaration',
                    :symbol($final)
                  )
                ) unless nqp::isnull($value)
                  || nqp::eqaddr($value,$type-object)
                  || nqp::istype($value.HOW,Metamodel::PackageHOW)
                  || (nqp::can($value.HOW, 'is_composed')
                       && !$value.HOW.is_composed($value)
                     );
            }

            # Upgrade what the name resolved to before this declaration
            # to a top level GLOBALish entry, as the multi-part branch
            # below does for a resolved leading part. `use` merges
            # GLOBALish into the consumer, which is the only route there
            # to a symbol nested under a unit-scoped module. The shadowed
            # lookup skips the whole current scope; a pre-existing symbol
            # here is an import's generated lexical, preferred first.
            # A name the compunit merely resolves from the setting or
            # outer context must stay out of GLOBALish. Hoisting it
            # would publish the setting type to every consumer and
            # collide with the consumer's own view of that name. The
            # exception is an our-scoped declaration installing into the
            # global stash itself, where the install below adopts the
            # hoisted entry's WHO and overwrites the entry right away.
            # No upgrade while compiling the setting, whose lexicals all
            # resolve without it. This runs after the collision check
            # above: when the current package is the global one, the
            # upgrade writes the very stash that check reads.
            if (my $setting := $resolver.setting) {
                my int $replaces-global-entry := $scope eq 'our'
                  && nqp::eqaddr($current-package, $resolver.get-global);
                my $pre-existing := $generated
                  && nqp::istype($generated,RakuAST::CompileTimeValue)
                  ?? $generated
                  !! $lexical;

                if nqp::isconcrete($pre-existing)
                  && nqp::istype($pre-existing,RakuAST::CompileTimeValue) {

                    $pre-existing := $replaces-global-entry
                      ?? $resolver.resolve-shadowed-lexical-constant($final)
                      !! $resolver.resolve-shadowed-lexical-constant-in-scopes(
                           $final
                    ) if nqp::eqaddr(
                           $pre-existing.compile-time-value,$type-object
                         );

                    self.IMPL-STASH-BIND(
                      $resolver.get-global,
                      $final,
                      $pre-existing.compile-time-value
                    ) if nqp::isconcrete($pre-existing)
                      && nqp::not_i(nqp::eqaddr(
                           $pre-existing.compile-time-value,$type-object
                         ))
                      && ($replaces-global-entry
                           || nqp::istype(
                                $pre-existing,RakuAST::Declaration::Import
                              )
                           || nqp::not_i(nqp::istype(
                                $pre-existing,RakuAST::Declaration::External
                              ))
                         );
                }
            }
        }
        else {
            my @parts := nqp::clone(self.IMPL-UNWRAP-LIST($name.parts));
            $final := nqp::pop(@parts).name;
            nqp::shift(@parts)
              if nqp::istype(
                   nqp::atpos(@parts,0),RakuAST::Name::Part::EmptyEdge
                 );
            my $first-read := nqp::atpos(@parts,0).name;
            my $resolved := $resolver.partially-resolve-name-constant(
              RakuAST::Name.new(|@parts)
            );

            # In 6.e and later, detect when the resolved path would
            # install over the enclosing package (e.g. class Foo::Bar
            # declared inside module Foo::Bar) and clear $resolved so
            # the else branch creates intermediate stubs under the
            # current package, producing Foo::Bar::Foo::Bar.
            # In 6.d and earlier, let $resolved stand so the legacy
            # silent-replace path below does the ModuleHOW steal_WHO
            # overwrite, matching the traditional grammar.
            if $resolved && self.IMPL-LANGUAGE-REVISION >= 3 {
                my $check           := self.IMPL-UNWRAP-LIST($resolved);
                my $check-target    := nqp::atpos($check,0);
                my $check-remaining := self.IMPL-UNWRAP-LIST($check[1]);

                $resolved := NQPMu
                  if nqp::not_i(nqp::elems($check-remaining))
                  && nqp::eqaddr(
                       nqp::atkey(
                         $resolver.IMPL-STASH-HASH($check-target),$final
                       ),
                       $current-package
                     );
            }

            if $resolved { # first parts of the name found
                $resolved := self.IMPL-UNWRAP-LIST($resolved);
                $target := nqp::atpos($resolved,0);

                # Capture the parent when the compilation unit's own scopes
                # or the setting resolve the leading name part. The own
                # scopes carry it for a class nested in a same-named unit
                # class, whose install must adopt the enclosing WHO, and an
                # in-source duplicate still dies through the our-package
                # declaration tracker. A leading part resolved from a
                # caller's frame, such as an EVAL redeclaring a class its
                # caller declared, is a plain redeclaration and must still
                # reach the collision check.
                my int $in-scopes;
                if nqp::atpos($resolved,2) eq 'lexical' {
                    if nqp::isconcrete(
                         $resolver.resolve-lexical-constant-in-scopes(
                           $first-read
                         )
                       ) {
                        $in-scopes := 1;
                        $setting-resolved-target := $target;
                    }
                    else {
                        my $lexical-first :=
                          $resolver.resolve-lexical-constant($first-read);
                        my $in-setting :=
                          $resolver.resolve-lexical-constant-in-setting(
                            $first-read
                          );

                        $setting-resolved-target := $target
                          if nqp::isconcrete($lexical-first)
                          && nqp::isconcrete($in-setting)
                          && nqp::eqaddr(
                               $lexical-first.compile-time-value,
                               $in-setting.compile-time-value
                             );
                    }
                }

                # Upgrade a lexically imported top level package to global.
                # Only a name the compilation unit's own scopes carry
                # qualifies, such as an import. A leading part resolved
                # from the setting or outer context must not be published
                # into this unit's GLOBALish, which every consumer merges
                # in.
                nqp::bindkey(
                  $resolver.get-global.WHO,
                  $first-read,
                  $resolver.resolve-lexical($first-read).compile-time-value
                ) if $scope eq 'our'
                  && nqp::isge_i(nqp::elems(@parts),1)
                  && $in-scopes;

                my $parts  := nqp::atpos($resolved,1);
                @parts := self.IMPL-UNWRAP-LIST($parts);

                # Ensure we install the package into the parent stash
                $scope := 'our';

                if nqp::elems(@parts) {
                    my $longname := $target.HOW.name($target);

                    for @parts {
                        $longname := $longname ~ '::' ~ $_.name;
                        my $package :=
                          Metamodel::PackageHOW.new_type(name => $longname);
                        $package.HOW.compose($package);
                        self.IMPL-STASH-BIND($target,$_.name,$package);
                        $target := $package;
                    }
                }
            }
            else {
                my $first-read := nqp::shift(@parts).name;
                $target := Metamodel::PackageHOW.new_type(:name($first-read));
                $target.HOW.compose($target);
                $resolver.current-scope.merge-generated-lexical-declaration(
                  :$resolver,
                  RakuAST::Declaration::LexicalPackage.new(
                    :lexical-name($first-read),
                    :compile-time-value($target),
                    :package(self)
                  )
                );

                # The slot is empty: the partial resolution above covers
                # the lexical scopes, GLOBAL, and the enclosing package's
                # stash, and an occupied slot takes the resolved branch.
                self.IMPL-STASH-BIND($current-package, $first-read, $target)
                  if $scope eq 'our';

                # Ensure we install the package into the generated stub
                $scope := 'our';

                my $longname := $first-read;
                for @parts {
                    $longname := $longname ~ '::' ~ $_.name;
                    my $package :=
                      Metamodel::PackageHOW.new_type(:name($longname));
                    $package.HOW.compose($package);
                    self.IMPL-STASH-BIND($target, $_.name, $package);
                    $target := $package;
                }
            }
        }

        # Catch in-source dupes the install-collision check below
        # silent-replaces: multi-part names (lexical-decl merge only
        # sees the leading identifier) and identifier dupes inside
        # an augment body (augment opens a fresh lexical scope). A
        # prior `package` declarator is itself a silent-replace target,
        # so do not flag it here either.
        $resolver.add-sorry(
          $resolver.build-exception('X::Redeclaration',
            :symbol($name.canonicalize(:colonpairs(0)))
          )
        ) if ($orig-scope eq 'our' || $orig-scope eq 'unit')
          && (my $existed := $resolver.declare-our-package($target,$final,self))
          && (!$name.is-identifier || $resolver.in-augment-scope)
          && $existed.declarator ne 'package';

        # Upgrade a lexically imported package stub to package scope if it
        # exists, but only an actual PackageHOW stub. A name resolving to a
        # concrete builtin (e.g. `grammar Grammar` finding the CORE Grammar)
        # is shadowed by this declaration, not adopted; injecting it makes
        # the silent-replace below steal the builtin's WHO out of the
        # setting's serialization context, which breaks precompilation.
        # The stub was captured before the lexical merge, which rebinds the
        # resolved declaration to this declaration's own type object.
        if nqp::not_i(nqp::eqaddr($lexical-stub,NQPMu)) && $scope eq 'our' {
            self.IMPL-STASH-BIND($target, $final, $lexical-stub);
        }

        if $scope eq 'our' {
            if nqp::not_i(nqp::isnull(
                 (my $existing := nqp::atkey(
                   $resolver.IMPL-STASH-HASH($target),$final
                 ))
               )) && nqp::not_i(nqp::eqaddr($existing,$type-object)) {

                if self.IMPL-SHOULD-SILENT-REPLACE(
                  $existing, $current-package, $name, $orig-scope,
                  nqp::eqaddr($target,$setting-resolved-target)
                ) {
                    self.IMPL-MAYBE-WORRY-SAME-NAME-AS-ENCLOSING(
                      $resolver, $existing, $type-object, $current-package,
                      $name
                    );
                    nqp::setwho($type-object,$existing.WHO);
                }
                else {
                    $resolver.add-sorry(
                      $resolver.build-exception('X::Redeclaration',
                        :symbol($name.canonicalize)
                      )
                    );
                }
            }
            self.IMPL-STASH-BIND($target, $final, $type-object);
        }
    }

    # Conditions under which an `our`-scoped install collision is
    # silently replaced rather than raising X::Redeclaration. Stub
    # PackageHOW upgrades; 6.d `module Foo::Bar { class Foo::Bar { } }`
    # enclosing-module replace; identifier and `my`-scope (caught
    # elsewhere); and cross-compunit reload (target resolved through
    # the setting), matching legacy `install_package`.
    method IMPL-SHOULD-SILENT-REPLACE(
                 Mu $existing,
                 Mu $current-package,
      RakuAST::Name $name,
                str $orig-scope,
                int $target-from-setting
    ) {
        $target-from-setting
          || $orig-scope eq 'my'
          || nqp::istype($existing.HOW,Metamodel::PackageHOW)
          || $name.is-identifier
          || (self.IMPL-LANGUAGE-REVISION < 3
               && nqp::istype($existing.HOW,Metamodel::ModuleHOW)
               && nqp::eqaddr($existing,$current-package)
             )
    }

    # Queue a SameNameAsEnclosing worry when a declaration silently
    # replaces its enclosing module or package with a non-container
    # kind on pre-6.e code. All gating lives here so the installer
    # call site stays readable.
    method IMPL-MAYBE-WORRY-SAME-NAME-AS-ENCLOSING(
      $resolver, $existing, $type-object, $current-package, $name
    ) {
        if self.IMPL-LANGUAGE-REVISION < 3
          && !$name.is-identifier
          && nqp::eqaddr($existing,$current-package) {
            my $existingHOW := $existing.HOW;
            my $enclosing-kind := nqp::istype($existingHOW,Metamodel::ModuleHOW)
              ?? 'module'
              !! nqp::istype($existingHOW,Metamodel::PackageHOW)
                ?? 'package'
                !! '';

            my int $inner-is-containerlike :=
              nqp::istype($type-object.HOW,Metamodel::ModuleHOW)
                || nqp::istype($type-object.HOW,Metamodel::PackageHOW);

            if $enclosing-kind && nqp::not_i($inner-is-containerlike) {
                nqp::bindattr(self,RakuAST::PackageInstaller,
                  '$!install-worries',[]
                ) unless nqp::isconcrete($!install-worries);

                nqp::push(
                  $!install-worries,
                  $resolver.build-exception('X::Package::SameNameAsEnclosing',
                    :kind(self.declarator),
                    :enclosing-kind($enclosing-kind),
                    :name($existing.HOW.name($existing))
                  )
                );
            }
        }
    }
}
